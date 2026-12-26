use itertools::Itertools as _;

use crate::{
    Error, GameAction, GameStateExt as _, GoToActionTile, InventoryGoal,
    ItemIterExt as _, ItemLookupExt as _, MenuCloser,
};
use game_state::{
    GameState, Item, ItemCategory, ItemId, SeededRng, StaticState,
};

use super::{
    SellToMerchantGoal,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct GeodeCrackingGoal {
    sell_minerals: bool,
    sell_gems: bool,
    sell_iridium_ore: bool,
    target_money: Option<i32>,
}

pub struct GeodePredictor {
    geodes_cracked: u32,
    game_id: u64,
    multiplayer_id: i64,
    lowest_mine_level_reached: i32,
}

impl Default for GeodeCrackingGoal {
    fn default() -> Self {
        Self::new()
    }
}

impl GeodeCrackingGoal {
    pub fn new() -> Self {
        Self {
            sell_minerals: false,
            sell_gems: false,
            sell_iridium_ore: false,
            target_money: None,
        }
    }

    pub fn sell_minerals(self, sell_minerals: bool) -> Self {
        Self {
            sell_minerals,
            ..self
        }
    }

    pub fn sell_gems(self, sell_gems: bool) -> Self {
        Self { sell_gems, ..self }
    }

    pub fn sell_iridium_ore(self, sell_iridium_ore: bool) -> Self {
        Self {
            sell_iridium_ore,
            ..self
        }
    }

    pub fn target_money(self, target_money: i32) -> Self {
        Self {
            target_money: Some(target_money),
            ..self
        }
    }

    #[allow(dead_code)]
    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let mut available =
            InventoryGoal::current().total_stored_and_carried(game_state)?;
        if let Some(held_item) = Self::held_item(game_state) {
            *available.entry(&held_item.id).or_default() += held_item.count;
        }

        let has_any_geode = ItemId::GEODES
            .iter()
            .any(|geode| available.contains_key(geode));

        Ok(!has_any_geode)
    }

    fn held_item(game_state: &GameState) -> Option<&Item> {
        if let Some(menu) = game_state.geode_menu()
            && let Some(held_item) = &menu.held_item
        {
            return Some(held_item);
        }
        None
    }

    pub fn geode_order(
        &self,
        game_state: &GameState,
    ) -> Result<Vec<ItemId>, Error> {
        let available = game_state
            .iter_accessible_items()?
            .chain(Self::held_item(game_state))
            .item_counts();

        let total_geodes = ItemId::GEODES
            .iter()
            .map(|geode_id| available.item_count(geode_id))
            .sum::<usize>();
        if total_geodes == 0 {
            return Ok(Vec::new());
        }

        let predictor = GeodePredictor::new(game_state)?;

        let sell_prices: Vec<_> = (0..total_geodes)
            .map(|i| {
                ItemId::GEODES.map(|geode| {
                    let item =
                        predictor.predict_ahead(&game_state.statics, &geode, i);
                    if matches!(
                        item.category,
                        Some(
                            ItemCategory::Mineral
                                | ItemCategory::Gem
                                | ItemCategory::Ore
                        )
                    ) {
                        item.stack_price()
                    } else {
                        0
                    }
                })
            })
            .collect();

        // Initial ordering.  We're going to be optimizing the order
        // afterwards, so the initial order doesn't need to be
        // optimal.  (And the number of iterations checking for
        // pairwise swaps doesn't really depend on the initial
        // state, either.)
        let mut order: Vec<usize> = ItemId::GEODES
            .iter()
            .enumerate()
            .flat_map(|(j, geode_id)| {
                let count = available.item_count(geode_id);
                std::iter::repeat_n(j, count)
            })
            .collect();

        // Check all pairwise swaps to improve order.
        for _ in 0..4 {
            let mut changed = false;
            for i in 0..total_geodes {
                for j in i + 1..total_geodes {
                    let before_swap =
                        sell_prices[i][order[i]] + sell_prices[j][order[j]];
                    let after_swap =
                        sell_prices[i][order[j]] + sell_prices[j][order[i]];
                    if after_swap > before_swap {
                        order.swap(i, j);
                        changed = true;
                    }
                }
            }

            if !changed {
                break;
            }
        }

        Ok(order
            .into_iter()
            .map(|i| ItemId::GEODES[i].clone())
            .collect())
    }

    fn next_geode(
        &self,
        game_state: &GameState,
    ) -> Result<Option<ItemId>, Error> {
        Ok(self.geode_order(game_state)?.into_iter().next())
    }
}

impl BotGoal for GeodeCrackingGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Crack geodes".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let inventory = &game_state.player.inventory;

        let opt_next_geode = self.next_geode(game_state)?;

        let reserved_items = {
            let mut reserved = game_state.iter_reserved_items()?.item_counts();

            game_state.iter_stored_items("Farm")?.for_each(|stored| {
                reserved.remove_item(&stored.id, stored.count);
            });
            reserved
        };

        let mut money_after_selling = game_state.player.current_money;
        let to_sell = SellToMerchantGoal::new("Blacksmith").sell_all(
            inventory
                .iter_items()
                .filter(|item| {
                    (self.sell_iridium_ore && item.id == ItemId::IRIDIUM_ORE)
                        || item
                            .category
                            .map(|category| match category {
                                ItemCategory::Gem => self.sell_gems,
                                ItemCategory::Mineral => self.sell_minerals,
                                _ => false,
                            })
                            .unwrap_or(false)
                })
                .filter_map(|item| {
                    let new_count = item
                        .count
                        .saturating_sub(reserved_items.item_count(&item.id));
                    (new_count > 0).then(|| item.clone().with_count(new_count))
                })
                .sorted_by_key(|item| item.price * (item.count as i32))
                .scan(game_state.player.current_money, |cumsum, item| {
                    let before_sell = *cumsum;
                    *cumsum += item.stack_price();
                    money_after_selling = *cumsum;
                    Some((before_sell, item))
                })
                .filter(|(cumsum, _)| {
                    self.target_money
                        .map(|target| *cumsum < target)
                        .unwrap_or(true)
                })
                .map(|(_, item)| item),
        );

        let has_full_inventory = inventory.num_empty_slots().saturating_sub(
            if Self::held_item(game_state)
                .filter(|held| inventory.current_slot(held).is_none())
                .is_some()
            {
                1
            } else {
                0
            },
        ) == 0;

        let can_pay_for_geode = game_state.player.current_money >= 25;
        let reached_target_money = self
            .target_money
            .map(|target| money_after_selling >= target)
            .unwrap_or(false);

        if opt_next_geode.is_none()
            || has_full_inventory
            || !can_pay_for_geode
            || reached_target_money
        {
            if game_state.geode_menu().is_some() {
                return Ok(MenuCloser::new().into());
            } else if (opt_next_geode.is_some()
                || game_state.player.room_name == "Blacksmith")
                && !to_sell.is_completed(game_state)
            {
                return Ok(to_sell.into());
            }
        }

        if reached_target_money || !can_pay_for_geode {
            return Ok(BotGoalResult::Completed);
        }

        let Some(next_geode) = opt_next_geode else {
            return Ok(BotGoalResult::Completed);
        };

        let prepare = InventoryGoal::current().with(
            ItemId::GEODES
                .into_iter()
                .map(|geode_type| geode_type.with_count(1000)),
        );
        if !prepare.is_completed(game_state)? {
            let prepare = prepare.with(ItemId::HOE).otherwise_empty();
            let prepare = if self.sell_gems {
                prepare.with_category(ItemCategory::Gem)
            } else {
                prepare
            };
            let prepare = if self.sell_minerals {
                prepare.with_category(ItemCategory::Mineral)
            } else {
                prepare
            };
            return Ok(prepare.into());
        }

        if let Some(menu) = game_state.dialogue_menu() {
            let Some(pixel) = menu.response_pixel("Process") else {
                // Not the blacksmith menu, so close it and proceed.
                return Ok(MenuCloser::new().into());
            };

            actions.do_action(GameAction::MouseOverPixel(pixel));
            actions.do_action(GameAction::LeftClick);
            return Ok(BotGoalResult::InProgress);
        }

        let Some(menu) = game_state.geode_menu() else {
            let goal = GoToActionTile::new("Blacksmith")
                .cancel_if(|game_state| game_state.geode_menu().is_some());
            return Ok(goal.into());
        };

        if menu.is_cracking_geode {
            return Ok(BotGoalResult::InProgress);
        }

        let (pixel, click) = if let Some(held_item) = &menu.held_item {
            if held_item.is_same_item(next_geode) {
                // The cursor is holding the correct geode, so drop it onto
                // Clint's anvil.
                (menu.crack_geode_button, GameAction::LeftClick)
            } else {
                // The cursor is holding an item, but it's not the
                // geode we want to open.
                let empty_slot =
                    inventory.empty_slot().ok_or(Error::ExpectedEmptySlot)?;
                (
                    menu.player_item_locations[empty_slot],
                    GameAction::LeftClick,
                )
            }
        } else {
            // The cursor is not holding an item, so pick one up.
            let next_slot = inventory
                .current_slot(&next_geode)
                .ok_or_else(|| Error::ExpectedItemInInventory(next_geode))?;
            (
                menu.player_item_locations[next_slot],
                GameAction::RightClick,
            )
        };

        actions.do_action(GameAction::MouseOverPixel(pixel));
        actions.do_action(click);
        Ok(BotGoalResult::InProgress)
    }
}

impl GeodePredictor {
    pub fn new(game_state: &GameState) -> Result<Self, Error> {
        let geodes_cracked =
            game_state.globals.get_stat("geodesCracked").unwrap_or(0);
        // The `Utility.getTreasureFromGeode` function uses the
        // current number of geodes cracked to seed the RNG.  However,
        // the `GeodeMenu.update` menu increments the number of geodes
        // cracked before calling `Utility.getTreasureFromGeode`.
        // Therefore, we must increment the count in order to match
        // the value used by `getTreasureFromGeode`.
        let geodes_cracked = geodes_cracked + 1;

        let game_id = game_state.globals.game_id;
        let multiplayer_id = game_state.globals.multiplayer_id;
        let lowest_mine_level_reached =
            game_state.globals.lowest_mine_level_reached;

        Ok(Self {
            geodes_cracked,
            game_id,
            multiplayer_id,
            lowest_mine_level_reached,
        })
    }

    fn generate_rng(&self, other_geodes: usize) -> SeededRng {
        let geodes_cracked = self.geodes_cracked + (other_geodes as u32);
        let mut rng = SeededRng::from_stardew_seed([
            geodes_cracked as f64,
            (self.game_id / 2) as f64,
            ((self.multiplayer_id as i32) / 2) as f64,
        ]);

        for _ in 0..2 {
            let num = rng.rand_in_range(1..10);
            for _ in 0..num {
                rng.rand_i32();
            }
        }

        rng
    }

    pub fn predict_ahead(
        &self,
        statics: &StaticState,
        geode: &ItemId,
        other_geodes: usize,
    ) -> Item {
        let geode_data = if geode == &ItemId::GEODE {
            &statics.geode
        } else if geode == &ItemId::FROZEN_GEODE {
            &statics.frozen_geode
        } else if geode == &ItemId::MAGMA_GEODE {
            &statics.magma_geode
        } else if geode == &ItemId::OMNI_GEODE {
            &statics.omni_geode
        } else {
            panic!("Could not find geode data for {geode}")
        };

        let mut rng = self.generate_rng(other_geodes);

        // Skip one roll used to check for Qi Beans.  (Roll occurs
        // regardless of whether Qi Beans can currently drop.)
        rng.rand_i32();

        if !geode_data.drops_default_items || rng.rand_bool() {
            for drop in &geode_data.drops {
                if !rng.rand_weighted_bool(drop.chance as f32) {
                    continue;
                }
                if let Some(cond) = &drop.condition {
                    // Prismatic Shards may not appear before the
                    // player's 16th geode being cracked.  This
                    // condition is checked after the RNG call, so the
                    // RNG state is still updated even if the
                    // condition prevents a Prismatic Shard from being
                    // produced.
                    assert_eq!(
                        cond, "PLAYER_STAT Current GeodesCracked 16",
                        "TODO: Handle conditions other than \
                         OmniGeode's condition for Prismatic Shards."
                    );

                    if self.geodes_cracked + (other_geodes as u32) < 16 {
                        continue;
                    }
                }
                let num_options = drop.item_list.len() as i32;
                let index = rng.rand_in_range(0..num_options) as usize;
                return statics
                    .enriched_item(drop.item_list[index].clone().into());
            }
        }

        let mut amount = rng.rand_in_range(0..3) * 2 + 1;
        if rng.rand_float() < 0.1 {
            amount = 10;
        }
        if rng.rand_float() < 0.01 {
            amount = 20;
        }

        let output_id = if rng.rand_bool() {
            match rng.rand_in_range(0..4) {
                0 | 1 => "(O)390",
                2 => {
                    amount = 1;
                    "(O)330"
                }
                _ => {
                    // Generate an Earth Crystal, Frozen Tear, or Fire Quartz
                    amount = 1;
                    if geode == &ItemId::GEODE {
                        "(O)86"
                    } else if geode == &ItemId::FROZEN_GEODE {
                        "(O)84"
                    } else if geode == &ItemId::MAGMA_GEODE {
                        "(O)82"
                    } else if geode == &ItemId::OMNI_GEODE {
                        match rng.rand_in_range(0..3) {
                            0 => "(O)82",
                            1 => "(O)84",
                            _ => "(O)86",
                        }
                    } else {
                        unreachable!("Item id {geode} was not a geode")
                    }
                }
            }
        } else if geode == &ItemId::GEODE {
            match rng.rand_in_range(0..3) {
                0 => "(O)378",
                1 if self.lowest_mine_level_reached > 25 => "(O)380",
                1 => "(O)378",
                _ => "(O)382",
            }
        } else if geode == &ItemId::FROZEN_GEODE {
            match rng.rand_in_range(0..4) {
                0 => "(O)378",
                1 => "(O)380",
                2 => "(O)382",
                _ if self.lowest_mine_level_reached > 75 => "(O)384",
                _ => "(O)380",
            }
        } else if geode == &ItemId::MAGMA_GEODE || geode == &ItemId::OMNI_GEODE
        {
            match rng.rand_in_range(0..5) {
                0 => "(O)378",
                1 => "(O)380",
                2 => "(O)382",
                3 => "(O)384",
                _ => {
                    amount = amount / 2 + 1;
                    "(O)386"
                }
            }
        } else {
            unreachable!("Item id {geode} was not a geode")
        };

        statics
            .enriched_item(ItemId::new(output_id).into())
            .with_count(amount as usize)
    }
}
