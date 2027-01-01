use game_state::{
    Bundle, BundleIngredient, GameState, Item, ItemId, ItemSet as _, Menu,
};
use itertools::{Either, Itertools as _};

use crate::{
    ActivateTile, Error, GameAction, GameStateExt as _, InventoryGoal,
    ItemLookupExt as _, MenuCloser,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct TurnInBundlesGoal {
    bundle_tick: Option<i32>,
}

impl TurnInBundlesGoal {
    pub fn new() -> Self {
        Self { bundle_tick: None }
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let can_donate = if game_state.player.room_name == "CommunityCenter" {
            self.to_turn_in(game_state, true)?.next().is_some()
        } else {
            self.can_complete_room(game_state)?
        };

        Ok(!can_donate)
    }

    fn can_complete_room(&self, game_state: &GameState) -> Result<bool, Error> {
        let remaining_bundles_per_room = game_state
            .statics
            .bundles
            .iter()
            .filter_map(|bundle| {
                let flags =
                    game_state.globals.bundles.get(&bundle.bundle_index)?;
                let num_completed =
                    flags.iter().map(|b| *b as usize).sum::<usize>();
                (num_completed < bundle.num_required)
                    .then(|| bundle.community_center_room.as_str())
            })
            .counts();

        let completable_bundles_per_room = self
            .to_turn_in(game_state, false)?
            .map(|(bundle, _)| bundle)
            .unique_by(|bundle| bundle.bundle_index)
            .map(|bundle| bundle.community_center_room.as_str())
            .counts();

        let has_completable_room =
            completable_bundles_per_room
                .iter()
                .any(|(room, completable)| {
                    remaining_bundles_per_room
                        .get(room)
                        .map(|remaining| completable >= remaining)
                        .unwrap_or(false)
                });

        Ok(has_completable_room)
    }

    fn to_turn_in<'a>(
        &self,
        game_state: &'a GameState,
        include_partial_bundles: bool,
    ) -> Result<impl Iterator<Item = (&'a Bundle, Option<Item>)> + 'a, Error>
    {
        let money = game_state.player.current_money;
        let mut available = if game_state.player.room_name == "CommunityCenter"
        {
            game_state.player.inventory.iter_items().item_counts()
        } else {
            game_state.iter_accessible_items()?.item_counts()
        };

        let has_catfish_bait = game_state
            .iter_accessible_items()?
            .find_map(|item| item.as_fishing_rod())
            .and_then(|rod| rod.bait.as_ref())
            .filter(|bait| {
                bait.id == ItemId::TARGETED_BAIT.with_subtype(ItemId::CATFISH)
            })
            .is_some();
        if !has_catfish_bait
            && let Some(worst_quality) = available
                .iter_items_with_quality(&ItemId::CATFISH.with_count(1))
                .map(|(id, _)| id)
                .next()
        {
            available.remove_item(&worst_quality, 1);
        }

        let available_copy = available.clone();
        let num_inventory_slots = game_state.player.inventory.num_slots();

        let iter = game_state
            .statics
            .bundles
            .iter()
            .filter_map(|bundle| {
                let flags =
                    game_state.globals.bundles.get(&bundle.bundle_index)?;
                Some((bundle, flags))
            })
            .map(|(bundle, flags)| {
                let num_completed =
                    flags.iter().map(|&b| b as usize).sum::<usize>();

                let num_completable = bundle
                    .ingredients
                    .iter()
                    .zip(flags)
                    .filter(|(ingredient, done)| match (ingredient, done) {
                        (_, true) => true,
                        (BundleIngredient::Item(item), _) => {
                            available.item_count(&item.id) >= item.count
                        }
                        (BundleIngredient::Gold(cost), _) => money >= *cost,
                    })
                    .count();

                let is_completed = num_completed >= bundle.num_required;
                let is_completable = num_completable >= bundle.num_required;

                (bundle, flags, num_completed, is_completed, is_completable)
            })
            .filter(|(_, _, _, is_completed, is_completable)| {
                *is_completed || *is_completable || include_partial_bundles
            })
            .sorted_by_key(|(bundle, _, _, is_completed, is_completable)| {
                (
                    !is_completed,
                    !is_completable,
                    bundle.num_bundles_to_unlock(),
                )
            })
            .scan(
                (0usize, 0i32),
                |cumsum, (bundle, flags, num_completed, _, is_completable)| {
                    let prev_completed_bundles = cumsum.0;
                    if is_completable
                        && prev_completed_bundles
                            >= bundle.num_bundles_to_unlock()
                    {
                        cumsum.0 += 1;
                        cumsum.1 += bundle.gp_cost(flags);
                    }
                    Some((
                        bundle,
                        flags,
                        num_completed,
                        prev_completed_bundles,
                        cumsum.1,
                    ))
                },
            )
            .filter(|(bundle, _, num_completed, _, _)| {
                *num_completed < bundle.num_required
            })
            .filter(move |(_, _, _, _, inclusive_gp_cost)| {
                money >= *inclusive_gp_cost
            })
            .filter(|(bundle, _, _, prev_completed_bundles, _)| {
                *prev_completed_bundles >= bundle.num_bundles_to_unlock()
            })
            .flat_map(move |(bundle, flags, num_completed, _, _)| {
                bundle
                    .ingredients
                    .iter()
                    .zip(flags)
                    .filter(|(_, done)| !**done)
                    .map(|(ingredient, _)| ingredient)
                    .filter(|ingredient| match ingredient {
                        BundleIngredient::Item(item) => {
                            available.item_count(&item.id) >= item.count
                        }
                        BundleIngredient::Gold(_) => true,
                    })
                    .sorted_by_key(|ingredient| ingredient.price())
                    .take(bundle.num_required - num_completed)
                    .map(move |ingredient| (bundle, ingredient))
            })
            .flat_map(move |(bundle, ingredient)| match ingredient {
                BundleIngredient::Gold(_) => {
                    Either::Left(std::iter::once((bundle, None)))
                }
                BundleIngredient::Item(item) => {
                    let num_available = available_copy.item_count(&item.id);

                    let have_enough = num_available >= item.count;
                    let iter = available_copy
                        .iter_items_with_quality(item)
                        .filter(move |_| have_enough)
                        .map(|(id, count)| id.with_count(count))
                        .map(move |item| (bundle, Some(item)));
                    Either::Right(iter)
                }
            })
            .scan(0usize, move |slots_used, (bundle, opt_item)| {
                *slots_used += opt_item.is_some() as usize;
                let max_slots = num_inventory_slots.saturating_sub(1);
                (*slots_used <= max_slots).then(|| (bundle, opt_item))
            });

        Ok(iter)
    }
}

impl BotGoal for TurnInBundlesGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Turn in bundles".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if self
            .bundle_tick
            .take_if(|tick| game_state.globals.game_mode_tick != *tick)
            .is_some()
        {
            // Completing rooms can cause changes to the walkability
            // of tiles within the Community Center.  It's too slow to
            // read these on each frame, so these are only updated on
            // request from a `BotGoal`.
            actions.refresh_current_location();
        }

        let Some((next_bundle, opt_next_item)) =
            self.to_turn_in(game_state, true)?.next()
        else {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        };

        if game_state.player.room_name != "CommunityCenter" {
            if !self.can_complete_room(game_state)? {
                return Ok(BotGoalResult::Completed);
            }

            let prepare = InventoryGoal::empty().with_exactly(
                self.to_turn_in(game_state, true)?
                    .filter_map(|(_, opt_item)| opt_item)
                    .item_counts()
                    .into_iter()
                    .map(|(id, count)| id.with_count(count)),
            );
            if !prepare.is_completed(game_state)? {
                return Ok(prepare.into());
            }
        }

        let menu = match &game_state.menu {
            Some(Menu::Junimo(junimo)) => junimo,
            Some(_) => {
                let cleanup = MenuCloser::new();
                return Ok(cleanup.into());
            }
            None => {
                let tile = next_bundle
                    .community_center_tile()
                    .expect("Bundle should exist in community center");
                let start = ActivateTile::new("CommunityCenter", tile);
                return Ok(start.into());
            }
        };

        let Some(&bundle_pixel) =
            menu.bundle_buttons.get(&next_bundle.bundle_index)
        else {
            // The bundle isn't in this room, so close the menu.
            let cleanup = MenuCloser::new();
            return Ok(cleanup.into());
        };

        if let Some(active_bundle) = menu.current_active_bundle {
            if active_bundle == next_bundle.bundle_index {
                // The correct bundle is open, so no action is needed.
            } else {
                // This is the correct room, but the wrong bundle.
                // Use the back button to close the current bundle.
                actions.do_action(GameAction::MouseOverPixel(menu.back_button));
                actions.do_action(GameAction::LeftClick);
                return Ok(BotGoalResult::InProgress);
            }
        } else {
            // The menu for the room is open, but no bundle is
            // selected.  Therefore, select the bundle.
            actions.do_action(GameAction::MouseOverPixel(bundle_pixel));
            actions.do_action(GameAction::LeftClick);
            return Ok(BotGoalResult::InProgress);
        };

        if let Some(item) = opt_next_item {
            let item_slot = game_state
                .player
                .inventory
                .current_slot(&item.id)
                .ok_or_else(|| {
                    Error::ExpectedItemInInventory(item.id.clone())
                })?;
            let item_pixel = menu.player_item_locations[item_slot];

            actions.do_action(GameAction::HoldLeftShift);
            actions.do_action(GameAction::MouseOverPixel(item_pixel));
            if game_state.inputs.holding_left_shift() {
                actions.do_action(GameAction::LeftClick);
            }
        } else if let Some(purchase) = menu.purchase_button {
            actions.do_action(GameAction::MouseOverPixel(purchase));
            actions.do_action(GameAction::LeftClick);
        } else {
            panic!("Neither bundle ingredient nor purchaseable bundle");
        }

        self.bundle_tick = Some(game_state.globals.game_mode_tick);
        Ok(BotGoalResult::InProgress)
    }
}
