use std::{borrow::Cow, fmt::Display};

use geometry::{CardinalDirection, Vector};
use itertools::Either;

use crate::{
    BuyFromMerchantGoal, CraftItemGoal, DiscardItemGoal, EquipGear, Error,
    FishInBubbles, ForagingGoal, GameAction, GameStateExt as _, InventoryGoal,
    ItemLookupExt as _, LoadUpFishingRod, MaintainStaminaGoal, MenuCloser,
    PickUpMachine, RepairBeachBridgeGoal, SelectItemGoal, SellToMerchantGoal,
    SmeltOre, StepCountForLuck, UseItem, UseItemOnTile, WaitUntilTimeOfDay,
};
use game_state::{
    GameState, Inventory, Item, ItemCategory, ItemId, ItemSet as _, Key,
    ObjectKind, TimeDelta, Timestamp,
};

use super::{
    ActivateTile, OrganizeInventoryGoal, UpgradeFishingRodGoal,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStack},
    movement_goal::MovementGoal,
};

pub struct FishingGoal {
    loc: FishingLocation,
    stop_time: Timestamp,
}

pub struct FishOnceGoal {
    target_bobber_pos: Option<Vector<f32>>,
    started_minigame: bool,
}

struct FishingMinigameGoal {
    target_bobber_pos: Option<Vector<f32>>,
    started_casting: bool,
    started_fishing: bool,
    swapped_to_treasure: bool,
    exit_tick: Option<i32>,
    wait_for_treasure_chest: bool,
}

#[allow(dead_code)]
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum FishingLocation {
    /// Either the river within the forest or the town, depending on
    /// where bubbles are available.
    Catfish,
    River,
    Ocean,
    OceanByWilly,
    Lake,
}

struct FishSelling<'a> {
    inventory: &'a Inventory,
    current_money: i32,
    multiplier: f32,
}

struct GetBaitMaker;

impl FishingGoal {
    pub fn new(loc: FishingLocation) -> Self {
        Self {
            loc,
            stop_time: Timestamp::new(2700),
        }
    }

    pub fn stop_time(self, stop_time: impl Into<Timestamp>) -> Self {
        Self {
            stop_time: stop_time.into(),
            ..self
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> bool {
        game_state.globals.in_game_time >= self.stop_time
    }

    fn pickup_bait_maker(
        &self,
        game_state: &GameState,
    ) -> Result<Option<PickUpMachine>, Error> {
        let opt_bait_maker = game_state
            .locations
            .iter()
            .filter(|loc| {
                self.loc
                    .possible_rooms()
                    .any(|possible| possible == loc.name)
            })
            .flat_map(|loc| loc.objects.iter().map(move |obj| (loc, obj)))
            .find(|(_, obj)| obj.kind.as_bait_maker().is_some());

        let Some((bait_maker_loc, bait_maker)) = &opt_bait_maker else {
            return Ok(None);
        };

        if bait_maker_loc.name == game_state.player.room_name
            && bait_maker.tile.chessboard_dist(game_state.player.tile()) <= 1
        {
            let pickup = PickUpMachine::new(
                bait_maker_loc.name.clone(),
                bait_maker.tile,
            );
            if !pickup.is_completed(game_state)? {
                return Ok(Some(pickup));
            }
        }

        Ok(None)
    }
}

impl FishingLocation {
    fn possible_rooms(&self) -> impl Iterator<Item = &'static str> {
        match self {
            FishingLocation::River => Either::Left(std::iter::once("Forest")),
            FishingLocation::Ocean => Either::Left(std::iter::once("Beach")),
            FishingLocation::OceanByWilly => {
                Either::Left(std::iter::once("Beach"))
            }
            FishingLocation::Lake => Either::Left(std::iter::once("Mountain")),
            FishingLocation::Catfish => {
                Either::Right(["Forest", "Town"].into_iter())
            }
        }
    }

    const fn room_name(&self) -> &'static str {
        match self {
            FishingLocation::River => "Forest",
            FishingLocation::Ocean => "Beach",
            FishingLocation::OceanByWilly => "Beach",
            FishingLocation::Lake => "Mountain",
            FishingLocation::Catfish => "Catfish",
        }
    }

    const fn tile(&self) -> Vector<isize> {
        match self {
            FishingLocation::River => Vector::new(70, 50),
            FishingLocation::Ocean => Vector::new(53, 25),
            FishingLocation::OceanByWilly => Vector::new(31, 36),
            FishingLocation::Lake => Vector::new(60, 37),
            FishingLocation::Catfish => panic!("Dynamic location for Catfish"),
        }
    }

    const fn facing(&self) -> CardinalDirection {
        match self {
            FishingLocation::River => CardinalDirection::South,
            FishingLocation::Ocean => CardinalDirection::South,
            FishingLocation::OceanByWilly => CardinalDirection::South,
            FishingLocation::Lake => CardinalDirection::East,
            FishingLocation::Catfish => {
                panic!("Dynamic facing direction for Catfish")
            }
        }
    }

    fn preferred_fish(&self, time_of_day: Timestamp) -> Option<ItemId> {
        match self {
            FishingLocation::Catfish | FishingLocation::River => {
                Some(ItemId::CATFISH)
            }
            FishingLocation::Lake => {
                Some(if time_of_day < Timestamp::new(1900) {
                    ItemId::LARGEMOUTH_BASS
                } else {
                    ItemId::BULLHEAD
                })
            }
            FishingLocation::Ocean | FishingLocation::OceanByWilly => None,
        }
    }
}

impl<'a> FishSelling<'a> {
    pub fn new(game_state: &'a GameState) -> Self {
        let inventory = &game_state.player.inventory;
        let current_money = game_state.player.current_money;
        let multiplier = game_state.daily.fish_price_multiplier();
        Self {
            inventory,
            current_money,
            multiplier,
        }
    }

    fn iter_fish(&self) -> impl Iterator<Item = &Item> + '_ {
        self.inventory
            .iter_items()
            .filter(|item| matches!(item.category, Some(ItemCategory::Fish)))
    }

    fn fish_money(&self) -> i32 {
        self.iter_fish()
            .map(|item| item.stack_price_with_perk(self.multiplier))
            .sum::<i32>()
    }

    pub fn available_money(&self) -> i32 {
        self.current_money + self.fish_money()
    }

    fn sell_all_fish(&self) -> LogicStack {
        SellToMerchantGoal::new("Buy Fish")
            .sell_all(self.iter_fish().cloned())
            .into()
    }
}

impl BotGoal for FishingGoal {
    fn description(&self) -> Cow<'static, str> {
        format!("Fish at {}", self.loc).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let opt_bait_maker = game_state
            .locations
            .iter()
            .filter(|loc| {
                self.loc
                    .possible_rooms()
                    .any(|possible| possible == loc.name)
            })
            .flat_map(|loc| loc.objects.iter().map(move |obj| (loc, obj)))
            .find(|(_, obj)| obj.kind.as_bait_maker().is_some());

        if game_state.globals.in_game_time >= self.stop_time {
            if let Some(pickup) = self.pickup_bait_maker(game_state)? {
                // We've reached the stopping time, but should grab
                // the bait maker before we leave.
                return Ok(pickup.into());
            }

            return Ok(BotGoalResult::Completed);
        }

        let player = &game_state.player;
        let inventory = &player.inventory;
        let opt_current_pole = game_state
            .iter_accessible_items()?
            .filter(|item| item.as_fishing_rod().is_some())
            .max_by_key(|item| {
                item.as_fishing_rod().unwrap().num_attachment_slots
            });

        let prepare_bait_maker = GetBaitMaker::new();
        let plan_for_bait_maker =
            prepare_bait_maker.is_completable(game_state)?;

        // Before leaving the farm, empty out the current inventory
        // except for the fishing pole.  If not currently on the farm,
        // can resume fishing without emptying out the inventory, so
        // long as we have the fishing rod.
        let mut preparation = InventoryGoal::current();
        if let Some(pole) = opt_current_pole {
            preparation = preparation.with(pole.clone());
        }
        if player.room_name == "Farm" {
            preparation = preparation
                .stamina_recovery_slots(2)
                .otherwise_empty()
                .craft_missing(true)
                .with(ItemId::BAIT.with_count(200))
                .with(ItemId::DELUXE_BAIT.with_count(200))
                .with(ItemId::BAIT_MAKER)
                .with_exactly(
                    game_state
                        .iter_accessible_items()?
                        .map(|item| &item.id)
                        .filter(|id| id.item_id == ItemId::CATFISH.item_id)
                        .min_by_key(|item| item.quality)
                        .map(|id| {
                            id.clone().with_count(plan_for_bait_maker as usize)
                        })
                        .unwrap_or(ItemId::CATFISH.with_count(0)),
                )
                .with_exactly(if plan_for_bait_maker {
                    // Grab either the pickaxe or the axe so that
                    // the bait maker can be relocated.  Avoid
                    // using the hoe, since that can't pick up a
                    // machine that is on top of hoe dirt.
                    game_state
                        .iter_accessible_items()?
                        .map(|item| &item.id)
                        .find(|&id| {
                            ItemId::AXES
                                .iter()
                                .chain(&ItemId::PICKAXES)
                                .any(|axe| id == axe)
                        })
                        .cloned()
                } else {
                    None
                });
        }

        if !preparation.is_completed(game_state)? {
            return Ok(preparation.into());
        }

        if opt_bait_maker.is_none()
            && !prepare_bait_maker.is_completed(game_state)?
        {
            return Ok(prepare_bait_maker.into());
        }

        let upgrade = UpgradeFishingRodGoal::new();
        if !upgrade.is_completed(game_state)? {
            return Ok(upgrade.into());
        }

        let Some(current_pole) = opt_current_pole else {
            return Ok(BotGoalResult::Completed);
        };

        // Organize inventory for visibility.  Keeps the fishing rod
        // and stamina items visible, while moving any fish that
        // aren't needed for targeted bait into the later inventory
        // slots.
        let loc = self.loc;
        let in_game_time = game_state.globals.in_game_time;

        let organization = OrganizeInventoryGoal::new(move |item| {
            use super::SortedInventoryLocation as Loc;
            if item.as_fishing_rod().is_some() {
                Loc::HotBarLeft
            } else if loc
                .preferred_fish(in_game_time)
                .map(|preferred| preferred.item_id == item.id.item_id)
                .unwrap_or(false)
            {
                Loc::HotBar
            } else if matches!(
                item.category,
                Some(ItemCategory::Fish | ItemCategory::Junk)
            ) {
                Loc::Hidden
            } else if item.edibility > 0 {
                Loc::HotBarRight
            } else {
                Loc::HotBar
            }
        });
        if !organization.is_completed(game_state) {
            return Ok(organization.into());
        }

        let fishing_rod = current_pole
            .as_fishing_rod()
            .expect("Guarded by earlier as_fishing_rod.is_some() check");

        // Load bait into fishing pole, if bait is available and the
        // fishing pole can use bait.
        let has_bait = |bait: &ItemId| -> bool {
            player.inventory.contains(bait)
                || fishing_rod
                    .bait
                    .as_ref()
                    .map(|current_bait| &current_bait.id == bait)
                    .unwrap_or(false)
        };
        let goal = LoadUpFishingRod::new().bait(
            self.loc
                .preferred_fish(in_game_time)
                .filter(|_| opt_bait_maker.is_some() || plan_for_bait_maker)
                .map(|preferred_fish| {
                    ItemId::TARGETED_BAIT.with_subtype(preferred_fish)
                })
                .filter(|preferred_bait| has_bait(preferred_bait))
                .unwrap_or_else(|| {
                    if has_bait(&ItemId::DELUXE_BAIT) {
                        ItemId::DELUXE_BAIT
                    } else {
                        ItemId::BAIT
                    }
                }),
        );
        if !goal.is_completed(game_state) {
            return Ok(goal.into());
        }

        if fishing_rod.num_attachment_slots > 0 {
            let opt_bait = fishing_rod.bait.as_ref();

            if in_game_time < Timestamp::new(1700)
                && opt_bait
                    .map(|bait| {
                        bait.is_same_item(&ItemId::BAIT)
                            && bait.count < 150
                            && self.loc == FishingLocation::OceanByWilly
                            && in_game_time > Timestamp::new(1630)
                    })
                    .unwrap_or(true)
                && (opt_bait_maker.is_none() && !plan_for_bait_maker)
            {
                // The fish shop is open, and we're either out of bait
                // or low on bait and nearby.  Sell all fish and buy
                // as much bait as available.
                let fish_selling = FishSelling::new(game_state);
                let total_cash = fish_selling.available_money() as usize;
                let num_to_buy = total_cash / 5;
                if num_to_buy > 0 {
                    let goal = fish_selling.sell_all_fish().then(
                        BuyFromMerchantGoal::new(
                            "Buy Fish",
                            ItemId::BAIT.with_count(num_to_buy),
                        ),
                    );
                    return Ok(goal.into());
                }
            }
        }

        let goal = MaintainStaminaGoal::new();
        if !goal.is_completed(game_state)? {
            return Ok(goal.into());
        }
        if player.current_stamina < 10.0 {
            return Ok(BotGoalResult::Completed);
        }

        if matches!(self.loc, FishingLocation::Lake) {
            let goal = SmeltOre::new()
                .move_ore_from_farm(false)
                .allow_crafting_furnaces(false)
                .leave_ore_at_mines(true);
            let plan = goal.smelting_plan(game_state)?;
            if plan.total_to_start() >= 5 && !goal.is_completed(game_state)? {
                if let Some(pickup) = self.pickup_bait_maker(game_state)? {
                    return Ok(pickup.into());
                }
                return Ok(goal.into());
            }
        }

        let opt_bubbles = match self.loc {
            FishingLocation::Catfish => FishInBubbles::choose_bubbles(
                game_state,
                ["Forest", "Town"],
                |bubbles| {
                    bubbles.bubble_room == "Town"
                        || bubbles.bubble_tile.right > 53
                        || bubbles.bubble_tile.down > 41
                },
            )?,
            FishingLocation::Lake => {
                FishInBubbles::choose_bubbles(game_state, ["Mountain"], |_| {
                    true
                })?
            }
            _ => None,
        };

        let stand_on = opt_bubbles
            .as_ref()
            .map(|bubbles| (bubbles.bubble_room.as_str(), bubbles.player_tile))
            .unwrap_or_else(|| (self.loc.room_name(), self.loc.tile()));

        let loc = game_state.get_room(&stand_on.0)?;

        if let Some((bait_maker_loc, bait_maker)) = &opt_bait_maker
            && (bait_maker_loc.name != stand_on.0
                || stand_on.1.chessboard_dist(bait_maker.tile) > 1)
        {
            // The bait maker isn't close enough to the fishing spot,
            // so we should pick it up.
            return Ok(PickUpMachine::new(
                bait_maker_loc.name.clone(),
                bait_maker.tile,
            )
            .into());
        }

        let movement = MovementGoal::new(stand_on.0, stand_on.1.into());
        if !movement.is_completed(game_state) {
            return Ok(movement.into());
        }

        if opt_bait_maker.is_none() && plan_for_bait_maker {
            let opt_tile = stand_on.1.iter_adjacent().find(|tile| {
                loc.water_tiles.is_unset(*tile)
                    && loc.blocked.is_unset(*tile)
                    && loc.no_furniture.is_unset(*tile)
            });
            if let Some(tile) = opt_tile {
                let goal =
                    UseItemOnTile::new(ItemId::BAIT_MAKER, &loc.name, tile);
                return Ok(goal.into());
            }
        }

        if let Some((loc, obj)) = opt_bait_maker
            && let Some(preferred_fish) = self.loc.preferred_fish(in_game_time)
        {
            let num_preferred_bait = fishing_rod
                .bait
                .as_ref()
                .filter(|bait| {
                    let targeted_bait = ItemId::TARGETED_BAIT
                        .with_subtype(preferred_fish.clone());
                    bait.id == targeted_bait
                })
                .map(|bait| bait.count)
                .unwrap_or(0);

            let bait_maker = obj
                .kind
                .as_bait_maker()
                .expect("Protected by earlier as_bait_maker().is_some() check");

            if bait_maker.held_item.is_none()
                && in_game_time + TimeDelta::from_minutes(20) < self.stop_time
                && let Some(into_bait) =
                    inventory.worst_quality_of_type(&preferred_fish)
            {
                let goal = UseItemOnTile::new(
                    into_bait.clone(),
                    loc.name.clone(),
                    obj.tile,
                );
                return Ok(goal.into());
            }

            if num_preferred_bait < 10 && bait_maker.ready_to_harvest {
                let goal = ActivateTile::new(loc.name.clone(), obj.tile);
                return Ok(goal.into());
            }

            if num_preferred_bait == 0 && bait_maker.held_item.is_some() {
                let goal = WaitUntilTimeOfDay::new(
                    game_state.globals.in_game_time
                        + TimeDelta::from_minutes(10),
                );
                return Ok(goal.into());
            }
        }

        if let Some(item) = player
            .inventory
            .iter_items()
            .find(|item| matches!(item.category, Some(ItemCategory::Book)))
        {
            let read = UseItem::new(item.id.clone());
            return Ok(read.into());
        }

        let equip_gear = EquipGear::new();
        if !equip_gear.is_completed(game_state) {
            return Ok(equip_gear.into());
        }

        if player.inventory.num_empty_slots() < 4
            && let Some(junk) = player
                .inventory
                .iter_items()
                .find(|item| matches!(item.category, Some(ItemCategory::Junk)))
        {
            return Ok(DiscardItemGoal::new(junk.id.clone()).into());
        }

        if in_game_time + TimeDelta::from_minutes(20) >= self.stop_time {
            // Pick up the bait maker before running out of time for
            // fishing.  This includes picking it up at the end of the
            // day.
            if let Some(pickup) = self.pickup_bait_maker(game_state)? {
                return Ok(pickup.into());
            }
        }

        if self.stop_time > Timestamp::new(2530)
            && in_game_time > Timestamp::new(2000)
        {
            // If there isn't enough time to passively manipulate luck
            // at the end of the day, actively walk into a wall to
            // manipulate luck.
            let goal = StepCountForLuck::new();
            if !goal.is_completed(game_state)? {
                return Ok(goal.into());
            }
        }

        let target_bobber = opt_bubbles
            .as_ref()
            .map(|bubbles| bubbles.best_bobber_pos(in_game_time))
            .unwrap_or_else(|| {
                let bobber_tile =
                    self.loc.tile() + self.loc.facing().offset() * 5;
                bobber_tile.into()
            });

        let fish_once = FishOnceGoal::new().target_bobber_pos(target_bobber);
        Ok(fish_once.into())
    }
}

impl FishOnceGoal {
    pub fn new() -> Self {
        Self {
            target_bobber_pos: None,
            started_minigame: false,
        }
    }

    pub fn target_bobber_pos(self, target_bobber_pos: Vector<f32>) -> Self {
        Self {
            target_bobber_pos: Some(target_bobber_pos),
            ..self
        }
    }
}

impl BotGoal for FishOnceGoal {
    fn description(&self) -> Cow<'static, str> {
        if let Some(target) = self.target_bobber_pos {
            format!("Fish once at {target}").into()
        } else {
            "Fish once".into()
        }
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if self.started_minigame {
            return Ok(BotGoalResult::Completed);
        }

        let opt_pole = game_state
            .player
            .inventory
            .iter_items()
            .filter(|item| item.as_fishing_rod().is_some())
            .max_by_key(|item| {
                item.as_fishing_rod().unwrap().num_attachment_slots
            });
        let Some(pole) = opt_pole else {
            return Ok(BotGoalResult::Completed);
        };

        let select_pole = SelectItemGoal::new(pole.id.clone());
        if !select_pole.is_completed(game_state) {
            return Ok(select_pole.into());
        }

        self.started_minigame = true;
        let minigame = FishingMinigameGoal::new()
            .target_bobber_pos(self.target_bobber_pos);
        Ok(minigame.into())
    }
}

impl Default for FishOnceGoal {
    fn default() -> Self {
        Self::new()
    }
}

impl FishingMinigameGoal {
    pub fn new() -> Self {
        Self {
            target_bobber_pos: None,
            started_casting: false,
            started_fishing: false,
            swapped_to_treasure: false,
            exit_tick: None,
            wait_for_treasure_chest: false,
        }
    }

    pub fn target_bobber_pos(
        self,
        target_bobber_pos: Option<Vector<f32>>,
    ) -> Self {
        Self {
            target_bobber_pos,
            ..self
        }
    }

    /// Where the mouse should be placed in order to cast the rod in
    /// the correct direction.  Used whenever `target_bobber_pos` is
    /// set.
    fn mouse_hover_tile(
        &self,
        game_state: &GameState,
    ) -> Option<Vector<isize>> {
        let target = self.target_bobber_pos?;

        let player = &game_state.player;
        let offset = target - player.center_pos();
        let facing = offset.closest_cardinal_direction();
        Some(player.tile() + facing.offset())
    }

    fn goal_casting_power(
        &self,
        game_state: &GameState,
    ) -> std::ops::Range<f32> {
        let ideal = if let Some(target) = self.target_bobber_pos {
            let player = &game_state.player;
            let offset = target - player.center_pos();
            let cast_dir = player.facing;
            let dist = cast_dir.offset().map(|i| i as f32).dot(offset);

            let added_distance = match player.skills.fishing_level() {
                0 => 0,
                1..4 => 1,
                4..8 => 2,
                8..15 => 3,
                15.. => 4,
            };

            let max_distance = match cast_dir {
                CardinalDirection::East | CardinalDirection::West => {
                    4 + added_distance
                }
                CardinalDirection::North | CardinalDirection::South => {
                    3 + added_distance
                }
            };

            let offset_dist = match cast_dir {
                CardinalDirection::East | CardinalDirection::West => 8.0 / 64.0,
                CardinalDirection::North | CardinalDirection::South => 0.0,
            };

            (dist + offset_dist) / (max_distance as f32)
        } else {
            1.0
        };

        let target = ideal.clamp(0.0, 1.0);
        target - 0.05..target + 0.05
    }

    fn bobber_steer_direction(
        &self,
        game_state: &GameState,
    ) -> Option<CardinalDirection> {
        let target = self.target_bobber_pos?;

        let landing_pos = game_state
            .fishing
            .bobber_landing_pos
            .map(|x| x / 64.0 - 0.5);

        let offset = target - landing_pos;
        let facing = game_state.player.facing.offset().map(|i| i as f32);
        let perp = offset - facing * offset.dot(facing);
        Some(perp.closest_cardinal_direction())
    }
}

impl BotGoal for FishingMinigameGoal {
    fn description(&self) -> Cow<'static, str> {
        "Fishing minigame".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let fishing = &game_state.fishing;

        if let Some(menu) = game_state.chest_menu() {
            self.wait_for_treasure_chest = false;
            let opt_item_pixel = menu
                .chest_items
                .iter_slots()
                .zip(menu.chest_item_locations.iter())
                .find(|(opt_item, _)| opt_item.is_some())
                .map(|(_, pixel)| pixel)
                .cloned();

            if let Some(pixel) = opt_item_pixel {
                actions
                    .do_action(GameAction::MouseOverPixel(pixel))
                    .annotate("Mouse over treasure");
                actions
                    .do_action(GameAction::LeftClick)
                    .annotate("Click on treasure");
                return Ok(BotGoalResult::InProgress);
            }
        }

        let cleanup = MenuCloser::new();
        if !cleanup.is_completed(game_state) {
            // Close any menus, such as a treasure chest that has already
            // been emptied out, or a first-geode popup that appeared from
            // a treasure chest.
            return Ok(cleanup.into());
        }

        if !fishing.is_holding_rod {
            // We can't start fishing unless a fishing rod has been
            // selected, which should be done by the parent goal.
            return Ok(BotGoalResult::Completed);
        }

        if fishing.showing_treasure {
            // The FishingRod variables get reset slightly earlier
            // than the display of the treasure chest.  If the readout
            // occurs after the FishingRod is reset but before the
            // treasure chest appears, the `FishOnceGoal` may exit
            // prematurely.
            //
            // If we know to expect a treasure chest, then we can wait
            // until the treasure chest appears.
            self.wait_for_treasure_chest = true;
        }

        if fishing.is_casting {
            self.started_casting = true;
        } else if fishing.pulling_out_of_water || fishing.showing_treasure {
            // Do nothing
        } else if fishing.bobber_in_air {
            // Steer the bobber towards the target point, if a target
            // point has been defined.
            self.started_casting = true;
            if let Some(dir) = self.bobber_steer_direction(game_state) {
                actions
                    .do_action(GameAction::Move(dir.into()))
                    .annotate("Steer bobber in flight");
            }
        } else if fishing.showing_fish {
            if !game_state.inputs.left_mouse_down()
                && !game_state.inputs.keys_pressed.contains(&Key::C)
                && self
                    .exit_tick
                    .map(|prev_tick| {
                        prev_tick + 5 < game_state.globals.game_tick
                    })
                    .unwrap_or(true)
            {
                self.exit_tick = Some(game_state.globals.game_tick);
                actions
                    .do_action(GameAction::LeftClick)
                    .annotate("Click through the new fish menu");
            }
        } else if fishing.is_timing_cast {
            self.started_casting = true;
            let goal_casting_power = self.goal_casting_power(game_state);
            if goal_casting_power.contains(&fishing.casting_power) {
                actions
                    .do_action(GameAction::ReleaseTool)
                    .annotate("Cast bobber");
            } else {
                actions
                    .do_action(GameAction::HoldTool)
                    .annotate("Wait for max cast distance");
            }
        } else if fishing.minigame_in_progress {
            if fishing.catch_progress > 0.8 {
                self.swapped_to_treasure = true;
            }
            let should_move_upward = if fishing.treasure_position.is_some()
                && self.swapped_to_treasure
            {
                fishing.should_move_upward_for_treasure()
            } else {
                fishing.should_move_upward_for_fish()
            };
            let action = if should_move_upward {
                GameAction::HoldTool
            } else {
                GameAction::ReleaseTool
            };
            actions.do_action(action).annotate("Playing minigame");
        } else if fishing.showing_fish {
            actions
                .do_action(GameAction::LeftClick)
                .annotate("Stop showing fish");
        } else if fishing.is_nibbling {
            self.started_fishing = true;
            actions
                .do_action(GameAction::ReleaseTool)
                .annotate("Start minigame");
        } else if fishing.is_fishing
            && (fishing.time_until_fishing_bite
                - fishing.fishing_bite_accumulator
                > 15000.0)
        {
            // Optimization for the BambooRod.  Even though I haven't
            // found a good way to manipulate `Game1.random` calls, I
            // can still view the results.  For the BambooRod, the
            // time to wait for a fish will be between 0.5 and 30
            // seconds.  If the waiting time is too long seconds, we
            // may as well re-roll instead of waiting.
            //
            // This only impacts the fishing with the BambooRod,
            // because use of any bait will decrease the maximum wait
            // time from 30 seconds to 15 seconds.
            //
            // Even though we don't go through the minigame, set the
            // `started_fishing` flag to true, so that the
            // `FishOnceGoal` will return control to the
            // `FishingGoal`.  (e.g.  In case stamina recovery is
            // needed before the re-cast of the fishing rod.)
            self.started_fishing = true;
            actions
                .do_action(GameAction::LeftClick)
                .annotate("Skip fish with long wait");
        } else if fishing.is_fishing {
            actions
                .do_action(GameAction::HoldTool)
                .annotate("Wait for nibble");
        } else if self.started_fishing {
            // This is the second time around, so stop here rather
            // than starting another attempt at fishing.
            if !self.wait_for_treasure_chest {
                return Ok(BotGoalResult::Completed);
            }
        } else if let Some(required_mouse_tile) =
            self.mouse_hover_tile(game_state)
            && game_state.inputs.mouse_tile_location != required_mouse_tile
        {
            actions.do_action(GameAction::MouseOverTile(required_mouse_tile));
        } else if self.started_casting {
            return Ok(BotGoalResult::Completed);
        } else {
            // Time to start fishing.
            actions
                .do_action(GameAction::HoldTool)
                .annotate("Start fishing");
        }

        Ok(BotGoalResult::InProgress)
    }
}

impl Display for FishingLocation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            FishingLocation::Catfish => write!(f, "Catfish"),
            FishingLocation::River => write!(f, "River"),
            FishingLocation::Ocean => write!(f, "Ocean"),
            FishingLocation::OceanByWilly => {
                write!(f, "Ocean, in front of Willy's")
            }
            FishingLocation::Lake => write!(f, "Lake"),
        }
    }
}

impl GetBaitMaker {
    pub fn new() -> Self {
        Self
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        Ok(matches!(
            self.next_step(game_state)?,
            None | Some(BotGoalResult::Completed)
        ))
    }

    pub fn is_completable(
        &self,
        game_state: &GameState,
    ) -> Result<bool, Error> {
        Ok(self.next_step(game_state)?.is_some())
    }

    /// Returns the next action to take, if possible, or None if the
    /// bait maker cannot be acquired.  This signature is distint from
    /// `BotGoal::apply`, because it needs to distinguish between "no
    /// action required because goal has been reached" and "no action
    /// required because goal is impossible".
    fn next_step(
        &self,
        game_state: &GameState,
    ) -> Result<Option<BotGoalResult>, Error> {
        let carried = game_state.player.inventory.to_hash_map();
        if carried.contains_key(&ItemId::BAIT_MAKER) {
            return Ok(Some(BotGoalResult::Completed));
        }

        let stored = game_state.iter_stored_items("Farm")?.item_counts();
        if stored.contains_key(&ItemId::BAIT_MAKER) {
            // Bait maker is stashed in a chest, so just pick it up.
            let goal = InventoryGoal::current().with(ItemId::BAIT_MAKER);
            return Ok(Some(goal.into()));
        }

        let opt_pickup = game_state
            .locations
            .iter()
            .filter(|loc| {
                ["Farm", "Town", "Forest", "Mountain", "Beach"]
                    .contains(&loc.name.as_str())
            })
            .find_map(|loc| {
                loc.objects.iter().find_map(|obj| {
                    obj.kind
                        .as_bait_maker()
                        .is_some()
                        .then(|| PickUpMachine::new(loc.name.clone(), obj.tile))
                })
            });
        if let Some(pickup) = opt_pickup {
            // Bait maker already exists, but we left it somewhere.
            return Ok(Some(pickup.into()));
        }

        let ingredients = || ItemId::BAIT_MAKER.iter_recipe().unwrap();

        if ingredients().all(|(id, count)| carried.item_count(&id) >= count) {
            // Have enough ingredients to craft the bait maker
            return Ok(Some(CraftItemGoal::new(ItemId::BAIT_MAKER).into()));
        }

        if ingredients().all(|(id, count)| {
            carried.item_count(&id) + stored.item_count(&id) >= count
        }) {
            // Just need to grab resources out of the chests, then we
            // could craft the bait maker.
            return Ok(Some(
                InventoryGoal::current()
                    .with(ingredients().map(|(id, count)| id.with_count(count)))
                    .into(),
            ));
        }

        let forageable = game_state
            .get_room("Beach")?
            .objects
            .iter()
            .filter_map(|obj| match &obj.kind {
                ObjectKind::Other { id, .. } => Some(id),
                _ => None,
            })
            .map(|id| (id, 1))
            .item_counts();
        if ingredients().any(|(id, count)| {
            carried.item_count(&id)
                + stored.item_count(&id)
                + forageable.item_count(&id)
                < count
        }) {
            // Even if we foraged everything from the beach, we still
            // wouldn't have enough to craft the bait maker.
            return Ok(None);
        }

        let repair_bridge = RepairBeachBridgeGoal::new();
        let bridge_is_repaired = repair_bridge.is_repaired(game_state)?;
        if !bridge_is_repaired
            && carried.item_count(&ItemId::WOOD)
                + stored.item_count(&ItemId::WOOD)
                < 300
        {
            // In theory we could pick up enough forage to craft a
            // bait maker, but have no way to get to the tidepools.
            return Ok(None);
        }

        // From here on, we've cleared all the checks, so we're ready
        // to start taking actions.

        // We need to grab everything that we need to bring to the
        // tidepools.  As long as we're headed down to the tidepools,
        // we might as well pick up all the coral/sea urchins there,
        // so any excess stays in the chests on the farm.
        let prepare = InventoryGoal::current().with(
            ingredients()
                .chain(std::iter::once((
                    ItemId::WOOD,
                    if bridge_is_repaired { 0 } else { 300 },
                )))
                .filter_map(|(id, count)| {
                    let num_forage = forageable.item_count(&id);
                    (num_forage < count)
                        .then(|| id.with_count(count - num_forage))
                }),
        );
        if !prepare.is_completed(game_state)? {
            return Ok(Some(prepare.into()));
        }

        if !repair_bridge.is_completed(game_state)? {
            return Ok(Some(repair_bridge.into()));
        }

        let foraging = ForagingGoal::new()
            .location("Beach")
            .take_if(|id| id == &ItemId::CORAL || id == &ItemId::SEA_URCHIN);
        Ok(Some(foraging.into()))
    }
}

impl BotGoal for GetBaitMaker {
    fn description(&self) -> Cow<'static, str> {
        "Grab/make a bait maker".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        Ok(self
            .next_step(game_state)?
            .unwrap_or_else(|| BotGoalResult::Completed))
    }
}
