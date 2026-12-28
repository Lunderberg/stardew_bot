use std::collections::{HashMap, HashSet};

use geometry::{Direction, Vector};
use itertools::{Either, Itertools as _};

use crate::{
    ActivateTile, CollectNearbyItems, CraftItemGoal, EquipGear, Error,
    GameAction, GameStateExt as _, GeodeFarmingGoal, InventoryGoal,
    ItemIterExt as _, ItemLookupExt as _, KeyEventInterrupt,
    MaintainStaminaGoal, MoveAdjacentTo, MovementGoal, Pathfinding,
    PauseForItemPickup, StepCountForLuck, UseItemOnTile,
    bot_logic::LogicStackItem,
    predictors::{MineBarrelPredictor, MineLevelPredictor, MineStonePredictor},
};
use game_state::{
    GameState, Item, ItemCategory, ItemId, Location, MineralKind, ObjectKind,
    StoneKind, TileMap, TimeDelta, Timestamp,
};

use super::{
    AttackNearbyEnemy, LocationExt as _, MenuCloser, OrganizeInventoryGoal,
    best_weapon,
    bot_logic::{
        ActionCollector, BotGoal, BotGoalResult, BotInterrupt, LogicStack,
    },
};

pub struct MineDelvingGoal {
    /// If true, prepare for the mines including items already in the
    /// inventory.  If false (default), clear out the inventory as
    /// part of preparation.
    keep_previous_inventory: bool,

    /// Time at which mining should stop.
    stop_time: Timestamp,
}

pub struct GoToDepth {
    depth: i32,
}

struct SmeltingPlan {
    old_furnaces: usize,
    new_furnaces: usize,
    copper_bars: usize,
    iron_bars: usize,
    gold_bars: usize,
    iridium_bars: usize,
    quartz: usize,
    fire_quartz: usize,
}

struct MineSingleLevel {
    mineshaft_level: i32,
    stop_time: Timestamp,
    plan: Option<MineLevelPlan>,
    /// The scale factor used to determine whether a detour is
    /// worthwhile to pick up a resource.  The higher this is, the
    /// longer a detour may be.
    mining_dist: u64,
}

struct MineLevelPlan {
    /// A stack of tiles that should be cleared.  Each tile can be
    /// popped from the stack once the object on it has been
    /// harvested.
    steps: Vec<PlannedStep>,

    /// The number of downward ladders when this plan was made.  Since
    /// monsters can drop ladders separate from the planned location,
    /// we need to replan whenever another ladder drops.
    num_ladders_down: usize,
}

#[derive(Debug, Clone, Copy)]
enum PlannedStep {
    Tile(Vector<isize>),
    Enemy(Vector<f32>),
}

#[allow(unused)]
struct WaitNearBomb;

struct UseMineLadder {
    mineshaft_level: i32,
    ladder_tile: Vector<isize>,
}

struct UseMineElevator {
    current_mineshaft_level: i32,
    elevator_tile: Vector<isize>,
    goal_mineshaft_level: i32,
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
enum MiningRegion {
    Copper,
    Iron,
    Gold,
}

const OFFSETS_ELEVATOR_TO_FURNACE: [Vector<isize>; 20] = [
    // Along back wall of mines
    Vector::new(1, 1),
    Vector::new(2, 1),
    Vector::new(3, 1),
    Vector::new(4, 1),
    Vector::new(5, 1),
    Vector::new(6, 1),
    Vector::new(7, 1),
    Vector::new(8, 1),
    // Along right wall of mines
    Vector::new(8, 2),
    Vector::new(8, 3),
    Vector::new(8, 4),
    Vector::new(8, 5),
    // A couple more in 2x2 blocks
    Vector::new(2, 3),
    Vector::new(3, 3),
    Vector::new(5, 3),
    Vector::new(6, 3),
    Vector::new(2, 4),
    Vector::new(3, 4),
    Vector::new(5, 4),
    Vector::new(6, 4),
];

// How much copper ore/coal should be reserved for crafting
// cherry bombs, rather than immediately smelted.
const CRAFTABLE_CHERRY_BOMBS: usize = 0;

impl SmeltingPlan {
    fn new(game_state: &GameState) -> Result<Self, Error> {
        let mines = game_state.get_room("Mine")?;

        let mut available = InventoryGoal::current()
            .room("Mine")
            .total_stored_and_carried(game_state)?;

        ItemId::CHERRY_BOMB
            .iter_recipe()
            .into_iter()
            .flatten()
            .for_each(|(ingredient, count)| {
                if let Some(current) = available.get_mut(&ingredient) {
                    *current =
                        current.saturating_sub(CRAFTABLE_CHERRY_BOMBS * count);
                }
            });

        let get_available = |item: &ItemId| -> usize {
            available.get(item).cloned().unwrap_or(0)
        };
        let mut copper_ore = get_available(&ItemId::COPPER_ORE);
        let mut copper_bars = get_available(&ItemId::COPPER_BAR);
        let mut iron_ore = get_available(&ItemId::IRON_ORE);
        let mut iron_bars = get_available(&ItemId::IRON_BAR);
        let mut gold_ore = get_available(&ItemId::GOLD_ORE);
        let mut iridium_ore = get_available(&ItemId::IRIDIUM_ORE);
        let mut stone = get_available(&ItemId::STONE);
        let mut coal = get_available(&ItemId::COAL);
        let mut quartz = get_available(&ItemId::QUARTZ);
        let mut fire_quartz = get_available(&ItemId::FIRE_QUARTZ);

        let mut required_refined_quartz = {
            let num_required = game_state
                .iter_reserved_items()?
                .filter(|(id, _)| *id == &ItemId::REFINED_QUARTZ)
                .map(|(_, count)| count)
                .sum::<usize>();

            let num_at_farm = game_state
                .iter_stored_items("Farm")?
                .filter(|item| item.id == ItemId::REFINED_QUARTZ)
                .map(|item| item.count)
                .sum::<usize>();

            let num_at_mines = get_available(&ItemId::REFINED_QUARTZ);

            num_required.saturating_sub(num_at_farm + num_at_mines)
        };

        let mut num_available_furnaces = 0;
        let mut num_old_furnaces = 0;

        mines
            .objects
            .iter()
            .filter_map(|obj| obj.kind.as_furnace())
            .for_each(|furnace| {
                num_old_furnaces += 1;

                let can_harvest = furnace.ready_to_harvest;
                let can_load = furnace.held_item.is_none() || can_harvest;
                if can_load {
                    num_available_furnaces += 1;
                }
            });
        let mut num_furnace_spaces = OFFSETS_ELEVATOR_TO_FURNACE
            .len()
            .saturating_sub(num_old_furnaces);

        let mut plan = SmeltingPlan {
            old_furnaces: num_old_furnaces,
            new_furnaces: 0,
            copper_bars: 0,
            iron_bars: 0,
            gold_bars: 0,
            iridium_bars: 0,
            quartz: 0,
            fire_quartz: 0,
        };

        fn limiting_factor<const N: usize>(values: [usize; N]) -> usize {
            values.into_iter().min().unwrap_or(0)
        }

        loop {
            let fire_quartz_to_smelt = limiting_factor([
                fire_quartz,
                coal,
                num_available_furnaces,
                required_refined_quartz,
            ]);
            if fire_quartz_to_smelt > 0 {
                plan.fire_quartz += fire_quartz_to_smelt;
                fire_quartz -= fire_quartz_to_smelt;
                coal -= fire_quartz_to_smelt;
                num_available_furnaces -= fire_quartz_to_smelt;
                required_refined_quartz = required_refined_quartz
                    .saturating_sub(3 * fire_quartz_to_smelt);
            }

            let quartz_to_smelt = limiting_factor([
                quartz,
                coal,
                num_available_furnaces,
                required_refined_quartz,
            ]);
            if quartz_to_smelt > 0 {
                plan.quartz += quartz_to_smelt;
                quartz -= quartz_to_smelt;
                coal -= quartz_to_smelt;
                num_available_furnaces -= quartz_to_smelt;
                required_refined_quartz -= quartz_to_smelt;
            }

            let new_iridium_bars = limiting_factor([
                iridium_ore / 5,
                coal,
                num_available_furnaces,
            ]);
            let new_gold_bars =
                limiting_factor([gold_ore / 5, coal, num_available_furnaces]);
            let new_iron_bars =
                limiting_factor([iron_ore / 5, coal, num_available_furnaces]);
            let new_copper_bars =
                limiting_factor([copper_ore / 5, coal, num_available_furnaces]);
            let new_furnaces = {
                let for_gold = limiting_factor([
                    copper_ore / 20,
                    stone / 25,
                    gold_ore / 5,
                    coal,
                    num_furnace_spaces,
                ]);
                let for_iron = limiting_factor([
                    copper_ore / 20,
                    stone / 25,
                    iron_ore / 5,
                    coal,
                    num_furnace_spaces,
                ]);
                let for_copper = limiting_factor([
                    copper_ore / 25,
                    stone / 25,
                    coal,
                    num_furnace_spaces,
                ]);
                [for_gold, for_iron, for_copper].into_iter().max().unwrap()
            };

            if new_iridium_bars > 0 {
                plan.iridium_bars += new_iridium_bars;
                iridium_ore -= 5 * new_iridium_bars;
                coal -= new_iridium_bars;
                num_available_furnaces -= new_iridium_bars;
            } else if new_gold_bars > 0 {
                plan.gold_bars += new_gold_bars;
                gold_ore -= 5 * new_gold_bars;
                coal -= new_gold_bars;
                num_available_furnaces -= new_gold_bars;
            } else if new_iron_bars > 0
                && (iron_bars <= copper_bars || new_copper_bars == 0)
            {
                plan.iron_bars += new_iron_bars;
                iron_bars += new_iron_bars;
                iron_ore -= 5 * new_iron_bars;
                coal -= new_iron_bars;
                num_available_furnaces -= new_iron_bars;
            } else if new_copper_bars > 0 {
                plan.copper_bars += new_copper_bars;
                copper_bars += new_copper_bars;
                copper_ore -= 5 * new_copper_bars;
                coal -= new_copper_bars;
                num_available_furnaces -= new_copper_bars;
            } else if new_furnaces > 0 {
                plan.new_furnaces += new_furnaces;
                num_available_furnaces += new_furnaces;
                copper_ore -= new_furnaces * 20;
                stone -= new_furnaces * 25;
                num_furnace_spaces -= new_furnaces;
            } else {
                break;
            }
        }

        Ok(plan)
    }
}

impl Default for MineDelvingGoal {
    fn default() -> Self {
        Self::new()
    }
}

impl MineDelvingGoal {
    pub fn new() -> Self {
        Self {
            keep_previous_inventory: false,
            stop_time: 2600.into(),
        }
    }

    pub fn keep_previous_inventory(
        self,
        keep_previous_inventory: bool,
    ) -> Self {
        Self {
            keep_previous_inventory,
            ..self
        }
    }

    pub fn stop_time(self, stop_time: impl Into<Timestamp>) -> Self {
        Self {
            stop_time: stop_time.into(),
            ..self
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let after_stop_time = game_state.globals.in_game_time >= self.stop_time;

        let currently_in_mines =
            game_state.current_room()?.mineshaft_details.is_some();

        let current_day = game_state
            .globals
            .stats
            .get("daysPlayed")
            .cloned()
            .unwrap_or(0);

        Ok(!currently_in_mines && (current_day < 5 || after_stop_time))
    }

    pub fn prepare_at_farm(
        &self,
        game_state: &GameState,
    ) -> Result<InventoryGoal, Error> {
        // Bring enough wood to make two storage chests at the
        // mines.  If the mines already have two storage chests,
        // or if the first storage chest contains wood to craft
        // the second, no need to bring wood along.
        let mines = game_state.get_room("Mine")?;

        let currently_stored_in_mines = mines
            .iter_stored_items()
            .map(|item| (&item.id, item.count))
            .into_grouping_map()
            .sum();

        let wood_from_crafted_chests = 50
            * mines
                .objects
                .iter()
                .filter_map(|obj| obj.kind.as_chest())
                .count();

        let iter_items_to_transfer = [
            ItemId::WOOD
                .with_count(100usize.saturating_sub(wood_from_crafted_chests)),
            ItemId::STONE.with_count(1000),
            ItemId::COAL.with_count(100),
            ItemId::COPPER_ORE.with_count(1000),
            ItemId::COPPER_BAR.with_count(1000),
            ItemId::IRON_ORE.with_count(1000),
            ItemId::IRON_BAR.with_count(1000),
            ItemId::GOLD_ORE.with_count(1000),
            ItemId::GOLD_BAR.with_count(1000),
            ItemId::IRIDIUM_ORE.with_count(1000),
            ItemId::IRIDIUM_BAR.with_count(1000),
            ItemId::FURNACE.with_count(1000),
        ]
        .into_iter()
        .map(|item| {
            if let Some(num_current) = currently_stored_in_mines.get(&item.id) {
                let new_count = item.count.saturating_sub(*num_current);
                item.with_count(new_count)
            } else {
                item
            }
        })
        .filter(|item| item.count > 0);

        let prepare = InventoryGoal::new(!self.keep_previous_inventory)
            .with(game_state.current_pickaxe()?.cloned())
            .with(ItemId::HOE)
            .with_exactly(iter_items_to_transfer)
            .stamina_recovery_slots(6)
            .with_weapon();
        Ok(prepare)
    }

    fn start_smelting(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        if game_state.player.room_name != "Mine" {
            return Ok(None);
        }

        let loc = game_state.current_room()?;

        let plan = SmeltingPlan::new(game_state)?;

        let prepare = InventoryGoal::current()
            .room("Mine")
            .craft_missing(true)
            .with(ItemId::FURNACE.with_count(plan.new_furnaces))
            .with(ItemId::COAL.with_count(
                plan.fire_quartz
                    + plan.quartz
                    + plan.copper_bars
                    + plan.iron_bars
                    + plan.gold_bars
                    + plan.iridium_bars,
            ))
            .with(ItemId::COPPER_ORE.with_count(plan.copper_bars * 5))
            .with(ItemId::IRON_ORE.with_count(plan.iron_bars * 5))
            .with(ItemId::GOLD_ORE.with_count(plan.gold_bars * 5))
            .with(ItemId::IRIDIUM_ORE.with_count(plan.iridium_bars * 5))
            .with(ItemId::QUARTZ.with_count(plan.quartz))
            .with(ItemId::FIRE_QUARTZ.with_count(plan.fire_quartz));

        let mut iter_smelt = std::iter::empty()
            .chain(std::iter::repeat_n(ItemId::FIRE_QUARTZ, plan.fire_quartz))
            .chain(std::iter::repeat_n(ItemId::QUARTZ, plan.quartz))
            .chain(std::iter::repeat_n(ItemId::COPPER_ORE, plan.copper_bars))
            .chain(std::iter::repeat_n(ItemId::IRON_ORE, plan.iron_bars))
            .chain(std::iter::repeat_n(ItemId::GOLD_ORE, plan.gold_bars))
            .chain(std::iter::repeat_n(ItemId::IRIDIUM_ORE, plan.iridium_bars));

        let iter_existing_furnaces = loc
            .objects
            .iter()
            .filter_map(|obj| {
                obj.kind.as_furnace().map(|furnace| (obj.tile, furnace))
            })
            .map(|(tile, furnace)| {
                let can_build = false;
                let can_harvest = furnace.ready_to_harvest;
                let can_load = furnace.held_item.is_none() || can_harvest;
                (tile, can_build, can_harvest, can_load)
            });

        let mine_elevator = game_state.get_mine_elevator()?;
        let iter_new_furnaces = OFFSETS_ELEVATOR_TO_FURNACE
            .iter()
            .skip(plan.old_furnaces)
            .take(plan.new_furnaces)
            .map(|offset| mine_elevator + *offset)
            .map(|tile| {
                let can_build = true;
                let can_harvest = false;
                let can_load = true;
                (tile, can_build, can_harvest, can_load)
            });

        let stack = LogicStack::new().then(prepare).then_iter(
            iter_existing_furnaces
                .chain(iter_new_furnaces)
                .flat_map(
                    |(tile, can_build, can_harvest, can_load)|
                      -> [Option<LogicStackItem>; 3] {

                    let build_furnace = can_build.then(|| {
                        UseItemOnTile::new(ItemId::FURNACE, "Mine", tile).into()
                    });

                    let take_complete = can_harvest
                        .then(|| ActivateTile::new("Mine", tile).into());

                    let start_new = can_load
                        .then(|| {
                            iter_smelt.next().map(|ore| {
                                UseItemOnTile::new(ore, "Mine", tile).into()
                            })
                        })
                        .flatten();
                    [build_furnace, take_complete, start_new]
                })
                .flatten(),
        );

        Ok((stack.len() > 1).then_some(stack))
    }

    fn upgrade_equipment(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        let has_max_magnetism =
            game_state.player.magnetic_radius_tiles() >= 6.0;
        if has_max_magnetism {
            return Ok(None);
        }

        let current_day =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1);
        if current_day <= 5 {
            // We get the recipe at level 4 mining, so it wouldn't be
            // available until after day 5.
            return Ok(None);
        }

        let goal = InventoryGoal::current()
            .room("Mine")
            .with(ItemId::GLOWSTONE_RING)
            .craft_missing(true);
        if !goal.is_completed(game_state)? {
            return Ok(Some(goal.into()));
        }

        let equip_gear = EquipGear::new();
        if !equip_gear.is_completed(game_state) {
            return Ok(Some(equip_gear.into()));
        }

        Ok(None)
    }

    fn preferred_mining_region(
        game_state: &GameState,
    ) -> Result<Option<MiningRegion>, Error> {
        let farm = game_state.get_room("Farm")?;
        let mines = game_state.get_room("Mine")?;

        let items = game_state
            .player
            .inventory
            .iter_items()
            .chain(
                [farm, mines]
                    .into_iter()
                    .flat_map(|loc| loc.objects.iter())
                    .filter_map(|obj| match &obj.kind {
                        ObjectKind::Chest(chest) => {
                            Some(Either::Left(chest.inventory.iter_items()))
                        }
                        ObjectKind::CraftingMachine(machine) => {
                            Some(Either::Right(machine.held_item.iter()))
                        }
                        _ => None,
                    })
                    .flatten(),
            )
            .item_counts();

        let deepest_level = game_state.globals.lowest_mine_level_reached;
        let reached_bottom = deepest_level >= 120;

        let opt_region_for_bundle = game_state
            .iter_reserved_items()?
            .filter(|(id, num_required)| items.item_count(id) < *num_required)
            .filter_map(|(id, _)| {
                [
                    Some(ItemId::SOLAR_ESSENCE),
                    Some(ItemId::VOID_ESSENCE),
                    Some(ItemId::REFINED_QUARTZ),
                    Some(ItemId::FIRE_QUARTZ),
                    Some(ItemId::GOLD_BAR),
                    (!reached_bottom).then(|| ItemId::RUBY),
                    (!reached_bottom).then(|| ItemId::EMERALD),
                ]
                .into_iter()
                .flatten()
                .any(|gold_region_id| *id == gold_region_id)
                .then(|| MiningRegion::Gold)
            })
            .min();

        let copper_ore = items.item_count(&ItemId::COPPER_ORE);
        let copper_bar = items.item_count(&ItemId::COPPER_BAR);
        let iron_ore = items.item_count(&ItemId::IRON_ORE);
        let iron_bar = items.item_count(&ItemId::IRON_BAR);
        let gold_ore = items.item_count(&ItemId::GOLD_ORE);
        let gold_bar = items.item_count(&ItemId::GOLD_BAR);
        let coal = items.item_count(&ItemId::COAL);

        // Reserve copper ore/coal for cherry bombs
        let copper_ore = copper_ore.saturating_sub(CRAFTABLE_CHERRY_BOMBS * 4);
        let coal = coal.saturating_sub(CRAFTABLE_CHERRY_BOMBS);

        let effective_copper_bars = copper_bar + copper_ore / 5;
        let effective_iron_bars = iron_bar + iron_ore / 5;
        let effective_gold_bars = gold_bar + gold_ore / 5;

        let enough_ore_to_smelt = iron_ore >= 5 || gold_ore >= 5;
        let num_furnaces = game_state
            .get_room("Mine")?
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::CraftingMachine(_)))
            .count();

        let preferred_region =
            if GeodeFarmingGoal::iter_geodes(game_state)?.unique().count() >= 2
            {
                // There's enough variety of geodes that we should
                // prioritize getting them for cash.
                None
            } else if coal == 0 {
                Some(MiningRegion::Iron)
            } else if enough_ore_to_smelt
                && num_furnaces < OFFSETS_ELEVATOR_TO_FURNACE.len()
            {
                // We have enough ore/coal to smelt a bar, and aren't
                // smelting it.  Therefore, it must be because we don't
                // have enough smelters.  Mine more copper to make more
                // smelters.
                Some(MiningRegion::Copper)
            } else if let Some(region_for_bundle) = opt_region_for_bundle
                && effective_copper_bars >= 5
            {
                // If we have enough copper bars for a tool upgrade, and a
                // bundle requires items from a region, collect items for
                // the bundle.
                Some(region_for_bundle)
            } else if effective_copper_bars <= effective_iron_bars
                && effective_copper_bars < 60
            {
                // If there are more iron bars than copper bars, mine more
                // copper.
                Some(MiningRegion::Copper)
            } else if effective_iron_bars < 60 {
                Some(MiningRegion::Iron)
            } else if effective_gold_bars < 10 {
                Some(MiningRegion::Gold)
            } else {
                None
            };

        Ok(preferred_region)
    }

    fn before_descending_into_mine(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        if let Some(start_smelting) = self.start_smelting(game_state)? {
            return Ok(Some(start_smelting));
        }

        if let Some(upgrade) = self.upgrade_equipment(game_state)? {
            return Ok(Some(upgrade));
        }

        let prepare = InventoryGoal::empty()
            .room("Mine")
            .with(game_state.current_pickaxe()?.cloned())
            .stamina_recovery_slots(2)
            .with_weapon()
            .with(ItemId::CHERRY_BOMB.clone().with_count(1000))
            .with(ItemId::STONE.clone().with_count(1000))
            .with(ItemId::COAL.clone().with_count(1000))
            .with(ItemId::COPPER_ORE.clone().with_count(1000))
            .with(ItemId::COPPER_BAR.clone().with_count(1000))
            .with(ItemId::IRON_ORE.clone().with_count(1000))
            .with(ItemId::IRON_BAR.clone().with_count(1000))
            .with(ItemId::GOLD_ORE.clone().with_count(1000))
            .with(ItemId::GOLD_BAR.clone().with_count(1000))
            .with(ItemId::GEODE.clone().with_count(1000))
            .with(ItemId::FROZEN_GEODE.clone().with_count(1000))
            .with(ItemId::MAGMA_GEODE.clone().with_count(1000))
            .with(ItemId::OMNI_GEODE.clone().with_count(1000));

        let prepare = if game_state.globals.in_game_time
            >= Timestamp::new(2200)
                .min(self.stop_time - TimeDelta::from_hours(1))
        {
            // If it's close to the end of the day, grab items that
            // should be brought back to the farm for the next day.

            let stored_at_farm =
                game_state.iter_stored_items("Farm")?.item_counts();
            let at_mines = InventoryGoal::empty()
                .room("Mine")
                .iter_stored_and_carried(game_state)?
                .item_counts();

            let iter_reserved = game_state
                .iter_reserved_items()?
                .filter(|(id, count)| {
                    let num_at_farm =
                        stored_at_farm.get(id).cloned().unwrap_or(0);

                    let num_at_mines = at_mines.get(id).cloned().unwrap_or(0);

                    (num_at_farm < *count)
                        && (num_at_farm + num_at_mines >= *count)
                })
                .map(|(id, count)| id.clone().with_count(count));

            let iter_gems = InventoryGoal::empty()
                .room("Mine")
                .iter_stored_and_carried(game_state)?
                .filter(|item| {
                    matches!(
                        item.category,
                        Some(ItemCategory::Gem | ItemCategory::Mineral)
                    )
                })
                .sorted_by_key(|item| std::cmp::Reverse(item.stack_price()))
                .cloned();

            let iter_bring_back = iter_reserved
                .map(|item| (item, true))
                .chain(iter_gems.map(|item| (item, false)))
                .enumerate()
                .filter(|(i, (_, is_reserved))| *is_reserved || (*i < 5))
                .map(|(_, (item, _))| item);

            prepare
                .with(ItemId::HOE)
                .with(ItemId::FIBERGLASS_ROD)
                .with(ItemId::IRIDIUM_ROD)
                .with(iter_bring_back)
        } else {
            prepare
        };

        if !prepare.is_completed(game_state)? {
            return Ok(Some(prepare.into()));
        }

        let organization = OrganizeInventoryGoal::new(|item| {
            use super::SortedInventoryLocation as Loc;
            if item.as_weapon().is_some()
                || item.as_chair().is_some()
                || ItemId::PICKAXES.iter().any(|pickaxe| pickaxe == item)
            {
                Loc::HotBarLeft
            } else if item.gp_per_stamina().is_some() {
                Loc::HotBarRight
            } else if item == &ItemId::COAL
                || item == &ItemId::COPPER_BAR
                || item == &ItemId::COPPER_ORE
                || item == &ItemId::IRON_BAR
                || item == &ItemId::IRON_ORE
                || item == &ItemId::CHERRY_BOMB
            {
                Loc::HotBar
            } else {
                Loc::Hidden
            }
        });
        if !organization.is_completed(game_state) {
            return Ok(Some(organization.into()));
        }

        Ok(None)
    }

    fn at_mine_entrance(
        &self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if game_state.globals.in_game_time >= self.stop_time {
            return Ok(BotGoalResult::Completed);
        }

        // If there's anything to prepare before going down, do so.
        // The check for the `mine_elevator_menu` is to avoid an edge
        // case that occurs if the furnaces finish smelting at the
        // exact same time that we opened the menu.
        if let Some(prepare) = self.before_descending_into_mine(game_state)? {
            if game_state.mine_elevator_menu().is_some() {
                return Ok(MenuCloser::new().into());
            }
            return Ok(prepare
                .cancel_if(|game_state| game_state.player.room_name != "Mine")
                .into());
        }

        if let Some(goals) =
            KeyEventInterrupt::unlock_community_center(game_state)
        {
            return Ok(goals.into());
        }

        let elevator_depth = {
            let lowest_level =
                game_state.globals.lowest_mine_level_reached.clamp(0, 120);
            (lowest_level / 5) * 5
        };

        let preferred_region = Self::preferred_mining_region(game_state)?;
        let go_to_depth = if preferred_region.is_none() {
            if GeodeFarmingGoal::iter_geodes(game_state)?
                .any(|(depth, _)| depth > elevator_depth)
            {
                elevator_depth
            } else {
                // It's worth geode-farming, and we have enough
                // elevator levels unlocked to do so.
                let farming = GeodeFarmingGoal::new();
                return Ok(farming.into());
            }
        } else if elevator_depth == 0 {
            1
        } else if elevator_depth < 40 {
            elevator_depth
        } else if matches!(preferred_region, Some(MiningRegion::Copper)) {
            20
        } else if elevator_depth < 80 {
            elevator_depth
        } else if matches!(preferred_region, Some(MiningRegion::Iron)) {
            60
        } else if elevator_depth > 80 && {
            let predictor = MineLevelPredictor::new(game_state);
            (elevator_depth..elevator_depth + 5)
                .any(|level| !predictor.predict(level).is_infested())
                && !(80..85)
                    .any(|level| !predictor.predict(level).is_infested())
        } {
            80
        } else if elevator_depth < 120 {
            elevator_depth
        } else {
            100
        };

        let goal = GoToDepth::new(go_to_depth);
        Ok(goal.into())
    }
}

impl GoToDepth {
    pub fn new(depth: i32) -> Self {
        Self { depth }
    }
}

impl BotGoal for GoToDepth {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Go to level {}", self.depth).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let current_room = game_state.current_room()?;

        let is_in_mines = current_room.mineshaft_details.is_some();
        let at_target_depth = current_room
            .mineshaft_details
            .as_ref()
            .map(|mineshaft| mineshaft.mineshaft_level)
            .unwrap_or(0)
            == self.depth;

        if at_target_depth {
            return Ok(BotGoalResult::Completed);
        }

        if self.depth == 1 {
            let tile = game_state
                .get_room("Mine")?
                .action_tiles
                .iter()
                .find(|(_, action)| action == "Mine")
                .map(|(tile, _)| tile)
                .cloned()
                .ok_or(Error::MineLadderNotFound)?;
            return Ok(ActivateTile::new("Mine", tile)
                .cancel_if(|game_state| {
                    game_state
                        .current_room()
                        .map(|loc| loc.mineshaft_details.is_some())
                        .unwrap_or(true)
                })
                .into());
        }

        let loc = if is_in_mines {
            current_room
        } else {
            game_state.get_room("Mine")?
        };
        let elevator_tile = UseMineElevator::elevator_tile(loc)?;

        let movement = MoveAdjacentTo::new(loc.name.clone(), elevator_tile);
        if !movement.is_completed(game_state) {
            return Ok(movement.into());
        }

        Ok(UseMineElevator::new(game_state, self.depth)?.into())
    }
}

impl BotGoal for MineDelvingGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Delve Mines".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if self.is_completed(game_state)? {
            return Ok(BotGoalResult::Completed);
        }

        let current_room = game_state.current_room()?;
        if current_room.name == "Farm" || current_room.name == "FarmHouse" {
            let prepare = self.prepare_at_farm(game_state)?;
            if !prepare.is_completed(game_state)? {
                return Ok(prepare.into());
            }
        }

        if current_room.name != "Mine"
            && !current_room.name.contains("UndergroundMine")
        {
            let movement = MovementGoal::new(
                "Mine",
                game_state.get_mine_elevator()?.into(),
            )
            .with_tolerance(1000.0);
            return Ok(movement.into());
        }

        if current_room.name == "Mine" {
            // Currently at the top level of the mines
            return self.at_mine_entrance(game_state, actions);
        }

        let mineshaft_level = current_room
            .mineshaft_details
            .as_ref()
            .map(|details| details.mineshaft_level)
            .unwrap_or(0);

        // If we are returning to the copper levels after having
        // reached iron, then we're here to get more copper ore.
        let prefer_mining_ore = mineshaft_level
            < 5 * (game_state.globals.lowest_mine_level_reached / 5);
        let mining_dist = if prefer_mining_ore { 8 } else { 4 };

        let room_name = current_room.name.clone();
        let goal = MineSingleLevel {
            mineshaft_level,
            stop_time: self.stop_time,
            plan: None,
            mining_dist,
        }
        .cancel_if(move |game_state| game_state.player.room_name != room_name)
        .with_interrupt(AttackNearbyEnemy::new())
        .with_interrupt(StepCountForLuck::new())
        .prevent_interrupts();
        Ok(goal.into())
    }
}

impl PlannedStep {
    fn tile(&self) -> Vector<isize> {
        match self {
            PlannedStep::Tile(tile) => *tile,
            PlannedStep::Enemy(pos) => pos.map(|i| i.round() as isize),
        }
    }
}

impl MineSingleLevel {
    fn is_infested(&self, loc: &Location) -> bool {
        let has_path_down = loc.objects.iter().any(|obj| {
            matches!(
                &obj.kind,
                ObjectKind::MineLadderDown | ObjectKind::Stone(_)
            )
        });
        !has_path_down
    }

    fn should_go_up(&self, game_state: &GameState) -> Result<bool, Error> {
        if self.mineshaft_level == 120 {
            // Having reached the bottom, time to go back up.
            return Ok(true);
        }

        if game_state.player.current_stamina <= 5.0 {
            // Not enough food to restore stamina, go up.
            return Ok(true);
        }

        let deepest_level = game_state.globals.lowest_mine_level_reached;
        let elevator_level = 5 * (deepest_level / 5);

        if self.mineshaft_level < elevator_level
            && self.mineshaft_level % 10 != 0
        {
            // We are revisiting this level for ore.
            // Therefore, go back up as soon as the
            // MineNearbyOre interrupts are completed.
            return Ok(true);
        }

        if game_state.globals.in_game_time >= self.stop_time {
            return Ok(true);
        }

        let loc = game_state.current_room()?;

        if self.mineshaft_level % 10 == 1 || self.mineshaft_level % 5 == 0 {
            // This level can easily be returned to, since it either
            // has an elevator on it, or is immediately after an empty
            // treasure level.  So, let's check if it's worth going
            // through this level at all.
            let mut has_any_stone = false;
            let predictor = MineStonePredictor::new(game_state)?;
            let has_ladder = loc.objects.iter().any(|obj| match &obj.kind {
                ObjectKind::MineLadderDown => true,
                ObjectKind::Stone(_) => {
                    has_any_stone = true;
                    predictor.will_produce_ladder(obj.tile)
                }
                _ => false,
            });
            if !has_ladder && has_any_stone {
                // There is no existing ladder, nor will any stone
                // produce a ladder.  There's at least one stone on
                // this level, so we know it isn't an infested floor.
                // Therefore, let's just go back to the surface and
                // re-roll the level for a better layout.
                return Ok(true);
            }
        }

        if self.mineshaft_level % 5 == 0 {
            match MineDelvingGoal::preferred_mining_region(game_state)? {
                Some(MiningRegion::Copper)
                    if (0..40).contains(&self.mineshaft_level) => {}
                Some(MiningRegion::Iron)
                    if (40..80).contains(&self.mineshaft_level)
                        && deepest_level >= 40 => {}
                Some(MiningRegion::Gold)
                    if (80..120).contains(&self.mineshaft_level)
                        && deepest_level >= 80 => {}
                None if GeodeFarmingGoal::iter_geodes(game_state)?
                    .any(|(depth, _)| depth > elevator_level) => {}
                _ => {
                    return Ok(true);
                }
            }
        }

        if self.mineshaft_level % 5 != 0 {
            // This is the deepest we've gone, and this level
            // doesn't have an elevator.  Therefore, keep
            // going to the next elevator level.
            return Ok(false);
        }

        let player_tile = game_state.player.tile();
        let dist_from_ladder = loc
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::MineLadderUp))
            .map(|obj| obj.tile.chessboard_dist(player_tile))
            .min()
            .unwrap_or(100);
        if dist_from_ladder > 3 {
            // We may have picked up additional items on a level
            // that has an elevator.  In that case, should keep
            // going on the floor, even if the inventory state has
            // changed.
            return Ok(false);
        }

        let num_empty_slots = game_state.player.inventory.num_empty_slots();
        if num_empty_slots < 5 {
            return Ok(true);
        }

        let num_weapons = game_state
            .player
            .inventory
            .iter_items()
            .filter(|item| item.as_weapon().is_some())
            .count();
        if num_weapons > 1 {
            return Ok(true);
        }

        let smelting_plan = SmeltingPlan::new(game_state)?;
        let can_smelt_bars =
            smelting_plan.copper_bars > 0 || smelting_plan.iron_bars > 0;
        if can_smelt_bars {
            return Ok(true);
        }

        Ok(false)
    }

    fn pathfinding<'a>(
        &self,
        game_state: &'a GameState,
    ) -> Result<Pathfinding<'a>, Error> {
        let loc = game_state.current_room()?;
        let pathfinding = loc
            .pathfinding(&game_state.statics)
            .include_border(true)
            .mine_boulder_clearing_cost(10000)
            .stone_clearing_cost(3000)
            .breakable_clearing_cost(500);
        Ok(pathfinding)
    }

    fn choose_target_tile(
        &self,
        game_state: &GameState,
        distances: &TileMap<Option<u64>>,
    ) -> Result<Vector<isize>, Error> {
        let current_room = game_state.current_room()?;

        let opt_ladder_down = current_room
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::MineLadderDown))
            .map(|obj| obj.tile)
            .filter(|tile| distances.is_some(*tile))
            .min_by_key(|tile| distances[*tile].unwrap());

        let opt_ladder_up = current_room
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::MineLadderUp))
            .map(|obj| obj.tile)
            .filter(|tile| distances.is_some(*tile))
            .min_by_key(|tile| distances[*tile].unwrap());

        let target_tile = if self.should_go_up(game_state)? {
            current_room
                .objects
                .iter()
                .filter(|obj| match obj.kind {
                    ObjectKind::MineLadderUp | ObjectKind::MineElevator => true,
                    ObjectKind::MineLadderDown => {
                        game_state.globals.in_game_time < self.stop_time
                    }
                    _ => false,
                })
                .map(|obj| obj.tile)
                .filter(|tile| distances.is_some(*tile))
                .min_by_key(|tile| distances[*tile].unwrap())
                .ok_or(Error::MineLadderNotFound)?
        } else if let Some(ladder_down) = opt_ladder_down {
            ladder_down
        } else if self.is_infested(current_room)
            && let Some(ladder_up) = opt_ladder_up
        {
            ladder_up + Vector::new(0, 1)
        } else {
            let predictor = MineStonePredictor::new(game_state)?;

            let iter_stones = || {
                current_room
                    .objects
                    .iter()
                    .filter(|obj| matches!(obj.kind, ObjectKind::Stone(_)))
                    .map(|obj| obj.tile)
            };

            let ladder_stones: HashSet<Vector<isize>> = iter_stones()
                .filter(|tile| predictor.will_produce_ladder(*tile))
                .collect();

            let preferred_stones = if ladder_stones.is_empty() {
                // No stone will produce a ladder if mined next.
                // Therefore, prefer to mine stones that will have a
                // high RNG value when rolling for the ladder.
                // Eventually, the `1/num_stones` term will allow the
                // ladder chance to exceed the RNG value for one of
                // the stones.  This will occur faster if we don't
                // break those low-RNG-roll stones ahead of time.
                let num_stones = iter_stones().count();
                iter_stones()
                    .map(|tile| (tile, predictor.ladder_rng_roll(tile)))
                    .sorted_by(|(_, a), (_, b)| b.total_cmp(a))
                    .map(|(tile, _)| tile)
                    .take((num_stones as f32 * 0.8).ceil() as usize)
                    .collect()
            } else {
                ladder_stones
            };

            preferred_stones
                .into_iter()
                .filter_map(|tile| distances.get(tile).map(|dist| (tile, dist)))
                .min_by_key(|(_, dist)| *dist)
                .map(|(tile, _)| tile)
                .ok_or(Error::MineLadderNotFound)?
        };

        Ok(target_tile)
    }

    fn generate_plan(
        &self,
        game_state: &GameState,
    ) -> Result<MineLevelPlan, Error> {
        let loc = game_state.current_room()?;

        let predictor = MineStonePredictor::new(game_state)?;
        let mineshaft_level = loc
            .mineshaft_details
            .as_ref()
            .map(|details| details.mineshaft_level)
            .unwrap_or(0);

        let player = &game_state.player;
        let opt_weapon = best_weapon(player.inventory.iter_items());

        let inventory = &player.inventory;

        let barrel_predictor = MineBarrelPredictor::new(game_state);
        let iter_tiles = loc.objects.iter().filter_map(|obj| {
            let dist = match &obj.kind {
                ObjectKind::Stone(stone) => {
                    let prediction = predictor.drop_from_stone(obj.tile, stone);
                    if prediction.omnigeode {
                        2000
                    } else if prediction.geode {
                        1500
                    } else if prediction.gem {
                        match stone {
                            StoneKind::Diamond => 4000,
                            _ => 2000,
                        }
                    } else if prediction.coal {
                        1500
                    } else if prediction.ore {
                        1000
                    } else {
                        return None;
                    }
                }
                ObjectKind::MineCartCoal => 3000,

                ObjectKind::MineBarrel if let Some(weapon) = opt_weapon => {
                    let club_level = |id: &ItemId| match id.as_ref() {
                        "(W)24" => 1,
                        "(W)26" => 2,
                        "(W)27" => 3,
                        "(W)46" => 4,
                        "(W)28" => 5,
                        _ => 0,
                    };
                    let ring_level = |opt_item: Option<&Item>| match opt_item
                        .map(|item| item.id.as_ref())
                    {
                        Some("(O)518") => 1,
                        Some("(O)519") => 2,
                        Some("(O)888") => 2,
                        Some("(O)527") => 3,
                        _ => 0,
                    };

                    let prediction =
                        barrel_predictor.predict(mineshaft_level, obj.tile);

                    if prediction.is_empty() {
                        return None;
                    } else if prediction.iter().any(|item| {
                        club_level(&item.id) > club_level(&weapon.id)
                            || ring_level(Some(&item))
                                > ring_level(
                                    player.equipment.left_ring.as_ref(),
                                )
                            || ring_level(Some(&item))
                                > ring_level(
                                    player.equipment.right_ring.as_ref(),
                                )
                    }) {
                        100000
                    } else {
                        500
                    }
                }

                ObjectKind::Chest(_) => 4000,
                ObjectKind::Mineral(mineral)
                    if {
                        let id = match mineral {
                            MineralKind::Quartz => &ItemId::QUARTZ,
                            MineralKind::EarthCrystal => &ItemId::EARTH_CRYSTAL,
                            MineralKind::FrozenTear => &ItemId::FROZEN_TEAR,
                            MineralKind::FireQuartz => &ItemId::FIRE_QUARTZ,
                            MineralKind::Other { id, .. } => id,
                        };
                        inventory.can_add(id)
                    } =>
                {
                    1000
                }

                other if other.is_forage() => 1000,

                _ => {
                    return None;
                }
            };

            Some((obj.tile, (dist * self.mining_dist, None)))
        });

        // If we're on a normal floor and an enemy has an item that
        // will be needed for a bundle, may be useful to get it.
        // Otherwise, if we're on an infested floor, we need to kill
        // all enemies regardless, so there's no point in colleting
        // the list of items we'd want.
        let opt_missing_items: Option<HashSet<ItemId>> = (!self
            .is_infested(loc))
        .then(|| -> Result<HashSet<ItemId>, Error> {
            let stored_items = game_state
                .player
                .inventory
                .iter_items()
                .chain(game_state.iter_stored_items("Farm")?)
                .chain(game_state.iter_stored_items("Mine")?)
                .item_counts();

            Ok(game_state
                .iter_reserved_items()?
                .filter(|(_, num_required)| *num_required < 50)
                .filter(|(id, num_required)| {
                    let num_stored = stored_items.get(id).unwrap_or(&0);
                    num_stored < num_required
                })
                .map(|(id, _)| id.clone())
                .collect())
        })
        .transpose()?;

        let has_max_magnetism =
            game_state.player.magnetic_radius_tiles() >= 6.0;
        let iter_monsters = loc.characters.iter().filter_map(|character| {
            let dist = if let Some(missing_items) = &opt_missing_items {
                if character.name == "Ghost" {
                    return None;
                } else if character
                    .item_drops
                    .iter()
                    .any(|drop| missing_items.contains(drop))
                {
                    4000
                } else if character
                    .item_drops
                    .iter()
                    .any(|drop| drop == &ItemId::COAL)
                {
                    1000
                } else if character
                    .item_drops
                    .iter()
                    .any(|drop| drop == &ItemId::SOLAR_ESSENCE)
                    && !has_max_magnetism
                {
                    8000
                } else {
                    return None;
                }
            } else {
                100000
            };
            Some((
                character.tile(),
                (dist * self.mining_dist, Some(character.center_pos())),
            ))
        });

        let mut desirable_rocks: HashMap<
            Vector<isize>,
            (u64, Option<Vector<f32>>),
        > = std::iter::empty()
            .chain(iter_tiles)
            .chain(iter_monsters)
            .collect();

        let player_tile = game_state.player.tile();
        let pathfinding = self.pathfinding(game_state)?;
        let distances = pathfinding.distances_forward(player_tile);
        let target_tile = self.choose_target_tile(game_state, &distances)?;

        let mut path = vec![
            PlannedStep::Tile(target_tile),
            PlannedStep::Tile(player_tile),
        ];

        loop {
            let mut full_path = Vec::<Vector<isize>>::new();
            let mut path_distances = Vec::<usize>::new();
            for (a, b) in path.iter().tuple_windows() {
                if let Ok(segment) =
                    pathfinding.path_between(a.tile(), b.tile())
                {
                    path_distances.push(segment.len());
                    full_path.extend(segment);
                } else {
                    path_distances.push(0);
                }
            }
            let distance_from_path = pathfinding.scaled_distances(full_path);

            let mut clusters = HashMap::<Vector<isize>, u64>::new();

            let opt_next_tile = desirable_rocks
                .iter()
                .map(|(&tile, &(max_dist, _))| {
                    if let Some(&max_cluster_dist) = clusters.get(&tile) {
                        return (tile, max_cluster_dist);
                    }

                    let mut seen = HashSet::<Vector<isize>>::new();
                    seen.insert(tile);
                    let mut to_visit = vec![tile];
                    let mut sum = max_dist;

                    while let Some(visiting) = to_visit.pop() {
                        visiting
                            .iter_adjacent()
                            .filter_map(|adj| {
                                desirable_rocks
                                    .get(&adj)
                                    .map(|adj_max_dist| (adj, adj_max_dist))
                            })
                            .filter(|(adj, _)| seen.insert(*adj))
                            .for_each(|(adj, (adj_max_dist, _))| {
                                to_visit.push(adj);
                                sum += adj_max_dist;
                            });
                    }
                    for cluster_tile in seen {
                        clusters.insert(cluster_tile, sum);
                    }
                    (tile, sum)
                })
                .filter_map(|(tile, max_dist)| {
                    distance_from_path
                        .get_opt(tile)
                        .map(|&dist| (tile, dist, max_dist))
                })
                .filter(|(_, dist, max_dist)| dist <= max_dist)
                .max_by_key(|(tile, dist, max_dist)| {
                    (max_dist - dist, tile.right, tile.down)
                })
                .map(|(tile, _, _)| tile);

            let next_step = if let Some(next_tile) = opt_next_tile {
                let (_, opt_monster_pos) = desirable_rocks
                    .remove(&next_tile)
                    .expect("`opt_next_tile` selected from `desirable_rocks`");
                if let Some(pos) = opt_monster_pos {
                    PlannedStep::Enemy(pos)
                } else {
                    PlannedStep::Tile(next_tile)
                }
            } else {
                break;
            };

            let distances_from_next =
                pathfinding.scaled_distances(next_step.tile());
            let Some(i_insert) = path
                .iter()
                .enumerate()
                .tuple_windows()
                .filter_map(|((_, a), (i, b))| {
                    let path_dist = path_distances[i - 1];
                    let dist_a = distances_from_next.get_opt(a.tile())?;
                    let dist_b = distances_from_next.get_opt(b.tile())?;
                    Some((i, (path_dist * 1000) as u64, dist_a + dist_b))
                })
                .min_by_key(|(_, dist_old, dist_new)| *dist_new - *dist_old)
                .map(|(i, _, _)| i)
            else {
                break;
            };

            path.insert(i_insert, next_step);
        }

        if path.len() > 2 {
            // Optimize the path away from the initial greedy path.
            let tsp = pathfinding.traveling_salesman(
                path.iter()
                    .map(|step| step.tile())
                    .collect::<Vec<_>>()
                    .as_slice(),
            );
            path = tsp.into_iter().map(|i| path[i]).collect();

            // Check if there's a different exit tile we want to use.
            let distances_from_path = pathfinding.distances_forward(
                path.iter()
                    .skip(1)
                    .tuple_windows()
                    .flat_map(|(a, b)| {
                        pathfinding
                            .path_between(a.tile(), b.tile())
                            .into_iter()
                            .flatten()
                    })
                    .collect::<Vec<_>>(),
            );

            let new_target_tile =
                self.choose_target_tile(game_state, &distances_from_path)?;
            if target_tile != new_target_tile {
                path[0] = PlannedStep::Tile(new_target_tile);

                // Optimize the path away from the initial greedy path.
                let tsp = pathfinding.traveling_salesman(
                    path.iter()
                        .map(|step| step.tile())
                        .collect::<Vec<_>>()
                        .as_slice(),
                );
                path = tsp.into_iter().map(|i| path[i]).collect();
            }

            // The TSP implementation assumes that we want to step
            // onto each of the target tiles.  In reality, getting
            // adjacent to the tiles is sufficient.  At any point, if
            // we are next to a target tile, we should collect it.
            // (This also has better behavior when re-routing.  If a
            // new ladder's appearance means that we won't actually
            // double back to the originally-planned exit, any
            // resources planned during that double-back would be
            // lost.)
            let mut better_path = Vec::<PlannedStep>::new();
            let mut options: Vec<Option<PlannedStep>> =
                path.iter().rev().map(|step| Some(*step)).collect();
            for i in 0..options.len() {
                let Some(next) = options[i].take() else {
                    continue;
                };
                if let Some(prev) = better_path.last() {
                    for tile in
                        pathfinding.path_between(prev.tile(), next.tile())?
                    {
                        for j in i + 1..options.len() - 1 {
                            if let Some(other) = options[j].take_if(|other| {
                                tile.chessboard_dist(other.tile()) <= 1
                            }) {
                                better_path.push(other);
                            }
                        }
                    }
                }
                better_path.push(next);
            }
            assert_eq!(path.len(), better_path.len());
            path = better_path.into_iter().rev().collect();
        }

        // We kept the player's position around to make the
        // bookkeeping easier, but we don't need to interact with it.
        // After popping it from the path, what remains are the tiles
        // we'll need to interact with.
        path.pop();

        let num_ladders_down = loc
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::MineLadderDown))
            .count();

        Ok(MineLevelPlan {
            steps: path,
            num_ladders_down,
        })
    }

    fn next_planned_step(
        &mut self,
        game_state: &GameState,
    ) -> Result<PlannedStep, Error> {
        let loc = game_state.current_room()?;

        let new_ladder_appeared = self
            .plan
            .as_ref()
            .map(|plan| {
                let num_ladders = loc
                    .objects
                    .iter()
                    .filter(|obj| {
                        matches!(obj.kind, ObjectKind::MineLadderDown)
                    })
                    .count();
                plan.num_ladders_down != num_ladders
            })
            .unwrap_or(false);
        if new_ladder_appeared {
            self.plan.take();
        }

        if let Some(plan) = &mut self.plan {
            while let Some(next) = plan.steps.last_mut() {
                let is_present = match next {
                    PlannedStep::Tile(tile) => loc.objects.iter().any(|obj| {
                        obj.tile == *tile
                            && match &obj.kind {
                                ObjectKind::Stone(_)
                                | ObjectKind::Mineral(_)
                                | ObjectKind::Chest(_)
                                | ObjectKind::MineLadderUp
                                | ObjectKind::MineLadderDown
                                | ObjectKind::MineHoleDown
                                | ObjectKind::MineElevator
                                | ObjectKind::MineCartCoal
                                | ObjectKind::MineBarrel => true,
                                other => other.is_forage(),
                            }
                    }),
                    PlannedStep::Enemy(pos) => {
                        let opt_closest = loc
                            .characters
                            .iter()
                            .map(|character| character.center_pos())
                            .min_by(|a, b| {
                                let a_dist = pos.dist2(*a);
                                let b_dist = pos.dist2(*b);
                                a_dist.total_cmp(&b_dist)
                            });
                        if let Some(closest) = opt_closest {
                            let is_close = pos.dist(closest) < 0.5;
                            if is_close {
                                // Update location of the monster
                                *pos = closest;
                            }
                            is_close
                        } else {
                            false
                        }
                    }
                };

                if is_present {
                    break;
                } else {
                    plan.steps.pop();
                }
            }
        }

        let incorrect_monster_count = self
            .plan
            .as_ref()
            .map(|plan| {
                let num_monsters = loc.characters.len();
                let num_expected = plan
                    .steps
                    .iter()
                    .filter(|step| matches!(step, PlannedStep::Enemy(_)))
                    .count();
                self.is_infested(loc) && num_monsters != num_expected
            })
            .unwrap_or(false);
        if incorrect_monster_count {
            self.plan.take();
        }

        let needs_replan = self
            .plan
            .as_ref()
            .map(|plan| plan.steps.is_empty())
            .unwrap_or(true);
        if needs_replan {
            self.plan = Some(self.generate_plan(game_state)?);
        }
        let plan = self.plan.as_mut().expect("Just populated plan");

        let tile = plan
            .steps
            .last()
            .cloned()
            .expect("Plan should be repopulated with at least one target");
        Ok(tile)
    }
}

impl BotGoal for MineSingleLevel {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Mine through level {}", self.mineshaft_level).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let current_room = game_state.current_room()?;
        if current_room
            .mineshaft_details
            .as_ref()
            .map(|details| details.mineshaft_level)
            != Some(self.mineshaft_level)
        {
            return Ok(BotGoalResult::Completed);
        }

        let equip_gear = EquipGear::new();
        if !equip_gear.is_completed(game_state) {
            return Ok(equip_gear.into());
        }

        let goal = MaintainStaminaGoal::new();
        if !goal.is_completed(game_state)? {
            return Ok(goal.into());
        }

        let player_tile = game_state.player.tile();

        let next_step = self.next_planned_step(game_state)?;
        let target_tile = next_step.tile();

        let clearable_tiles = game_state.collect_clearable_tiles()?;

        // If path to target tile requires breaking a rock along the
        // way, treat that rock as the next target tile.
        let target_tile = self
            .pathfinding(game_state)?
            .forbid_diagonals()
            .path_between(player_tile, target_tile)?
            .into_iter()
            .find(|tile| clearable_tiles.contains_key(tile))
            .unwrap_or(target_tile);

        let opt_tool = clearable_tiles
            .get(&target_tile)
            .and_then(|opt| opt.as_ref());

        let current_tick = game_state.globals.game_tick;
        let num_objects = current_room.objects.len();
        let num_enemies = current_room.characters.len();
        let cancellation = move |game_state: &GameState| -> bool {
            if game_state.player.using_tool || game_state.any_menu_open() {
                // This action has some state to it, and shouldn't
                // be interrupted.
                return false;
            }

            // If more than half a second has passed, clear out the
            // current movement/tile goals and re-plan.
            let time_passed = game_state.globals.game_tick > current_tick + 30;

            let current_room = game_state.current_room().ok();

            // If the number of objects in the room increased, then
            // cancel out and re-plan.  This can occur if a nearby
            // enemy is killed, dropping a ladder.
            let new_object_appeared = {
                let current_num_objects = current_room
                    .map(|room| room.objects.len())
                    .unwrap_or(num_objects);
                current_num_objects > num_objects
            };

            // If the number of enemies has changed, it may indicate
            // either that an enemy was killed, in which case we may
            // need to path to the newly-dropped item, or that an
            // enemy spawned, in which case we may need to path to the
            // enemy in order to collect useful drops from it.
            let enemy_count_changed = {
                let current_num_enemies = current_room
                    .map(|room| room.characters.len())
                    .unwrap_or(num_enemies);
                current_num_enemies != num_enemies
            };
            time_passed || new_object_appeared || enemy_count_changed
        };

        let opt_object_kind = current_room
            .objects
            .iter()
            .find(|obj| obj.tile == target_tile)
            .map(|obj| &obj.kind);

        let would_leave_floor = matches!(
            opt_object_kind,
            Some(
                ObjectKind::MineLadderUp
                    | ObjectKind::MineLadderDown
                    | ObjectKind::MineElevator
            )
        );
        let pause_pickup = PauseForItemPickup::new();

        if player_tile.chessboard_dist(target_tile) > 1 {
            Ok(MoveAdjacentTo::new(
                game_state.player.room_name.clone(),
                target_tile.into(),
            )
            .require_clear_diagonals(
                target_tile == next_step.tile()
                    && matches!(next_step, PlannedStep::Enemy(_)),
            )
            .cancel_if(cancellation)
            .with_interrupt(CollectNearbyItems::new())
            .into())
        } else if let Some(tool) = opt_tool {
            let room_name = game_state.player.room_name.clone();
            let goal = UseItemOnTile::new(
                tool.clone(),
                room_name.clone(),
                target_tile,
            );
            Ok(goal.cancel_if(cancellation).into())
        } else if would_leave_floor && !pause_pickup.is_completed(game_state)? {
            Ok(pause_pickup.into())
        } else if matches!(
            opt_object_kind,
            Some(ObjectKind::MineLadderUp | ObjectKind::MineLadderDown)
        ) {
            Ok(UseMineLadder::new(self.mineshaft_level, target_tile).into())
        } else if matches!(opt_object_kind, Some(ObjectKind::MineElevator)) {
            Ok(UseMineElevator::new(game_state, 0)?.into())
        } else {
            let room_name = game_state.player.room_name.clone();
            let goal = ActivateTile::new(room_name, target_tile);
            Ok(goal.cancel_if(cancellation).into())
        }
    }
}

#[allow(unused)]
fn cherry_bomb_placement<Pred>(
    game_state: &GameState,
    seed_tile: Vector<isize>,
    mut should_bomb: Pred,
) -> Result<Option<Vector<isize>>, Error>
where
    Pred: FnMut(Vector<isize>) -> bool,
{
    let craft_cherry_bomb = CraftItemGoal::new(ItemId::CHERRY_BOMB);
    if !craft_cherry_bomb.is_completable(game_state) {
        return Ok(None);
    }

    let loc = game_state.current_room()?;

    let is_shallow = loc
        .mineshaft_details
        .as_ref()
        .map(|mineshaft| mineshaft.mineshaft_level < 40)
        .unwrap_or(true);
    if is_shallow {
        return Ok(None);
    }

    let placeable = {
        let pathfinding = loc.pathfinding(&game_state.statics);
        let clear = pathfinding.clear();
        let reachable = pathfinding.reachable(game_state.player.tile());
        clear.imap(|tile, &is_clear| is_clear && reachable.is_set(tile))
    };

    const CHERRY_BOMB_DIST2: isize = 12;
    let opt_bomb_tile = seed_tile
        .iter_dist2(CHERRY_BOMB_DIST2)
        .filter(|&bomb_tile| placeable.is_set(bomb_tile))
        .map(|bomb_tile| {
            let num_bombed = bomb_tile
                .iter_dist2(CHERRY_BOMB_DIST2)
                .filter(|&bombed_tile| should_bomb(bombed_tile))
                .count();
            (bomb_tile, num_bombed)
        })
        .max_by_key(|(_, num_bombed)| *num_bombed)
        .filter(|(_, num_bombed)| *num_bombed >= 5)
        .map(|(bomb_tile, _)| bomb_tile);

    Ok(opt_bomb_tile)
}

impl WaitNearBomb {
    #[allow(unused)]
    pub fn new() -> Self {
        Self
    }
}

impl BotInterrupt for WaitNearBomb {
    fn description(&self) -> std::borrow::Cow<'_, str> {
        "Wait near bomb".into()
    }

    fn check(
        &mut self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        let loc = game_state.current_room()?;
        let Some(bomb) = loc.bombs.first() else {
            return Ok(None);
        };

        let player_tile = game_state.player.tile();
        let bomb_tile = bomb.tile();

        let pathfinding = loc.pathfinding(&game_state.statics);

        let player_dist = pathfinding.distances_forward(player_tile);

        let opt_target_tile = bomb
            .within_range(player_tile)
            .then(|| {
                // Within range of the bomb, so find somewhere to run.
                pathfinding
                    .iter_dijkstra_forward(player_tile)
                    .map(|(tile, _)| tile)
                    .find(|tile| !bomb.within_range(*tile))
            })
            .flatten()
            .or_else(|| {
                // Out of range of the bomb, so move around without
                // going too far away.
                let perimeter = bomb.perimeter_dist2();
                Direction::iter_cardinal()
                    .map(|dir| player_tile + dir.offset())
                    .find(|adj| {
                        player_dist.is_some(*adj)
                            && perimeter.contains(&adj.dist2(bomb_tile))
                    })
            });

        let Some(target_tile) = opt_target_tile else {
            return Ok(None);
        };

        let stack = LogicStack::new()
            .then(MovementGoal::new(loc.name.clone(), target_tile.into()))
            .cancel_if(|game_state| {
                game_state
                    .current_room()
                    .map(|loc| loc.bombs.is_empty())
                    .unwrap_or(true)
            });

        Ok(Some(stack))
    }
}

impl UseMineLadder {
    pub fn new(mineshaft_level: i32, ladder_tile: Vector<isize>) -> Self {
        Self {
            mineshaft_level,
            ladder_tile,
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let loc = game_state.current_room()?;

        let at_expected_depth = loc
            .mineshaft_details
            .as_ref()
            .map(|mineshaft| mineshaft.mineshaft_level == self.mineshaft_level)
            .unwrap_or(false);

        let found_mine_ladder = loc.objects.iter().any(|obj| {
            obj.tile == self.ladder_tile
                && matches!(
                    obj.kind,
                    ObjectKind::MineLadderUp | ObjectKind::MineLadderDown
                )
        });

        let near_mine_ladder =
            game_state.player.tile().chessboard_dist(self.ladder_tile) <= 1;

        let can_use_ladder =
            at_expected_depth && found_mine_ladder && near_mine_ladder;

        Ok(!can_use_ladder)
    }
}

impl BotGoal for UseMineLadder {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Use Mine Ladder".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if game_state.globals.currently_fading_to_black {
            if game_state.pause_menu().is_none() {
                actions.do_action(GameAction::ExitMenu);
            }
            return Ok(BotGoalResult::InProgress);
        } else if game_state.globals.currently_fading_in {
            return Ok(BotGoalResult::InProgress);
        }

        if self.is_completed(game_state)? {
            // One way or another, we can no longer go up the mine
            // ladder.  Maybe we already took the ladder up, maybe a
            // screen transition triggered so we're no longer in the
            // place we thought we were, maybe an enemy's knockback
            // pushed us too far from the ladder.  Whatever the case,
            // it's something that should be handled in the parent
            // scope.
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        }

        let Some(_dialogue) = game_state.dialogue_menu() else {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                // Close out of any other menus that may be open.
                return Ok(cleanup.into());
            }

            // Click on the ladder to use it.
            return Ok(ActivateTile::new(
                game_state.player.room_name.clone(),
                self.ladder_tile,
            )
            .into());
        };

        // The return-to-surface menu is open, so send a
        // confirmation.
        actions.do_action(GameAction::ConfirmMenu);
        return Ok(BotGoalResult::InProgress);
    }
}

impl UseMineElevator {
    pub fn new(
        game_state: &GameState,
        goal_mineshaft_level: i32,
    ) -> Result<Self, Error> {
        let loc = game_state.current_room()?;
        let current_mineshaft_level = loc
            .mineshaft_details
            .as_ref()
            .map(|details| details.mineshaft_level)
            .unwrap_or(0);
        let elevator_tile = Self::elevator_tile(loc)?;
        Ok(Self {
            current_mineshaft_level,
            elevator_tile,
            goal_mineshaft_level,
        })
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let loc = game_state.current_room()?;

        let at_initial_depth = if self.current_mineshaft_level == 0 {
            loc.name == "Mine"
        } else {
            loc.mineshaft_details
                .as_ref()
                .map(|mineshaft| {
                    mineshaft.mineshaft_level == self.current_mineshaft_level
                })
                .unwrap_or(false)
        };

        let found_mine_elevator = Self::elevator_tile(loc)
            .map(|tile| tile == self.elevator_tile)
            .unwrap_or(false);

        let near_mine_elevator =
            game_state.player.tile().chessboard_dist(self.elevator_tile) <= 1;

        let can_use_elevator =
            at_initial_depth && found_mine_elevator && near_mine_elevator;

        Ok(!can_use_elevator)
    }

    fn elevator_tile(loc: &Location) -> Result<Vector<isize>, Error> {
        let opt_tile = if loc.name == "Mine" {
            loc.action_tiles
                .iter()
                .find(|(_, action)| action == "MineElevator")
                .map(|(tile, _)| *tile)
        } else if loc.mineshaft_details.is_some() {
            loc.objects
                .iter()
                .find(|obj| matches!(obj.kind, ObjectKind::MineElevator))
                .map(|obj| obj.tile)
        } else {
            None
        };
        opt_tile.ok_or(Error::MineElevatorNotFound)
    }
}

impl BotGoal for UseMineElevator {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Elevator to floor {}", self.goal_mineshaft_level).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if game_state.globals.currently_fading_to_black {
            if game_state.pause_menu().is_none() {
                actions.do_action(GameAction::ExitMenu);
            }
            return Ok(BotGoalResult::InProgress);
        } else if game_state.globals.currently_fading_in {
            return Ok(BotGoalResult::InProgress);
        }

        if self.is_completed(game_state)? {
            // Maybe reached the target level, or maybe just knocked
            // away from the elevator by some untimely knockback.
            // Either way, the parent goal should reassess the
            // situation and decide what to do next.
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        }

        if let Some(menu) = game_state.mine_elevator_menu() {
            let i_button = self.goal_mineshaft_level as usize / 5;
            let pixel =
                menu.buttons.get(i_button).cloned().unwrap_or_else(|| {
                    panic!(
                        "TODO: Requested depth {}, \
                         which requires button {i_button}, \
                         but elevator only has {} buttons",
                        self.goal_mineshaft_level,
                        menu.buttons.len(),
                    )
                });
            actions.do_action(GameAction::MouseOverPixel(pixel));
            actions.do_action(GameAction::LeftClick);
            return Ok(BotGoalResult::InProgress);
        }

        let room_name = if self.current_mineshaft_level == 0 {
            "Mine".into()
        } else {
            format!("UndergroundMine{}", self.current_mineshaft_level)
        };
        Ok(ActivateTile::new(room_name.clone(), self.elevator_tile)
            .cancel_if(move |game_state| {
                game_state.player.room_name != room_name
            })
            .into())
    }
}
