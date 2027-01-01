use std::collections::{HashMap, HashSet};

use game_state::{GameState, ItemId, ItemOrItemRef as _, ItemSet};
use geometry::Vector;

use crate::{
    ActivateTile, Error, GameStateExt as _, InventoryGoal, ItemLookupExt as _,
    UseItemOnTile,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStackItem},
};

pub struct SmeltOre {
    reserved_items: HashMap<ItemId, usize>,
    move_ore_from_farm: bool,
    allow_crafting_furnaces: bool,
    leave_ore_at_mines: bool,
}

pub(crate) const OFFSETS_ELEVATOR_TO_FURNACE: [Vector<isize>; 20] = [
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

#[derive(Debug)]
pub struct SmeltingPlan {
    new_furnaces: usize,
    copper_bars: usize,
    iron_bars: usize,
    gold_bars: usize,
    iridium_bars: usize,
    quartz: usize,
    fire_quartz: usize,
}

impl SmeltingPlan {}

impl SmeltOre {
    pub fn new() -> Self {
        Self {
            reserved_items: Default::default(),
            move_ore_from_farm: false,
            allow_crafting_furnaces: true,
            leave_ore_at_mines: false,
        }
    }

    pub fn move_ore_from_farm(self, move_ore_from_farm: bool) -> Self {
        Self {
            move_ore_from_farm,
            ..self
        }
    }

    pub fn allow_crafting_furnaces(
        self,
        allow_crafting_furnaces: bool,
    ) -> Self {
        Self {
            allow_crafting_furnaces,
            ..self
        }
    }

    pub fn leave_ore_at_mines(self, leave_ore_at_mines: bool) -> Self {
        Self {
            leave_ore_at_mines,
            ..self
        }
    }

    pub fn reserve(mut self, items: impl ItemSet) -> Self {
        for item in items.iter_item_set() {
            if let Some(prev) = self.reserved_items.get_mut(item.item_id_ref())
            {
                *prev += item.count();
            } else {
                let count = item.count();
                self.reserved_items.insert(item.item_id(), count);
            }
        }
        self
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let plan = self.smelting_plan(game_state)?;
        let can_smelt = plan.fire_quartz > 0
            || plan.quartz > 0
            || plan.copper_bars > 0
            || plan.iron_bars > 0
            || plan.gold_bars > 0
            || plan.iridium_bars > 0;

        let can_pickup = game_state.player.room_name == "Mine"
            && game_state.get_room("Mine")?.objects.iter().any(|obj| {
                obj.kind
                    .as_furnace()
                    .map(|furnace| furnace.ready_to_harvest)
                    .unwrap_or(false)
            });

        let can_dropoff = game_state.player.room_name == "Mine"
            && self.leave_ore_at_mines
            && game_state.player.inventory.iter_items().any(|item| {
                [
                    ItemId::COPPER_ORE,
                    ItemId::IRON_ORE,
                    ItemId::GOLD_ORE,
                    ItemId::IRIDIUM_ORE,
                    ItemId::QUARTZ,
                    ItemId::FIRE_QUARTZ,
                ]
                .contains(&item.id)
            });

        let can_do_something = can_smelt || can_pickup || can_dropoff;
        Ok(!can_do_something)
    }

    pub fn smelting_plan(
        &self,
        game_state: &GameState,
    ) -> Result<SmeltingPlan, Error> {
        let mines = game_state.get_room("Mine")?;

        let mut available = game_state
            .player
            .inventory
            .iter_items()
            .chain(game_state.iter_stored_items("Mine")?)
            .chain(
                game_state
                    .iter_stored_items("Farm")?
                    .filter(|_| self.move_ore_from_farm),
            )
            .item_counts();

        self.reserved_items.iter().for_each(|(id, count)| {
            if let Some(current) = available.get_mut(&id) {
                *current = current.saturating_sub(*count);
            }
        });

        let mut copper_ore = available.item_count(&ItemId::COPPER_ORE);
        let mut copper_bars = available.item_count(&ItemId::COPPER_BAR);
        let mut iron_ore = available.item_count(&ItemId::IRON_ORE);
        let mut iron_bars = available.item_count(&ItemId::IRON_BAR);
        let mut gold_ore = available.item_count(&ItemId::GOLD_ORE);
        let mut iridium_ore = available.item_count(&ItemId::IRIDIUM_ORE);
        let mut stone = available.item_count(&ItemId::STONE);
        let mut coal = available.item_count(&ItemId::COAL);
        let mut quartz = available.item_count(&ItemId::QUARTZ);
        let mut fire_quartz = available.item_count(&ItemId::FIRE_QUARTZ);
        let mut furnace_items = available.item_count(&ItemId::FURNACE);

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

            let num_at_mines = available.item_count(&ItemId::REFINED_QUARTZ);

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

            let place_furnaces =
                limiting_factor([furnace_items, num_furnace_spaces]);
            if place_furnaces > 0
                && num_available_furnaces == 0
                && coal >= 1
                && (copper_ore >= 5
                    || iron_ore >= 5
                    || gold_ore >= 5
                    || iridium_ore >= 5)
            {
                plan.new_furnaces += 1;
                furnace_items -= 1;
                num_available_furnaces += 1;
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
            let new_furnaces = if self.allow_crafting_furnaces {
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
            } else {
                0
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

    fn pick_up_from_farm(
        &self,
        game_state: &GameState,
    ) -> Result<Option<InventoryGoal>, Error> {
        if !self.move_ore_from_farm {
            return Ok(None);
        }

        const ORE_PER_COAL: [(ItemId, usize); 6] = [
            (ItemId::COPPER_ORE, 5),
            (ItemId::IRON_ORE, 5),
            (ItemId::GOLD_ORE, 5),
            (ItemId::IRIDIUM_ORE, 5),
            (ItemId::QUARTZ, 1),
            (ItemId::FIRE_QUARTZ, 1),
        ];

        let carried = game_state.player.inventory.iter_items().item_counts();
        let mines = game_state.iter_stored_items("Mine")?.item_counts();
        let farm = game_state.iter_stored_items("Farm")?.item_counts();

        let ore_and_coal = ORE_PER_COAL.map(|(id, count)| {
            let a = mines.item_count(&id);
            let b = carried.item_count(&id);
            let c = farm.item_count(&id);

            let num_smelting = (a + b + c) / count;
            let to_carry = (num_smelting > (a + b) / count)
                .then(|| id.with_count(num_smelting * count - a));
            let coal = num_smelting;
            (to_carry, coal)
        });

        let total_coal =
            ore_and_coal.iter().map(|(_, coal)| coal).sum::<usize>();

        let coal_to_carry = total_coal.saturating_sub(
            carried.item_count(&ItemId::COAL) + mines.item_count(&ItemId::COAL),
        );

        let goal = InventoryGoal::current()
            .with(ore_and_coal.into_iter().filter_map(|(opt_ore, _)| opt_ore))
            .with(ItemId::COAL.with_count(coal_to_carry));

        if goal.is_completed(game_state)? {
            return Ok(None);
        }

        Ok(Some(goal))
    }

    fn after_smelting(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStackItem>, Error> {
        if self.leave_ore_at_mines && game_state.player.room_name == "Mine" {
            // We've finished this round of smelting, and should
            // leave the ore behind for next time.
            let dropoff = InventoryGoal::current().room("Mine").with_exactly([
                ItemId::COPPER_ORE.with_count(0),
                ItemId::IRON_ORE.with_count(0),
                ItemId::GOLD_ORE.with_count(0),
                ItemId::IRIDIUM_ORE.with_count(0),
                ItemId::QUARTZ.with_count(0),
                ItemId::FIRE_QUARTZ.with_count(0),
                ItemId::COAL.with_count(0),
            ]);
            if !dropoff.is_completed(&game_state)? {
                return Ok(Some(dropoff.into()));
            }
        }

        Ok(None)
    }
}

impl BotGoal for SmeltOre {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Smelt ore".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let loc = game_state.get_room("Mine")?;
        let plan = self.smelting_plan(game_state)?;

        let opt_next_smelt: Option<ItemId> = [
            (plan.fire_quartz, ItemId::FIRE_QUARTZ),
            (plan.quartz, ItemId::QUARTZ),
            (plan.copper_bars, ItemId::COPPER_ORE),
            (plan.iron_bars, ItemId::IRON_ORE),
            (plan.gold_bars, ItemId::GOLD_ORE),
            (plan.iridium_bars, ItemId::IRIDIUM_ORE),
        ]
        .into_iter()
        .find_map(|(count, ore)| (count > 0).then(|| ore));

        if opt_next_smelt.is_none()
            && (game_state.player.room_name != "Mine"
                || !loc.objects.iter().any(|obj| {
                    obj.kind
                        .as_furnace()
                        .map(|furnace| furnace.ready_to_harvest)
                        .unwrap_or(false)
                }))
        {
            if let Some(after_smelt) = self.after_smelting(game_state)? {
                return Ok(after_smelt.into());
            }

            return Ok(BotGoalResult::Completed);
        };

        if let Some(pickup) = self.pick_up_from_farm(game_state)? {
            return Ok(pickup.into());
        }

        let prepare = InventoryGoal::current()
            .room("Mine")
            .craft_missing(true)
            .with_exactly(ItemId::FURNACE.with_count(plan.new_furnaces))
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

        if !prepare.is_completed(game_state)? {
            return Ok(prepare.into());
        }

        for obj in &loc.objects {
            let Some(furnace) = obj.kind.as_furnace() else {
                continue;
            };
            if furnace.ready_to_harvest {
                return Ok(ActivateTile::new(loc.name.clone(), obj.tile).into());
            } else if furnace.held_item.is_none()
                && let Some(next_smelt) = opt_next_smelt
            {
                return Ok(UseItemOnTile::new(
                    next_smelt,
                    loc.name.clone(),
                    obj.tile,
                )
                .into());
            }
        }

        if plan.new_furnaces == 0 {
            return Ok(BotGoalResult::Completed);
        }
        if !game_state.player.inventory.contains(&ItemId::FURNACE) {
            return Ok(BotGoalResult::Completed);
        }

        let mine_elevator = game_state.get_mine_elevator()?;
        let existing_furnaces: HashSet<_> = loc
            .objects
            .iter()
            .filter(|obj| obj.kind.as_furnace().is_some())
            .map(|obj| obj.tile)
            .collect();
        let opt_new_furnace = OFFSETS_ELEVATOR_TO_FURNACE
            .into_iter()
            .map(|offset| mine_elevator + offset)
            .find(|tile| !existing_furnaces.contains(tile));
        if let Some(new_furnace) = opt_new_furnace {
            return Ok(UseItemOnTile::new(
                ItemId::FURNACE,
                loc.name.clone(),
                new_furnace,
            )
            .into());
        }

        Ok(BotGoalResult::Completed)
    }
}
