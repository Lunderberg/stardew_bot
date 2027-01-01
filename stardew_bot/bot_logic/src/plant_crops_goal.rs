use std::collections::{HashMap, HashSet};

use geometry::Vector;
use itertools::{Either, Itertools as _};

use crate::{
    ClearTreeGoal, Error, MaintainStaminaGoal, ObjectKindExt as _,
    UseItemOnTile,
};
use game_state::{
    CropPhase, GameState, HoeDirt, Item, ItemCategory, ItemId, ObjectKind,
    Quality, ResourceClumpKind, SeededRng, StaticState, TileMap, TimeDelta,
    Timestamp,
};

use super::{
    ActivateTile, BuyFromMerchantGoal, ClayPredictor, FarmPlan,
    FillWateringCan, GameStateExt as _, InventoryGoal, LocationExt as _,
    OrganizeInventoryGoal,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStack},
};

#[derive(Clone)]
pub struct PlantCropsGoal {
    /// The seeds that should be planted
    seeds: Vec<Item>,

    /// The plan on where to place seeds, sprinklers, and scarecrows.
    plan: Option<CropPlantingPlan>,

    /// The time at which this goal should stop early, if not already
    /// completed.
    stop_time: Timestamp,

    /// If `Some(dist)`, the maximum distance in tiles that the bot
    /// may travel to dig up clay while preparing the field.  If
    /// `None` (default), do not prioritize digging up clay.
    opportunistic_clay_farming: Option<u64>,

    /// If true, and if there are insufficient seeds in the player's
    /// inventory and storage chests, buy extra seeds from Pierre.  If
    /// false, plant the seeds that are available and do not buy extra
    /// seeds.
    buy_missing_seeds: bool,

    /// If `stop_after_buying_seeds` is true, buy any seeds from
    /// Pierre but do not plant them.  This is mainly used to buy
    /// seeds when near Pierre, to be planted later.
    stop_after_buying_seeds: bool,

    /// A read may occur after the player's inventory has been updated
    /// but before the game location has been updated.  This will
    /// appear as if the player has insufficient seeds/materials, and
    /// may cause the bot to head to Pierre or the storage chests to
    /// buy/craft additional materials.  To avoid this, this field
    /// tracks the game tick on which the decision to buy/craft was
    /// made.  The decision is only applied if made again on the
    /// following frame.
    tick_decided_to_gather_items: Option<i32>,

    /// If true (default), missing items (e.g. sprinklers/scarecrows)
    /// will be crafted as needed.  If false, these items will not be
    /// crafted.
    craft_missing: bool,
}

pub struct CropQualityPredictor {
    /// The unique id of the game.
    game_id: u64,

    /// The number of days played so far.
    days_played: u32,

    /// The number of days required before the crop can be harvested.
    /// If using `CropQualityPredictor` to determine where to plant
    /// crops, this should be the growing time of the crop.  If using
    /// `CropQualityPredictor` to determine the order in which to
    /// harvest already-grown crops, this should be zero.
    days_to_grow: u32,

    /// The farming level at time of harvest.
    farming_level: u8,

    /// The type of fertilizer used for the crop.
    fertilizer: Option<ItemId>,
}

#[derive(Clone)]
struct CropPlantingPlan {
    /// After planting, what should be located at each tile.
    final_state: HashMap<Vector<isize>, ItemId>,

    /// The subset of `final_state` that contain seeds.
    seed_tiles: HashSet<Vector<isize>>,

    /// Spaces surrounding the farm that should be cleared.
    empty_spaces: HashSet<Vector<isize>>,
}

impl PlantCropsGoal {
    pub fn new<Iter, T>(seeds: Iter) -> Self
    where
        Iter: IntoIterator<Item = T>,
        T: Into<Item>,
    {
        let seeds = seeds.into_iter().map(Into::into).collect();
        Self {
            seeds,
            plan: None,
            stop_time: Timestamp::new(2600),
            opportunistic_clay_farming: None,
            buy_missing_seeds: true,
            stop_after_buying_seeds: false,
            tick_decided_to_gather_items: None,
            craft_missing: true,
        }
    }

    pub fn opportunistic_clay_farming(self, dist: u64) -> Self {
        Self {
            opportunistic_clay_farming: Some(dist),
            ..self
        }
    }

    pub fn buy_missing_seeds(self, buy_missing_seeds: bool) -> Self {
        Self {
            buy_missing_seeds,
            ..self
        }
    }

    pub fn only_buy_missing_seeds(self) -> Self {
        Self {
            buy_missing_seeds: true,
            stop_after_buying_seeds: true,
            ..self
        }
    }

    pub fn craft_missing(self, craft_missing: bool) -> Self {
        Self {
            craft_missing,
            ..self
        }
    }

    pub fn stop_time(self, stop_time: impl Into<Timestamp>) -> Self {
        Self {
            stop_time: stop_time.into(),
            ..self
        }
    }

    /// Returns the next step required to prepare the tile.
    ///
    /// - None: The tile needs no additional processing
    /// - Some(None): The tile should be activated
    /// - Some(Some(item)): An item should be used on the tile
    fn next_step_of_tile(
        statics: &StaticState,
        opt_current: Option<&ObjectKind>,
        goal: &ItemId,

        // Exclude showing the watering step.  When using this
        // function to determine if additional items must be
        // bought/crafted, a tile with unwatered seeds should not
        // cause the bot to think the tile requires seeds.
        assume_watered: bool,
    ) -> Option<Option<ItemId>> {
        let is_seed = statics
            .object_data
            .get(goal)
            .map(|data| matches!(data.category, ItemCategory::Seed))
            .unwrap_or(false);

        if let Some(current) = opt_current {
            match current {
                ObjectKind::Sprinkler(sprinkler) if goal == &sprinkler.id() => {
                    None
                }
                ObjectKind::Scarecrow if goal == &ItemId::SCARECROW => None,

                ObjectKind::HoeDirt(HoeDirt {
                    is_watered: false, ..
                }) if is_seed && !assume_watered => {
                    Some(Some(ItemId::WATERING_CAN))
                }

                ObjectKind::HoeDirt(HoeDirt { crop: None, .. }) => {
                    Some(Some(goal.clone()))
                }

                ObjectKind::HoeDirt(HoeDirt {
                    crop: Some(crop),
                    is_watered,
                }) if &crop.seed == goal && (*is_watered || assume_watered) => {
                    None
                }

                ObjectKind::Other { .. } if current.is_forage() => Some(None),

                ObjectKind::Stone(_)
                | ObjectKind::Mineral(_)
                | ObjectKind::Wood
                | ObjectKind::Fiber
                | ObjectKind::Grass
                | ObjectKind::PotOfGold
                | ObjectKind::Tree(_)
                | ObjectKind::FruitTree(_)
                | ObjectKind::ArtifactSpot
                | ObjectKind::SeedSpot
                | ObjectKind::Torch
                | ObjectKind::HoeDirt(_)
                | ObjectKind::Sprinkler(_)
                | ObjectKind::Scarecrow => Some(current.get_tool()),

                ObjectKind::Chest(_)
                | ObjectKind::MineLadderUp
                | ObjectKind::MineLadderDown
                | ObjectKind::MineHoleDown
                | ObjectKind::MineElevator
                | ObjectKind::MineCartCoal
                | ObjectKind::MineBarrel
                | ObjectKind::CraftingMachine(_)
                | ObjectKind::CrabPot(_)
                | ObjectKind::Other { .. }
                | ObjectKind::Unknown => {
                    panic!("Planned farming tile should not contain {current}.")
                }
            }
        } else {
            let item = if is_seed { ItemId::HOE } else { goal.clone() };
            Some(Some(item))
        }
    }

    /// Iterator through the available planting steps that may
    /// currently be applied.
    fn iter_steps<'a>(
        &'a self,
        game_state: &'a GameState,
    ) -> Result<impl Iterator<Item = (Vector<isize>, Option<ItemId>)> + 'a, Error>
    {
        if game_state.globals.in_game_time >= self.stop_time {
            return Ok(Either::Left(std::iter::empty()));
        }

        let farm = game_state.get_room("Farm")?;

        let plan = self.plan.as_ref().expect("Populated by self.fill_plan()");

        let current_state = farm.generate_tile_lookup();
        let to_clear_clumps: HashMap<Vector<isize>, Option<ItemId>> = farm
            .resource_clumps
            .iter()
            .flat_map(|clump| {
                let tool = match clump.kind {
                    ResourceClumpKind::Stump => ItemId::COPPER_AXE,
                    ResourceClumpKind::LargeLog => ItemId::STEEL_AXE,
                    ResourceClumpKind::Boulder => ItemId::STEEL_PICKAXE,
                    ResourceClumpKind::Meteorite => ItemId::GOLD_PICKAXE,
                    ResourceClumpKind::MineBoulder => ItemId::PICKAXE,
                    ResourceClumpKind::GiantCrop(_) => ItemId::AXE,
                };
                clump
                    .shape
                    .iter_points()
                    .map(move |tile| (tile, Some(tool.clone())))
            })
            .collect();
        let inventory =
            InventoryGoal::current().total_stored_and_carried(game_state)?;

        let iter_steps = plan
            .final_state
            .iter()
            .filter_map(move |(tile, goal)| {
                let opt_next_step =
                    to_clear_clumps.get(tile).cloned().or_else(|| {
                        let opt_current = current_state.get(tile).copied();
                        Self::next_step_of_tile(
                            &game_state.statics,
                            opt_current,
                            goal,
                            false,
                        )
                    });
                let next_step = opt_next_step?;
                Some((*tile, next_step))
            })
            .filter(move |(_, opt_item)| {
                opt_item
                    .as_ref()
                    .map(|item| inventory.get(item).is_some())
                    .unwrap_or(true)
            });

        let iter_clear = farm
            .objects
            .iter()
            .filter(|obj| plan.empty_spaces.contains(&obj.tile))
            .filter(|obj| match &obj.kind {
                ObjectKind::HoeDirt(_) => false,
                ObjectKind::Tree(_) => false,
                _ => true,
            })
            .map(|obj| (obj.tile, obj.kind.get_tool()));

        let opt_axe = game_state.current_axe()?;
        let iter =
            iter_steps
                .chain(iter_clear)
                .filter_map(move |(tile, opt_item)| {
                    let is_axe = opt_item
                        .as_ref()
                        .map(|id| id == &ItemId::AXE)
                        .unwrap_or(false);
                    if is_axe {
                        let axe = opt_axe?.clone();
                        Some((tile, Some(axe)))
                    } else {
                        Some((tile, opt_item))
                    }
                });

        Ok(Either::Right(iter))
    }

    pub fn num_seeds(&self) -> usize {
        self.seeds.iter().map(|seed| seed.count).sum::<usize>()
    }

    /// Check if the planting has been completed.
    pub fn is_completed(
        &mut self,
        game_state: &GameState,
    ) -> Result<bool, Error> {
        self.fill_plan(game_state)?;
        Ok(self.iter_steps(game_state)?.next().is_none())
    }

    /// Populate the planned state of farming tiles, after all
    /// planting has been completed.
    pub fn fill_plan(&mut self, game_state: &GameState) -> Result<(), Error> {
        if self.plan.is_some() {
            return Ok(());
        }
        let plan = FarmPlan::plan(game_state)?;

        let num_seeds = self.num_seeds();

        let iter_regions = || {
            plan.arable_regions
                .iter()
                .scan(0usize, |cumsum, region| {
                    let prev_tiles = *cumsum;
                    *cumsum += region.plantable.len();
                    Some((prev_tiles, region))
                })
                .filter(|(prev_tiles, _)| *prev_tiles < num_seeds)
                .map(|(_, region)| region)
        };

        let farm = game_state.get_room("Farm")?;
        let distance_to_water = farm
            .pathfinding(&game_state.statics)
            .ignoring_obstacles()
            .distances_reverse(
                farm.iter_water_tiles().collect::<Vec<_>>().as_slice(),
            );

        let mut seed_assignment: Vec<(Vector<isize>, Option<ItemId>)> = {
            let previous: HashMap<_, _> = farm
                .objects
                .iter()
                .filter_map(|obj| -> Option<Result<_, Error>> {
                    let crop = obj.kind.as_hoe_dirt()?.crop.as_ref()?;
                    let has_crop_after_harvest = match &crop.phase {
                        CropPhase::Seed
                        | CropPhase::Growing
                        | CropPhase::Regrowing => {
                            // Today's harvest will not impact these
                            // tiles, and so we shouldn't plan to
                            // plant a new seed at this tile.
                            true
                        }

                        CropPhase::Harvestable => {
                            // Today's harvest will get a crop from
                            // this tile.  Whether the tile can then
                            // be re-planted depends on whether it is
                            // a re-growing crop.
                            let crop_data =
                                match game_state.statics.get_crop(&crop.seed) {
                                    Ok(ok) => ok,
                                    Err(err) => {
                                        return Some(Err(err.into()));
                                    }
                                };
                            crop_data.regrow_days.is_some()
                        }
                    };
                    has_crop_after_harvest.then(|| Ok((obj.tile, &crop.seed)))
                })
                .collect::<Result<_, _>>()?;

            iter_regions()
                .flat_map(|region| region.plantable.iter().cloned())
                .map(|tile| {
                    let opt_seed = previous.get(&tile).cloned().cloned();
                    (tile, opt_seed)
                })
                .collect()
        };

        for seed in &self.seeds {
            let num_currently_planted = seed_assignment
                .iter()
                .filter(|(_, opt_prev_seed)| {
                    opt_prev_seed
                        .as_ref()
                        .map(|prev_seed| &seed.id == prev_seed)
                        .unwrap_or(false)
                })
                .count();

            let days_to_grow =
                game_state.statics.get_crop(&seed.id)?.days_to_grow;
            let upcoming_xp = self
                .seeds
                .iter()
                .map(|seed| (&seed.id, seed.count))
                .chain(farm.iter_planted_seeds().map(|crop| (&crop.seed, 1)))
                .map(|(id, count)| {
                    game_state.statics.get_crop(id).map(|crop| {
                        if crop.days_to_grow <= days_to_grow {
                            let xp = crop.xp_per_harvest as usize;
                            xp * count
                        } else {
                            0
                        }
                    })
                })
                .sum::<Result<usize, _>>()?;
            let upcoming_farming_level =
                game_state.player.skills.upcoming_farming_level(upcoming_xp);

            let predictor = CropQualityPredictor::new(game_state, days_to_grow)
                .with_farming_level(upcoming_farming_level);
            seed_assignment
                .iter()
                .enumerate()
                .filter(|(_, (_, opt_seed))| opt_seed.is_none())
                .map(|(i, (tile, _))| (i, *tile))
                .sorted_by_key(|(_, tile)| {
                    let quality = if seed.count < 100 {
                        predictor.predict(*tile)
                    } else {
                        Quality::Normal
                    };
                    let dist = distance_to_water
                        .get_opt(*tile)
                        .cloned()
                        .unwrap_or(u64::MAX);
                    (std::cmp::Reverse(quality), dist)
                })
                .take(seed.count.saturating_sub(num_currently_planted))
                .for_each(|(i, _)| {
                    seed_assignment[i].1 = Some(seed.id.clone());
                });
        }

        let seed_locations = TileMap::collect_true(
            farm.shape,
            seed_assignment
                .iter()
                .filter_map(|(tile, opt_seed)| {
                    opt_seed.is_some().then_some(tile)
                })
                .cloned(),
        );

        let is_first_day = game_state.globals.days_played() == 1;
        let iter_craftables =
            iter_regions().filter(|_| !is_first_day).flat_map(|region| {
                let iter_sprinklers = region
                    .sprinklers
                    .iter()
                    .filter(|tile| {
                        tile.iter_cardinal()
                            .any(|adj| seed_locations.is_set(adj))
                    })
                    .map(|&tile| (tile, ItemId::SPRINKLER));

                let iter_scarecrows = region
                    .scarecrows
                    .iter()
                    .map(|&tile| (tile, ItemId::SCARECROW));

                iter_sprinklers.chain(iter_scarecrows)
            });

        let mut seed_tiles = HashSet::<Vector<isize>>::new();

        let iter_seeds = seed_assignment
            .into_iter()
            .filter_map(|(tile, opt_seed)| opt_seed.map(|seed| (tile, seed)))
            .inspect(|(tile, _)| {
                seed_tiles.insert(*tile);
            });

        let final_state: HashMap<_, _> =
            iter_seeds.chain(iter_craftables).collect();

        let avoid_clearing: HashSet<_> = game_state
            .get_room("Farm")?
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::FruitTree(_)))
            .map(|obj| obj.tile)
            .collect();

        let reachable = farm
            .pathfinding(&game_state.statics)
            .wood_clearing_cost(0)
            .stone_clearing_cost(0)
            .breakable_clearing_cost(0)
            .reachable(game_state.get_farm_door()?);

        let empty_spaces = std::iter::empty()
            .chain(
                iter_regions()
                    .flat_map(|region| region.map.iter_true())
                    .filter(|&tile| reachable.is_set(tile)),
            )
            .chain(final_state.keys().flat_map(|tile| tile.iter_nearby()))
            .filter(|adj| !final_state.contains_key(adj))
            .filter(|adj| !avoid_clearing.contains(adj))
            .collect();

        self.plan = Some(CropPlantingPlan {
            final_state,
            seed_tiles,
            empty_spaces,
        });

        Ok(())
    }

    /// In order to craft all the required scarecrows, how much wood
    /// should we collect?
    pub fn required_wood(
        &mut self,
        game_state: &GameState,
    ) -> Result<usize, Error> {
        self.fill_plan(game_state)?;
        let current: usize = game_state
            .iter_accessible_items()?
            .filter(|item| item.id == ItemId::SCARECROW)
            .map(|item| item.count)
            .sum();
        let required: usize = self
            .iter_required_items(game_state)?
            .filter(|(id, _)| **id == ItemId::SCARECROW)
            .map(|(_, count)| count)
            .sum();

        Ok(required.saturating_sub(current) * 50)
    }

    /// Count the number of each item is required to complete the
    /// planned planting of the farm.
    ///
    /// For each `(item,count)` pair, the player's inventory and
    /// storage should have at least `count` of `item` in order to
    /// complete the planned planting.
    fn iter_required_items(
        &self,
        game_state: &GameState,
    ) -> Result<impl Iterator<Item = (&ItemId, usize)> + '_, Error> {
        let farm = game_state.get_room("Farm")?;
        let plan = self.plan.as_ref().expect("Populated by self.fill_plan()");
        let current_state = farm.generate_tile_lookup();

        let iter_items_required = plan
            .final_state
            .iter()
            .filter(|(tile, goal_item)| {
                let opt_current = current_state.get(tile).copied();
                let opt_next_step = Self::next_step_of_tile(
                    &game_state.statics,
                    opt_current,
                    goal_item,
                    true,
                );
                opt_next_step.is_some()
            })
            .map(|(_, id)| id)
            .counts()
            .into_iter();

        Ok(iter_items_required)
    }

    /// Attempt to buy enough seeds to meet the target number to farm.
    fn try_buy_missing_seeds(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        if !self.buy_missing_seeds {
            return Ok(None);
        }

        let open_time = Timestamp::new(900);
        let close_time = Timestamp::new(1700);
        let store_is_open = (game_state.globals.days_played() % 7 != 3)
            && (open_time..close_time)
                .contains(&game_state.globals.in_game_time);
        if !store_is_open {
            return Ok(None);
        }

        let iter_purchase = self
            .iter_required_items(game_state)?
            .map(|(id, count)| {
                let item: Item = id.clone().into();
                let item = item.with_count(count);

                game_state.statics.enriched_item(item)
            })
            .filter(|item| matches!(item.category, Some(ItemCategory::Seed)))
            .map(|item| {
                BuyFromMerchantGoal::new("Buy General", item)
                    .include_stored_items("Farm")
                    .include_stored_items("FarmHouse")
            });

        let mut buy_items = LogicStack::new();
        for goal in iter_purchase {
            if !goal.is_completed(game_state)? {
                buy_items = buy_items.then(goal);
            }
        }

        if buy_items.len() > 0 {
            Ok(Some(buy_items))
        } else {
            Ok(None)
        }
    }
}

impl BotGoal for PlantCropsGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Plant crops".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if game_state.globals.in_game_time > self.stop_time {
            return Ok(BotGoalResult::Completed);
        }

        self.fill_plan(game_state)?;

        if self.stop_after_buying_seeds {
            // Early handling in case we want to buy the seeds while
            // we're out, but plant them later.
            if let Some(buy_seeds) = self.try_buy_missing_seeds(game_state)? {
                return Ok(buy_seeds.into());
            } else {
                return Ok(BotGoalResult::Completed);
            }
        }

        let opt_gather = self.try_buy_missing_seeds(game_state)?;

        if let Some(gather_items) = opt_gather {
            // In some cases, the update to the player's inventory can
            // occur before the update to the game location.  In that
            // case, the total number of seeds may appear to be less
            // than the required number of seeds.  To avoid running
            // off to the general store, wait until the choice to buy
            // seeds has been made for a few game ticks in a row.
            let tick = game_state.globals.game_tick;
            if let Some(prev_tick) = self.tick_decided_to_gather_items {
                if tick < prev_tick + 2 {
                    return Ok(BotGoalResult::InProgress);
                }
            } else {
                self.tick_decided_to_gather_items = Some(tick);
                return Ok(BotGoalResult::InProgress);
            }

            return Ok(gather_items.into());
        } else {
            self.tick_decided_to_gather_items = None;
        }

        let initial_tile = if game_state.player.room_name == "Farm" {
            game_state.player.tile()
        } else {
            game_state.closest_entrance("Farm")?
        };
        let farm = game_state.get_room("Farm")?;
        let plan = self.plan.as_ref().expect("Populated by self.fill_plan()");
        let current_hoe_dirt: HashSet<_> = farm
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::HoeDirt(_)))
            .map(|obj| obj.tile)
            .collect();

        let distances = farm
            .pathfinding(&game_state.statics)
            .include_border(true)
            .distances_forward(initial_tile);

        let clear_distances = farm
            .pathfinding(&game_state.statics)
            .include_border(true)
            .stone_clearing_cost(0)
            .wood_clearing_cost(0)
            .breakable_clearing_cost(0)
            .distances_forward(initial_tile);

        let obstructed_pathfinding = farm
            .pathfinding(&game_state.statics)
            .stone_clearing_cost(1000)
            .wood_clearing_cost(1000)
            .breakable_clearing_cost(1000)
            .forbid_diagonals();

        let obstructed_distances =
            obstructed_pathfinding.distances_forward(initial_tile);

        let iter_tiles_to_hoe = || -> Result<_, Error> {
            let iter = self
                .iter_steps(game_state)?
                .filter(|(_, opt_item)| {
                    opt_item
                        .as_ref()
                        .map(|item| item == &ItemId::HOE)
                        .unwrap_or(false)
                })
                .map(|(tile, _)| tile)
                .sorted_by_key(|tile| (tile.right, tile.down));
            Ok(iter)
        };

        let clay_tiles: HashSet<Vector<isize>> = 'clay_tiles: {
            let Some(max_clay_dist) = self.opportunistic_clay_farming else {
                // Not doing opporunistic clay farming.
                break 'clay_tiles Default::default();
            };

            let is_within_clay_range = |tile: &Vector<isize>| {
                clear_distances
                    .get_opt(*tile)
                    .map(|&dist| dist <= max_clay_dist)
                    .unwrap_or(false)
            };

            // Returns an iterator of tiles that will be hoed in
            // preparation for planting, and are within the allowed
            // distance for opportunistic clay farming.
            let iter_potential_clay_tiles = || {
                plan.seed_tiles
                    .iter()
                    .cloned()
                    .filter(|tile| !current_hoe_dirt.contains(tile))
                    .filter(is_within_clay_range)
            };

            let clay_predictor = ClayPredictor::new(game_state);
            let clay_tiles: HashSet<Vector<isize>> =
                iter_potential_clay_tiles()
                    .filter(|tile| clay_predictor.will_produce_clay(*tile))
                    .collect();

            if !clay_tiles.is_empty() {
                // There's at least one tile that would produce clay.
                break 'clay_tiles clay_tiles;
            }

            // We are deliberately restricting the tiles that may be
            // inspected for clay, to avoid spending time running
            // around the farm area.  Therefore, use an empty HashSet
            // for `clay_tiles`, allowing any nearby tile to be hoed.
            if iter_tiles_to_hoe()?.any(|tile| !is_within_clay_range(&tile)) {
                break 'clay_tiles Default::default();
            }

            // There are no tiles that will produce clay in the next
            // use of the hoe.  The hoe should be used on whichever
            // tile would take the longest before producing clay.
            // This maximizes the clay production for the last few
            // tiles, since it preserves tiles that are soon to
            // produce clay, even if they are adjacent to the player.
            let num_remaining = iter_tiles_to_hoe()?.count();
            let uses_until_clay = |tile: Vector<isize>| {
                clay_predictor
                    .iter_will_produce_clay(tile)
                    .take(num_remaining + 1)
                    .take_while(|will_be_clay| !will_be_clay)
                    .count()
            };
            let longest_until_clay =
                iter_potential_clay_tiles().map(&uses_until_clay).max();
            iter_potential_clay_tiles()
                .filter(|tile| {
                    Some(uses_until_clay(*tile)) == longest_until_clay
                })
                .collect()
        };

        let opt_next_step: Option<(Vector<isize>, Option<ItemId>)> = self
            .iter_steps(game_state)?
            .filter(|(tile, opt_item)| {
                opt_item
                    .as_ref()
                    .map(|item| {
                        item != &ItemId::HOE
                            || clay_tiles.is_empty()
                            || clay_tiles.contains(tile)
                    })
                    .unwrap_or(true)
            })
            .min_by_key(|(tile, opt_item)| {
                let need_clay_before_deadline =
                    self.opportunistic_clay_farming.is_some()
                        && self.stop_time
                            < game_state.globals.in_game_time
                                + TimeDelta::from_hours(2);

                let tile = *tile;
                let is_adjacent = distances.get_opt(tile) == Some(&1);
                let dist = distances
                    .get_opt(tile)
                    .map(|&dist| (false, dist))
                    .or_else(|| {
                        obstructed_distances
                            .get_opt(tile)
                            .map(|&dist| (true, dist))
                    })
                    .unwrap_or((true, u64::MAX));

                let uses_hoe = opt_item.as_ref() == Some(&ItemId::HOE);
                let uses_watering_can =
                    opt_item.as_ref() == Some(&ItemId::WATERING_CAN);
                (
                    need_clay_before_deadline
                        && (uses_hoe || uses_watering_can),
                    need_clay_before_deadline && uses_watering_can,
                    std::cmp::Reverse(is_adjacent),
                    dist,
                )
            });

        let Some((tile, opt_item)) = opt_next_step else {
            return Ok(BotGoalResult::Completed);
        };

        let (tile, opt_item): (Vector<isize>, Option<ItemId>) =
            if distances.is_none(tile) {
                let clearable_tiles = farm.collect_clearable_tiles(
                    Some(&ItemId::SCYTHE),
                    game_state.current_pickaxe()?,
                    game_state.current_axe()?,
                )?;
                obstructed_pathfinding
                    .path_between(initial_tile, tile)?
                    .into_iter()
                    .find_map(|tile| {
                        clearable_tiles
                            .get(&tile)
                            .map(|opt_item| (tile, opt_item.clone()))
                    })
                    .expect(
                        "Obstruction must exist whenever \
                         distances.is_none() returns true.",
                    )
            } else {
                (tile, opt_item)
            };

        // For day 1, the seeds from Pierre are in a chest in the
        // farmhouse.  If the plan requires those seeds, we should
        // grab them.
        let get_free_seeds = InventoryGoal::current()
            .with(
                self.iter_required_items(game_state)?
                    .map(|(id, count)| id.clone().with_count(count)),
            )
            .room("FarmHouse");
        if !get_free_seeds.is_completed(game_state)? {
            return Ok(get_free_seeds.into());
        }

        let get_tools = InventoryGoal::current()
            .with(
                self.iter_required_items(game_state)?
                    .map(|(id, count)| id.clone().with_count(count)),
            )
            .with(ItemId::WATERING_CAN)
            .with(ItemId::HOE)
            .with(ItemId::PICKAXE)
            .with(game_state.current_axe()?.cloned())
            .with(ItemId::SCYTHE)
            .craft_missing(self.craft_missing)
            .stamina_recovery_slots(1);
        if !get_tools.is_completed(game_state)? {
            let get_tools = get_tools
                .stamina_recovery_slots(3)
                .keep_if(|item| {
                    matches!(item.category, Some(ItemCategory::Seed))
                })
                .otherwise_empty();
            return Ok(get_tools.into());
        }

        let goal = MaintainStaminaGoal::new();
        if !goal.is_completed(game_state)? {
            return Ok(goal.into());
        }
        if game_state.player.current_stamina < 2.0 {
            return Ok(BotGoalResult::Completed);
        }

        let sort_inventory = OrganizeInventoryGoal::new(|item| {
            use crate::SortedInventoryLocation as SIL;
            if item.id.item_id.starts_with("(T)")
                || item.id.item_id.starts_with("(W)")
                || item.as_chair().is_some()
                || (matches!(item.category, Some(ItemCategory::Seed))
                    && !item.id.is_tree_seed()
                    && !item.id.is_fruit_sapling()
                    && item != &ItemId::MIXED_SEEDS)
                || item == &ItemId::SPRINKLER
                || item == &ItemId::SCARECROW
            {
                SIL::HotBarLeft
            } else if item.gp_per_stamina().is_some() {
                SIL::HotBarRight
            } else if item == &ItemId::CLAY || item == &ItemId::WOOD {
                SIL::HotBar
            } else {
                SIL::Hidden
            }
        });
        if !sort_inventory.is_completed(game_state) {
            return Ok(sort_inventory.into());
        }

        if let Some(item) = opt_item {
            if item == ItemId::WATERING_CAN {
                let goal = FillWateringCan::if_empty();
                if !goal.is_completed(game_state) {
                    return Ok(goal.into());
                }
            }

            if item == ItemId::AXE || item == ItemId::COPPER_AXE {
                let goal = ClearTreeGoal::new(tile);
                if !goal.is_completed(game_state)? {
                    return Ok(goal.into());
                }
            }

            let action = UseItemOnTile::new(item.clone(), "Farm", tile);
            Ok(action.into())
        } else {
            let action = ActivateTile::new("Farm", tile);
            Ok(action.into())
        }
    }
}

impl CropQualityPredictor {
    pub fn new(game_state: &GameState, days_to_grow: u32) -> Self {
        let days_played =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1);
        let game_id = game_state.globals.game_id;
        let farming_level = game_state.player.skills.farming_level();
        Self {
            game_id,
            days_played,
            days_to_grow,
            farming_level,
            fertilizer: None,
        }
    }

    pub fn with_farming_level(self, farming_level: u8) -> Self {
        Self {
            farming_level,
            ..self
        }
    }

    #[allow(dead_code)]
    pub fn with_fertilizer(self, fertilizer: ItemId) -> Self {
        Self {
            fertilizer: Some(fertilizer),
            ..self
        }
    }

    fn fertilizer_boost(&self) -> u8 {
        match self
            .fertilizer
            .as_ref()
            .map(|id| &*id.item_id)
            .unwrap_or("")
        {
            "(O)368" => 1,
            "(O)369" => 2,
            "(O)919" => 3,
            _ => 0,
        }
    }

    fn prob_gold(&self) -> f32 {
        let base_chance = 0.01;
        let from_skill = 0.2 * (self.farming_level as f32 / 10.0);
        let from_fertilizer = 0.2
            * (self.fertilizer_boost() as f32)
            * ((self.farming_level + 2) as f32 / 12.0);
        base_chance + from_skill + from_fertilizer
    }

    pub fn predict(&self, tile: Vector<isize>) -> Quality {
        let mut rng = SeededRng::from_stardew_seed([
            (tile.right * 7) as f64,
            (tile.down * 11) as f64,
            (self.days_played + self.days_to_grow) as f64,
            self.game_id as f64,
        ]);

        let prob_gold = self.prob_gold();

        // Automatic success for deluxe fertilizer, but still rolls
        // RNG.
        let prob_silver = (prob_gold * 2.0).min(0.75);

        // Only checked for deluxe fertilizer, no RNG roll otherwise.
        let prob_iridium = prob_gold / 2.0;

        let fertilizer = self.fertilizer_boost();
        if fertilizer >= 3 && rng.rand_float() < prob_iridium {
            Quality::Iridium
        } else if rng.rand_float() < prob_gold {
            Quality::Gold
        } else if rng.rand_float() < prob_silver || fertilizer >= 3 {
            Quality::Silver
        } else {
            Quality::Normal
        }
    }
}
