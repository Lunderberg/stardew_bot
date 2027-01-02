use crate::{
    EggFestival, Error, GiveGiftGoal, GoToRoomGoal, ManageCrabPots,
    PickUpUpgradedTool, SecondDay, SellForCashGoal, SmeltOre, StepCountForLuck,
    TurnInBundlesGoal, UpgradeBackpackGoal, UpgradeFishingRodGoal,
    UpgradeToolGoal,
};
use game_state::{
    CropPhase, GameState, ItemCategory, ItemId, Quality, Timestamp,
};

use super::{
    BuyFromMerchantGoal, CheckAllMail, ClearFarmGoal, CollectNearbyItems,
    ExpandStorageInterrupt, ExpandTreeFarm, FirstDay, FishingGoal,
    FishingLocation, ForagingGoal, GameStateExt as _, GeodeCrackingGoal,
    HarvestCropsGoal, InventoryGoal, KeyEventInterrupt, LocationExt as _,
    MineDelvingGoal, OpportunisticForaging, PlantCropsGoal, SellToMerchantGoal,
    ShipMostFishGoal, WaterCropsGoal,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStack},
};

pub struct GenericDay;

impl BotGoal for GenericDay {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Generic Day".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let current_day = game_state.globals.get_stat("daysPlayed")?;
        if current_day == 1 {
            let goal = LogicStack::new()
                .then(FirstDay)
                .with_interrupt(
                    OpportunisticForaging::new(5.0).min_empty_slots(4),
                )
                .cancel_if(|game_state| {
                    game_state.globals.get_stat("daysPlayed").unwrap_or(0) != 1
                });
            return Ok(goal.into());
        } else if current_day == 2 {
            let goal = SecondDay.cancel_if(|game_state| {
                game_state.globals.get_stat("daysPlayed").unwrap_or(0) != 2
            });
            return Ok(goal.into());
        }

        let farm = game_state.get_room("Farm")?;

        let has_fishing_rod = game_state
            .iter_accessible_items()?
            .any(|item| item.as_fishing_rod().is_some());

        let current_day = game_state
            .globals
            .stats
            .get("daysPlayed")
            .cloned()
            .unwrap_or(0);

        // Since this goal is intended to run once at the start of
        // each day, it generally should avoid depending on the
        // current time of day, with completed goals checking their
        // completion criteria and finishing immediately.  For some
        // repeatable goals such as smelting, resuming the bot may
        // erroneously re-trigger a goal that had already been
        // completed.  In that case, the time of day may be used to
        // restrict a start-of-day activity.
        let in_game_time = game_state.globals.in_game_time;

        let events_triggered = &game_state.globals.events_triggered;

        let should_buy_iridium_rod = {
            let has_iridium_rod = game_state
                .player
                .inventory
                .iter_items()
                .chain(game_state.iter_stored_items("Farm")?)
                .chain(game_state.iter_stored_items("Mine")?)
                .filter_map(|item| item.as_fishing_rod())
                .any(|rod| rod.can_use_tackle());

            !has_iridium_rod
                && events_triggered.contains("ccBoilerRoom")
                && game_state.daily.tomorrow_weather == "Rain"
                && game_state.globals.days_played() % 7 != 6
        };

        let need_early_battery = game_state.need_early_battery();

        let current_pickaxe = game_state.current_pickaxe()?;

        let at_farm = game_state.player.room_name == "Farm"
            || game_state.player.room_name == "FarmHouse";

        let mut plant_crops = if current_day < 5 {
            PlantCropsGoal::new([ItemId::PARSNIP_SEEDS.with_count(60)])
                .buy_missing_seeds(false)
        } else if current_day < 14 {
            PlantCropsGoal::new([ItemId::KALE_SEEDS.with_count(200)])
        } else {
            PlantCropsGoal::new([ItemId::STRAWBERRY_SEEDS.with_count(400)])
                .buy_missing_seeds(false)
        };

        let main_crop_planted = farm
            .iter_planted_seeds()
            .filter(|crop| !matches!(crop.phase, CropPhase::Seed))
            .filter(|crop| {
                crop.seed == ItemId::PARSNIP_SEEDS
                    || crop.seed == ItemId::KALE_SEEDS
                    || crop.seed == ItemId::STRAWBERRY_SEEDS
            })
            .count()
            >= plant_crops.num_seeds() * 9 / 10;

        // Day13 is when we try to buy as many strawberry seeds as
        // possible, and also unlock the Vault.  So Day12 is when we
        // should wrap up as many money-making schemes as possible.
        let need_cash = current_day == 12;

        let stack = LogicStack::new()
            .then(CheckAllMail)
            .then(TurnInBundlesGoal::new());

        let stack = if current_day == 2 || !has_fishing_rod {
            stack
                .then(HarvestCropsGoal::new())
                .then(WaterCropsGoal::new())
                .then(ExpandTreeFarm::new())
                .then(FishingGoal::new(FishingLocation::OceanByWilly))
        } else if game_state.daily.is_raining
            && (main_crop_planted || current_day < 8)
        {
            // If we get a rainy day on day 6 or 7, we can delay the
            // Kale planting while still harvesting it in time to
            // plant Strawberries.  This is worth while in order to
            // get the additional catfish income.

            // TODO: Conditionally apply HarvestCropsGoal, based on
            // whether delaying the harvest will prevent a harvest at
            // the end of the season.
            let harvest = HarvestCropsGoal::new();
            let stop_fishing_time =
                if harvest.num_harvestable(game_state)? > 150 {
                    2200
                } else {
                    2400
                };

            stack
                .then(
                    FishingGoal::new(FishingLocation::Catfish)
                        .stop_time(stop_fishing_time),
                )
                .then(ShipMostFishGoal::new())
                .then(harvest)
        } else if current_day == 4 {
            stack
                .then(ClearFarmGoal::new().stop_time(620).target_wood(50))
                .then(FishingGoal::new(FishingLocation::Lake).stop_time(1200))
                .then(ShipMostFishGoal::new().sell_to_willy(true))
                .then(PickUpUpgradedTool::new())
                .then(UpgradeBackpackGoal::new().second_upgrade())
                .then(BuyFromMerchantGoal::new(
                    "Saloon",
                    ItemId::SALAD.with_count(30),
                ))
                .then(HarvestCropsGoal::new())
                .then(WaterCropsGoal::new())
                .then(
                    ClearFarmGoal::new()
                        .stop_time(2300)
                        .target_wood(400)
                        .tiles_for_planting(200),
                )
                .then(ExpandTreeFarm::new())
                .then(StepCountForLuck::new())
                .then(
                    ClearFarmGoal::new()
                        .target_wood(400)
                        .tiles_for_planting(200),
                )
                .then(FishingGoal::new(FishingLocation::Ocean))
        } else if current_day == 5
            || (current_day > 5
                && game_state.globals.lowest_mine_level_reached < 40)
        {
            stack
                .then(HarvestCropsGoal::new())
                .then(WaterCropsGoal::new())
                .then(ShipMostFishGoal::new())
                .then(MineDelvingGoal::new())
        } else if current_day >= 6 && game_state.player.tool_ready_for_pickup {
            let mine_delving = MineDelvingGoal::new();
            stack
                .then(HarvestCropsGoal::new())
                .then(plant_crops)
                .then_if(ClearFarmGoal::new().stop_time(1030), need_cash)
                .then(mine_delving.prepare_at_farm(game_state)?)
                .then_if(
                    InventoryGoal::current()
                        .with(ItemId::HOE)
                        .with(ItemId::GEODE.with_count(1000))
                        .with(ItemId::FROZEN_GEODE.with_count(1000))
                        .with(ItemId::MAGMA_GEODE.with_count(1000))
                        .with(ItemId::OMNI_GEODE.with_count(1000)),
                    need_cash,
                )
                .then_if(
                    InventoryGoal::current().with_exactly(
                        ItemId::PARSNIP
                            .with_quality(Quality::Gold)
                            .with_count(need_early_battery as usize),
                    ),
                    need_early_battery,
                )
                .then_if(
                    GiveGiftGoal::new(
                        "Pam",
                        ItemId::PARSNIP.with_quality(Quality::Gold),
                    ),
                    need_early_battery,
                )
                .then(PickUpUpgradedTool::new())
                .then_if(
                    GeodeCrackingGoal::new().sell_minerals(true),
                    need_cash,
                )
                .then(BuyFromMerchantGoal::new(
                    "Saloon",
                    ItemId::SALAD.with_count(20),
                ))
                .then(mine_delving)
        } else if current_day == 13 {
            stack
                .then(ExpandTreeFarm::new())
                .then(MineDelvingGoal::new().stop_time(1300))
                .then(EggFestival::new())
        } else if (14..).contains(&current_day) && !main_crop_planted {
            let low_on_coal = game_state
                .iter_accessible_items()?
                .filter(|item| item.id == ItemId::COAL)
                .map(|item| item.count)
                .sum::<usize>()
                < 10;
            stack
                .then_if(plant_crops.clone().stop_time(900), low_on_coal)
                .then_if(
                    GeodeCrackingGoal::new()
                        .sell_gems(true)
                        .sell_minerals(true),
                    low_on_coal,
                )
                .then_if(
                    BuyFromMerchantGoal::new(
                        "Blacksmith",
                        ItemId::COAL.with_count(50),
                    ),
                    low_on_coal,
                )
                .then(plant_crops)
                .then_if(
                    FishingGoal::new(FishingLocation::River).stop_time(2400),
                    game_state.daily.is_raining,
                )
        } else if (6..12).contains(&current_day) && !main_crop_planted {
            // If we can upgrade the axe on day 6, great.  If not,
            // then skip the upgrade for now, since we want to upgrade
            // the pickaxe on days 8/10/12 in order to have the
            // Iridium Pickaxe prior to the Desert Festival.
            let should_upgrade_axe =
                game_state.current_axe()?.is_some() && current_day == 6;

            let mine_delving = MineDelvingGoal::new();
            stack
                .then(HarvestCropsGoal::new())
                .then(
                    plant_crops
                        .clone()
                        .buy_missing_seeds(false)
                        .craft_missing(false)
                        .stop_time(1400)
                        .opportunistic_clay_farming(6),
                )
                .then_if(
                    InventoryGoal::empty()
                        .with(ItemId::HOE)
                        .with(ItemId::WOOD.with_count(1000))
                        .with_category(ItemCategory::Gem)
                        .with_category(ItemCategory::Mineral)
                        .with(ItemId::GEODE.with_count(1000))
                        .with(ItemId::FROZEN_GEODE.with_count(1000))
                        .with(ItemId::MAGMA_GEODE.with_count(1000))
                        .with(ItemId::OMNI_GEODE.with_count(1000))
                        .with(ItemId::CLAY.with_count(1000))
                        .with_exactly(
                            ItemId::PARSNIP
                                .with_quality(Quality::Gold)
                                .with_count(need_early_battery as usize),
                        )
                        .stamina_recovery_slots(1),
                    game_state.player.room_name == "Farm"
                        || game_state.player.room_name == "FarmHouse",
                )
                .then_if(
                    InventoryGoal::current()
                        .with(ItemId::AXE)
                        .with(ItemId::COPPER_BAR.with_count(5)),
                    should_upgrade_axe,
                )
                .then_if(UpgradeToolGoal::new(ItemId::AXE), should_upgrade_axe)
                .then_if(
                    GiveGiftGoal::new(
                        "Pam",
                        ItemId::PARSNIP.with_quality(Quality::Gold),
                    ),
                    need_early_battery,
                )
                .then(
                    GeodeCrackingGoal::new()
                        .sell_gems(true)
                        .sell_minerals(true)
                        .sell_iridium_ore(true),
                )
                .then(
                    SellToMerchantGoal::new("Carpenter")
                        .sell_all(ItemId::CLAY)
                        .min_to_sell(10),
                )
                .then(BuyFromMerchantGoal::new(
                    "Carpenter",
                    ItemId::WOOD
                        .with_count(plant_crops.required_wood(game_state)?),
                ))
                .then(plant_crops.clone().only_buy_missing_seeds())
                .then(ManageCrabPots::new().for_bundles(true))
                .then(plant_crops.clone())
                .then_if(mine_delving.prepare_at_farm(game_state)?, at_farm)
                .then(
                    BuyFromMerchantGoal::new(
                        "Saloon",
                        ItemId::SALAD.with_count(30),
                    )
                    .include_stored_items("Farm"),
                )
                .then(BuyFromMerchantGoal::new(
                    "Blacksmith",
                    ItemId::COAL.with_count(100),
                ))
                .then(BuyFromMerchantGoal::new(
                    "Blacksmith",
                    ItemId::COPPER_ORE.with_count(500),
                ))
                .then_if(
                    ForagingGoal::new().location("Beach"),
                    game_state
                        .iter_accessible_items()?
                        .all(|item| item.id != ItemId::BAIT_MAKER),
                )
                .then(mine_delving)
        } else if current_day >= 6 && should_buy_iridium_rod {
            stack
                .then(HarvestCropsGoal::new())
                .then(plant_crops)
                .then(WaterCropsGoal::new())
                .then_if(ExpandTreeFarm::new(), current_day % 2 == 0)
                .then_if(
                    InventoryGoal::empty()
                        .with_exactly(ItemId::QUARTZ.with_count(0))
                        .with_exactly(ItemId::FIRE_QUARTZ.with_count(0))
                        .with_category(ItemCategory::Gem)
                        .with_category(ItemCategory::Mineral)
                        .with(ItemId::GEODE.with_count(1000))
                        .with(ItemId::FROZEN_GEODE.with_count(1000))
                        .with(ItemId::MAGMA_GEODE.with_count(1000))
                        .with(ItemId::OMNI_GEODE.with_count(1000)),
                    at_farm,
                )
                .then(
                    MineDelvingGoal::new()
                        .keep_previous_inventory(true)
                        .stop_time(1400),
                )
                .then(
                    InventoryGoal::empty()
                        .room("Mine")
                        .with_exactly(ItemId::QUARTZ.with_count(0))
                        .with_exactly(ItemId::FIRE_QUARTZ.with_count(0))
                        .with_category(ItemCategory::Gem)
                        .with_category(ItemCategory::Mineral)
                        .with(ItemId::GEODE.with_count(1000))
                        .with(ItemId::FROZEN_GEODE.with_count(1000))
                        .with(ItemId::MAGMA_GEODE.with_count(1000))
                        .with(ItemId::OMNI_GEODE.with_count(1000)),
                )
                .then(
                    GeodeCrackingGoal::new()
                        .sell_gems(true)
                        .sell_minerals(true)
                        .target_money(8000),
                )
                .then(UpgradeFishingRodGoal::new().buy_tackle(true))
                .then(MineDelvingGoal::new())
        } else if current_day < 5 {
            stack
                .then(HarvestCropsGoal::new())
                .then(WaterCropsGoal::new())
                .then(ExpandTreeFarm::new())
                .then(FishingGoal::new(FishingLocation::Lake))
        } else if (8..13).contains(&current_day)
            && let Some(pickaxe) = current_pickaxe
        {
            // TODO: For days 10/12, will need to pick up the pickaxe
            // before mining.
            let tool_upgrade = UpgradeToolGoal::new(pickaxe.clone());
            let mine_delving = MineDelvingGoal::new().stop_time(1500);
            let vault_cash = if events_triggered.contains("ccVault") {
                0
            } else {
                42500
            };
            stack
                .then_if(mine_delving.prepare_at_farm(game_state)?, at_farm)
                .then_if(
                    InventoryGoal::current().with(
                        ItemId::GEODES
                            .into_iter()
                            .map(|id| id.with_count(1000)),
                    ),
                    at_farm,
                )
                .then_if(GoToRoomGoal::new("Mine"), at_farm)
                .then(mine_delving)
                .then(
                    GeodeCrackingGoal::new()
                        .target_money(
                            tool_upgrade.gp_cost() + vault_cash + 1000,
                        )
                        .sell_minerals(true),
                )
                .then(tool_upgrade)
                .then(ManageCrabPots::new().for_bundles(true))
                .then(TurnInBundlesGoal::new())
                .then(HarvestCropsGoal::new())
                .then(plant_crops)
                .then(WaterCropsGoal::new())
                .then_if(ExpandTreeFarm::new(), current_day % 2 == 0)
                .then(FishingGoal::new(FishingLocation::Lake))
        } else if current_pickaxe.is_none() {
            stack
                .then_if(
                    SmeltOre::new()
                        .move_ore_from_farm(true)
                        .allow_crafting_furnaces(false)
                        .leave_ore_at_mines(true),
                    in_game_time < Timestamp::new(630)
                        && events_triggered.contains("ccBoilerRoom"),
                )
                .then(HarvestCropsGoal::new())
                .then(plant_crops)
                .then(WaterCropsGoal::new())
                .then(ClearFarmGoal::new().tiles_for_planting(400))
        } else {
            stack
                .then(HarvestCropsGoal::new())
                .then(plant_crops)
                .then(WaterCropsGoal::new())
                .then(ManageCrabPots::new().for_bundles(true))
                .then_if(ExpandTreeFarm::new(), current_day % 2 == 0)
                .then(MineDelvingGoal::new())
        };

        let should_forage = current_day % 7 == 6;

        Ok(stack
            .then_if(
                // Sell items in order to have enough cash for strawberry
                // seeds at the egg festival.
                SellForCashGoal::new(40000),
                need_cash,
            )
            .then_if(
                // If a rainy day has time after catfish, try to get
                // an eel for the bundle.
                FishingGoal::new(FishingLocation::Ocean),
                game_state.daily.is_raining
                    && game_state
                        .iter_missing_items()?
                        .any(|(id, _)| id == &ItemId::EEL),
            )
            .then_if(
                InventoryGoal::empty()
                    .with(ItemId::HOE)
                    .stamina_recovery_slots(2),
                should_forage,
            )
            .then_if(ForagingGoal::new().location("Forest"), should_forage)
            .then_if(ForagingGoal::new(), should_forage)
            .then_if(
                MineDelvingGoal::new(),
                current_pickaxe.is_some() && current_day >= 5,
            )
            .then_if(FishingGoal::new(FishingLocation::Lake), current_day >= 6)
            .then(ClearFarmGoal::new())
            .with_interrupt(KeyEventInterrupt::new())
            .with_interrupt(OpportunisticForaging::new(5.0))
            .with_interrupt(CollectNearbyItems::new())
            .with_interrupt(ExpandStorageInterrupt::new())
            .into())
    }
}
