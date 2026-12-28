use game_state::{GameState, Item, ItemId, Timestamp};

use crate::{
    Error, GameAction, GameStateExt as _, GoToActionTile, InventoryGoal,
    MenuCloser, ShopMenuExt as _,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct UpgradeToolGoal {
    tool: ItemId,
}

enum UpgradeLevel {
    Copper,
    Steel,
    Gold,
    Iridium,
}

impl UpgradeToolGoal {
    pub fn new(tool: ItemId) -> Self {
        Self { tool }
    }

    fn upgraded_tool(&self) -> ItemId {
        if self.tool == ItemId::AXE {
            ItemId::COPPER_AXE
        } else if self.tool == ItemId::COPPER_AXE {
            ItemId::STEEL_AXE
        } else if self.tool == ItemId::STEEL_AXE {
            ItemId::GOLD_AXE
        } else if self.tool == ItemId::GOLD_AXE {
            ItemId::IRIDIUM_AXE
        } else if self.tool == ItemId::PICKAXE {
            ItemId::COPPER_PICKAXE
        } else if self.tool == ItemId::COPPER_PICKAXE {
            ItemId::STEEL_PICKAXE
        } else if self.tool == ItemId::STEEL_PICKAXE {
            ItemId::GOLD_PICKAXE
        } else if self.tool == ItemId::GOLD_PICKAXE {
            ItemId::IRIDIUM_PICKAXE
        } else if self.tool == ItemId::HOE {
            ItemId::COPPER_HOE
        } else if self.tool == ItemId::COPPER_HOE {
            ItemId::STEEL_HOE
        } else if self.tool == ItemId::STEEL_HOE {
            ItemId::GOLD_HOE
        } else if self.tool == ItemId::GOLD_HOE {
            ItemId::IRIDIUM_HOE
        } else if self.tool == ItemId::WATERING_CAN {
            ItemId::COPPER_WATERING_CAN
        } else if self.tool == ItemId::COPPER_WATERING_CAN {
            ItemId::STEEL_WATERING_CAN
        } else if self.tool == ItemId::STEEL_WATERING_CAN {
            ItemId::GOLD_WATERING_CAN
        } else if self.tool == ItemId::GOLD_WATERING_CAN {
            ItemId::IRIDIUM_WATERING_CAN
        } else {
            panic!("Unknown tool id: '{}'", self.tool)
        }
    }

    fn upgrade_level(&self) -> UpgradeLevel {
        if self.tool == ItemId::AXE {
            UpgradeLevel::Copper
        } else if self.tool == ItemId::COPPER_AXE {
            UpgradeLevel::Steel
        } else if self.tool == ItemId::STEEL_AXE {
            UpgradeLevel::Gold
        } else if self.tool == ItemId::GOLD_AXE {
            UpgradeLevel::Iridium
        } else if self.tool == ItemId::PICKAXE {
            UpgradeLevel::Copper
        } else if self.tool == ItemId::COPPER_PICKAXE {
            UpgradeLevel::Steel
        } else if self.tool == ItemId::STEEL_PICKAXE {
            UpgradeLevel::Gold
        } else if self.tool == ItemId::GOLD_PICKAXE {
            UpgradeLevel::Iridium
        } else if self.tool == ItemId::HOE {
            UpgradeLevel::Copper
        } else if self.tool == ItemId::COPPER_HOE {
            UpgradeLevel::Steel
        } else if self.tool == ItemId::STEEL_HOE {
            UpgradeLevel::Gold
        } else if self.tool == ItemId::GOLD_HOE {
            UpgradeLevel::Iridium
        } else if self.tool == ItemId::WATERING_CAN {
            UpgradeLevel::Copper
        } else if self.tool == ItemId::COPPER_WATERING_CAN {
            UpgradeLevel::Steel
        } else if self.tool == ItemId::STEEL_WATERING_CAN {
            UpgradeLevel::Gold
        } else if self.tool == ItemId::GOLD_WATERING_CAN {
            UpgradeLevel::Iridium
        } else {
            panic!("Unknown tool id: '{}'", self.tool)
        }
    }

    fn material_cost(&self) -> Item {
        match self.upgrade_level() {
            UpgradeLevel::Copper => ItemId::COPPER_BAR,
            UpgradeLevel::Steel => ItemId::IRON_BAR,
            UpgradeLevel::Gold => ItemId::GOLD_BAR,
            UpgradeLevel::Iridium => ItemId::IRIDIUM_BAR,
        }
        .with_count(5)
    }

    pub fn gp_cost(&self) -> i32 {
        match self.upgrade_level() {
            UpgradeLevel::Copper => 2000,
            UpgradeLevel::Steel => 5000,
            UpgradeLevel::Gold => 10000,
            UpgradeLevel::Iridium => 25000,
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let exists_somewhere = game_state
            .iter_accessible_items()?
            .any(|item| item.id == self.tool);

        let material_cost = self.material_cost();
        let material_available = game_state
            .iter_accessible_items()?
            .filter(|item| item.id == material_cost.id)
            .map(|item| item.count)
            .sum::<usize>();
        let have_materials = material_available >= material_cost.count;

        let have_gp = game_state.player.current_money >= self.gp_cost();

        let time_open = Timestamp::new(900);
        let time_close = Timestamp::new(1550);
        let blacksmith_open =
            (time_open..time_close).contains(&game_state.globals.in_game_time);

        let can_upgrade =
            have_gp && have_materials && exists_somewhere && blacksmith_open;

        Ok(!can_upgrade)
    }
}

impl BotGoal for UpgradeToolGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Upgrade {}", self.tool).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if self.is_completed(game_state)? {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        }

        let prepare = InventoryGoal::current()
            .with(self.tool.clone())
            .with(self.material_cost());
        if !prepare.is_completed(game_state)? {
            return Ok(prepare.into());
        }

        if let Some(menu) = game_state.shop_menu() {
            menu.do_menu_navigation(actions, &self.upgraded_tool())?;
            Ok(BotGoalResult::InProgress)
        } else if let Some(menu) = game_state.dialogue_menu() {
            let Some(pixel) = menu.response_pixel("Upgrade") else {
                // Wrong menu, so close it and try again
                let cleanup = MenuCloser::new();
                if cleanup.is_completed(game_state) {
                    return Ok(BotGoalResult::InProgress);
                } else {
                    return Ok(cleanup.into());
                }
            };

            actions.do_action(GameAction::MouseOverPixel(pixel));
            actions.do_action(GameAction::LeftClick);
            Ok(BotGoalResult::InProgress)
        } else {
            Ok(GoToActionTile::new("Blacksmith").into())
        }
    }
}

pub struct PickUpUpgradedTool;

impl PickUpUpgradedTool {
    pub fn new() -> Self {
        Self
    }

    pub fn is_completed(&self, game_state: &GameState) -> bool {
        !game_state.player.tool_ready_for_pickup
    }
}

impl BotGoal for PickUpUpgradedTool {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Pick up upgraded tool".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let cleanup = MenuCloser::new();
        if !cleanup.is_completed(game_state) {
            return Ok(cleanup.into());
        }

        if self.is_completed(game_state) {
            return Ok(BotGoalResult::Completed);
        }

        let pickup = GoToActionTile::new("Blacksmith")
            .cancel_if(|game_state| !game_state.player.tool_ready_for_pickup);
        Ok(pickup.into())
    }
}
