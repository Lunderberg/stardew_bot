use game_state::GameState;

use crate::{
    Error, GameAction, GoToActionTile, MenuCloser,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct UpgradeBackpackGoal {
    second_upgrade: bool,
}

impl UpgradeBackpackGoal {
    pub fn new() -> Self {
        Self {
            second_upgrade: false,
        }
    }

    pub fn second_upgrade(self) -> Self {
        Self {
            second_upgrade: true,
            ..self
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> bool {
        let player = &game_state.player;
        let inventory_size = player.inventory.items.len();
        let current_money = player.current_money;

        let goal_size = if self.second_upgrade { 36 } else { 24 };
        let purchase_price = if self.second_upgrade { 10000 } else { 2000 };

        inventory_size >= goal_size || current_money < purchase_price
    }
}

impl BotGoal for UpgradeBackpackGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Upgrade backpack".into()
    }

    fn apply(
        &mut self,
        game_state: &game_state::GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if self.is_completed(game_state) {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        }

        let Some(menu) = game_state.dialogue_menu() else {
            let goal = GoToActionTile::new("BuyBackpack");
            return Ok(goal.into());
        };

        let Some(pixel) = menu.response_pixel("Purchase") else {
            return Ok(MenuCloser::new().into());
        };

        actions.do_action(GameAction::MouseOverPixel(pixel));
        actions.do_action(GameAction::LeftClick);
        Ok(BotGoalResult::InProgress)
    }
}
