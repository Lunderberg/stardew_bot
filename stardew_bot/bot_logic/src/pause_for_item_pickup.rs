use game_state::{FloatingItem, GameState};

use crate::{
    Error, GameAction, MenuCloser,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct PauseForItemPickup;

impl PauseForItemPickup {
    pub fn new() -> Self {
        Self
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let item_exists = self.item_exists_within_range(game_state)?;
        let pause_menu_open = game_state.pause_menu().is_some();

        let should_wait = item_exists || pause_menu_open;
        Ok(!should_wait)
    }

    pub fn item_nearly_out_of_range(
        &self,
        game_state: &GameState,
    ) -> Result<bool, Error> {
        let mut iter = self.iter_items_within_range(game_state, true)?;
        Ok(iter.next().is_some())
    }

    fn iter_items_within_range<'a>(
        &self,
        game_state: &'a GameState,
        check_near_edge_of_magnetism: bool,
    ) -> Result<impl Iterator<Item = &'a FloatingItem> + 'a, Error> {
        let player = &game_state.player;
        let inventory = &player.inventory;
        let radius = player.magnetic_radius_tiles();

        let player_pos = player.center_pos();
        let iter =
            game_state.current_room()?.items.iter().filter(move |item| {
                let dist = player_pos.chessboard_dist(item.tile_pos());
                let below_max_range = dist < radius;
                let above_min_range = if check_near_edge_of_magnetism {
                    dist > radius - 0.55
                } else {
                    true
                };
                let can_pick_up = inventory.can_add(&item.id);
                above_min_range && below_max_range && can_pick_up
            });
        Ok(iter)
    }

    fn item_exists_within_range(
        &self,
        game_state: &GameState,
    ) -> Result<bool, Error> {
        let mut iter = self.iter_items_within_range(game_state, false)?;
        Ok(iter.next().is_some())
    }
}

impl BotGoal for PauseForItemPickup {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Pause for item pickup".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let item_exists = self.item_exists_within_range(game_state)?;

        if !item_exists {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        }

        if game_state.pause_menu().is_none() {
            actions.do_action(GameAction::ExitMenu);
        }

        Ok(BotGoalResult::InProgress)
    }
}
