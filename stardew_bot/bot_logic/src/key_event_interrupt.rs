use game_state::{GameState, Timestamp};
use geometry::Vector;

use crate::Error;

use super::{
    ActivateTile, GoToRoomGoal, MenuCloser,
    bot_logic::{BotInterrupt, LogicStack},
};

pub struct KeyEventInterrupt;

impl Default for KeyEventInterrupt {
    fn default() -> Self {
        Self::new()
    }
}

impl KeyEventInterrupt {
    pub fn new() -> Self {
        Self
    }

    pub fn unlock_community_center(
        game_state: &GameState,
    ) -> Option<LogicStack> {
        let current_day = game_state
            .globals
            .stats
            .get("daysPlayed")
            .cloned()
            .unwrap_or(0);

        let community_center_unlocked =
            game_state.globals.events_triggered.contains("ccDoorUnlock");
        let can_unlock_community_center = current_day >= 5
            && !game_state.daily.is_raining
            && (Timestamp::new(830)..Timestamp::new(1230))
                .contains(&game_state.globals.in_game_time);
        (!community_center_unlocked && can_unlock_community_center).then(|| {
            LogicStack::new()
                .then(GoToRoomGoal::new("BusStop"))
                .then(GoToRoomGoal::new("Town"))
                .cancel_if(|game_state| {
                    game_state.globals.events_triggered.contains("ccDoorUnlock")
                })
        })
    }
}

impl BotInterrupt for KeyEventInterrupt {
    fn description(&self) -> std::borrow::Cow<'_, str> {
        "Trigger key events".into()
    }

    fn check(
        &mut self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        if game_state.player.using_tool || game_state.any_menu_open() {
            return Ok(None);
        }

        let check_flag = |name: &str| -> bool {
            game_state.globals.events_triggered.contains(name)
        };

        // Opportunistically unlock the community center if we are
        // pathing through the Backwoods at a point when it could be
        // unlocked.  The `unlock_community_center` check can also be
        // used to check elsewhere if this even can be triggered.
        if game_state.player.room_name == "Backwoods" {
            if let Some(goals) = Self::unlock_community_center(game_state) {
                return Ok(goals.into());
            }
        }

        // When the community center has been unlocked (entering the
        // town from the bus stop on a sunny day between 8 AM and 1
        // PM, on day 5 or later), enter the community center and
        // trigger the menu.
        if check_flag("ccDoorUnlock") && !check_flag("seenJunimoNote") {
            // The bundle locations in the community center are
            // hard-coded, and not defined in terms of tile
            // properties.  Therefore, hard-coding the locations here
            // as well.
            let goal = LogicStack::new()
                .then(ActivateTile::new("CommunityCenter", Vector::new(14, 23)))
                .then(MenuCloser::new());
            return Ok(Some(goal));
        }

        if check_flag("wizardJunimoNote")
            && !check_flag("canReadJunimoText")
            && game_state.player.room_name != "WizardHouse"
            && !game_state.daily.is_raining
        {
            return Ok(Some(GoToRoomGoal::new("WizardHouse").into()));
        }

        Ok(None)
    }
}
