use ratatui::{
    layout::Constraint,
    widgets::{Row, StatefulWidget, Table, TableState},
};
use tui_utils::WidgetWindow;

use crate::{Error, GameState};
use bot_logic::LocationExt as _;
use game_state::{ItemCategory, ItemId};

pub struct PlayerStats {
    table_state: TableState,
}

impl Default for PlayerStats {
    fn default() -> Self {
        Self::new()
    }
}

impl PlayerStats {
    pub fn new() -> Self {
        Self {
            table_state: TableState::new(),
        }
    }
}

impl WidgetWindow<Error> for PlayerStats {
    fn title(&self) -> std::borrow::Cow<'_, str> {
        "Player Stats".into()
    }

    fn draw<'a>(
        &'a mut self,
        globals: &'a tui_utils::TuiGlobals,
        area: ratatui::layout::Rect,
        buf: &mut ratatui::prelude::Buffer,
    ) {
        let game_state = globals
            .get::<GameState>()
            .expect("Generated/updated in top-level GUI update");
        let global_state = &game_state.globals;
        let player_state = &game_state.player;
        let daily_state = &game_state.daily;

        let farm = game_state
            .get_room("Farm")
            .expect("Farm should always exist");

        let exact_time = {
            let hours = global_state.in_game_time.hours();
            let minutes = global_state.in_game_time.minutes();
            let (num, denom) = global_state.ms_accumulated_toward_in_game_time;
            let seconds = (600 * num) / denom;

            let minutes = minutes + seconds / 60;
            let seconds = seconds % 60;
            format!("{hours:>2}:{minutes:02}:{seconds:02}")
        };

        let fungible_gold = player_state.current_money
            + player_state
                .inventory
                .iter_items()
                .filter(|item| -> bool {
                    matches!(item.category, Some(ItemCategory::Fish))
                        || item.id == ItemId::CLAY
                })
                .map(|item| {
                    let multiplier = match &item.category {
                        Some(ItemCategory::Fish) => {
                            daily_state.fish_price_multiplier()
                        }
                        _ => 1.0,
                    };
                    item.stack_price_with_perk(multiplier)
                })
                .sum::<i32>();

        let potential_tomorrow_gold = player_state.current_money
            + player_state
                .inventory
                .iter_items()
                .chain(farm.iter_stored_items())
                .filter(|item| -> bool {
                    matches!(
                        item.category,
                        Some(
                            ItemCategory::Fish
                                | ItemCategory::Gem
                                | ItemCategory::Mineral
                        )
                    ) || item.id == ItemId::CLAY
                })
                .map(|item| item.stack_price())
                .sum::<i32>();

        let table = Table::new(
            [
                Row::new(["Time".into(), exact_time]),
                Row::default(),
                Row::new([
                    "Moving".into(),
                    player_state
                        .movement
                        .map(|dir| format!("{dir}"))
                        .unwrap_or("".into()),
                ]),
                Row::default(),
                Row::new(["Fungible GP".into(), format!("{fungible_gold}")]),
                Row::new([
                    "Sell-able GP".into(),
                    format!("{potential_tomorrow_gold}"),
                ]),
                Row::default(),
                Row::new([
                    "Farming XP".into(),
                    format!("{}", player_state.skills.farming_xp),
                ]),
                Row::new([
                    "Mining XP".into(),
                    format!("{}", player_state.skills.mining_xp),
                ]),
                Row::new([
                    "Foraging XP".into(),
                    format!("{}", player_state.skills.foraging_xp),
                ]),
                Row::new([
                    "Fishing XP".into(),
                    format!("{}", player_state.skills.fishing_xp),
                ]),
                Row::new([
                    "Combat XP".into(),
                    format!("{}", player_state.skills.combat_xp),
                ]),
                Row::default(),
                Row::new([
                    "Daily luck".into(),
                    format!("{}", daily_state.daily_luck),
                ]),
                Row::new([
                    "Weather forecast".into(),
                    daily_state.tomorrow_weather.clone(),
                ]),
            ],
            [Constraint::Min(16), Constraint::Percentage(100)],
        );

        StatefulWidget::render(table, area, buf, &mut self.table_state);
    }
}
