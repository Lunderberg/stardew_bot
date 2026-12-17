use game_state::{CraftingMachine, GameState, Item, ItemId, Location};
use geometry::Vector;

use crate::{
    Error, MovementGoal, UseItemOnTile,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct PickUpMachine {
    room: String,
    tile: Vector<isize>,
}

impl PickUpMachine {
    pub fn new(room: impl Into<String>, tile: Vector<isize>) -> Self {
        Self {
            room: room.into(),
            tile,
        }
    }

    pub fn near_player(game_state: &GameState) -> Result<Option<Self>, Error> {
        let loc = game_state.current_room()?;
        Ok(loc
            .objects
            .iter()
            .find(|obj| obj.kind.as_crafting_machine().is_some())
            .map(|obj| Self::new(loc.name.clone(), obj.tile)))
    }

    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        let loc = game_state.get_room(&self.room)?;
        let can_cleanup = (self.find_machine(loc).is_some()
            && self.choose_tool(game_state).is_some())
            || self.find_pickup(loc).is_some();
        Ok(!can_cleanup)
    }

    fn find_machine<'a>(
        &self,
        loc: &'a Location,
    ) -> Option<&'a CraftingMachine> {
        loc.objects
            .iter()
            .find(|obj| obj.tile == self.tile)
            .and_then(|obj| obj.kind.as_crafting_machine())
            .filter(|machine| {
                machine.ready_to_harvest || machine.held_item.is_none()
            })
    }

    fn choose_tool<'a>(&self, game_state: &'a GameState) -> Option<&'a Item> {
        let player = &game_state.player;
        player
            .inventory
            .iter_filled_slots()
            .filter(|(_, item)| {
                std::iter::empty()
                    .chain(ItemId::AXES)
                    .chain(ItemId::PICKAXES)
                    .chain(ItemId::HOES)
                    .any(|tool| item.id == tool)
            })
            .max_by_key(|(slot, _)| *slot == player.active_hotbar_index)
            .map(|(_, item)| item)
    }

    fn find_pickup(&self, loc: &Location) -> Option<Vector<f32>> {
        loc.items
            .iter()
            .filter(|floating_item| {
                floating_item.id == ItemId::FURNACE
                    || floating_item.id == ItemId::BAIT_MAKER
            })
            .map(|floating_item| floating_item.position / 64.0)
            .filter(|pos| pos.dist(self.tile.into()) < 2.0)
            .min_by(|a, b| {
                let tile = self.tile.into();
                a.dist2(tile).total_cmp(&b.dist2(tile))
            })
    }
}

impl BotGoal for PickUpMachine {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Pick up machine from {} on {}", self.tile, self.room).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let loc = game_state.get_room(&self.room)?;

        if let Some(_) = self.find_machine(loc)
            && let Some(tool) = self.choose_tool(game_state)
        {
            return Ok(UseItemOnTile::new(
                tool.clone(),
                self.room.clone(),
                self.tile,
            )
            .into());
        }

        if let Some(pickup) = self.find_pickup(loc) {
            let movement = MovementGoal::new(self.room.clone(), pickup);
            if movement.is_completed(game_state) {
                return Ok(BotGoalResult::InProgress);
            } else {
                let num_items = loc.items.len();
                let room_name = loc.name.clone();
                return Ok(movement
                    .cancel_if(move |game_state| {
                        game_state
                            .get_room(&room_name)
                            .map(|loc| loc.items.len() != num_items)
                            .unwrap_or(true)
                    })
                    .into());
            }
        }

        Ok(BotGoalResult::Completed)
    }
}
