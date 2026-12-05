use geometry::{Direction, Vector};
use itertools::Itertools as _;

use crate::{Error, GameAction};
use game_state::{GameState, Item, ItemCategory, ItemId};

use super::{
    MovementGoal, SelectItemGoal,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStack},
};

pub struct UseItemOnTile {
    item: Item,
    room: String,
    tile: Vector<isize>,
    item_used: bool,
}

pub struct SwingWithAnimationCancel {
    tool_used: bool,
}

impl UseItemOnTile {
    pub fn new(
        item: impl Into<Item>,
        room: impl Into<String>,
        tile: Vector<isize>,
    ) -> Self {
        let item = item.into();
        let room = room.into();
        Self {
            item,
            room,
            tile,
            item_used: false,
        }
    }
}

impl BotGoal for UseItemOnTile {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Use {} on {} in {}", self.item, self.tile, self.room).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let player = &game_state.player;
        let player_tile = player.tile();

        if self.item_used {
            return Ok(BotGoalResult::Completed);
        }

        if player.inventory.current_slot(&self.item).is_none() {
            return Ok(BotGoalResult::Completed);
        }

        let select_item = SelectItemGoal::new(self.item.id.clone());
        if !select_item.is_completed(game_state) {
            return Ok(select_item.into());
        }

        let refilling_watering_can = self.item.as_watering_can().is_some()
            && game_state.get_room(&self.room)?.is_water(self.tile);
        let is_scythe = self.item.id == ItemId::SCYTHE;

        let target_tile = self.tile;
        let is_within_range = move |game_state: &GameState| -> bool {
            !refilling_watering_can
                && !is_scythe
                && game_state.player.tile().chessboard_dist(target_tile) <= 1
        };

        let threshold = if refilling_watering_can {
            // Move closer to the edge of the water.  This avoids some
            // edge conditions where the watering can isn't quite
            // within range of the refill.
            1.0
        } else if is_scythe {
            // Using the scythe to clear multiple tiles, including
            // grass.  Walk as close to the target tile as possible.
            1.0
        } else {
            // Threshold allowing 1 tile in any direction, including
            // diagonals.  This case won't typically hit the
            // threshold, and will instead be cancelled based on tile
            // adjacency.
            1.5
        };
        let movement = MovementGoal::new(self.room.clone(), self.tile.into())
            .with_tolerance(threshold);

        if !movement.is_completed(game_state) && !is_within_range(game_state) {
            let room_name = player.room_name.clone();
            let goal = LogicStack::new()
                .then(movement)
                .cancel_if(is_within_range)
                .cancel_if(move |game_state| {
                    game_state.player.room_name != room_name
                });
            return Ok(goal.into());
        }

        let requires_adjacent_tile = match self.item.id.item_id.as_ref() {
            "(T)Pickaxe" | "(T)Axe" | "(T)Hoe" => true,
            _ => false,
        };
        let requires_noncolliding_tile =
            self.item.id.item_id.starts_with("(BC)")
                || (self.item.id.item_id.starts_with("(O)")
                    && game_state
                        .statics
                        .object_data
                        .get(&self.item.id)
                        .map(|data| match &data.category {
                            ItemCategory::Seed => false,
                            ItemCategory::Book => false,
                            ItemCategory::SkillBook => false,
                            _ => true,
                        })
                        .unwrap_or(true)
                    && game_state
                        .statics
                        .crop_data
                        .get(&self.item.id)
                        .map(|crop| !crop.uses_trellis)
                        .unwrap_or(true));

        let player_pos = player.center_pos();
        let requires_movement = 'requires_movement: {
            if requires_adjacent_tile && player_tile == self.tile {
                break 'requires_movement true;
            }

            if requires_noncolliding_tile {
                let offset = player_pos - self.tile.map(|i| i as f32);
                // Check for overlap between tile's bbox (64x64
                // pixels) and player's bbox (48x32 pixels).
                if offset.down.abs() < 0.75 && offset.right.abs() < 0.625 {
                    break 'requires_movement true;
                }
            }

            false
        };

        if requires_movement {
            // This tool requires the player to be standing adjacent
            // to the targeted tile, and cannot be used when standing
            // on the tile itself.  Move to an adjacent clear tile.

            let clear_tiles = game_state
                .current_room()?
                .collect_clear_tiles(&game_state.statics);
            let dir = Direction::iter()
                .filter(|dir| dir.is_cardinal())
                .filter(|dir| clear_tiles[self.tile + dir.offset()])
                .sorted_by(|&dir_a, &dir_b| {
                    let dot_product = |dir: Direction| {
                        let player_offset =
                            player_pos - self.tile.map(|x| x as f32);
                        let dir_offset = dir.offset().map(|x| x as f32);

                        player_offset.dot(dir_offset)
                    };
                    dot_product(dir_a).total_cmp(&dot_product(dir_b))
                })
                .next()
                .expect("At least one direction should be accessible");

            let tile: Vector<f32> = self.tile.into();
            let dir_offset: Vector<f32> = dir.offset().into();
            let dir_scale = if requires_noncolliding_tile { 1.3 } else { 1.0 };
            let goal = MovementGoal::new(
                player.room_name.clone(),
                tile + dir_offset * dir_scale,
            );
            return Ok(goal.into());
        }

        let mouse_tile = if is_scythe && player_tile == self.tile {
            // If we click the mouse over the same tile that the
            // player occupies, the scythe will be swung in whichever
            // direction the player is currently facing.  If the
            // player is near the edge of a tile, this can mean that
            // the scythe's arc doesn't actually cover the center of
            // the tile.  Therefore, adjust the mouse position such
            // that the player will swing the scythe in the direction
            // of the center of the specified tile.
            let tile_pos: Vector<f32> = self.tile.into();
            let direction =
                (tile_pos - player.center_pos()).closest_cardinal_direction();
            player_tile + direction.offset()
        } else {
            self.tile
        };

        actions.do_action(GameAction::MouseOverTile(mouse_tile));
        if game_state.inputs.mouse_tile_location == mouse_tile {
            self.item_used = true;
            let wait_for_animation_cancel = {
                let id = &self.item.id.item_id;
                id.starts_with("(T)") || id.starts_with("(W)")
            };
            if wait_for_animation_cancel {
                return Ok(SwingWithAnimationCancel::new()
                    .prevent_interrupts()
                    .into());
            } else {
                actions.do_action(GameAction::LeftClick);
            }
        }
        Ok(BotGoalResult::InProgress)
    }
}

impl SwingWithAnimationCancel {
    pub fn new() -> Self {
        Self { tool_used: false }
    }
}

impl BotGoal for SwingWithAnimationCancel {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Swing tool".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        // Prior to starting this BotGoal, the player should already
        // be lined up to use the tool, in the correct location, with
        // the tool selected, and with the mouse in the appropriate
        // location to use the tool.
        //
        // This is separated into a distinct `BotGoal`, because it is
        // an uninterruptible step within interruptible high-level
        // goals.  (e.g. While a tool is swinging, if an enemy comes
        // within range, the animation canceling of the tool usage
        // should be completed prior to triggering the interrupt to
        // hit the enemy.)

        let player = &game_state.player;
        let using_tool = player.using_tool;

        if !using_tool {
            if self.tool_used {
                // The tool use has been completed, and the animation
                // has been cancelled.
                return Ok(BotGoalResult::Completed);
            } else {
                // Start swinging the tool.
                actions.do_action(GameAction::LeftClick);
                return Ok(BotGoalResult::InProgress);
            }
        }

        self.tool_used = true;

        let is_tool = player
            .selected_item()
            .map(|item| item.id.item_id.starts_with("(T)"))
            .unwrap_or(false);
        let can_animation_cancel = if is_tool {
            // When a tool has an effect, the `last_click` field
            // is zeroed out.  At this point, we know that the
            // tool's effect has been applied, and the remaining
            // animation can be skipped.
            player.last_click == Vector::zero()
        } else {
            // For a melee weapon, the `last_click` field is
            // zeroed out almost immediately, but the weapon has
            // an effect for each animation frame of the swipe.
            // The animation has 7 frames.  The first 5 frames
            // take 175 ms total.  The 6th frame takes longer,
            // (e.g. 130 ms for the Scythe).  The player can only
            // move again after the 6th frame finishes.
            //
            // Therefore, animation cancel out of the swipe when
            // reaching the 6th frame.
            player
                .weapon_swipe_animation_frame
                .map(|frame| frame >= 5)
                .unwrap_or(false)
        };
        if can_animation_cancel {
            actions.do_action(GameAction::AnimationCancel);
        }

        Ok(BotGoalResult::InProgress)
    }
}
