use game_state::GameState;
use geometry::Vector;

use crate::{Error, GameAction, PauseForItemPickup};

use super::{
    LocationExt as _, MovementGoal,
    bot_logic::{
        ActionCollector, BotGoal, BotGoalResult, BotInterrupt, LogicStack,
    },
};

pub struct CollectNearbyItems {
    previous_trigger: Option<i32>,
    /// If Some, will search for nearby items within the specified
    /// radius.  If None, will use the magnetic radius based on the
    search_radius: Option<f32>,
    cluster_search_radius: f32,
    cluster_radius: f32,
    min_items_in_cluster: usize,
}

struct WalkTowardDebris {
    search_radius: f32,
    goal_dist: f32,
}

struct PickUpCluster {
    room: String,
    center: Vector<f32>,
    radius: f32,
    player_radius: f32,
}

impl Default for CollectNearbyItems {
    fn default() -> Self {
        Self::new()
    }
}

impl CollectNearbyItems {
    pub fn new() -> Self {
        Self {
            previous_trigger: None,
            search_radius: None,
            cluster_search_radius: 10.0,
            cluster_radius: 2.5,
            min_items_in_cluster: 3,
        }
    }

    #[allow(dead_code)]
    pub fn with_search_radius(self, search_radius: f32) -> Self {
        Self {
            search_radius: Some(search_radius),
            ..self
        }
    }

    /// The search radius, in tiles, between the player and the debris
    /// to be picked up.
    fn search_radius(&self, game_state: &GameState) -> f32 {
        self.search_radius
            .unwrap_or_else(|| game_state.player.magnetic_radius_tiles() + 0.1)
    }

    fn iter_items_within_radius(
        game_state: &GameState,
        center: Vector<f32>,
        max_dist: f32,
    ) -> Result<impl Iterator<Item = Vector<f32>> + '_, Error> {
        let max_dist2 = max_dist * max_dist;

        let inventory = &game_state.player.inventory;
        let iter = game_state
            .current_room()?
            .items
            .iter()
            .filter(|item| inventory.can_add(item))
            .map(|item| item.position / 64.0)
            .filter(move |pos| {
                let dist2 = center.dist2(*pos);
                dist2 <= max_dist2
            });

        Ok(iter)
    }

    fn nearby_cluster(
        &self,
        game_state: &GameState,
    ) -> Result<Option<Vector<f32>>, Error> {
        let (sum_pos, count) = Self::iter_items_within_radius(
            game_state,
            game_state.player.center_pos(),
            self.cluster_search_radius,
        )?
        .fold((Vector::<f32>::zero(), 0usize), |(sum, count), pos| {
            (sum + pos, count + 1)
        });
        if count < self.min_items_in_cluster {
            // Not enough items near the player to form a cluster.
            return Ok(None);
        }

        let item_centroid = sum_pos / (count as f32);

        let closest_item = Self::iter_items_within_radius(
            game_state,
            game_state.player.center_pos(),
            self.cluster_search_radius,
        )?
        .min_by(|a, b| {
            let a_dist2 = item_centroid.dist2(*a);
            let b_dist2 = item_centroid.dist2(*b);
            a_dist2.total_cmp(&b_dist2)
        })
        .expect("Already checked that there's items near the player");

        let (sum_cluster, num_in_cluster) = Self::iter_items_within_radius(
            game_state,
            closest_item,
            self.cluster_radius,
        )?
        .fold((Vector::<f32>::zero(), 0usize), |(sum, count), pos| {
            (sum + pos, count + 1)
        });
        if num_in_cluster < self.min_items_in_cluster {
            // The items around the player are not clustered together.
            return Ok(None);
        }

        let cluster_centroid = sum_cluster / (num_in_cluster as f32);

        let reachable = game_state
            .current_room()?
            .pathfinding(&game_state.statics)
            .include_border(true)
            .reachable(game_state.player.tile());
        if !reachable.is_set(cluster_centroid.map(|x| x.round() as isize)) {
            // The items are near the player, but are not accessible.
            return Ok(None);
        }

        Ok(Some(cluster_centroid))
    }
}

impl BotInterrupt for CollectNearbyItems {
    fn description(&self) -> std::borrow::Cow<'_, str> {
        "Collect nearby items".into()
    }

    fn check(
        &mut self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        if self
            .previous_trigger
            .map(|prev| game_state.globals.game_tick < prev + 2)
            .unwrap_or(false)
        {
            return Ok(None);
        }

        let pause_pickup = PauseForItemPickup::new();
        if pause_pickup.item_nearly_out_of_range(game_state)? {
            return Ok(Some(pause_pickup.into()));
        }

        let search_radius = self.search_radius(game_state);
        let goal_dist = search_radius - 0.55;
        let goal = WalkTowardDebris {
            search_radius: search_radius,
            goal_dist: goal_dist,
        };

        if !goal.is_completed(game_state)? {
            self.previous_trigger = Some(game_state.globals.game_tick);
            return Ok(Some(goal.into()));
        }

        if let Some(center) = self.nearby_cluster(game_state)? {
            let pickup = PickUpCluster {
                room: game_state.player.room_name.clone(),
                center,
                radius: self.cluster_radius,
                player_radius: search_radius,
            };
            if !pickup.is_completed(game_state)? {
                self.previous_trigger = Some(game_state.globals.game_tick);
                return Ok(Some(pickup.into()));
            }
        }

        Ok(None)
    }
}

impl WalkTowardDebris {
    fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        Ok(self.iter_offsets(game_state)?.next().is_none())
    }

    fn iter_offsets<'a>(
        &'a self,
        game_state: &'a GameState,
    ) -> Result<impl Iterator<Item = Vector<f32>> + 'a, Error> {
        let inventory = &game_state.player.inventory;

        let player_pos = game_state.player.center_pos();

        let iter = game_state
            .current_room()?
            .items
            .iter()
            .filter(|item| inventory.can_add(item))
            .map(move |item| item.tile_pos() - player_pos)
            .filter(|offset| {
                let dist = offset.right.abs().max(offset.down.abs());
                self.goal_dist < dist && dist < self.search_radius
            });

        Ok(iter)
    }
}

impl BotGoal for WalkTowardDebris {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        format!("Walk toward debris within {} tiles", self.search_radius).into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let opt_nearby_item = self
            .iter_offsets(game_state)?
            .min_by(|a, b| a.mag2().total_cmp(&b.mag2()));

        if let Some(offset) = opt_nearby_item {
            actions.do_action(GameAction::Move(offset.closest_direction()));
            return Ok(BotGoalResult::InProgress);
        }

        Ok(BotGoalResult::Completed)
    }
}

impl PickUpCluster {
    pub fn is_completed(&self, game_state: &GameState) -> Result<bool, Error> {
        Ok(self.iter_items(game_state)?.next().is_none())
    }

    fn iter_items<'a>(
        &'a self,
        game_state: &'a GameState,
    ) -> Result<
        impl Iterator<Item = (Vector<f32>, f32, Vector<isize>)> + 'a,
        Error,
    > {
        let loc = game_state.get_room(&self.room)?;

        let player_tile = game_state.player.tile();
        let reachable = loc
            .pathfinding(&game_state.statics)
            .allow_chair_jump(true)
            .reachable(player_tile);

        let player_pos = game_state.player.center_pos();
        let iter = loc
            .items
            .iter()
            .map(|item| item.position / 64.0)
            .filter(move |pos| pos.dist(player_pos) > self.player_radius)
            .map(|pos| (pos, pos.dist(self.center)))
            .filter(|(_, dist)| *dist < self.radius)
            .filter_map(move |(pos, dist)| {
                let stand_on = pos
                    .as_tile()
                    .iter_nearby()
                    .filter(|&tile| reachable.is_set(tile))
                    .min_by(|&a, &b| {
                        let a: Vector<f32> = a.into();
                        let b: Vector<f32> = b.into();
                        a.dist(pos).total_cmp(&b.dist(pos))
                    })?;
                Some((pos, dist, stand_on))
            });

        Ok(iter)
    }
}

impl BotGoal for PickUpCluster {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Pick up items".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if game_state.player.room_name != self.room {
            return Ok(BotGoalResult::Completed);
        }

        let loc = game_state.get_room(&self.room)?;

        let player_tile = game_state.player.tile();

        let opt_next_item = self
            .iter_items(game_state)?
            .min_by(|(_, dist_a, _), (_, dist_b, _)| dist_a.total_cmp(dist_b));

        let Some((pos, _, stand_on)) = opt_next_item else {
            return Ok(BotGoalResult::Completed);
        };

        let pickup = PauseForItemPickup::new();
        if !pickup.is_completed(game_state)? {
            return Ok(pickup.into());
        }

        let target_pos = if pos.as_tile() == stand_on || player_tile == stand_on
        {
            pos
        } else {
            stand_on.into()
        };

        let num_items = loc.items.len();
        let room_name = self.room.clone();
        Ok(MovementGoal::new(self.room.clone(), target_pos)
            .with_tolerance(0.5)
            .cancel_if(move |game_state| {
                game_state
                    .get_room(&room_name)
                    .map(|loc| loc.items.len())
                    .unwrap_or(0)
                    != num_items
            })
            .into())
    }
}
