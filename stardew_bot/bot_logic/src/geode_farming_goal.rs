use game_state::{GameState, ItemId, ObjectKind, StoneKind};
use geometry::Vector;

use crate::{
    AttackNearbyEnemy, Error, GameStateExt as _, GoToDepth, ItemIterExt as _,
    ItemLookupExt as _, LocationExt as _, MaintainStaminaGoal, MovementGoal,
    PauseForItemPickup, StepCountForLuck, UseItemOnTile,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult, LogicStack},
    predictors::MineStonePredictor,
};

pub struct GeodeFarmingGoal {
    deepest_level: i32,
}

const ELEVATOR_LOCATIONS: [(i32, Vector<isize>); 12] = [
    (5, Vector::new(10, 5)),
    (15, Vector::new(7, 8)),
    (25, Vector::new(29, 4)),
    (35, Vector::new(6, 6)),
    (45, Vector::new(10, 5)),
    (55, Vector::new(7, 8)),
    (65, Vector::new(29, 4)),
    (75, Vector::new(6, 6)),
    (85, Vector::new(10, 5)),
    (95, Vector::new(7, 8)),
    (105, Vector::new(29, 4)),
    (115, Vector::new(6, 6)),
];

const OFFSETS: [Vector<isize>; 5] = [
    Vector::new(-1, 1),
    Vector::new(1, 1),
    Vector::new(-1, 2),
    Vector::new(0, 2),
    Vector::new(1, 2),
];

impl GeodeFarmingGoal {
    pub fn new() -> Self {
        Self { deepest_level: 0 }
    }

    pub fn iter_tiles() -> impl Iterator<Item = (i32, Vector<isize>)> {
        ELEVATOR_LOCATIONS
            .into_iter()
            .flat_map(|(depth, elevator)| {
                OFFSETS
                    .into_iter()
                    .map(move |offset| (depth, elevator + offset))
            })
            .filter(|(depth, tile)| {
                // Valid spawn locations for stones require the "Back"
                // layer to have the "Type" property to be present,
                // and to have the value "Stone".  Most mine tiles
                // have this property set, but tiles with cobblestone
                // paths do not.  These should be excluded from checks
                // for geode-farming.
                match depth % 40 {
                    25 => {
                        *tile != Vector::new(29, 6)
                            && *tile != Vector::new(30, 6)
                    }
                    _ => true,
                }
            })
    }

    pub fn iter_geodes(
        game_state: &GameState,
    ) -> Result<impl Iterator<Item = (i32, ItemId)>, Error> {
        let predictor = MineStonePredictor::new(game_state)?;
        let iter = Self::iter_tiles().flat_map(move |(depth, tile)| {
            let prediction = predictor
                .clone()
                .mineshaft_level(depth)
                .drop_from_stone(tile, &StoneKind::Normal);
            let geode_kind = match depth {
                ..40 => ItemId::GEODE,
                40..80 => ItemId::FROZEN_GEODE,
                80.. => ItemId::MAGMA_GEODE,
            };
            [
                (geode_kind, prediction.geode),
                (ItemId::OMNI_GEODE, prediction.omnigeode),
            ]
            .into_iter()
            .filter(|(_, will_drop)| *will_drop)
            .map(move |(id, _)| (depth, id))
        });

        Ok(iter)
    }

    fn check_for_pickups(
        &self,
        game_state: &GameState,
    ) -> Result<Option<LogicStack>, Error> {
        let loc = game_state.current_room()?;

        let has_max_magnetism =
            game_state.player.magnetic_radius_tiles() >= 6.0;
        if has_max_magnetism {
            // We already have the maximum magnetism, so no further
            // search is required.
            return Ok(None);
        }

        let available = game_state
            .player
            .inventory
            .iter_items()
            .chain(game_state.iter_stored_items("Mine")?)
            .item_counts();
        if available.item_count(&ItemId::IRON_BAR) < 5
            || available.item_count(&ItemId::SOLAR_ESSENCE) >= 5
        {
            // Solar essence is not currently the limiting factor in
            // making a Glowstone Ring to get the improved magnetism.
            return Ok(None);
        }

        let distances = loc
            .pathfinding(&game_state.statics)
            .scaled_distances(game_state.player.tile());
        let opt_enemy = loc.characters.iter().find(|character| {
            character.is_monster()
                && character
                    .item_drops
                    .iter()
                    .any(|drop| drop == &ItemId::SOLAR_ESSENCE)
                && distances
                    .get_opt(character.tile())
                    .map(|&dist| dist < 10000)
                    .unwrap_or(false)
        });
        let Some(enemy) = opt_enemy else {
            return Ok(None);
        };

        let room_name = game_state.player.room_name.clone();
        let current_tick = game_state.globals.game_tick;
        let num_enemies = loc.characters.len();
        let stack = MovementGoal::new(loc.name.clone(), enemy.tile().into())
            .cancel_if(move |game_state| {
                let Ok(loc) = game_state.current_room() else {
                    return true;
                };
                loc.name != room_name
                    || loc.characters.len() != num_enemies
                    || current_tick + 120 < game_state.globals.game_tick
            })
            .with_interrupt(AttackNearbyEnemy::new())
            .with_interrupt(StepCountForLuck::new());

        Ok(Some(stack))
    }
}

impl BotGoal for GeodeFarmingGoal {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Farm geodes".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let eat = MaintainStaminaGoal::new();
        if !eat.is_completed(game_state)? {
            return Ok(eat.into());
        }

        let predictor = MineStonePredictor::new(game_state)?;

        let loc = game_state.current_room()?;
        let player_tile = game_state.player.tile();

        let opt_stone = loc
            .objects
            .iter()
            .filter(|obj| player_tile.chessboard_dist(obj.tile) <= 1)
            .find(|obj| match &obj.kind {
                ObjectKind::Stone(kind) => {
                    let prediction = predictor.drop_from_stone(obj.tile, kind);
                    prediction.coal
                        || prediction.gem
                        || prediction.ore
                        || prediction.geode
                        || prediction.omnigeode
                }
                _ => false,
            })
            .map(|obj| obj.tile);
        if let Some(stone) = opt_stone
            && let Some(pickaxe) = game_state.current_pickaxe()?
        {
            return Ok(UseItemOnTile::new(
                pickaxe.clone(),
                loc.name.clone(),
                stone,
            )
            .into());
        }

        let pickup = PauseForItemPickup::new();
        if !pickup.is_completed(game_state)? {
            return Ok(pickup.into());
        }

        if let Some(collect) = self.check_for_pickups(game_state)? {
            return Ok(collect.into());
        }

        let current_depth = loc
            .mineshaft_details
            .as_ref()
            .map(|mineshaft| mineshaft.mineshaft_level)
            .unwrap_or(0);

        if current_depth == 0 && self.deepest_level > 0 {
            return Ok(BotGoalResult::Completed);
        }

        self.deepest_level = self.deepest_level.max(current_depth);

        let next_depth = Self::iter_tiles()
            .filter(|(depth, _)| *depth > current_depth)
            .find(|(depth, tile)| {
                let prediction = predictor
                    .clone()
                    .mineshaft_level(*depth)
                    .drop_from_stone(*tile, &StoneKind::Normal);
                prediction.gem
                    || prediction.ore
                    || prediction.geode
                    || prediction.omnigeode
            })
            .map(|(depth, _)| depth)
            .unwrap_or(0);

        if current_depth == 0 && next_depth == 0 {
            return Ok(BotGoalResult::Completed);
        }

        Ok(GoToDepth::new(next_depth).into())
    }
}
