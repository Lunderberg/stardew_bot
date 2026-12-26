use game_state::{GameState, ItemId, ObjectKind, StoneKind};
use geometry::Vector;

use crate::{
    Error, GameStateExt as _, GoToDepth, MaintainStaminaGoal,
    PauseForItemPickup, UseItemOnTile,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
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
    ) -> Result<impl Iterator<Item = ItemId>, Error> {
        let predictor = MineStonePredictor::new(game_state)?;
        let iter = Self::iter_tiles()
            .flat_map(move |(depth, tile)| {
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
            })
            .filter(|(_, will_drop)| *will_drop)
            .map(|(id, _)| id);

        Ok(iter)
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
