use game_state::{GameState, ObjectKind, SeededRng, StoneKind};
use geometry::Vector;
use itertools::Itertools as _;

use crate::Error;

#[derive(Clone)]
pub struct MineStonePredictor {
    game_id: u64,
    days_played: u32,
    mining_level: u8,
    daily_luck: f32,
    mineshaft_level: i32,
    num_enemies: usize,
    num_stones: usize,
    generated_ladder: bool,
}

#[derive(Default)]
pub struct MineStonePrediction {
    pub ladder: bool,
    pub coal: bool,
    pub gem: bool,
    pub ore: bool,
    pub geode: bool,
    pub omnigeode: bool,
}

impl MineStonePredictor {
    pub fn new(game_state: &GameState) -> Result<Self, Error> {
        let room = game_state.current_room()?;

        let game_id = game_state.globals.game_id;
        let daily_luck = game_state.daily.daily_luck as f32;
        let mining_level = game_state.player.skills.mining_level();

        let days_played =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1);

        let (mineshaft_level, generated_ladder) =
            if let Some(details) = &room.mineshaft_details {
                (details.mineshaft_level, details.generated_ladder)
            } else {
                (0, false)
            };

        let num_enemies = room
            .characters
            .iter()
            .filter(|character| character.health.is_some())
            .count();

        let num_stones = room
            .objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::Stone(_)))
            .count();

        Ok(Self {
            game_id,
            days_played,
            daily_luck,
            mining_level,
            mineshaft_level,
            generated_ladder,
            num_enemies,
            num_stones,
        })
    }

    pub fn mineshaft_level(self, mineshaft_level: i32) -> Self {
        Self {
            mineshaft_level,
            ..self
        }
    }

    pub fn days_played(self, days_played: u32) -> Self {
        Self {
            days_played,
            ..self
        }
    }

    pub fn generated_ladder(self, generated_ladder: bool) -> Self {
        Self {
            generated_ladder,
            ..self
        }
    }

    pub fn ladder_chance(&self) -> f32 {
        if self.generated_ladder {
            return 0.0;
        }

        let base_chance = 0.02;
        let from_remaining_stones = 1.0 / (self.num_stones.max(1) as f32);
        let from_daily_luck = self.daily_luck / 5.0;
        let from_enemies = if self.num_enemies == 0 { 0.04 } else { 0.0 };

        base_chance + from_remaining_stones + from_daily_luck + from_enemies
    }

    fn generate_rng(&self, tile: Vector<isize>) -> SeededRng {
        let mut rng = SeededRng::from_stardew_seed([
            self.days_played as f64,
            (self.game_id / 2) as f64,
            (tile.right * 1000) as f64,
            tile.down as f64,
            self.mineshaft_level as f64,
        ]);

        // Skip unused value;
        rng.rand_i32();

        rng
    }

    pub fn ladder_rng_roll(&self, tile: Vector<isize>) -> f32 {
        let mut rng = self.generate_rng(tile);
        rng.rand_float()
    }

    pub fn will_produce_ladder(&self, tile: Vector<isize>) -> bool {
        self.ladder_rng_roll(tile) < self.ladder_chance()
    }

    pub fn drop_from_stone(
        &self,
        tile: Vector<isize>,
        kind: &StoneKind,
    ) -> MineStonePrediction {
        let mut prediction = MineStonePrediction::default();

        let mut rng = self.generate_rng(tile);

        // Skip RNG roll to generate a ladder, only called if the
        // level did not contain a ladder during generation.
        if !self.generated_ladder {
            prediction.ladder = rng.rand_float() < self.ladder_chance();
        }

        match kind {
            StoneKind::Normal => {}
            StoneKind::DoubleStone => {
                // 3 rolls that determine the number of stone
                for _ in 0..3 {
                    rng.rand_i32();
                }

                prediction.coal = rng.rand_float() < 0.08;
                return prediction;
            }
            StoneKind::Copper
            | StoneKind::Iron
            | StoneKind::Gold
            | StoneKind::Iridium => {
                prediction.ore = true;
                return prediction;
            }

            StoneKind::Gem
            | StoneKind::Mystic
            | StoneKind::Diamond
            | StoneKind::Ruby
            | StoneKind::Jade
            | StoneKind::Amethyst
            | StoneKind::Topaz
            | StoneKind::Emerald
            | StoneKind::Aquamarine => {
                prediction.gem = true;
                return prediction;
            }

            StoneKind::Other { name, id } => todo!(
                "Handle stone with name {name}, \
                 id {id} in the StonePredictor"
            ),
        }

        // TODO: If the player has Gemologist profession, skip a roll
        // for the extra gem.  (Roll occurs regardless of whether the
        // stone type can actually drop a gem.)

        // TODO: If the player has unlocked Secret Note drops, skip a
        // roll that determines whether a secret note will be dropped.

        let chance_modifier =
            self.daily_luck / 2.0 + (self.mining_level as f32) * 0.005;

        let geode_chance = 0.022 * (1.0 + chance_modifier);
        prediction.geode = rng.rand_float() < geode_chance;

        if self.mineshaft_level > 20 {
            let omnigeode_chance = 0.005 * (1.0 + chance_modifier);
            prediction.omnigeode = rng.rand_float() < omnigeode_chance;
        }

        prediction
    }
}

impl MineStonePrediction {
    pub fn has_drop(&self) -> bool {
        self.coal || self.gem || self.ore || self.geode || self.omnigeode
    }
}

impl std::fmt::Display for MineStonePrediction {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.ladder || self.has_drop() {
            write!(
                f,
                "{}",
                [
                    ("Ladder", self.ladder),
                    ("Coal", self.coal),
                    ("Gem", self.gem),
                    ("Ore", self.ore),
                    ("Geode", self.geode),
                    ("Omnigeode", self.omnigeode),
                ]
                .into_iter()
                .filter(|(_, drop)| *drop)
                .map(|(name, _)| name)
                .join(", ")
            )
        } else {
            write!(f, "None")
        }
    }
}
