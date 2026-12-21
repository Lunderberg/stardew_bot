use game_state::{GameState, Item, ItemId, Location, Quality, SeededRng};
use geometry::Vector;

pub struct CrabPotPredictor {
    game_id: u32,
    days_played: u32,
}

impl CrabPotPredictor {
    pub fn new(game_state: &GameState) -> Self {
        let game_id: u32 = game_state.globals.game_id as u32;
        let days_played: u32 =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1);

        // The calls to `CrabPot.dayUpdate` occur after the day is
        // incremented, and so any prediction/manipulation must use
        // the following day to seed the RNG.
        let days_played = days_played + 1;

        Self {
            game_id,
            days_played,
        }
    }

    pub fn predict(&self, loc: &Location, tile: Vector<isize>) -> Item {
        let bait = &ItemId::BAIT;

        let offset = {
            let tile_blocked = |dx: isize, dy: isize| -> bool {
                let adj = tile + Vector::new(dx, dy);
                loc.water_tiles.is_unset(adj)
                    || (loc.has_building_layer.is_set(adj)
                        && loc.blocked.is_unset(adj))
            };

            let mut offset = Vector::<isize>::new(0, 0);
            if tile_blocked(-1, 0) {
                offset.right += 32;
            }
            if tile_blocked(1, 0) {
                offset.right -= 32;
            }
            if offset.right != 0 && tile_blocked(offset.right.signum(), 1) {
                offset.down -= 42;
            }
            if tile_blocked(0, -1) {
                offset.down += 32;
            }
            if tile_blocked(0, 1) {
                offset.down -= 42;
            }
            offset
        };

        let mut rng = SeededRng::from_stardew_seed([
            self.days_played as f64,
            (self.game_id / 2) as f64,
            (tile.right * 1000) as f64,
            (tile.down * 255) as f64,
            (offset.right * 1000 + offset.down) as f64,
        ]);

        let is_mariner = false;

        // The chance for junk can vary based on location, but that's
        // mostly just a few odd exceptions that I don't plan to use.
        // For example, a 45% chance of junk for crab pots used in the
        // pond of the beach farm.
        let mut chance_for_junk = if is_mariner { 0.0 } else { 0.2 };
        let mut quality = Quality::Normal;
        let mut count = 1;
        if bait == &ItemId::DELUXE_BAIT {
            quality = Quality::Silver;
            chance_for_junk /= 2.0;
        } else if bait == &ItemId::WILD_BAIT {
            chance_for_junk /= 2.0;
            if rng.rand_weighted_bool(0.25) {
                count = 2;
            }
        } else if bait == &ItemId::TARGETED_BAIT {
            chance_for_junk /= 2.0;
        }

        let options = match loc.name.as_str() {
            "Beach" => [
                Some((ItemId::LOBSTER, 0.05)),
                Some((ItemId::CRAB, 0.1)),
                Some((ItemId::OYSTER, 0.15)),
                Some((ItemId::CLAM, 0.15)),
                Some((ItemId::SHRIMP, 0.2)),
                Some((ItemId::COCKLE, 0.3)),
                Some((ItemId::MUSSEL, 0.35)),
            ],
            "Forest" | "Town" | "Mountain" => [
                Some((ItemId::SNAIL, 0.25)),
                Some((ItemId::CRAYFISH, 0.35)),
                Some((ItemId::PERIWINKLE, 0.55)),
                None,
                None,
                None,
                None,
            ],
            other => todo!("Handle crab-pot prediction in '{other}'"),
        };

        if is_mariner {
            // One RNG roll is consumed for the `chance_for_junk`,
            // even though the probability is 0 for the mariner.
            rng.rand_weighted_bool(chance_for_junk);

            // The mariner has a flat chance for each option.
            let num_options = options.iter().flatten().count();
            options
                .into_iter()
                .flatten()
                .nth(rng.rand_in_range(0..num_options as i32) as usize)
                .map(|(fish, _)| fish.with_quality(quality).with_count(count))
                .expect("RNG roll within range of iterator")
        } else {
            (!rng.rand_weighted_bool(chance_for_junk))
                .then(|| {
                    // Try to get a fish.  However, still possible to get junk
                    // by failing every RNG roll.

                    options
                        .into_iter()
                        .flatten()
                        .find(|(_, prob)| {
                            // TODO: Adjust chance for targeted bait that
                            // matches the possible fish.
                            rng.rand_float() < *prob
                        })
                        .map(|(fish, _)| {
                            fish.with_quality(quality).with_count(count)
                        })
                })
                .flatten()
                .unwrap_or_else(|| {
                    let junk = ItemId::new(format!(
                        "(O){}",
                        rng.rand_in_range(168..173)
                    ));
                    junk.into()
                })
        }
    }
}
