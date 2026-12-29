use itertools::Itertools as _;
use std::collections::HashSet;

use game_state::{GameState, ItemId, ItemSet as _};
use geometry::Vector;

use crate::{
    ActivateTile, BuyFromMerchantGoal, Error, GameStateExt as _,
    ItemLookupExt as _, LocationExt as _, UseItemOnTile,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
    predictors::CrabPotPredictor,
};

pub struct ManageCrabPots {
    for_bundles: bool,
}

impl ManageCrabPots {
    pub fn new() -> Self {
        Self { for_bundles: false }
    }

    pub fn for_bundles(self, for_bundles: bool) -> Self {
        Self {
            for_bundles,
            ..self
        }
    }
}

impl BotGoal for ManageCrabPots {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Manage crab pots".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        _actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        if !self.for_bundles {
            todo!("Handle crab-pot management for non-bundle purposes");
        }

        let is_crab_pot = |id: &ItemId| -> bool {
            ItemId::CRAB_POT_OCEAN.iter().any(|crab_pot| crab_pot == id)
        };

        let available = game_state.iter_accessible_items()?.item_counts();

        let mut missing_items: HashSet<_> = game_state
            .statics
            .bundles
            .iter()
            .filter_map(|bundle| {
                let flags =
                    game_state.globals.bundles.get(&bundle.bundle_index)?;
                let num_done = flags.iter().filter(|done| **done).count();
                Some(
                    bundle
                        .iter_remaining_items(flags)
                        .filter(|item| is_crab_pot(&item.id))
                        .take(bundle.num_required - num_done),
                )
            })
            .flatten()
            .filter(|item| available.item_count(&item.id) < item.count)
            .map(|item| &item.id)
            .collect();

        if missing_items.is_empty() {
            // We've collected everything that's needed for the
            // bundles, so no further interactions required.
            return Ok(BotGoalResult::Completed);
        }

        let beach = game_state.get_room("Beach")?;

        let opt_full_crab_pot = beach
            .objects
            .iter()
            .find(|obj| {
                obj.kind
                    .as_crab_pot()
                    .and_then(|crab_pot| crab_pot.held_item.as_ref())
                    .map(|held| missing_items.contains(&held.id))
                    .unwrap_or(false)
            })
            .map(|obj| obj.tile);
        if let Some(tile) = opt_full_crab_pot {
            // A crab pot already has the item that we want, so go and
            // pick it up.
            return Ok(ActivateTile::new("Beach", tile).into());
        }

        let predictor = CrabPotPredictor::new(game_state);
        let opt_requires_bait = beach
            .objects
            .iter()
            .filter_map(|obj| {
                obj.kind.as_crab_pot().map(|crab_pot| (obj.tile, crab_pot))
            })
            .find(|(tile, crab_pot)| {
                let prediction = predictor.predict(beach, *tile);
                missing_items.remove(&prediction.id) && crab_pot.bait.is_none()
            });
        if let Some((tile, _)) = opt_requires_bait {
            let goal = UseItemOnTile::new(ItemId::BAIT, "Beach", tile);
            return Ok(goal.into());
        }

        if missing_items.is_empty() {
            // There's a few items we still need to collect, but we've
            // set up all the crab pots to get them tomorrow.
            return Ok(BotGoalResult::Completed);
        }

        let num_crab_pots = beach
            .objects
            .iter()
            .filter(|obj| obj.kind.as_crab_pot().is_some())
            .count();

        for id in [ItemId::CRAB_POT, ItemId::BAIT] {
            let goal = BuyFromMerchantGoal::new(
                "Buy Fish",
                id.with_count(missing_items.len()),
            );
            if !goal.is_completed(game_state)? {
                // Buy the supplies from Willy.
                return Ok(goal
                    .cancel_if(move |game_state| {
                        // It's possible that we have an inconsistent
                        // game state, in which the crab pot has been
                        // removed from the player's inventory, but
                        // hasn't yet appeared on the beach.  In that
                        // case, we may erroneously start moving
                        // toward Willy's shop to buy another crab
                        // pot.
                        game_state
                            .get_room("Beach")
                            .map(|beach| {
                                beach
                                    .objects
                                    .iter()
                                    .filter(|obj| {
                                        obj.kind.as_crab_pot().is_some()
                                    })
                                    .count()
                            })
                            .unwrap_or(0)
                            != num_crab_pots
                    })
                    .into());
            }
        }

        // Since we need to return here later, prefer placement near
        // the Beach's entrance, rather than the usual prioritization
        // of locations near the player.
        let search_from = Vector::new(38, 0);
        let opt_placement = beach
            .pathfinding(&game_state.statics)
            .include_border(true)
            .iter_dijkstra_forward(search_from)
            .map(|(tile, _)| tile)
            .filter(|&tile| {
                beach.water_tiles.is_set(tile) && beach.blocked.is_set(tile)
            })
            .find(|&tile| {
                missing_items.contains(&predictor.predict(beach, tile).id)
            });
        if let Some(tile) = opt_placement {
            return Ok(
                UseItemOnTile::new(ItemId::CRAB_POT, "Beach", tile).into()
            );
        }

        todo!(
            "Would like [{}]",
            missing_items
                .iter()
                .map(|id| format!(
                    "{}",
                    (*id)
                        .clone()
                        .with_count(1)
                        .pretty_print(&game_state.statics.object_data)
                ))
                .join(", ")
        )
    }
}
