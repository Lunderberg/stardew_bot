use std::collections::BTreeSet;

use geometry::{CardinalDirection, Direction, TileSet, Vector};
use itertools::Itertools as _;

use crate::Error;
use game_state::{
    GameState, Location, ObjectKind, ResourceClumpKind, StaticState, TileMap,
    WarpKind,
};

#[derive(Debug, Clone)]
pub struct Pathfinding<'a> {
    statics: &'a StaticState,
    location: &'a Location,

    /// The allowed movement types for the player to make.
    movement_rules: MovementRules,

    /// How per-tile movement costs should be computed.
    cost_rules: TileCostRules,
}

pub struct GlobalPathfinding<'gs> {
    /// The full game state.  Used to access location data (for object
    /// presence) and static data (for crop trellis use) when
    /// determining local movement costs.
    game_state: &'gs GameState,

    /// The movement rules to follow.
    movement_rules: MovementRules,

    /// How per-tile movement costs should be computed.
    cost_rules: TileCostRules,
}

#[derive(Debug, Clone, Copy)]
pub enum MovementKind {
    /// Only allow movement by in cardinal directions.
    Cardinal,

    /// Allow movement along unblocked diagonals.  This requires both
    /// off-diagonal tiles to be clear, as the player's bounding box
    /// will intersect with those tiles during the movement.  For
    /// example, to move from NW to SE, the tiles to NE and SW must be
    /// clear.
    UnblockedDiagonals,

    /// Allow movement by walking along unblocked diagonals, and by
    /// performing chair jumps.
    ChairJump,
}

/// Rules from which to determine the costs of moving through a tile.
///
/// These are set by the caller, and then applied to a given location.
#[derive(Debug, Clone)]
struct TileCostRules {
    /// If `Some(cost)`, allow walking through tiles that contain
    /// small stone debris, with an additional penalty as specified.
    /// If `None`, do not allow walking through tiles that contain
    /// small stones.
    clear_stone: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain 2x2
    /// boulders on the farm, with an additional penalty as specified.
    /// If `None`, do not allow walking through tiles that contain 2x2
    /// boulders.
    ///
    /// This applies specifically to boulders outside of the mines,
    /// which require an iron pickaxe.  See `clear_mine_boulders` for
    /// clearing of boulders in the mine, as those can be broken using
    /// a regular pickaxe.
    clear_boulders: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain 2x2
    /// boulders in the mines, with an additional penalty as
    /// specified.  If `None`, do not allow walking through tiles that
    /// contain 2x2 boulders.
    ///
    /// This applies specifically to boulders in the mines, which can
    /// be broken using a regular pickaxe.  See `clear_boulders` for
    /// clearing of boulders on the farm, which require an iron
    /// pickaxe.
    clear_mine_boulders: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain wood
    /// debris/twigs, with an additional penalty as specified.  If
    /// `None`, do not allow walking through tiles that contain wood
    /// debris/twigs.
    clear_wood: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain 2x2
    /// stumps, with an additional penalty as specified.  If `None`,
    /// do not allow walking through tiles that contain 2x2 stumps.
    clear_stumps: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain
    /// breakable objects (fiber/weeds on the farm, barrels in the
    /// mines), with an additional penalty as specified.  If `None`,
    /// do not allow walking through tiles that contain breakable
    /// objects.
    clear_breakables: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain
    /// forageable objects (flowers/leeks/etc), with an additional
    /// penalty as specified.  If `None`, do not allow walking through
    /// tiles that contain forageable objects.
    clear_forage: Option<u64>,

    /// If `Some(cost)`, allow walking through tiles that contain
    /// trees, with an additional penalty as specified.  If `None`, do
    /// not allow walking through tiles that contain trees.
    clear_trees: Option<u64>,

    /// The additional cost associated with moving through a tile that
    /// contains grass.
    grass_penalty: u64,

    /// If `Some(cost)`, allow walking through tiles that contain
    /// craftable objects (e.g. scarecrows, sprinklers), with an
    /// additional penalty as specified.  If `None`, do not allow
    /// walking through tiles that contain craftable objects.
    clear_craftables: Option<u64>,

    /// If true, treat NPCs as obstacles to be avoided.  If false,
    /// ignore NPCs while pathfinding.
    avoid_npcs: bool,

    /// If `Some(cost)`, impose a penalty for walking on tiles
    /// adjacent to an NPC.  Defaults to `Some(0)`.
    npc_proximity_cost: Option<u64>,
}

/// Computed costs and allowed movements through a tile.
#[derive(Debug, Clone, Copy)]
struct TileCosts {
    /// Additional traversal costs for the tile.  Should be relative
    /// to the cost of walking across a single tile, which is defined
    /// to be 1000.
    ///
    /// If `None`, the tile will be not used for the path.
    cost: Option<u64>,

    /// True if a chair can be placed down on the tile, false
    /// otherwise.
    chairable: bool,

    /// True if the tile can be used when standing up from a chair.
    stand_up_target: bool,
}

/// Which rules to apply when determining potential paths between
/// tiles.
#[derive(Debug, Clone, Copy)]
struct MovementRules {
    /// The allowed movement types for the player to make.
    kind: MovementKind,

    /// If true, results will allow the final tile of a path to be on
    /// an unreachable tile.  If false, the final tile of a path must
    /// not be blocked.
    ///
    /// Including the border is useful when identifying tiles on which
    /// a tool may be used, where the player only needs to stand next
    /// to the final tile.  Excluding the border is useful when
    /// identifying tiles on which the player may stand.
    include_border: bool,

    /// When including the border, used to determine which tiles along
    /// the border are valid.  If `require_clear_diagonal_to_border`
    /// is false, the diagonal movement to reach the border (e.g. a
    /// tool swing) does not require a clear path.  If
    /// `require_clear_diagonal_to_border` is true, the diagonal
    /// movement to reach the border (e.g. a weapon swing) must be
    /// clear.
    require_clear_diagonal_to_border: bool,
}

/// The computed costs to travel on each tile within a room.
#[derive(Debug, Clone)]
struct LocalMovement {
    /// Per-tile information relevant to pathfinding.  Determines
    /// which movement options can legally be used, and whether
    /// passing through the tile should be penalized.
    map: TileMap<TileCosts>,

    /// The movement rules to follow.
    movement_rules: MovementRules,

    /// The direction in which the search proceeds.  Used to determine
    /// which chair-jumps are allowed, since they are not symmetric
    /// under time reversal.
    ///
    /// TODO: Should this be part of `MovementRules`?
    search_dir: SearchDirection,
}

/// Movement that may be taken by the bot as part of pathfinding
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PathStep {
    /// The chair jump that should be performed.  This is the
    /// preferred method of movement, as in-game time doesn't pass
    /// when sitting down or standing up.
    Chair(ChairJump),

    /// The direction that may be walked.
    Walk(Direction),
}

/// A chair-jump that should be performed as part of moving between
/// two locations.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ChairJump {
    /// The tile on which the chair should be placed.  Must be
    /// currently open, and adjacent to the tile the player is on.
    pub chair_tile: Vector<isize>,

    /// The direction the chair should be facing when placed.
    pub facing: CardinalDirection,
}

struct IterDijkstra {
    /// Which tiles have been completed in this search
    finished: TileMap<bool>,

    /// Sorted set of upcoming tiles to visit
    to_visit: BTreeSet<DijkstraEntry>,

    movement: LocalMovement,
}

#[derive(Debug, Clone, Copy)]
struct WarpInfo {
    location: Vector<isize>,
    i_target_room: usize,
    target_location: Vector<isize>,
}

struct GlobalInfoPerRoom {
    local: LocalMovement,
    warps: Vec<WarpInfo>,
    finished: TileMap<bool>,
}

struct IterDijkstraGlobal<'gs> {
    settings: GlobalPathfinding<'gs>,

    /// The local movement rules.  Expanded only when needed for a
    /// given room.
    ///
    /// Initialized with `None` in each value,
    local: Vec<Option<GlobalInfoPerRoom>>,

    /// Sorted set of upcoming tiles to visit
    to_visit: BTreeSet<DijkstraEntry>,

    /// The direction in which the search proceeds.  Used to determine
    /// which chair-jumps are allowed, since they are not symmetric
    /// under time reversal.
    ///
    /// TODO: Should this be part of `MovementRules`?
    search_dir: SearchDirection,
}

/// Tracking for points during A* search.
///
/// Implements `Eq` and `Ord`, with comparisons based solely on the
/// `dist_plus_heuristic` and `tile` fields.  This allows them to be
/// used as entries in a `std::collection::BTreeSet`, ordered by
/// priority, with the tile's location as a tie-breaker.
struct AStarEntry {
    /// The distance from the initial point to the current tile, plus
    /// the heurstic from the current tile to the goal tile.
    dist_plus_heuristic: u64,
    tile: Vector<isize>,
    dist: u64,
    dir: Option<Direction>,
    should_propagate: bool,
}

/// Tracking for points during Dijkstra search.
///
/// Implements `Eq` and `Ord`, with comparisons based solely on the
/// `dist`, `room_index`, and `tile` fields.  This allows them to be
/// used as entries in a `std::collection::BTreeSet`, ordered by
/// priority, with the tile's location as a tie-breaker.
#[derive(Debug, PartialEq, Eq)]
struct DijkstraEntry {
    /// The index of the room in which this entry occurs.  For local
    /// searches, will always be zero.
    room_index: usize,

    /// The tile
    tile: Vector<isize>,

    /// The distance from the initial point to the current tile.
    dist: u64,

    /// The step taken to reach this tile.  This is always the step
    /// that the player would need to take, regardless of whether
    /// using forward iteration starting at the player's location, or
    /// using backward iteration starting at the goal location.
    step: Option<PathStep>,

    /// If true, then the player can stand on this tile, and so paths
    /// may contain this as an intermediate.  If false, then the
    /// player cannot stand on this tile.  This may only be true when
    /// `include_border` is set, as that allows the search to
    /// terminate at a tile that the player may interact with, but may
    /// not stand on.
    should_propagate: bool,
}

/// The direction in which movement options should be searched.
///
/// If walking between two points, forward searches (player to goal)
/// and reverse searches (goal to player) are equivalent.  However,
/// chair jumps allow movement in both cardinal and diagonal
/// directions when sitting down, but only allow movement in cardinal
/// directions when standing up.  Therefore, the iteration must be
/// aware of whether the search is starting from the player or
/// starting from the goal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SearchDirection {
    /// Iterate forward, from the player's position to a goal location.
    Forward,

    /// Iterate backwards, from a goal location toward the player's location.
    Reverse,
}

/// Internal implementation, provide a lower bound on the distance
/// between two tiles.
fn heuristic_between_points(a: Vector<isize>, b: Vector<isize>) -> u64 {
    let offset = (a - b).map(|x| x.unsigned_abs() as u64);

    let min = offset.right.min(offset.down);
    let max = offset.right.max(offset.down);

    let diagonal_movements = min;
    let cardinal_movements = max - min;
    1414 * diagonal_movements + 1000 * cardinal_movements
}

impl<'a> Pathfinding<'a> {
    pub fn new(location: &'a Location, statics: &'a StaticState) -> Self {
        Pathfinding {
            location,
            statics,
            movement_rules: MovementRules {
                kind: MovementKind::UnblockedDiagonals,
                include_border: false,
                require_clear_diagonal_to_border: false,
            },
            cost_rules: TileCostRules {
                clear_stone: None,
                clear_boulders: None,
                clear_mine_boulders: None,
                clear_wood: None,
                clear_stumps: None,
                clear_breakables: None,
                clear_forage: None,
                clear_trees: None,
                grass_penalty: 100,
                clear_craftables: None,
                avoid_npcs: true,
                npc_proximity_cost: Some(0),
            },
        }
    }

    pub fn forbid_diagonals(self) -> Self {
        Self {
            movement_rules: MovementRules {
                kind: MovementKind::Cardinal,
                ..self.movement_rules
            },
            ..self
        }
    }

    pub fn allow_chair_jump(self, allow_chair_jump: bool) -> Self {
        Self {
            movement_rules: MovementRules {
                kind: if allow_chair_jump {
                    MovementKind::ChairJump
                } else {
                    MovementKind::UnblockedDiagonals
                },
                ..self.movement_rules
            },

            ..self
        }
    }

    pub fn stone_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stone: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn mine_boulder_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_mine_boulders: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn wood_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_wood: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    #[allow(dead_code)]
    pub fn stump_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stumps: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn clear_breakables(self, clear_breakables: bool) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_breakables: clear_breakables.then(|| 0),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn breakable_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_breakables: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    #[allow(dead_code)]
    pub fn forage_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_forage: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn tree_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_trees: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn do_not_clear_trees(self) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_trees: None,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn grass_movement_cost(self, grass_penalty: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                grass_penalty,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn craftable_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_craftables: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn ignoring_small_obstacles(self) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stone: Some(0),
                clear_wood: Some(0),
                clear_breakables: Some(0),
                clear_forage: Some(0),
                clear_trees: Some(0),
                clear_craftables: Some(0),
                grass_penalty: 0,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn ignoring_obstacles(self) -> Self {
        let self_ = self.ignoring_small_obstacles();
        Self {
            cost_rules: TileCostRules {
                clear_boulders: Some(0),
                clear_mine_boulders: Some(0),
                clear_wood: Some(0),
                clear_stumps: Some(0),
                ..self_.cost_rules
            },
            ..self_
        }
    }

    pub fn avoid_npcs(self, avoid_npcs: bool) -> Self {
        Self {
            cost_rules: TileCostRules {
                avoid_npcs,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn npc_proximity_cost(self, npc_proximity_cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                npc_proximity_cost: Some(npc_proximity_cost),
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn include_border(self, include_border: bool) -> Self {
        Self {
            movement_rules: MovementRules {
                include_border,
                ..self.movement_rules
            },
            ..self
        }
    }

    pub fn require_clear_diagonal_to_border(
        self,
        require_clear_diagonal_to_border: bool,
    ) -> Self {
        Self {
            movement_rules: MovementRules {
                require_clear_diagonal_to_border,
                ..self.movement_rules
            },
            ..self
        }
    }

    fn local_movement(&self, search_dir: SearchDirection) -> LocalMovement {
        let map = self.cost_rules.tile_costs(self.location, self.statics);

        LocalMovement {
            map,
            movement_rules: self.movement_rules.clone(),
            search_dir,
        }
    }

    pub fn walkable(&self) -> TileMap<bool> {
        self.local_movement(SearchDirection::Forward).walkable()
    }

    pub fn clear(&self) -> TileMap<bool> {
        self.local_movement(SearchDirection::Forward).clear()
    }

    pub fn reachable(&self, initial: Vector<isize>) -> TileMap<bool> {
        self.local_movement(SearchDirection::Forward)
            .reachable(initial)
    }

    pub fn distances_forward(
        &self,
        initial: impl TileSet,
    ) -> TileMap<Option<u64>> {
        self.distances(initial, SearchDirection::Forward)
    }

    pub fn distances_reverse(
        &self,
        goal: impl TileSet,
    ) -> TileMap<Option<u64>> {
        self.distances(goal, SearchDirection::Reverse)
    }

    fn distances(
        &self,
        tiles: impl TileSet,
        search_dir: SearchDirection,
    ) -> TileMap<Option<u64>> {
        let mut distances = self.location.blocked.map(|_| None);

        self.local_movement(search_dir)
            .iter_dijkstra(tiles)
            .for_each(|(tile, dist)| {
                assert!(distances[tile].is_none());
                distances[tile] = Some(dist / 1000);
            });

        distances
    }

    pub fn scaled_distances(
        &self,
        initial: impl TileSet,
    ) -> TileMap<Option<u64>> {
        let mut distances = self.location.blocked.map(|_| None);

        self.iter_dijkstra_entries(initial, SearchDirection::Forward)
            .for_each(|entry| {
                assert!(distances[entry.tile].is_none());
                distances[entry.tile] = Some(entry.dist);
            });

        distances
    }

    pub fn traveling_salesman(&self, points: &[Vector<isize>]) -> Vec<usize> {
        let distance_matrix: Vec<u64> = points
            .iter()
            .flat_map(|from| {
                let dist_map = self.scaled_distances(*from);
                points.iter().map(move |to| {
                    dist_map
                        .get_opt(*to)
                        .cloned()
                        .expect("All points should be reachable")
                })
            })
            .collect();
        let n = points.len();
        let get_dist =
            |i: usize, j: usize| -> u64 { distance_matrix[j * n + i] };

        let mut path: Vec<usize> = (0..n).collect();
        // Initial greedy path
        for i in 1..(n - 1) {
            let prev = path[i - 1];
            let j = (i..(n - 1))
                .min_by_key(|j| get_dist(prev, path[*j]))
                .expect("At least one point exists");
            path.swap(i, j);
        }

        for _ in 0..3 {
            // Check pairs of edges, and see whether reversing the
            // path between those edges would be beneficial.  (N^2
            // for number of edges, typically 30-ish pieces of
            // clay to pick up.)
            //
            // Technically, I'd then repeat the pairwise checks
            // until converged, but I want an upper bound on the
            // compute time, so I limit it to 3 passes.  In
            // practice, it seems to finish after 1-2 passes
            // anyways.
            //
            // This takes longer to plan than just walking toward
            // the closest piece of clay, but only for the first
            // frame of the bot.  Spending the extra 20-25 ms to
            // plan the route does miss a few frames, but makes
            // the overall collection be much consistently faster.
            let mut made_swap = false;

            for i in 1..(n - 2) {
                for j in (i + 1)..(n - 1) {
                    // Before: A - B - (mid) - C - D
                    // After: A - C - (mid reversed) - B - D

                    let a = path[i - 1];
                    let b = path[i];
                    let c = path[j];
                    let d = path[j + 1];
                    let before = get_dist(a, b) + get_dist(c, d);
                    let after = get_dist(a, c) + get_dist(b, d);
                    if after < before {
                        path[i..=j].reverse();
                        made_swap = true;
                    }
                }
            }

            if !made_swap {
                break;
            }
        }

        path
    }

    /// Given a target location, return the direction to travel from
    ///
    /// Interrupts are often location-dependent, such as triggering
    /// when the player is within range of a forageable item, and so
    /// `LocalMovementGoal` is often interrupted.  When resumed, the
    /// player may be in a different location than when interrupted,
    /// so any waypoint-based method may have out-of-date waypoints.
    /// Using a direction map allows the local pathfinding to resume
    /// without interruption when this occurs.
    pub fn direction_map(
        &self,
        target: impl TileSet + Copy,
    ) -> TileMap<PathStep> {
        let mut map: TileMap<Option<PathStep>> =
            self.location.blocked.map(|_| None);

        for entry in
            self.iter_dijkstra_entries(target, SearchDirection::Reverse)
        {
            if let Some(step) = entry.step {
                map[entry.tile] = Some(step);
            }
        }

        map.imap(|tile, opt_step| {
            opt_step.unwrap_or_else(|| {
                let offset = target
                    .iter()
                    .map(|target_tile| target_tile - tile)
                    .min_by_key(|offset| offset.mag2())
                    .expect("Must have at least one target tile");
                PathStep::Walk(offset.closest_direction())
            })
        })
    }

    pub fn path_between(
        &self,
        initial: Vector<isize>,
        goal: impl TileSet + Copy,
    ) -> Result<Vec<Vector<isize>>, Error> {
        self.local_movement(SearchDirection::Forward).path_between(
            initial,
            goal,
            &self.location.name,
        )
    }

    fn iter_dijkstra_entries(
        &self,
        initial: impl TileSet,
        search_dir: SearchDirection,
    ) -> impl Iterator<Item = DijkstraEntry> {
        self.local_movement(search_dir)
            .iter_dijkstra_entries(initial)
    }

    /// Starting from the specified tiles, iterate through all
    /// reachable tiles.
    ///
    /// This should be used when starting at the player's location and
    /// searching forward.  For starting at the goal location, use
    /// `iter_dijkstra_reverse`.
    pub fn iter_dijkstra_forward<'b, 'c, 'd>(
        &'b self,
        initial: impl TileSet,
    ) -> impl Iterator<Item = (Vector<isize>, u64)> {
        self.local_movement(SearchDirection::Forward)
            .iter_dijkstra(initial)
    }

    /// Starting from the specified tiles, iterate through all
    /// reachable tiles.
    ///
    /// This should be used when starting at the goal location and
    /// searching backward toward the player.  For starting at the
    /// player location, use `iter_dijkstra_forward`.
    pub fn iter_dijkstra_reverse<'b, 'c, 'd>(
        &'b self,
        goal: impl TileSet,
    ) -> impl Iterator<Item = (Vector<isize>, u64)> {
        self.local_movement(SearchDirection::Reverse)
            .iter_dijkstra(goal)
    }
}

impl<'gs> GlobalPathfinding<'gs> {
    pub fn new(game_state: &'gs GameState) -> Self {
        Self {
            game_state,
            movement_rules: MovementRules {
                kind: MovementKind::UnblockedDiagonals,
                include_border: false,
                require_clear_diagonal_to_border: false,
            },
            cost_rules: TileCostRules {
                clear_stone: None,
                clear_boulders: None,
                clear_mine_boulders: None,
                clear_wood: None,
                clear_stumps: None,
                clear_breakables: None,
                clear_forage: None,
                clear_trees: None,
                grass_penalty: 100,
                clear_craftables: None,
                avoid_npcs: true,
                npc_proximity_cost: Some(0),
            },
        }
    }

    pub fn forbid_diagonals(self) -> Self {
        Self {
            movement_rules: MovementRules {
                kind: MovementKind::Cardinal,
                ..self.movement_rules
            },
            ..self
        }
    }

    pub fn allow_chair_jump(self) -> Self {
        Self {
            movement_rules: MovementRules {
                kind: MovementKind::ChairJump,
                ..self.movement_rules
            },

            ..self
        }
    }

    pub fn stone_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stone: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn mine_boulder_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_mine_boulders: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn wood_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_wood: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    #[allow(dead_code)]
    pub fn stump_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stumps: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn clear_breakables(self, clear_breakables: bool) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_breakables: clear_breakables.then(|| 0),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn breakable_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_breakables: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    #[allow(dead_code)]
    pub fn forage_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_forage: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn tree_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_trees: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }
    pub fn do_not_clear_trees(self) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_trees: None,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn grass_movement_cost(self, grass_penalty: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                grass_penalty,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn craftable_clearing_cost(self, cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_craftables: Some(cost),
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn ignoring_small_obstacles(self) -> Self {
        Self {
            cost_rules: TileCostRules {
                clear_stone: Some(0),
                clear_wood: Some(0),
                clear_breakables: Some(0),
                clear_forage: Some(0),
                clear_trees: Some(0),
                clear_craftables: Some(0),
                grass_penalty: 0,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn ignoring_obstacles(self) -> Self {
        let self_ = self.ignoring_small_obstacles();
        Self {
            cost_rules: TileCostRules {
                clear_boulders: Some(0),
                clear_mine_boulders: Some(0),
                clear_wood: Some(0),
                clear_stumps: Some(0),
                ..self_.cost_rules
            },
            ..self_
        }
    }

    pub fn avoid_npcs(self, avoid_npcs: bool) -> Self {
        Self {
            cost_rules: TileCostRules {
                avoid_npcs,
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn npc_proximity_cost(self, npc_proximity_cost: u64) -> Self {
        Self {
            cost_rules: TileCostRules {
                npc_proximity_cost: Some(npc_proximity_cost),
                ..self.cost_rules
            },
            ..self
        }
    }

    pub fn include_border(self, include_border: bool) -> Self {
        Self {
            movement_rules: MovementRules {
                include_border,
                ..self.movement_rules
            },
            ..self
        }
    }

    fn iter_dijkstra_entries(
        self,
        initial_room: &str,
        initial: impl TileSet,
        search_dir: SearchDirection,
    ) -> Result<impl Iterator<Item = DijkstraEntry> + 'gs, Error> {
        let local = self.game_state.locations.iter().map(|_| None).collect();
        let room_index = self
            .game_state
            .locations
            .iter()
            .position(|loc| loc.name == initial_room)
            .ok_or_else(|| Error::UnknownRoom(initial_room.into()))?;

        let to_visit = initial
            .iter()
            .map(|tile| DijkstraEntry {
                room_index,
                tile,
                dist: 0,
                step: None,
                should_propagate: true,
            })
            .collect();
        Ok(IterDijkstraGlobal {
            settings: self,
            local,
            to_visit,
            search_dir,
        })
    }

    /// Starting from the specified tiles, iterate through all
    /// reachable tiles.
    ///
    /// This should be used when starting at the player's location and
    /// searching forward.  For starting at the goal location, use
    /// `iter_dijkstra_reverse`.
    pub fn iter_dijkstra_forward(
        self,
        initial_room: &str,
        initial: impl TileSet,
    ) -> Result<impl Iterator<Item = ((usize, Vector<isize>), u64)> + 'gs, Error>
    {
        self.iter_dijkstra_entries(
            initial_room,
            initial,
            SearchDirection::Forward,
        )
        .map(|iter| {
            iter.map(|entry| ((entry.room_index, entry.tile), entry.dist))
        })
    }
}

impl PathStep {
    pub fn chair_jump(&self) -> Option<ChairJump> {
        match self {
            PathStep::Chair(chair_jump) => Some(*chair_jump),
            _ => None,
        }
    }
}

impl TileCostRules {
    /// An iterator of (tile,movement_cost)
    ///
    /// Each element specifies a tile, and an update to the movement
    /// cost required for passing through a tile.  If any update is
    /// `None`, then that tile is impassable.
    fn movement_cost_component<'a>(
        &'a self,
        loc: &'a Location,
        statics: &'a StaticState,
    ) -> impl Iterator<Item = (Vector<isize>, TileCosts)> + 'a {
        // Handle tiles that are not passable, even with an additional
        // movement cost.
        let iter_blocked = loc
            .blocked
            .iter()
            .filter(|(_, b)| **b)
            .map(|(tile, _)| tile);

        let iter_bush = loc.iter_bush_tiles();

        let iter_furniture = loc
            .furniture
            .iter()
            .filter(|piece| !piece.is_walkable())
            .flat_map(|piece| piece.shape.iter_points());

        let iter_buildings = loc.iter_building_tiles();

        let iter_unwalkable = std::iter::empty()
            .chain(iter_blocked)
            .chain(iter_bush)
            .chain(iter_furniture)
            .chain(iter_buildings)
            .map(|tile| (tile, TileCosts::blocked()));

        let iter_npcs = loc
            .characters
            .iter()
            .chain(
                loc.current_event
                    .iter()
                    .flat_map(|event| event.characters.iter()),
            )
            .filter(|_| self.avoid_npcs)
            .filter(|character| !character.is_monster())
            .map(|character| character.tile())
            .flat_map(|tile| {
                let npc_tile =
                    self.avoid_npcs.then(|| (tile, TileCosts::blocked()));
                let npc_region = tile.iter_nearby().map(|adj| {
                    (
                        adj,
                        TileCosts {
                            cost: self.npc_proximity_cost,
                            chairable: true,
                            stand_up_target: true,
                        },
                    )
                });
                npc_tile.into_iter().chain(npc_region)
            });

        // Handle tiles that may be passable, but with an additional
        // movement cost.
        let iter_clumps = loc.resource_clumps.iter().flat_map(|clump| {
            let cost = match &clump.kind {
                ResourceClumpKind::Stump => self.clear_stumps,
                ResourceClumpKind::Boulder => self.clear_boulders,
                ResourceClumpKind::MineBoulder => self.clear_mine_boulders,
                _ => None,
            };
            clump.shape.iter_points().map(move |tile| {
                (
                    tile,
                    TileCosts {
                        cost,
                        chairable: true,
                        stand_up_target: true,
                    },
                )
            })
        });

        let iter_obj = loc.objects.iter().map(|obj| {
            let cost = match &obj.kind {
                ObjectKind::Stone(_) => self.clear_stone,
                ObjectKind::Wood => self.clear_wood,
                ObjectKind::Fiber | ObjectKind::MineBarrel => {
                    self.clear_breakables
                }
                ObjectKind::Tree(tree) if tree.growth_stage > 0 => {
                    self.clear_trees
                }
                ObjectKind::Grass => Some(self.grass_penalty),

                ObjectKind::CraftingMachine(_)
                | ObjectKind::Sprinkler(_)
                | ObjectKind::Scarecrow => self.clear_craftables,

                other if other.is_walkable(statics) => {
                    // Can walk on this tile without penalty (e.g. a
                    // rug on the floor)
                    Some(0)
                }
                other if other.is_forage() => self.clear_forage,
                _ => None,
            };

            (
                obj.tile,
                TileCosts {
                    cost,
                    chairable: true,
                    stand_up_target: true,
                },
            )
        });

        let iter_no_stand_up = {
            let iter_warps = loc
                .warps
                .iter()
                .filter(|warp| matches!(warp.kind, WarpKind::Automatic))
                .map(|warp| warp.location)
                .flat_map(|tile| {
                    Direction::VALUES
                        .into_iter()
                        .map(|dir| dir.offset())
                        .chain([Vector::zero()])
                        .map(move |offset| tile + offset)
                });
            let iter_obstructed = loc.iter_obstructed_tiles(statics);

            std::iter::empty()
                .chain(iter_warps)
                .chain(iter_obstructed)
                .map(|tile| {
                    (
                        tile,
                        TileCosts {
                            cost: Some(0),
                            chairable: false,
                            stand_up_target: false,
                        },
                    )
                })
        };

        let iter_no_chair = {
            let no_furniture = loc.no_furniture.iter_true();
            let near_buildings = loc.buildings.iter().flat_map(|building| {
                let below_farmhouse_door = (building.kind == "Farmhouse")
                    .then(|| building.shape.top_left + Vector::new(5, 5));
                building.shape.iter_points().chain(below_farmhouse_door)
            });
            let iter_obj = loc
                .objects
                .iter()
                .filter(|obj| match &obj.kind {
                    ObjectKind::ArtifactSpot | ObjectKind::SeedSpot => true,
                    ObjectKind::HoeDirt(dirt) => dirt.crop.is_some(),
                    ObjectKind::Tree(_) => true,
                    _ => false,
                })
                .map(|obj| obj.tile);
            std::iter::empty()
                .chain(no_furniture)
                .chain(near_buildings)
                .chain(iter_obj)
                .map(|tile| {
                    (
                        tile,
                        TileCosts {
                            cost: Some(0),
                            chairable: false,
                            stand_up_target: true,
                        },
                    )
                })
        };

        std::iter::empty()
            .chain(iter_unwalkable)
            .chain(iter_clumps)
            .chain(iter_obj)
            .chain(iter_npcs)
            .chain(iter_no_stand_up)
            .chain(iter_no_chair)
    }

    fn tile_costs(
        &self,
        location: &Location,
        statics: &StaticState,
    ) -> TileMap<TileCosts> {
        // Collect all the tile costs into a single TileMap
        let is_mineshaft = location.mineshaft_details.is_some();
        let mut map = location.blocked.map(|_| TileCosts {
            chairable: !is_mineshaft,
            ..TileCosts::open()
        });

        self.movement_cost_component(location, statics).for_each(
            |(tile, component)| {
                if let Some(details) = map.get_mut(tile) {
                    details.cost = match (details.cost, component.cost) {
                        (None, _) | (_, None) => None,
                        (Some(a), Some(b)) => {
                            // Add the two costs together, as some objects can
                            // coexist on the same tile.  For example, a stone
                            // that has grass underneath it.
                            Some(a + b)
                        }
                    };

                    details.stand_up_target =
                        details.stand_up_target && component.stand_up_target;
                    details.chairable =
                        details.chairable && component.chairable;
                }
            },
        );

        map
    }
}

impl TileCosts {
    fn blocked() -> Self {
        Self {
            cost: None,
            chairable: false,
            stand_up_target: false,
        }
    }

    fn open() -> Self {
        Self {
            cost: Some(0),
            chairable: true,
            stand_up_target: true,
        }
    }
}

impl LocalMovement {
    pub fn walkable(&self) -> TileMap<bool> {
        self.map.map(|details| details.cost.is_some())
    }

    pub fn clear(&self) -> TileMap<bool> {
        self.map.map(|details| details.cost == Some(0))
    }

    pub fn reachable(&self, initial: Vector<isize>) -> TileMap<bool> {
        let mut reachable = self.map.map(|_| false);
        if reachable.in_bounds(initial) {
            reachable[initial] = true;
        }

        let mut to_visit = vec![initial];
        while let Some(tile) = to_visit.pop() {
            // Technically not all directions are accessible by chair
            // jumps in all cases, but it's a close enough
            // approximation for now.
            for dir in Direction::iter() {
                let adj = tile + dir.offset();
                if !reachable.is_unset(adj) {
                    continue;
                }

                let (walkable, chairable) = {
                    let tile_details = &self.map[adj];
                    (tile_details.cost.is_some(), tile_details.chairable)
                };

                if !dir.is_cardinal() && !chairable {
                    // But if we're moving diagonally, at least make
                    // sure that the diagonal movement allows chair
                    // placement.
                    continue;
                }

                if walkable && (dir.is_cardinal() || chairable) {
                    // The player may move from `tile` to `adj`.
                    // Therefore `adj` is reachable, and other tiles
                    // may be reachable through it.
                    reachable[adj] = true;
                    to_visit.push(adj);
                } else if self.movement_rules.include_border {
                    let is_valid = dir.is_cardinal()
                        || !self
                            .movement_rules
                            .require_clear_diagonal_to_border
                        || [
                            Vector::new(dir.offset().right, 0),
                            Vector::new(0, dir.offset().down),
                        ]
                        .into_iter()
                        .map(|partial| tile + partial)
                        .all(|off_diagonal| {
                            self.map
                                .get(off_diagonal)
                                .map(|tile_details| tile_details.cost.is_some())
                                .unwrap_or(false)
                        });
                    if is_valid {
                        // The player may not walk onto this tile, but can
                        // interact with it, and we are checking
                        // reachability for interactions.  Therefore,
                        // `adj` is reachable, but other tiles should not
                        // be transitively searched through it.
                        reachable[adj] = true;
                    }
                }
            }
        }

        reachable
    }

    fn path_between(
        &self,
        initial: Vector<isize>,
        goal: impl TileSet + Copy,
        room_name: &str,
    ) -> Result<Vec<Vector<isize>>, Error> {
        let mut best: TileMap<Option<(u64, Option<Direction>)>> =
            TileMap::empty(self.map.width() + 2, self.map.height() + 2);

        let get_heuristic = |tile: Vector<isize>| -> u64 {
            goal.iter()
                .map(|goal_tile| heuristic_between_points(goal_tile, tile))
                .min()
                .unwrap()
        };

        let mut to_visit = BTreeSet::<AStarEntry>::new();
        to_visit.insert(AStarEntry {
            dist_plus_heuristic: get_heuristic(initial),
            tile: initial,
            dist: 0,
            dir: None,
            should_propagate: true,
        });
        // Offset between the actual tile position and the tile
        // position in the `best` map, because often the goal tile map
        // be one unit outside of the map boundary (e.g. Warp
        // locations to adjacent screens).
        let best_tile_offset = Vector::<isize>::new(1, 1);

        let mut opt_final_tile: Option<Vector<isize>> = None;

        while let Some(visiting) = to_visit.pop_first() {
            assert!(
                best.in_bounds(visiting.tile + best_tile_offset),
                "Tile {} is out of bounds for location '{}'",
                visiting.tile,
                room_name,
            );
            let is_best = best[visiting.tile + best_tile_offset]
                .map(|(prev, _)| visiting.dist_plus_heuristic <= prev)
                .unwrap_or(true);
            if !is_best {
                continue;
            }

            let tile = visiting.tile;
            best[tile + best_tile_offset] =
                Some((visiting.dist_plus_heuristic, visiting.dir));

            let tolerance = if visiting.should_propagate { 1 } else { 0 };
            if goal.iter().any(|goal_tile| {
                visiting.tile.chessboard_dist(goal_tile) <= tolerance
            }) {
                opt_final_tile = Some(visiting.tile);
                break;
            }

            let iter_dir = Direction::iter()
                .filter(|_| visiting.should_propagate)
                .filter(|dir| match self.movement_rules.kind {
                    MovementKind::Cardinal => dir.is_cardinal(),
                    _ => true,
                });

            for dir in iter_dir {
                let offset = dir.offset();
                let new_tile = tile + offset;

                let check_tile = |tile: Vector<isize>| -> bool {
                    self.map
                        .get(tile)
                        .and_then(|details| details.cost)
                        .is_some()
                };

                let is_walkable = check_tile(new_tile);
                let is_valid_path = if dir.is_cardinal() {
                    is_walkable
                } else {
                    is_walkable
                        && check_tile(tile + Vector::new(0, offset.down))
                        && check_tile(tile + Vector::new(offset.right, 0))
                };

                if !(is_valid_path
                    || (self.movement_rules.include_border && !is_walkable))
                {
                    // The player may not move to this tile, and we
                    // are looking for locations where the player may
                    // stand, not places where the player can reach
                    // with a tool.  Therefore, no further processing
                    // required for this Direction.
                    continue;
                }

                let tile_dist = if dir.is_cardinal() { 1000 } else { 1414 };
                let opt_additional_cost =
                    self.map.get(new_tile).and_then(|details| details.cost);
                let additional_cost = opt_additional_cost.unwrap_or(0);

                let new_dist = visiting.dist + tile_dist + additional_cost;
                let new_heuristic = get_heuristic(new_tile);
                let new_dist_plus_heuristic = new_dist + new_heuristic;

                let is_best = best[new_tile + best_tile_offset]
                    .map(|(prev, _)| new_dist_plus_heuristic < prev)
                    .unwrap_or(true);

                if is_best {
                    // This is the best known route to access the new tile.
                    best[new_tile + best_tile_offset] =
                        Some((new_dist_plus_heuristic, Some(dir)));

                    to_visit.insert(AStarEntry {
                        dist_plus_heuristic: new_dist_plus_heuristic,
                        tile: new_tile,
                        dist: new_dist,
                        dir: Some(dir),
                        should_propagate: is_valid_path,
                    });
                }
            }
        }

        let final_tile =
            opt_final_tile.ok_or_else(|| Error::NoRouteToTargets {
                room: room_name.to_string(),
                start: initial,
                goals: goal.iter().collect(),
            })?;

        let mut path: Vec<_> =
            std::iter::successors(Some(final_tile), |&path_tile| {
                let dir = best[path_tile + best_tile_offset]?.1?;
                Some(path_tile - dir.offset())
            })
            .collect();

        path.reverse();

        Ok(path)
    }

    fn iter_dijkstra_entries(
        self,
        initial_or_goal: impl TileSet,
    ) -> impl Iterator<Item = DijkstraEntry> {
        IterDijkstra {
            finished: self.map.map(|_| false),
            to_visit: initial_or_goal
                .iter()
                .map(|tile| DijkstraEntry {
                    room_index: 0,
                    dist: 0,
                    tile,
                    step: None,
                    should_propagate: true,
                })
                .collect(),
            movement: self,
        }
    }

    pub fn iter_dijkstra(
        self,
        tiles: impl TileSet,
    ) -> impl Iterator<Item = (Vector<isize>, u64)> {
        self.iter_dijkstra_entries(tiles)
            .map(|entry| (entry.tile, entry.dist))
    }

    fn iter_next_tile<'a>(
        &'a self,
        entry: &DijkstraEntry,
    ) -> impl Iterator<Item = DijkstraEntry> + 'a {
        let DijkstraEntry {
            room_index: prev_room,
            tile: prev_tile,
            dist: prev_dist,
            ..
        } = *entry;

        let is_tool_swing = prev_dist == 0
            && self.movement_rules.include_border
            && matches!(self.search_dir, SearchDirection::Reverse);

        let iter_walking = Direction::iter()
            .filter(|dir| match self.movement_rules.kind {
                MovementKind::Cardinal => dir.is_cardinal(),
                _ => true,
            })
            .filter(move |dir| {
                let offset = dir.offset();

                let check_tile = |tile: Vector<isize>| -> bool {
                    self.map
                        .get(tile)
                        .and_then(|details| details.cost)
                        .is_some()
                };

                let is_walkable = check_tile(prev_tile + offset);
                let clear_along_diagonals = dir.is_cardinal()
                    || (check_tile(prev_tile + Vector::new(0, offset.down))
                        && check_tile(
                            prev_tile + Vector::new(offset.right, 0),
                        ));
                let is_accessible = is_walkable && clear_along_diagonals;

                let include_border = self.movement_rules.include_border;
                let require_clear_diagonal_to_border =
                    self.movement_rules.require_clear_diagonal_to_border;
                is_accessible
                    || (is_tool_swing
                        && (clear_along_diagonals
                            || !require_clear_diagonal_to_border))
                    || (!is_walkable
                        && include_border
                        && (clear_along_diagonals
                            || !require_clear_diagonal_to_border))
            })
            .map(move |dir| {
                let new_tile = prev_tile + dir.offset();

                let tile_dist = if is_tool_swing {
                    10
                } else if dir.is_cardinal() {
                    1000
                } else {
                    1414
                };
                let opt_additional_cost =
                    self.map.get(new_tile).and_then(|details| details.cost);
                let additional_cost = opt_additional_cost.unwrap_or(0);

                let new_dist = prev_dist + tile_dist + additional_cost;

                let step = PathStep::Walk(match self.search_dir {
                    SearchDirection::Forward => dir,
                    SearchDirection::Reverse => dir.opposite(),
                });

                DijkstraEntry {
                    room_index: prev_room,
                    dist: new_dist,
                    tile: new_tile,
                    step: Some(step),
                    should_propagate: opt_additional_cost.is_some(),
                }
            });

        let iter_chair_jump = Direction::VALUES
            .into_iter()
            .cartesian_product(CardinalDirection::VALUES)
            .filter(move |_| !is_tool_swing)
            .filter(|_| {
                matches!(self.movement_rules.kind, MovementKind::ChairJump)
            })
            .filter(|(sit_down_dir, stand_up_dir)| {
                sit_down_dir.opposite() != *stand_up_dir
            })
            .map(move |(sit_down_dir, stand_up_dir)| {
                let (chair_tile, next_tile) = match self.search_dir {
                    SearchDirection::Forward => {
                        let initial_tile = prev_tile;
                        let chair_tile = initial_tile + sit_down_dir.offset();
                        let stand_up_tile = chair_tile + stand_up_dir.offset();
                        (chair_tile, stand_up_tile)
                    }
                    SearchDirection::Reverse => {
                        let stand_up_tile = prev_tile;
                        let chair_tile = stand_up_tile - stand_up_dir.offset();
                        let initial_tile = chair_tile - sit_down_dir.offset();
                        (chair_tile, initial_tile)
                    }
                };
                let chair_jump = ChairJump {
                    chair_tile,
                    facing: stand_up_dir,
                };
                let step = PathStep::Chair(chair_jump);
                let tile_dist = match sit_down_dir {
                    Direction::North
                    | Direction::East
                    | Direction::South
                    | Direction::West => {
                        // Best case scenario, can just move
                        // in a straight line.
                        100
                    }

                    Direction::NorthWest | Direction::NorthEast => {
                        // When jumping out of a chair, the
                        // player is centered in the stand-up
                        // tile along the X axis, but is along
                        // the top of the tile in Y.
                        // Therefore, can immediately start a
                        // NW/NE chair jump without any
                        // movement in-between.
                        //
                        // But it would be silly to going left
                        // and right, so giving it just a
                        // little deprioritization relative to
                        // cardinal directions.
                        105
                    }
                    Direction::SouthWest | Direction::SouthEast => {
                        // However, a chair-jump going SW/SE
                        // requires first walking in that
                        // direction.  Therefore, to avoid
                        // these unless extra useful.
                        150
                    }
                };

                let additional_cost: u64 = [chair_tile, next_tile]
                    .into_iter()
                    .filter_map(|tile| self.map.get(tile))
                    .filter_map(|details| details.cost)
                    .sum();

                let new_dist = prev_dist + tile_dist + additional_cost;
                DijkstraEntry {
                    room_index: prev_room,
                    tile: next_tile,
                    dist: new_dist,
                    step: Some(step),
                    should_propagate: true,
                }
            })
            .filter(|next| {
                self.map
                    .get(next.tile)
                    .and_then(|details| details.cost)
                    .is_some()
            })
            .filter(|next| {
                let chair_jump = next
                    .step
                    .and_then(|step| step.chair_jump())
                    .expect("Constructed as chair jump");

                let can_place_chair = self
                    .map
                    .get(chair_jump.chair_tile)
                    .map(|details| details.chairable)
                    .unwrap_or(false);

                let can_stand_up = self
                    .map
                    .get(chair_jump.chair_tile + chair_jump.facing.offset())
                    .map(|details| details.stand_up_target)
                    .unwrap_or(false);

                can_place_chair && can_stand_up
            });

        std::iter::empty()
            .chain(iter_walking)
            .chain(iter_chair_jump)
    }
}

impl Iterator for IterDijkstra {
    type Item = DijkstraEntry;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let mut entry = self.to_visit.pop_first()?;
            let tile = entry.tile;

            if let Some(finished) = self.finished.get_mut(tile) {
                if *finished {
                    continue;
                } else {
                    *finished = true;
                }
            }

            if entry.should_propagate {
                self.movement
                    .iter_next_tile(&entry)
                    .filter(|next| self.finished.is_unset(next.tile))
                    .for_each(|next_entry| {
                        self.to_visit.insert(next_entry);
                    });
            }

            if self.movement.movement_rules.include_border
                && matches!(self.movement.search_dir, SearchDirection::Forward)
            {
                // The tile's distance include the penalty required to
                // stand on the tile.  We need that when propagating
                // to the next tile, since that only passes through
                // the location.  However, if we're explicitly looking
                // for the location as a target for a tool usage, we
                // care about getting adjacent to the tile, and aren't
                // actually going to stand on it.  Therefore, ,
                // subtract off any explict cost of standing on the
                // tile itself.
                let cost = self
                    .movement
                    .map
                    .get(entry.tile)
                    .and_then(|details| details.cost)
                    .unwrap_or(0);
                entry.dist -= cost;
            }

            if self.finished.in_bounds(tile) {
                break Some(entry);
            }
        }
    }
}

impl<'gs> Iterator for IterDijkstraGlobal<'gs> {
    type Item = DijkstraEntry;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let mut entry = self.to_visit.pop_first()?;
            let i_room = entry.room_index;
            let tile = entry.tile;

            let per_room = self.local[i_room].get_or_insert_with(|| {
                let game_state = self.settings.game_state;
                let location = &game_state.locations[i_room];
                let pathfinding = Pathfinding {
                    statics: &game_state.statics,
                    location,
                    movement_rules: self.settings.movement_rules,
                    cost_rules: self.settings.cost_rules.clone(),
                };
                let local = pathfinding.local_movement(self.search_dir);
                let finished = local.map.map(|_| false);

                if matches!(self.search_dir, SearchDirection::Reverse) {
                    todo!(
                        "Handle searching in reverse direction.  \
                         (Current implementation only finds outgoing warps, \
                         whereas reverse search requires incoming warps.)"
                    )
                }

                let warps = location
                    .warps
                    .iter()
                    .filter(|warp| match &warp.kind {
                        WarpKind::Automatic => true,
                        WarpKind::Door => true,
                        WarpKind::LockedDoor { closes, .. } => {
                            game_state.globals.in_game_time < *closes
                        }
                        WarpKind::Minecart { event, .. } => {
                            game_state.globals.events_triggered.contains(event)
                        }
                    })
                    .filter(|warp| warp.requires_friendship.is_none())
                    .filter_map(|warp| {
                        let i_target_room = game_state
                            .locations
                            .iter()
                            .position(|loc| loc.name == warp.target_room)?;
                        let warp_info = WarpInfo {
                            location: warp.location,
                            i_target_room,
                            target_location: warp.target,
                        };
                        Some(warp_info)
                    })
                    .collect();
                GlobalInfoPerRoom {
                    local,
                    warps,
                    finished,
                }
            });
            if let Some(finished) = per_room.finished.get_mut(tile) {
                if *finished {
                    continue;
                } else {
                    *finished = true;
                }
            }

            let per_room = self.local[i_room].as_ref().expect("Just populated");

            if entry.should_propagate {
                std::iter::empty()
                    .chain(per_room.local.iter_next_tile(&entry))
                    .chain(
                        per_room
                            .warps
                            .iter()
                            .filter(|warp| {
                                warp.location.chessboard_dist(tile) <= 1
                            })
                            .map(|warp| DijkstraEntry {
                                room_index: warp.i_target_room,
                                tile: warp.target_location,
                                dist: entry.dist + 1,
                                step: Some(PathStep::Walk(
                                    (warp.location - tile).closest_direction(),
                                )),
                                should_propagate: true,
                            }),
                    )
                    .filter(|next| {
                        self.local[next.room_index]
                            .as_ref()
                            .map(|per_room| {
                                per_room.finished.is_unset(next.tile)
                            })
                            .unwrap_or(true)
                    })
                    .for_each(|next_entry| {
                        self.to_visit.insert(next_entry);
                    });
            }

            if self.settings.movement_rules.include_border
                && matches!(self.search_dir, SearchDirection::Forward)
            {
                // The tile's distance include the penalty required to
                // stand on the tile.  We need that when propagating
                // to the next tile, since that only passes through
                // the location.  However, if we're explicitly looking
                // for the location as a target for a tool usage, we
                // care about getting adjacent to the tile, and aren't
                // actually going to stand on it.  Therefore, ,
                // subtract off any explict cost of standing on the
                // tile itself.
                let cost = per_room
                    .local
                    .map
                    .get(entry.tile)
                    .and_then(|details| details.cost)
                    .unwrap_or(0);
                entry.dist -= cost;
            }

            if per_room.finished.in_bounds(tile) {
                break Some(entry);
            }
        }
    }
}

impl std::cmp::PartialEq for AStarEntry {
    fn eq(&self, other: &Self) -> bool {
        self.dist_plus_heuristic == other.dist_plus_heuristic
            && self.tile == other.tile
    }
}
impl std::cmp::Eq for AStarEntry {}

impl std::cmp::PartialOrd for AStarEntry {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl std::cmp::Ord for AStarEntry {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.dist_plus_heuristic
            .cmp(&other.dist_plus_heuristic)
            .then_with(|| self.tile.right.cmp(&other.tile.right))
            .then_with(|| self.tile.down.cmp(&other.tile.down))
    }
}

impl std::cmp::PartialOrd for DijkstraEntry {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl std::cmp::Ord for DijkstraEntry {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.dist
            .cmp(&other.dist)
            .then_with(|| self.tile.right.cmp(&other.tile.right))
            .then_with(|| self.tile.down.cmp(&other.tile.down))
    }
}
