use dsl::{RustNativeObject, SymbolicGraph, SymbolicValue};
use geometry::{CardinalDirection, Direction, Vector};

use crate::Error;

use super::{Inventory, Item};

#[derive(RustNativeObject, Debug, Clone)]
pub struct PlayerState {
    // Position-related info
    pub position: Vector<f32>,
    pub facing: CardinalDirection,
    pub movement: Option<Direction>,
    pub is_sitting: bool,
    pub is_getting_up: bool,
    pub room_name: String,

    // Player's progression
    pub skills: PlayerSkills,
    pub current_stamina: f32,
    pub max_stamina: i32,
    pub current_health: i32,
    pub max_health: i32,
    pub is_eating: bool,

    // Inventory-related info
    pub inventory: Inventory,
    pub equipment: Equipment,
    pub active_hotbar_index: usize,
    pub current_money: i32,
    // pub buffs: Vec<Buff>,

    // Info related to the current action being performed
    pub using_tool: bool,
    pub can_move: bool,
    pub can_release_tool: bool,
    pub last_click: Vector<isize>,

    pub animation: PlayerAnimation,
    pub weapon_swipe_animation_frame: Option<i32>,
    pub club_smash_animation_frame: Option<i32>,
    pub club_cooldown: i32,

    // Per-player game state
    pub num_unread_mail: usize,
    pub tool_ready_for_pickup: bool,

    pub friendships: Vec<Friendship>,
}

#[derive(RustNativeObject, Debug, Clone)]
pub struct PlayerSkills {
    pub farming_xp: usize,
    pub fishing_xp: usize,
    pub foraging_xp: usize,
    pub mining_xp: usize,
    pub combat_xp: usize,
}

#[derive(RustNativeObject, Debug, Clone)]
pub struct Friendship {
    pub name: String,
    pub points: i32,
    pub talked_today: bool,
    pub gifted_today: bool,
    pub gifts_this_week: i32,
}

#[allow(dead_code)]
#[derive(RustNativeObject, Debug, Clone)]
pub struct Buff {
    pub kind: String,
    pub source: String,
    pub total_duration_ms: i32,
    pub remaining_duration_ms: i32,
}

#[derive(RustNativeObject, Debug, Clone)]
pub struct PlayerAnimation {
    pub current_animation: i32,
    pub animation_frame: i32,
    pub timer: f32,
    pub interval: f32,
}

#[derive(RustNativeObject, Debug, Clone)]
pub struct Equipment {
    pub left_ring: Option<Item>,
    pub right_ring: Option<Item>,
    pub boots: Option<Item>,
}

impl PlayerState {
    pub(crate) fn def_read_player(
        graph: &mut SymbolicGraph,
    ) -> Result<SymbolicValue, Error> {
        graph.named_native_function(
            "new_f32_vector",
            |right: f32, down: f32| Vector::<f32> { right, down },
        )?;

        graph.named_native_function(
            "new_isize_vector",
            |right: isize, down: isize| Vector::<isize> { right, down },
        )?;

        graph.named_native_function(
            "new_movement_direction",
            |directions: &Vec<i32>| -> Option<Direction> {
                let to_dir = |value: i32| -> Option<Direction> {
                    match value {
                        0 => Some(Direction::North),
                        1 => Some(Direction::East),
                        2 => Some(Direction::South),
                        3 => Some(Direction::West),
                        _ => None,
                    }
                };

                let dir_0 = directions.first().cloned().and_then(to_dir);
                let dir_1 = directions.get(1).cloned().and_then(to_dir);
                match (dir_0, dir_1) {
                    (d, None) => d,
                    (Some(Direction::North), Some(Direction::East))
                    | (Some(Direction::East), Some(Direction::North)) => {
                        Some(Direction::NorthEast)
                    }
                    (Some(Direction::North), Some(Direction::West))
                    | (Some(Direction::West), Some(Direction::North)) => {
                        Some(Direction::NorthWest)
                    }
                    (Some(Direction::South), Some(Direction::East))
                    | (Some(Direction::East), Some(Direction::South)) => {
                        Some(Direction::SouthEast)
                    }
                    (Some(Direction::South), Some(Direction::West))
                    | (Some(Direction::West), Some(Direction::South)) => {
                        Some(Direction::SouthWest)
                    }
                    _ => None,
                }
            },
        )?;

        graph.named_native_function(
            "new_skills",
            |farming_xp: usize,
             fishing_xp: usize,
             foraging_xp: usize,
             mining_xp: usize,
             combat_xp: usize| PlayerSkills {
                farming_xp,
                fishing_xp,
                foraging_xp,
                mining_xp,
                combat_xp,
            },
        )?;

        graph.named_native_function(
            "new_friendship",
            |name: &str,
             points: i32,
             talked_today: bool,
             gifted_today: bool,
             gifts_this_week: i32| {
                // In Stardew Valley Expanded, Marlon becomes a
                // friend-able NPC.  The name of the NPC in the
                // friendship menu is different from the name of the
                // NPC in the `StardewValley.Character` class.
                // Normalizing them here means that it doesn't require
                // special handling in all NPC interaction goals.
                let name = if name == "MarlonFay" { "Marlon" } else { name };
                Friendship {
                    name: name.to_string(),
                    points,
                    talked_today,
                    gifted_today,
                    gifts_this_week,
                }
            },
        )?;

        graph.named_native_function(
            "new_buff",
            |kind: &str,
             source: &str,
             total_duration_ms: i32,
             remaining_duration_ms: i32| Buff {
                kind: kind.to_string(),
                source: source.to_string(),
                total_duration_ms,
                remaining_duration_ms,
            },
        )?;

        graph.named_native_function(
            "new_player_animation",
            |current_animation: i32,
             animation_frame: i32,
             timer: f32,
             interval: f32| PlayerAnimation {
                current_animation,
                animation_frame,
                timer,
                interval,
            },
        )?;

        graph.named_native_function(
            "new_equipment",
            |left_ring: Option<&Item>,
             right_ring: Option<&Item>,
             boots: Option<&Item>| Equipment {
                left_ring: left_ring.cloned(),
                right_ring: right_ring.cloned(),
                boots: boots.cloned(),
            },
        )?;

        graph.named_native_function(
            "new_player",
            |position: &Vector<f32>,
             facing: i32,
             movement: Option<&Direction>,
             is_sitting: bool,
             is_getting_up: bool,
             room_name: &str,
             skills: &PlayerSkills,
             inventory: &Inventory,
             equipment: &Equipment,
             active_hotbar_index: usize,
             current_money: i32,
             using_tool: bool,
             can_move: bool,
             can_release_tool: bool,
             last_click: &Vector<isize>,
             animation: &PlayerAnimation,
             weapon_swipe_animation_frame: Option<i32>,
             club_smash_animation_frame: Option<i32>,
             club_cooldown: i32,
             current_stamina: f32,
             max_stamina: i32,
             current_health: i32,
             max_health: i32,
             is_eating: bool,
             num_unread_mail: usize,
             tool_ready_for_pickup: bool,
             friendships: &Vec<Friendship>,
             // buffs: &Vec<Buff>
                | {

                    let facing = match facing {
                        0 => CardinalDirection::North,
                        1 => CardinalDirection::East,
                        2 => CardinalDirection::South,
                        3 => CardinalDirection::West,
                        _ => panic!("Invalid value {facing} for player's facing direction"),
                    };
                PlayerState {
                    position: *position,
                    facing,
                    movement: movement.cloned(),
                    is_sitting,
                    is_getting_up,
                    room_name: room_name.into(),
                    skills: skills.clone(),
                    inventory: inventory.clone(),
                    equipment: equipment.clone(),
                    active_hotbar_index,
                    using_tool,
                    can_move,
                    can_release_tool,
                    last_click: *last_click,
                    animation: animation.clone(),
                    weapon_swipe_animation_frame,
                    club_smash_animation_frame,
                    club_cooldown,
                    current_money,
                    current_stamina,
                    max_stamina,
                    current_health,
                    max_health,
                    is_eating,
                    num_unread_mail,
                    tool_ready_for_pickup,
                    friendships: friendships.clone(),
                    // buffs: buffs.clone(),
                }
            },
        )?;

        let player = graph.parse(stringify! {
            fn read_friendships() {
                let dict = StardewValley.Game1
                    ._player
                    .friendshipData
                    .dict;

                let num_friends = dict
                    ._count
                    .prim_cast::<usize>();

                (0..num_friends)
                    .map(|i| dict._entries[i])
                    .map(|entry| {
                        let name = entry.key.read_string();
                        let friend = entry.value.value;

                        let points = friend.points.value;
                        let talked_today = friend.talkedToToday.value;
                        let gifted_today = friend.giftsToday.value > 0i32;
                        let gifts_this_week = friend.giftsThisWeek.value;

                        new_friendship(
                            name,
                            points,
                            talked_today,
                            gifted_today,
                            gifts_this_week,
                        )
                    })
                    .collect()
            }

            fn read_buffs() {
                let dict = StardewValley.Game1
                    ._player
                    .buffs
                    .AppliedBuffs
                    .as::<
                       "System.Collections.Generic.Dictionary`2"
                         <System.String, StardewValley.Buff>
                    >();

                let num_entries = dict
                    ._count
                    .prim_cast::<usize>();

                (0..num_entries)
                    .map(|i| dict._entries[i])
                    .map(|entry| {
                        let kind = entry.value.id.read_string();
                        let source = entry.value.source.read_string();
                        let total_duration_ms = entry.value.totalMillisecondsDuration;
                        let remaining_duration_ms = entry.value.millisecondsDuration;
                        new_buff(
                            kind,
                            source,
                            total_duration_ms,
                            remaining_duration_ms,
                        )
                    })
                    .filter(|buff| buff.is_some())
                    .collect()
            }

            fn read_player() {
                let player = StardewValley.Game1._player;

                let position = {
                    let pos = player
                        .position
                        .Field
                        .value;

                    new_f32_vector(pos.X, pos.Y)
                };

                let facing = player
                    .facingDirection
                    .value;

                let num_movement_directions = player
                    .movementDirections
                    ._size
                    .prim_cast::<usize>();
                let directions = (0..num_movement_directions)
                    .map(|i| player
                        .movementDirections
                        ._items[i])
                    .collect();
                let movement = new_movement_direction(directions);
                let is_sitting = player.isSitting.value;
                let is_getting_up = player.isStopSitting;

                let room_name = player
                    .currentLocationRef
                    .locationName
                    .value
                    .read_string();

                let skills = {
                    let skill_list = player.experiencePoints.elements._items;
                    let farming = skill_list[0].value;
                    let fishing = skill_list[1].value;
                    let foraging = skill_list[2].value;
                    let mining = skill_list[3].value;
                    let combat = skill_list[4].value;

                    new_skills(farming, fishing, foraging, mining, combat)
                };

                let inventory = read_inventory(player.netItems.value);

                let equipment = {
                    let left_ring = read_item(player.leftRing.value);
                    let right_ring = read_item(player.rightRing.value);
                    let boots = read_item(player.boots.value);
                    new_equipment(
                        left_ring,
                        right_ring,
                        boots,
                    )
                };

                let active_hotbar_index = player
                    .currentToolIndex
                    .value
                    .prim_cast::<usize>();

                let using_tool = player.usingTool.value;
                let can_move = player.canMove;
                let can_release_tool = player.netCanReleaseTool.value;
                let last_click = {
                    let pos = StardewValley.Game1._player.lastClick;
                    new_isize_vector(pos.X, pos.Y)
                };

                let current_stamina = player.netStamina.value;
                let max_stamina = player.maxStamina.value;
                let current_health = player.health;
                let max_health = player.maxHealth;
                let is_eating = player.isEating;

                let current_money = player.teamRoot.value.money.value;

                let num_unread_mail = player
                    .mailbox
                    .count
                    .value
                    .prim_cast::<usize>();

                let tool_ready_for_pickup = {
                    let upgrade_in_progress = player
                        .toolBeingUpgraded
                        .value
                        .is_some();

                    let days_remaining = player
                        .daysLeftForToolUpgrade
                        .value;

                    upgrade_in_progress && (days_remaining == 0i32)
                };

                let sprite = player.sprite.value.as::<StardewValley.FarmerSprite>();
                let timer = sprite.timer;
                let interval = sprite.interval;
                let current_animation = sprite.currentSingleAnimation;
                let animation_frame = sprite.currentAnimationIndex;
                let animation = new_player_animation(
                    current_animation,
                    animation_frame,
                    timer,
                    interval,
                );

                let is_swinging_melee_weapon = (
                    sprite.currentSingleAnimation == 232i32 ||
                        sprite.currentSingleAnimation == 240i32 ||
                        sprite.currentSingleAnimation == 248i32 ||
                        sprite.currentSingleAnimation == 256i32
                );
                let weapon_swipe_animation_frame = if is_swinging_melee_weapon {
                    sprite.currentAnimationIndex
                } else {
                    None
                };

                let is_using_club_smash = (
                    sprite.currentSingleAnimation == 160i32 ||
                        sprite.currentSingleAnimation == 168i32 ||
                        sprite.currentSingleAnimation == 176i32 ||
                        sprite.currentSingleAnimation == 184i32
                );
                let club_smash_animation_frame = if is_using_club_smash {
                    sprite.currentAnimationIndex
                } else {
                    None
                };

                let club_cooldown = StardewValley.Tools
                    .MeleeWeapon
                    .clubCooldown;

                let friendships = read_friendships();
                let buffs = read_buffs();

                new_player(
                    position,
                    facing,
                    movement,
                    is_sitting,
                    is_getting_up,
                    room_name,
                    skills,
                    inventory,
                    equipment,
                    active_hotbar_index,
                    current_money,
                    using_tool,
                    can_move,
                    can_release_tool,
                    last_click,
                    animation,
                    weapon_swipe_animation_frame,
                    club_smash_animation_frame,
                    club_cooldown,
                    current_stamina,
                    max_stamina,
                    current_health,
                    max_health,
                    is_eating,
                    num_unread_mail,
                    tool_ready_for_pickup,
                    friendships,
                    // buffs,
                )
            }
        })?;

        Ok(player)
    }

    fn center_pixel(&self) -> Vector<isize> {
        let offset = Vector::<isize>::new(8, 0);
        let bounding_box = Vector::<isize>::new(48, 32);

        let position = self.position.map(|x| x as isize);
        position + offset + bounding_box / 2
    }

    /// The tile that contains the center of the player's bounding
    /// box.  This is the tile used to determine tool reach (may only
    /// target tiles at or adjacent to the player's tile).
    pub fn tile(&self) -> Vector<isize> {
        self.center_pixel().map(|x| x / 64)
    }

    /// The center of the player's bounding box, adjusted to be
    /// directly comparable to tile coordinates.
    pub fn center_pos(&self) -> Vector<f32> {
        self.center_pixel().map(|x| {
            let x = x - 32;
            let x = x as f32;
            x / 64.0
        })
    }

    pub fn selected_item(&self) -> Option<&Item> {
        self.inventory
            .items
            .get(self.active_hotbar_index)
            .and_then(|opt_item| opt_item.as_ref())
    }

    /// The player's current magnetic radius, in tiles.
    pub fn magnetic_radius_tiles(&self) -> f32 {
        let bonus_pixels = self
            .equipment
            .iter()
            .map(|item| item.id.bonus_magnetism_pixels())
            .sum::<isize>();
        2.0 + (bonus_pixels as f32) / 64.0
    }
}

impl PlayerSkills {
    fn xp_to_level(xp: usize) -> u8 {
        if xp > 15000 {
            10
        } else if xp > 10000 {
            9
        } else if xp > 6900 {
            8
        } else if xp > 4800 {
            7
        } else if xp > 3300 {
            6
        } else if xp > 2150 {
            5
        } else if xp > 1300 {
            4
        } else if xp > 770 {
            3
        } else if xp > 380 {
            2
        } else if xp > 100 {
            1
        } else {
            0
        }
    }

    pub fn farming_level(&self) -> u8 {
        Self::xp_to_level(self.farming_xp)
    }
    pub fn fishing_level(&self) -> u8 {
        Self::xp_to_level(self.fishing_xp)
    }
    pub fn foraging_level(&self) -> u8 {
        Self::xp_to_level(self.foraging_xp)
    }
    pub fn mining_level(&self) -> u8 {
        Self::xp_to_level(self.mining_xp)
    }
    pub fn combat_level(&self) -> u8 {
        Self::xp_to_level(self.combat_xp)
    }

    pub fn upcoming_farming_level(&self, upcoming_xp: usize) -> u8 {
        Self::xp_to_level(self.farming_xp + upcoming_xp)
    }
}

impl Equipment {
    pub fn iter(&self) -> impl Iterator<Item = &'_ Item> + '_ {
        [&self.left_ring, &self.right_ring, &self.boots]
            .into_iter()
            .flatten()
    }
}
