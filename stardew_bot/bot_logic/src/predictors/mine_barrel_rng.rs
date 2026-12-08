use game_state::{GameState, Item, ItemId, SeededRng};
use geometry::Vector;

pub struct MineBarrelPredictor {
    days_played: u32,
    daily_luck: f32,
    mystery_boxes_active: bool,
    reached_mine_bottom: bool,
    is_difficult_mines: bool,
}

impl MineBarrelPredictor {
    pub fn new(game_state: &GameState) -> Self {
        let days_played: u32 =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1);
        let daily_luck = game_state.daily.daily_luck as f32;
        let mystery_boxes_active = false;
        let reached_mine_bottom = false;
        let is_difficult_mines = false;
        Self {
            days_played,
            daily_luck,
            mystery_boxes_active,
            reached_mine_bottom,
            is_difficult_mines,
        }
    }

    pub fn predict(&self, level: i32, tile: Vector<isize>) -> Vec<Item> {
        let mut rng = SeededRng::from_stardew_seed([
            tile.right as f64,
            (tile.down * 10000) as f64,
            self.days_played as f64,
            level as f64,
        ]);
        let mut items = Vec::<Item>::new();

        if rng.rand_float() < 0.2 {
            if rng.rand_float() < 0.1 {
                let count = rng.rand_in_range(2..4);
                let count = if rng.rand_float() < 0.1 + self.daily_luck {
                    count + 1
                } else {
                    count
                };
                let season = (self.days_played - 1) / 28 % 4;
                let day_of_month = (self.days_played - 1) % 28 + 1;
                let use_next_season = match season {
                    0 => day_of_month > 23,
                    1 | 2 | 3 => day_of_month > 20,
                    other => unreachable!("value % 4 cannot produce {other}"),
                };
                let season = if use_next_season {
                    (season + 1) % 4
                } else {
                    season
                };
                let item = match season {
                    0 => "(O)CarrotSeeds",
                    1 => "(O)SummerSquashSeeds",
                    2 => "(O)BroccoliSeeds",
                    3 => "(O)PowdermelonSeeds",
                    other => unreachable!("value % 4 cannot produce {other}"),
                };
                items.push(ItemId::new(item).with_count(count as usize));
            }
            return items;
        }

        let is_desert_festival = false;
        if is_desert_festival && level > 120 {
            let floor = level - 121;
            let calico_egg_skull_cavern_rating = 0;
            let chance =
                (floor + calico_egg_skull_cavern_rating * 2) as f32 * 0.003;
            let chance = chance.min(0.33);
            if rng.rand_float() < chance {
                let count = rng.rand_in_range(1..4) as usize;
                items.push(ItemId::new("(O)CalicoEgg").with_count(count));
            }
        }

        // 5% chance of Qi Beans, only used if Qi Bean quest is active.
        rng.rand_float();

        if self.mystery_boxes_active {
            let chance = 0.0081 + self.daily_luck / 15.0;
            let chance = chance * 0.66;
            if rng.rand_float() < chance {
                items.push(ItemId::new("(O)MysteryBox").into());
            }
        }

        {
            // Utility.trySpawnRareObject(
            //   who, new Vector2(x, y) * 64f, location,
            //   1.5, 1.0, -1, r
            // );
            let chance_modifier = 1.5;
            let luck_modifier = 1.0 + self.daily_luck;

            let has_farming_mastery = false;
            if has_farming_mastery {
                if rng.rand_float() < 0.001 * chance_modifier * luck_modifier {
                    items.push(ItemId::new("(O)GoldenAnimalCracker").into());
                }
            }

            if rng.rand_float() < 0.002 * chance_modifier {
                // The choice of cosmetic item is based on `Game1.random`,
                // so we can't predict it, and it doesn't consume any
                // rolls from `rng`.
                items.push(ItemId::new("RandomCosmeticItem").into());
            }
            if rng.rand_float() < 0.0006 * chance_modifier {
                // The choice of skill book is similarly based on
                // `Game1.random`.
                items.push(ItemId::new("(O)SkillBook_%d").into());
            }
        }

        // There's a different rule-set that gets applied at this
        // point if the dangerous mines/skull cavern are active.
        if self.is_difficult_mines {
            todo!("Handle RNG prediction for difficult mines");
        }

        let opt_item =
            if rng.rand_float() < 0.65 {
                if rng.rand_float() < 0.8 {
                    // Ore rewards here
                    match level {
                        ..0 => panic!("Mine level {level} doesn't exist"),
                        0..40 => {
                            match rng.rand_in_range(0..9) {
                                0 => Some(ItemId::COAL.with_count(
                                    rng.rand_in_range(1..3) as usize,
                                )),
                                1 => Some(ItemId::COPPER_ORE.with_count(
                                    rng.rand_in_range(1..4) as usize,
                                )),
                                2 => None,
                                3 => Some(ItemId::STONE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                4 => Some(ItemId::WOOD.with_count(
                                    rng.rand_in_range(2..3) as usize,
                                )),
                                5 => {
                                    let id = if self.reached_mine_bottom {
                                        ItemId::QUARTZ
                                    } else if rng.rand_in_range(0..2) == 0 {
                                        ItemId::new_const("(O)92")
                                    } else {
                                        ItemId::new_const("(O)370")
                                    };
                                    let count = rng.rand_in_range(2..4);
                                    Some(id.with_count(count as usize))
                                }
                                6 => Some(ItemId::WOOD.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                7 => Some(ItemId::STONE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                8 => Some(ItemId::MIXED_SEEDS.into()),
                                other => {
                                    unreachable!(
                                        "Can't roll {other} in range 0..9"
                                    )
                                }
                            }
                        }

                        40..80 => {
                            match rng.rand_in_range(0..9) {
                                0 => Some(ItemId::COAL.with_count(
                                    rng.rand_in_range(1..3) as usize,
                                )),
                                1 => Some(ItemId::IRON_ORE.with_count(
                                    rng.rand_in_range(1..4) as usize,
                                )),
                                2 => None,
                                3 => Some(ItemId::COPPER_ORE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                4 => Some(ItemId::WOOD.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                5 => {
                                    let id = if self.reached_mine_bottom {
                                        ItemId::FROZEN_TEAR
                                    } else if rng.rand_in_range(0..2) == 0 {
                                        ItemId::new_const("(O)92")
                                    } else {
                                        ItemId::new_const("(O)371")
                                    };
                                    let count = rng.rand_in_range(2..4);
                                    Some(id.with_count(count as usize))
                                }
                                6 => Some(ItemId::STONE.with_count(
                                    rng.rand_in_range(2..4) as usize,
                                )),
                                7 => Some(ItemId::STONE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                8 => Some(ItemId::MIXED_SEEDS.into()),
                                other => {
                                    unreachable!(
                                        "Can't roll {other} in range 0..9"
                                    )
                                }
                            }
                        }

                        80.. => {
                            match rng.rand_in_range(0..8) {
                                0 => Some(ItemId::COAL.with_count(
                                    rng.rand_in_range(1..3) as usize,
                                )),
                                1 => Some(ItemId::GOLD_ORE.with_count(
                                    rng.rand_in_range(1..4) as usize,
                                )),
                                2 => None,
                                3 => Some(ItemId::IRON_ORE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                4 => Some(ItemId::COPPER_ORE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                5 => Some(ItemId::STONE.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                6 => Some(ItemId::WOOD.with_count(
                                    rng.rand_in_range(2..6) as usize,
                                )),
                                7 => Some(
                                    ItemId::new_const("(O)881").with_count(
                                        rng.rand_in_range(2..6) as usize,
                                    ),
                                ),
                                other => {
                                    unreachable!(
                                        "Can't roll {other} in range 0..8"
                                    )
                                }
                            }
                        }
                    }
                } else {
                    // Cheap rewards here
                    let id = match level {
                        ..0 => panic!("Mine level {level} doesn't exist"),
                        0..40 => match rng.rand_in_range(0..4) {
                            0 | 1 | 2 => ItemId::new_const("(O)78"),
                            3 => ItemId::GEODE,
                            other => {
                                unreachable!("Can't roll {other} in range 0..4")
                            }
                        },
                        40..80 => match rng.rand_in_range(0..4) {
                            0 | 2 | 3 => ItemId::new_const("(O)78"),
                            1 => ItemId::FROZEN_GEODE,
                            other => {
                                unreachable!("Can't roll {other} in range 0..4")
                            }
                        },
                        80.. => match rng.rand_in_range(0..4) {
                            2 if self.reached_mine_bottom => {
                                ItemId::FIRE_QUARTZ
                            }
                            0 | 2 | 3 => ItemId::new_const("(O)78"),
                            1 => ItemId::MAGMA_GEODE,
                            other => {
                                unreachable!("Can't roll {other} in range 0..4")
                            }
                        },
                    };
                    Some(id.with_count(rng.rand_in_range(1..3) as usize))
                }
            } else if rng.rand_float() < 0.4 {
                // More valuable rewards here
                let id = match level {
                    ..0 => panic!("Mine level {level} doesn't exist"),
                    0..40 => match rng.rand_in_range(0..5) {
                        0 => ItemId::new_const("(O)66"),
                        1 => ItemId::new_const("(O)68"),
                        2 => ItemId::new_const("(O)709"),
                        3 => ItemId::GEODE,
                        4 => self.special_item(level, tile),
                        other => {
                            unreachable!("Can't roll {other} in range 0..5")
                        }
                    },
                    40..80 => match rng.rand_in_range(0..5) {
                        0 => ItemId::new_const("(O)62"),
                        1 => ItemId::new_const("(O)70"),
                        2 => ItemId::new_const("(O)709"),
                        3 => ItemId::FROZEN_GEODE,
                        4 => self.special_item(level, tile),
                        other => {
                            unreachable!("Can't roll {other} in range 0..5")
                        }
                    },
                    80.. => match rng.rand_in_range(0..5) {
                        0 => ItemId::new_const("(O)60"),
                        1 => ItemId::new_const("(O)64"),
                        2 => ItemId::new_const("(O)709"),
                        3 => ItemId::OMNI_GEODE,
                        // Game1.createItemDebris(
                        //       MineShaft.getSpecialItemForThisMineLevel(mineLevel, x, y),
                        //       new Vector2(x, y) * 64f + new Vector2(32f, 32f),
                        //       r.Next(4), // Direction
                        //       location);
                        4 => self.special_item(level, tile),
                        other => {
                            unreachable!("Can't roll {other} in range 0..5")
                        }
                    },
                };
                Some(id.into())
            } else {
                None
            };
        if let Some(item) = opt_item {
            items.push(item);
        }

        items
    }

    fn special_item(&self, level: i32, tile: Vector<isize>) -> ItemId {
        let mut rng = SeededRng::from_stardew_seed([
            level as f64,
            self.days_played as f64,
            tile.right as f64,
            (tile.down * 9999) as f64,
        ]);

        if self.is_difficult_mines {
            todo!("Handle special item RNG prediction for difficult mines");
        }

        match level {
            ..20 => match rng.rand_in_range(0..6) {
                0 => ItemId::new_const("(W)16"),
                1 => ItemId::new_const("(W)24"),
                2 => ItemId::new_const("(B)504"),
                3 => ItemId::new_const("(B)505"),
                4 => ItemId::new_const("(O)516"),
                5 => ItemId::new_const("(O)518"),
                other => panic!("Can't roll {other} in range 0..6"),
            },
            20..40 => match rng.rand_in_range(0..7) {
                0 => ItemId::new_const("(W)22"),
                1 => ItemId::new_const("(W)24"),
                2 => ItemId::new_const("(B)504"),
                3 => ItemId::new_const("(B)505"),
                4 => ItemId::new_const("(O)516"),
                5 => ItemId::new_const("(O)518"),
                6 => ItemId::new_const("(W)15"),
                other => panic!("Can't roll {other} in range 0..7"),
            },
            40..60 => match rng.rand_in_range(0..7) {
                0 => ItemId::new_const("(W)6"),
                1 => ItemId::new_const("(W)26"),
                2 => ItemId::new_const("(W)15"),
                3 => ItemId::new_const("(B)510"),
                4 => ItemId::new_const("(O)517"),
                5 => ItemId::new_const("(O)519"),
                6 => ItemId::new_const("(W)27"),
                other => panic!("Can't roll {other} in range 0..7"),
            },
            60..80 => match rng.rand_in_range(0..7) {
                0 => ItemId::new_const("(W)26"),
                1 => ItemId::new_const("(W)27"),
                2 => ItemId::new_const("(B)508"),
                3 => ItemId::new_const("(B)510"),
                4 => ItemId::new_const("(O)517"),
                5 => ItemId::new_const("(O)519"),
                6 => ItemId::new_const("(W)19"),
                other => panic!("Can't roll {other} in range 0..7"),
            },
            80..100 => match rng.rand_in_range(0..8) {
                0 | 1 => ItemId::new_const("(W)48"),
                2 => ItemId::new_const("(B)511"),
                3 => ItemId::new_const("(B)513"),
                4 => ItemId::new_const("(W)18"),
                5 => ItemId::new_const("(W)28"),
                6 => ItemId::new_const("(W)52"),
                7 => ItemId::new_const("(W)3"),
                other => panic!("Can't roll {other} in range 0..8"),
            },
            100..120 => match rng.rand_in_range(0..8) {
                0 => ItemId::new_const("(W)19"),
                1 => ItemId::new_const("(W)50"),
                2 => ItemId::new_const("(B)511"),
                3 => ItemId::new_const("(B)513"),
                4 => ItemId::new_const("(W)18"),
                5 => ItemId::new_const("(W)46"),
                6 => ItemId::new_const("(O)887"),
                7 => ItemId::new_const("(W)3"),
                other => panic!("Can't roll {other} in range 0..8"),
            },
            120.. => match rng.rand_in_range(0..12) {
                0 => ItemId::new_const("(W)45"),
                1 => ItemId::new_const("(W)50"),
                2 => ItemId::new_const("(B)511"),
                3 => ItemId::new_const("(B)513"),
                4 => ItemId::new_const("(W)18"),
                5 => ItemId::new_const("(W)28"),
                6 => ItemId::new_const("(W)52"),
                7 => ItemId::new_const("(O)787"),
                8 => ItemId::new_const("(B)878"),
                9 => ItemId::new_const("(O)856"),
                10 => ItemId::new_const("(O)859"),
                11 => ItemId::new_const("(O)887"),
                other => panic!("Can't roll {other} in range 0..12"),
            },
        }
    }
}
