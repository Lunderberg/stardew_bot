use crate::{
    BotActionDisplay, BotGoalDisplay, Error, FishingUI, GameState,
    InputDisplay, LocationDisplay, PlayerStats, PredictedLuckDisplay,
    RngDisplay, RunningLog, TuiDrawRate, X11Handler,
    game_action_to_x11::apply_game_action,
};

use bot_logic::{
    BotLogic, GameAction, GameStateExt as _, GeodePredictor, ItemIterExt as _,
};
use game_state::{
    BundleIngredient, GameReaderStats, GameStateReader, ItemCategory, ItemId,
};

use env_var_flag::env_var_flag;
use geometry::Vector;
use memory_reader::MemoryReader;
use stardew_utils::stardew_valley_pid;
use tui_utils::{
    TerminalContext, TuiGlobals, WidgetSideEffects, WidgetWindow,
    inputs::{KeyBindingMatch, KeySequence, SigintHandler},
    widgets::DynamicLayout,
};

use crossterm::event::Event;
use itertools::{Either, Itertools as _};

use ratatui::Frame;

pub struct StardewBot {
    /// Stop after a fixed number of frames (used for profiling).
    max_render_frames: Option<usize>,

    /// Show the time required to run the bot's startup steps.
    show_startup_times: bool,

    /// Information shared to all sub-windows
    tui_globals: TuiGlobals,

    /// Layout of sub-windows
    layout: DynamicLayout,

    /// Container of subwindows
    buffers: TuiBuffers,

    /// An object that can generate and update a `GameState` object,
    /// to reflect the current state of the game.
    game_state_reader: GameStateReader,

    /// Cumulative statistics on how much the `GameStateReader` needed
    /// to read from the remote process.
    reader_stats: GameReaderStats,

    /// Previous frame's per-widget timers
    widget_timing_stats: Vec<WidgetTimingStatistics>,

    x11_handler: X11Handler,

    // Interactions owned by the top-level UI
    should_exit: bool,
    keystrokes: KeySequence,
    most_recent_unknown_key_sequence: Option<std::time::Instant>,
}

struct TuiBuffers {
    running_log: RunningLog,
    draw_rate: TuiDrawRate,
    fishing: FishingUI,
    player_stats: PlayerStats,
    location: LocationDisplay,
    keyboard: InputDisplay,
    bot_goals: BotGoalDisplay,
    rng_display: RngDisplay,
    predicted_luck_display: PredictedLuckDisplay,
    bot_actions: BotActionDisplay,
}

#[allow(unused)]
#[derive(Clone, Default)]
pub(crate) struct FrameTimingStatistics {
    /// The amount of time intended to be used for each frame.
    /// (e.g. 33.3 ms for a 30 FPS interface)
    pub target_time_per_frame: std::time::Duration,

    /// The amount of sleep requested after completion of the previous
    /// frame.  This is chosen to have `main_loop_duration` and
    /// `sleep_requested` add up to `target_time_per_draw`.
    pub sleep_requested: std::time::Duration,

    /// The amount of sleep that actually occurred after the previous
    /// frame.  May be less than `sleep_requested` if user input was
    /// received, or if the OS wakes the thread early, or if the
    /// OS-dependent result of `std::time::Instant::now()` doesn't
    /// have enough granularity.
    pub sleep_actual: std::time::Duration,

    /// The time required to handle user input, if any.
    pub handle_input: std::time::Duration,

    /// The time required to update any values that are read out for
    /// each frame.
    pub update_per_frame_values: std::time::Duration,

    /// The time required to make a new decision based on the current
    /// state of the game.
    pub update_bot_logic: std::time::Duration,

    /// The time required to process per-frame updates.
    pub periodic_update: std::time::Duration,

    /// The time required to re-draw the GUI
    pub draw: std::time::Duration,

    /// The total processing time used by the frame, excluding any
    /// time spent sleeping.
    pub main_loop_active: std::time::Duration,

    /// The total amount of time spent in the frame, including both
    /// processing and sleeping.
    pub total_frame_time: std::time::Duration,
}

pub(crate) struct WidgetTimingStatistics {
    pub step: &'static str,
    pub widget_name: String,
    pub duration: std::time::Duration,
}

impl TuiBuffers {
    fn new() -> Self {
        Self {
            running_log: RunningLog::new(100),
            draw_rate: TuiDrawRate::new(),
            fishing: FishingUI::new(),
            player_stats: PlayerStats::new(),
            location: LocationDisplay,
            keyboard: InputDisplay,
            bot_goals: BotGoalDisplay,
            rng_display: RngDisplay,
            predicted_luck_display: PredictedLuckDisplay,
            bot_actions: BotActionDisplay::new(),
        }
    }

    fn buffer_list(&mut self) -> Vec<Box<&mut dyn WidgetWindow<Error>>> {
        vec![
            Box::new(&mut self.running_log),
            Box::new(&mut self.draw_rate),
            Box::new(&mut self.fishing),
            Box::new(&mut self.player_stats),
            Box::new(&mut self.location),
            Box::new(&mut self.keyboard),
            Box::new(&mut self.bot_goals),
            Box::new(&mut self.rng_display),
            Box::new(&mut self.predicted_luck_display),
            Box::new(&mut self.bot_actions),
        ]
    }
}

impl StardewBot {
    pub fn new(show_startup_times: bool) -> Result<Self, Error> {
        let pid = stardew_valley_pid()?;
        let reader = MemoryReader::new(pid)?;

        let mut tui_globals = TuiGlobals::new(reader);

        macro_rules! time_it {
            ($step:literal, $expr:expr) => {{
                let start = std::time::Instant::now();
                let res = $expr;
                let end = std::time::Instant::now();
                if show_startup_times {
                    println!("{}: {:?}", $step, end - start);
                }
                res
            }};
        }

        time_it!(
            "Initialize from DLLs",
            tui_globals.cached_reader().init_dlls()
        )?;

        let game_state_reader = time_it!(
            "Compile",
            GameState::build_reader(tui_globals.cached_reader())
        )?;

        let (game_state, stats) = time_it!(
            "Read current state",
            game_state_reader.read_full_state(tui_globals.cached_reader())
        )?;

        if show_startup_times {
            println!("\tNum Values: {}", stats.num_values_read);
            println!("\tNum Bytes: {}", stats.num_bytes_read);
            println!(
                "\tNum Pages (w/o cache): {}",
                stats.num_pages_read_ignoring_cache
            );
            println!("\tNum Pages (w/  cache): {}", stats.num_pages_read);

            time_it!(
                "Test-run of bot logic",
                BotLogic::new(true).update(&game_state)
            )?;
        }

        tui_globals.insert(game_state);

        tui_globals.insert(BotLogic::new(false));

        let mut x11_handler = X11Handler::new()?;

        let stardew_window =
            x11_handler.find_window_blocking("Stardew Valley")?;

        x11_handler.set_main_window(stardew_window);
        match x11_handler.root_shape() {
            Vector {
                right: 3072,
                down: 1920,
            } => {
                x11_handler.move_and_resize_window(650, 530, 1700, 1000)?;
            }
            _ => {
                x11_handler.move_and_resize_window(30, 68, 1100, 700)?;
            }
        }

        x11_handler.query_window_location()?;

        let mut buffers = TuiBuffers::new();

        buffers
            .running_log
            .add_log(format!("SD window: {stardew_window:?}"));

        let mut layout = DynamicLayout::new();
        // FPS and %active in top row
        layout.split_vertically(Some(3), None);
        layout.switch_to_buffer(1);
        layout.cycle_next();

        // Stack of bot goals in left column
        layout.split_horizontally(Some(25), None);
        layout.switch_to_buffer(6);
        layout.cycle_next();

        // Placeholder for main window
        layout.split_horizontally(None, Some(30));
        layout.cycle_next();

        // Player states in top-right
        layout.split_vertically(Some(13), None);
        layout.switch_to_buffer(3);
        layout.cycle_next();

        // Keyboard outputs in center-right
        layout.split_vertically(Some(10), None);
        layout.switch_to_buffer(5);
        layout.cycle_next();

        // Log messages in bottom-right
        layout.switch_to_buffer(0);
        layout.cycle_next();

        // Cycle back to the main window, and display something there.
        layout.cycle_next();
        layout.cycle_next();
        // layout.switch_to_buffer(2);
        layout.switch_to_buffer(4);

        Ok(Self {
            max_render_frames: None,
            show_startup_times,
            tui_globals,
            layout,
            buffers,
            game_state_reader,
            reader_stats: Default::default(),
            widget_timing_stats: Vec::new(),
            x11_handler,
            should_exit: false,
            keystrokes: KeySequence::default(),
            most_recent_unknown_key_sequence: None,
        })
    }

    pub fn max_render_frames(self, max_render_frames: Option<usize>) -> Self {
        Self {
            max_render_frames,
            ..self
        }
    }

    pub fn show_bundle_status(&self) -> Result<(), Error> {
        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let accessible = game_state.iter_accessible_items()?.item_counts();

        game_state
            .statics
            .bundles
            .iter()
            .into_group_map_by(|bundle| &bundle.community_center_room)
            .into_iter()
            .for_each(|(room, bundles)| {
                println!("{room}");
                bundles.into_iter().for_each(|bundle| {
                    let flags = game_state
                        .globals
                        .bundles
                        .get(&bundle.bundle_index)
                        .unwrap();

                    let num_done =
                        flags.iter().map(|b| *b as usize).sum::<usize>();

                    println!(
                        "\t'{}' Bundle ({num_done}/{})",
                        bundle.name, bundle.num_required
                    );

                    bundle
                        .ingredients
                        .iter()
                        .zip(flags)
                        .filter(|_| num_done < bundle.num_required)
                        .for_each(|(ingredient, &done)| {
                            let done_char = if done {
                                '🗹'
                            } else if match ingredient {
                                BundleIngredient::Gold(_) => false,
                                BundleIngredient::Item(item) => accessible
                                    .get(&item.id)
                                    .map(|&count| item.count <= count)
                                    .unwrap_or(false),
                            } {
                                '☑'
                            } else {
                                '☐'
                            };

                            match ingredient {
                                BundleIngredient::Gold(gp) => {
                                    println!("\t\t{done_char} {gp} GP")
                                }
                                BundleIngredient::Item(item) => {
                                    let item = item.pretty_print(
                                        &game_state.statics.object_data,
                                    );

                                    println!("\t\t{done_char} {item}");
                                }
                            }
                        });
                });
            });

        Ok(())
    }

    pub fn show_geode_prediction(
        &self,
        opt_num_geodes: Option<usize>,
    ) -> Result<(), Error> {
        use bot_logic::GeodeCrackingGoal;

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let predictor = GeodePredictor::new(game_state)?;

        let iter_selected = if let Some(num_geodes) = opt_num_geodes {
            Either::Left(std::iter::repeat(None::<ItemId>).take(num_geodes))
        } else {
            let iter = GeodeCrackingGoal::new()
                .geode_order(&game_state)?
                .into_iter()
                .map(Some);
            Either::Right(iter)
        };

        let col_width = iter_selected
            .clone()
            .enumerate()
            .flat_map(|(i, _)| {
                ItemId::GEODES.map(|geode| {
                    predictor.predict_ahead(&game_state.statics, &geode, i)
                })
            })
            .map(|item| {
                format!(
                    "{}",
                    item.pretty_print(&game_state.statics.object_data)
                )
                .len()
            })
            .max()
            .unwrap_or(10);

        iter_selected
            .clone()
            .enumerate()
            .for_each(|(i, opt_selected)| {
                if i % 40 == 0 {
                    let header_len = (col_width + 2) * ItemId::GEODES.len() + 3;
                    println!("|{:-^header_len$}|", "");

                    let regular = "After";
                    let frozen = i;
                    let magma = "Geodes";
                    let omni = "Cracked";
                    println!(
                        "| {regular: >col_width$} \
                         | {frozen: >col_width$} \
                         | {magma: >col_width$} \
                         | {omni: >col_width$} \
                         |"
                    );
                    let regular = "Regular";
                    let frozen = "Frozen";
                    let magma = "Magma";
                    let omni = "Omni";
                    println!(
                        "| {regular: >col_width$} \
                         | {frozen: >col_width$} \
                         | {magma: >col_width$} \
                         | {omni: >col_width$} \
                         |"
                    );

                    println!("|{:-^header_len$}|", "");
                }

                for geode in ItemId::GEODES {
                    let prediction =
                        predictor.predict_ahead(&game_state.statics, &geode, i);
                    let formatted = format!(
                        "{}",
                        prediction
                            .pretty_print(&game_state.statics.object_data)
                    );
                    let color = if Some(geode) == opt_selected {
                        "\x1B[1;33m"
                    } else {
                        ""
                    };
                    let reset = "\x1B[0m";
                    print!("| {color}{formatted: >col_width$}{reset} ");
                }
                println!("|");
            });

        let mut gold = 0i32;
        let mut cracking_cost = 0i32;
        let mut sell_price = 0i32;
        let unsold = iter_selected
            .enumerate()
            .filter_map(|(i, opt_selected)| {
                let geode = opt_selected?;
                cracking_cost += 25;
                sell_price += game_state
                    .statics
                    .object_data
                    .get(&geode)
                    .map(|data| data.price)
                    .unwrap_or(0);
                Some(predictor.predict_ahead(&game_state.statics, &geode, i))
            })
            .filter(|item| {
                let will_sell = match &item.category {
                    Some(ItemCategory::Mineral | ItemCategory::Gem) => true,
                    Some(ItemCategory::Ore) => item.id == ItemId::IRIDIUM_ORE,
                    _ => false,
                };

                if will_sell {
                    gold += item.stack_price();
                }

                !will_sell
            })
            .item_counts();

        println!("");
        println!("Sell price: {sell_price} GP");

        println!("");
        println!(
            "{} GP (after {cracking_cost} GP to crack geodes)",
            gold - cracking_cost,
        );
        unsold
            .into_iter()
            .sorted_by(|(id_a, _), (id_b, _)| {
                let key = |id| {
                    game_state
                        .statics
                        .object_data
                        .get(id)
                        .map(|data| data.name.as_str())
                        .unwrap_or_else(|| &id.item_id)
                };
                key(id_a).cmp(key(id_b))
            })
            .for_each(|(id, count)| {
                println!(
                    "{}",
                    id.with_count(count)
                        .pretty_print(&game_state.statics.object_data)
                )
            });

        Ok(())
    }

    pub fn show_mine_level_prediction(&self) -> Result<(), Error> {
        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let current_day = game_state.globals.days_played();

        for days_ahead in 0..10 {
            let day = current_day + days_ahead;
            let season = ["Spring", "Summer", "Fall", "Winter"]
                [((day / 28) % 4) as usize];
            let day_in_season = day % 28;
            println!("{season} {day_in_season}");

            let predictor =
                bot_logic::predictors::MineLevelPredictor::new(game_state)
                    .days_ahead(days_ahead);

            for level in 1..=120 {
                let prediction = predictor.predict(level);
                if !prediction.is_normal() {
                    println!("\t{level: >3}: {prediction}");
                }
            }
        }

        Ok(())
    }

    pub fn show_mine_barrel_prediction(&self) -> Result<(), Error> {
        use bot_logic::predictors::MineBarrelPredictor;
        use game_state::ObjectKind;

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let loc = game_state.current_room()?;
        let Some(mineshaft) = &loc.mineshaft_details else {
            println!("Currently in {}, not the Underground Mines", loc.name);
            return Ok(());
        };

        let predictor = MineBarrelPredictor::new(game_state);

        loc.objects
            .iter()
            .filter(|obj| matches!(obj.kind, ObjectKind::MineBarrel))
            .map(|obj| obj.tile)
            .for_each(|tile| {
                let prediction =
                    predictor.predict(mineshaft.mineshaft_level, tile);
                println!(
                    "In level {}, barrel at {tile}",
                    mineshaft.mineshaft_level,
                );
                for item in prediction {
                    println!(
                        "\tPrediction: {}",
                        item.pretty_print(&game_state.statics.object_data),
                    );
                }
            });

        Ok(())
    }

    pub fn show_garbage_can_prediction(
        &self,
        num_days: usize,
    ) -> Result<(), Error> {
        use bot_logic::predictors::{GarbageCan, GarbageCanPredictor};

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let days_played =
            game_state.globals.get_stat("daysPlayed").unwrap_or(1) as usize;

        for day_offset in 0..num_days {
            let day = days_played + day_offset;
            let predictor =
                GarbageCanPredictor::new(&game_state).days_played(day as u32);
            let cans = [
                GarbageCan::Blacksmith,
                GarbageCan::EmilyAndHaley,
                GarbageCan::Evelyn,
                GarbageCan::JodiAndKent,
                GarbageCan::JojaMart,
                GarbageCan::Mayor,
                GarbageCan::Museum,
                GarbageCan::Saloon,
            ];
            println!("Day {day}");

            for can in cans {
                let predictions = predictor.predict(can);
                if !predictions.is_empty() {
                    println!("Garbage can: {can:?}");
                    for prediction in predictions {
                        let item = prediction
                            .item
                            .pretty_print(&game_state.statics.object_data);
                        if let Some(min_luck) = prediction.required_luck {
                            println!("\tif luck > {min_luck:.3}: {item}");
                        } else {
                            println!("\t{item}");
                        }
                    }
                }
            }
            println!("");
        }

        Ok(())
    }

    pub fn show_bubble_prediction(&self) -> Result<(), Error> {
        use bot_logic::predictors::FishingBubblePredictor;

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        game_state.locations.iter().try_for_each(
            |loc| -> Result<_, Error> {
                FishingBubblePredictor::new(game_state, &loc.name)?
                    .predict()
                    .into_iter()
                    .for_each(|bubbles| {
                        println!(
                            "In {}, bubbles at {} from {} to {}",
                            loc.name,
                            bubbles.tile,
                            bubbles.duration.start,
                            bubbles.duration.end,
                        );
                    });
                Ok(())
            },
        )?;

        Ok(())
    }

    pub fn show_crab_pot_prediction(&self) -> Result<(), Error> {
        use bot_logic::predictors::CrabPotPredictor;

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");
        let predictor = CrabPotPredictor::new(game_state);

        game_state
            .locations
            .iter()
            .filter(|loc| loc.name == "Beach")
            .flat_map(|loc| {
                loc.objects
                    .iter()
                    .filter(|obj| obj.kind.as_crab_pot().is_some())
                    .map(move |obj| (loc, obj.tile))
            })
            .for_each(|(loc, tile)| {
                let prediction = predictor.predict(loc, tile);
                println!(
                    "At {tile}, predicting {}",
                    prediction.pretty_print(&game_state.statics.object_data)
                );
            });

        Ok(())
    }

    pub fn show_geode_farming_prediction(
        &self,
        opt_day: Option<u32>,
    ) -> Result<(), Error> {
        use bot_logic::{GeodeFarmingGoal, predictors::MineStonePredictor};
        use game_state::StoneKind;

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");
        let predictor = MineStonePredictor::new(game_state)?;

        let predictor = if let Some(day) = opt_day {
            predictor.days_played(day)
        } else {
            predictor
        };

        for (depth, tile) in GeodeFarmingGoal::iter_tiles() {
            for generated_ladder in [false, true] {
                let prediction = predictor
                    .clone()
                    .mineshaft_level(depth)
                    .generated_ladder(generated_ladder)
                    .drop_from_stone(tile, &StoneKind::Normal);
                if prediction.has_drop() {
                    println!(
                        "At depth {depth}, \
                         if ladder {} generated in level-gen, \
                         stone at tile {tile} \
                         will drop {prediction}",
                        if generated_ladder { "was" } else { "was not" },
                    );
                }
            }
        }

        Ok(())
    }

    pub fn run(&mut self) -> Result<(), Error> {
        use crossterm::event;

        let mut context = TerminalContext::new()?;
        let handler = SigintHandler::new();

        let target_fps = 120;
        let target_time_per_frame =
            std::time::Duration::from_secs(1) / target_fps;

        let mut timing_stats = FrameTimingStatistics::default();
        let mut timing_stats_cum = FrameTimingStatistics::default();
        let mut event_poll_result = false;

        let before_main_loop = std::time::Instant::now();

        let iter_frame = if let Some(num_frames) = self.max_render_frames {
            Either::Left(0..num_frames)
        } else {
            Either::Right(0..)
        };

        let mut num_frames = 0;
        for _ in iter_frame {
            let main_loop_start = std::time::Instant::now();

            // The `event_poll_result` is set at the end of each loop,
            // indicating whether the next loop has user input to
            // process.
            //
            // Not sure where the best place is to split the loop
            // between successive frames.  The current split requires
            // `event_poll_result` to be propagated forward.  However,
            // it makes for an easier interpretation of
            // `FrameTimingStastics`, as all timings are local to the
            // body of the main loop.
            if event_poll_result {
                let event_received = event::read()?;
                self.handle_event(event_received);
            }
            let finished_handle_input = std::time::Instant::now();

            self.update_game_state();
            let finished_updating_per_frame_values = std::time::Instant::now();

            let refresh_current_location = self.update_bot_logic();
            let finished_updating_bot_logic = std::time::Instant::now();

            if refresh_current_location {
                self.refresh_current_location();
            }

            let mut side_effects = WidgetSideEffects::default();
            side_effects.broadcast(timing_stats.clone());

            for timing_stat in self.take_widget_timing_stats() {
                side_effects.broadcast(timing_stat);
            }
            self.periodic_update(side_effects);

            let finished_periodic_update = std::time::Instant::now();
            context.draw(|frame| self.draw(frame))?;

            if handler.received() || self.should_exit {
                break;
            }

            let main_loop_becomes_inactive = std::time::Instant::now();
            let main_loop_active = main_loop_becomes_inactive - main_loop_start;

            let sleep_requested = if env_var_flag("UNCAP_FPS") {
                std::time::Duration::ZERO
            } else {
                target_time_per_frame.saturating_sub(main_loop_active)
            };
            event_poll_result = event::poll(sleep_requested)?;
            let finished_sleep = std::time::Instant::now();

            timing_stats = FrameTimingStatistics {
                target_time_per_frame,
                sleep_requested,
                sleep_actual: finished_sleep - main_loop_becomes_inactive,
                handle_input: finished_handle_input - main_loop_start,
                update_per_frame_values: finished_updating_per_frame_values
                    - finished_handle_input,
                update_bot_logic: finished_updating_bot_logic
                    - finished_updating_per_frame_values,
                periodic_update: finished_periodic_update
                    - finished_updating_bot_logic,
                draw: main_loop_becomes_inactive - finished_periodic_update,
                main_loop_active,
                total_frame_time: finished_sleep - main_loop_start,
            };
            timing_stats_cum.increment(&timing_stats);

            num_frames += 1;
        }
        let after_main_loop = std::time::Instant::now();

        context.dispose()?;

        if self.show_startup_times {
            let main_loop_time = after_main_loop - before_main_loop;
            println!("Main loop: {main_loop_time:?}");
            if num_frames > 0 {
                println!(
                    "Main loop per frame: {:?}",
                    main_loop_time / num_frames
                );

                println!("");

                println!(
                    "Avg. sleep (requested) / frame: {:?}",
                    timing_stats_cum.sleep_requested / num_frames,
                );
                println!(
                    "Avg. sleep (actual) / frame: {:?}",
                    timing_stats_cum.sleep_actual / num_frames,
                );

                println!("");

                let per_frame =
                    |value| -> f32 { (value as f32) / (num_frames as f32) };
                println!(
                    "Values read / frame: {:.1}",
                    per_frame(self.reader_stats.num_values_read),
                );
                println!(
                    "Bytes read / frame: {:.1}",
                    per_frame(self.reader_stats.num_bytes_read),
                );
                println!(
                    "Pages read / frame (w/o cache): {:.1}",
                    per_frame(self.reader_stats.num_pages_read_ignoring_cache),
                );
                println!(
                    "Pages read / frame (w/  cache): {:.1}",
                    per_frame(self.reader_stats.num_pages_read),
                );
            }
        }

        Ok(())
    }

    fn take_widget_timing_stats(&mut self) -> Vec<WidgetTimingStatistics> {
        let mut out = Vec::new();
        std::mem::swap(&mut out, &mut self.widget_timing_stats);
        out
    }

    pub fn draw(&mut self, frame: &mut Frame) {
        let mut buffers = self.buffers.buffer_list();
        let mut layout = self
            .layout
            .drawable(&mut buffers, &self.tui_globals)
            .timing_callback(|name, duration| {
                self.widget_timing_stats.push(WidgetTimingStatistics {
                    step: "Render",
                    widget_name: name.into(),
                    duration,
                });
            });

        frame.render_widget(&mut layout, frame.area());
    }

    pub fn update_game_state(&mut self) {
        if let Err(err) = self.try_update_game_state() {
            self.buffers.running_log.add_log(format!("Error: {err}"));
        }
    }

    fn try_update_game_state(&mut self) -> Result<(), Error> {
        let requires_new_location_read = {
            let (delta, stats) = self
                .game_state_reader
                .read_delta_state(self.tui_globals.cached_reader())?;
            self.reader_stats.increment(&stats);

            let game_state = self
                .tui_globals
                .get_mut::<GameState>()
                .expect("Globals should always contain a GameState");

            let requires_new_location_read =
                game_state.requires_new_location_read(&delta);

            game_state.apply_delta(delta);
            requires_new_location_read
        };

        if requires_new_location_read {
            self.try_update_current_location()?;
        }

        Ok(())
    }

    pub fn refresh_current_location(&mut self) {
        if let Err(err) = self.try_update_current_location() {
            self.buffers.running_log.add_log(format!("Error: {err}"));
        }
    }

    fn try_update_current_location(&mut self) -> Result<(), Error> {
        let (loc, stats) = self
            .game_state_reader
            .read_full_current_location(self.tui_globals.cached_reader())?;
        self.reader_stats.increment(&stats);

        self.tui_globals
            .get_mut::<GameState>()
            .expect("Globals should always contain a GameState")
            .update_location(loc);

        Ok(())
    }

    pub fn update_bot_logic(&mut self) -> bool {
        if !self.x11_handler.main_window_is_active().unwrap_or(true) {
            return false;
        }

        // TODO: Either extend anymap to allow mutable access to
        // multiple keys, or add a generic parameter to WidgetWindow
        // indicating what type of global values are expected.
        let mut bot_logic = self
            .tui_globals
            .take::<BotLogic>()
            .expect("Globals should always contain a BotLogic");

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        let res = bot_logic
            .update(game_state)
            .map_err(|err| -> Error { err.into() })
            .and_then(|(actions, logs, refresh_current_location)| {
                for message in logs {
                    self.buffers.running_log.add_log(message);
                }
                self.apply_game_actions(actions)?;
                Ok(refresh_current_location)
            });
        let refresh_current_location = match res {
            Ok(refresh_current_location) => refresh_current_location,
            Err(err) => {
                self.buffers.running_log.add_log(format!("Error: {err}"));
                false
            }
        };

        self.tui_globals.insert(bot_logic);
        refresh_current_location
    }

    pub fn handle_event(&mut self, event: Event) {
        if let Err(err) = self.try_handle_event(event) {
            self.buffers.running_log.add_log(format!("Error: {err}"));
        }
    }

    fn try_handle_event(&mut self, event: Event) -> Result<(), Error> {
        match event {
            Event::Key(key) => {
                self.keystrokes.push(key);

                match self.apply_key_binding()? {
                    KeyBindingMatch::Full => {
                        self.keystrokes.clear();
                    }
                    KeyBindingMatch::Partial => {}
                    KeyBindingMatch::Mismatch => {
                        let now = std::time::Instant::now();
                        let raise_err = self
                            .most_recent_unknown_key_sequence
                            .map(|prev| {
                                now - prev > std::time::Duration::from_secs(1)
                            })
                            .unwrap_or(true);
                        if raise_err {
                            self.most_recent_unknown_key_sequence = Some(now);
                            return Err(Error::UnknownKeySequence(
                                std::mem::take(&mut self.keystrokes),
                            ));
                        } else {
                            self.keystrokes.clear();
                        }
                    }
                }
            }
            Event::Mouse(mouse) => self.layout.handle_mouse_event(mouse),
            _ => {}
        }

        Ok(())
    }

    fn apply_key_binding(&mut self) -> Result<KeyBindingMatch, Error> {
        let keystrokes = &self.keystrokes;

        let mut side_effects = WidgetSideEffects::default();

        let result = KeyBindingMatch::Mismatch
            .or_try_binding("C-c", keystrokes, || {
                self.should_exit = true;
            })
            .or_else(|| {
                // The layout will forward the key bindings to either
                // the active window, or to a buffer selection window
                // if present.
                self.layout.apply_key_binding(
                    keystrokes,
                    &self.tui_globals,
                    &mut side_effects,
                    &mut self.buffers.buffer_list(),
                )
            });

        self.apply_side_effects(side_effects);

        Ok(result)
    }

    pub fn periodic_update(&mut self, mut side_effects: WidgetSideEffects) {
        let mut buffer_list = self.buffers.buffer_list();

        if let Err(err) = buffer_list.iter_mut().try_for_each(|buffer| {
            let before = std::time::Instant::now();
            let res =
                buffer.periodic_update(&self.tui_globals, &mut side_effects);
            let after = std::time::Instant::now();

            self.widget_timing_stats.push(WidgetTimingStatistics {
                step: "Periodic Update",
                widget_name: buffer.title().to_string(),
                duration: after - before,
            });

            res
        }) {
            side_effects.add_log(format!("Error: {err}"));
        }

        self.apply_side_effects(side_effects);
    }

    fn apply_side_effects(&mut self, mut side_effects: WidgetSideEffects) {
        if let Err(err) = self.try_apply_side_effects(&mut side_effects) {
            side_effects.add_log(format!("Error: {err}"));
        }

        // Re-process the log messages last, since handling other side
        // effects may result in additional log messages.
        self.buffers
            .running_log
            .apply_side_effects(&self.tui_globals, &mut side_effects)
            .unwrap();
    }

    fn try_apply_side_effects(
        &mut self,
        side_effects: &mut WidgetSideEffects,
    ) -> Result<(), Error> {
        self.buffers
            .buffer_list()
            .iter_mut()
            .try_for_each(|buffer| {
                buffer.apply_side_effects(&self.tui_globals, side_effects)
            })?;

        self.apply_game_actions(side_effects.into_iter::<GameAction>())
    }

    fn apply_game_actions(
        &mut self,
        actions: impl IntoIterator<Item = GameAction>,
    ) -> Result<(), Error> {
        let allowed_to_run = self.x11_handler.main_window_is_active()?
            && !self.x11_handler.caps_lock_active()?;
        if !allowed_to_run {
            return Ok(());
        }

        let game_state = self
            .tui_globals
            .get::<GameState>()
            .expect("Globals should always contain a GameState");

        actions.into_iter().try_for_each(|action| {
            apply_game_action(action, &mut self.x11_handler, game_state)
        })?;

        Ok(())
    }
}

impl FrameTimingStatistics {
    fn increment(&mut self, other: &Self) {
        self.sleep_requested += other.sleep_requested;
        self.sleep_actual += other.sleep_actual;
        self.handle_input += other.handle_input;
        self.update_per_frame_values += other.update_per_frame_values;
        self.update_bot_logic += other.update_bot_logic;
        self.periodic_update += other.periodic_update;
        self.draw += other.draw;
        self.main_loop_active += other.main_loop_active;
        self.total_frame_time += other.total_frame_time;
    }
}
