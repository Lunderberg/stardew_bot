use stardew_bot::{Error, StardewBot};
use structopt::StructOpt;

#[derive(StructOpt)]
struct Arguments {
    #[structopt(long = "--num-frames")]
    num_frames: Option<usize>,

    #[structopt(long = "--show-startup-times")]
    show_startup_times: bool,

    #[structopt(long = "--show-bundle-status")]
    show_bundle_status: bool,

    #[structopt(long = "--predict-geodes")]
    predict_geodes: Option<Option<usize>>,

    #[structopt(long = "--predict-mine-levels")]
    predict_mine_levels: bool,

    #[structopt(long = "--predict-mine-barrels")]
    predict_mine_barrels: bool,

    #[structopt(long = "--predict-garbage-cans")]
    predict_garbage_cans: Option<usize>,

    #[structopt(long = "--predict-bubbles")]
    predict_bubbles: bool,

    #[structopt(long = "--predict-crab-pots")]
    predict_crab_pots: bool,

    #[structopt(long = "--predict-geode-farming")]
    predict_geode_farming: Option<Option<u32>>,
}

fn main() -> Result<(), Error> {
    let args = Arguments::from_args();

    let mut bot = StardewBot::new(args.show_startup_times)?
        .max_render_frames(args.num_frames);

    if args.show_bundle_status {
        bot.show_bundle_status()?;
    } else if args.predict_mine_levels {
        bot.show_mine_level_prediction()?;
    } else if args.predict_mine_barrels {
        bot.show_mine_barrel_prediction()?;
    } else if let Some(opt_num_geodes) = args.predict_geodes {
        bot.show_geode_prediction(opt_num_geodes)?;
    } else if let Some(num_days) = args.predict_garbage_cans {
        bot.show_garbage_can_prediction(num_days)?;
    } else if args.predict_bubbles {
        bot.show_bubble_prediction()?;
    } else if args.predict_crab_pots {
        bot.show_crab_pot_prediction()?;
    } else if let Some(opt_day) = args.predict_geode_farming {
        bot.show_geode_farming_prediction(opt_day)?;
    } else {
        bot.run()?;
    }

    Ok(())
}
