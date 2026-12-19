use core::error::Error;
use std::{
    fmt::{Display, Formatter},
    path::PathBuf,
    str::FromStr,
};
use structopt::StructOpt;

#[allow(dead_code)]
#[derive(Debug, StructOpt)]
#[structopt(name = "asdi", about = "Datalog.")]
struct CommandLine {
    /// The level of logging to perform; from off to trace
    #[structopt(long, short = "v", parse(from_occurrences))]
    verbose: i8,

    #[structopt(subcommand)]
    cmd: Command,
}

#[allow(dead_code)]
#[derive(Debug, StructOpt)]
enum Command {
    Check { file: PathBuf },
    Run { file: PathBuf, evaluator: Evaluator },
}

#[derive(Debug)]
enum Evaluator {
    None,
    Naive,
    Stratified,
}

impl Display for Evaluator {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::None => "none",
            Self::Naive => "naive",
            Self::Stratified => "stratified",
        }
        .fmt(f)
    }
}

impl FromStr for Evaluator {
    type Err = String;

    fn from_str(s: &str) -> Result<Evaluator, String> {
        match s {
            "none" => Ok(Self::None),
            "naive" => Ok(Self::Naive),
            "stratified" => Ok(Self::Stratified),
            _ => Err("Not one of 'none' | 'naive' | 'stratified'".to_string()),
        }
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    let _args = CommandLine::from_args();
    Ok(())
}
