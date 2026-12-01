mod puzzle;
mod puzzles;
use crate::puzzle::Puzzle;
use puzzles::year2025;
use std::fs;
use std::time::Instant;

const PUZZLES: [(u32, &[&dyn SomePuzzle]); 1] = [(
    2025,
    &[
        &year2025::day1::PUZZLE,
        &year2025::day2::PUZZLE,
        &year2025::day3::PUZZLE,
        &year2025::day4::PUZZLE,
        &year2025::day5::PUZZLE,
        &year2025::day6::PUZZLE,
        &year2025::day7::PUZZLE,
    ],
)];

fn main() {
    PUZZLES.into_iter().for_each(|(year, puzzles)| {
        println!("{}", year);
        [false, true].iter().for_each(|is_real_data| {
            let t = if *is_real_data { "real" } else { "examples" };
            println!("  {}", t);
            puzzles.iter().for_each(|puzzle| {
                println!("    {}", puzzle.number());
                let input =
                    fs::read_to_string(format!("../inputs/{}/{}/{}", t, year, puzzle.number()))
                        .expect("no input file");
                puzzle.with_parts(*is_real_data, &input, &|n, run| {
                    let expected = fs::read_to_string(format!(
                        "../outputs/{}/{}/{}/{}",
                        year,
                        t,
                        puzzle.number(),
                        n
                    ))
                    .expect("no golden file");
                    let expected = expected.trim_end();
                    let start = Instant::now();
                    let output = run();
                    let elapsed = start.elapsed();
                    println!(
                        "      {}: {}",
                        n,
                        if expected == output {
                            format!("OK ({:?})", elapsed)
                        } else {
                            format!("expected {}, got {}", expected, output)
                        }
                    );
                });
            });
        })
    })
}

pub trait SomePuzzle {
    fn number(&self) -> u32;
    fn with_parts(&self, is_real_data: bool, input: &str, f: &dyn Fn(usize, &dyn Fn() -> String));
}
impl<Input, const N: usize> SomePuzzle for Puzzle<Input, { N }> {
    fn number(&self) -> u32 {
        self.number
    }
    fn with_parts(&self, is_real_data: bool, s: &str, f: &dyn Fn(usize, &dyn Fn() -> String)) {
        let input = (self.parser)(is_real_data, s);
        for (i, p) in self.parts.iter().enumerate() {
            f(i + 1, &|| p(&input));
        }
    }
}
