use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 4)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (usize, usize) {
    
    let lines = input.trim().lines();

    let mut part1 = 0;

    find_min_length(lines.map(|l| l.to_owned()).collect_vec(), &mut part1);

    let mut part2_string = input.trim().to_owned();
    part2_string.retain(|c| c != '\n');
    println!("{}", part2_string);

    let mut part2 = 0;

    find_min_length(vec![part2_string], &mut part2);

    (part1, part2)
}

fn find_min_length(lines: Vec<String>, part1: &mut usize) {
    'next_line: for line in lines {
        //println!("{}", line);
        let lineb = line.as_bytes();
        'next_length: for l in 1..=lineb.len() {
            // for each possible instruction length
            // println!("instr length={}", l);
            for x in 0..l {
                // for each instruction
                let mut specified = None;
                for i in (x..lineb.len()).step_by(l) {
                    // println!("instr length={} instr={} index={} c={}", l, x, i, lineb[i] as char);
                    // if the character at each position in the string for
                    // that instruction is either common or '?', then we're happy

                    if lineb[i] == b'?' {
                        continue;
                    } else if specified == None {
                        specified = Some(lineb[i]);
                    } else if let Some(s) = specified && lineb[i] == s {
                        // matches
                        continue;
                    } else {
                        // this instruction length doesn't work, try the next one
                        continue 'next_length;
                    }
                }

            }

                // all matches, so this should be the minimum instruction length
                *part1 += l;
                continue 'next_line;
        }
            panic!("no valid length found for {:?}", line);
    }
}

#[test]
fn test_example1() {
    let input = r###"
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 16);
}
