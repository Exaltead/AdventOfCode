use std::cmp::min;

use aoc_lib::gird::{Grid, GridPosition};

fn main() {
    let grid = Grid::read_grid("input.txt");
    //println!("{}", grid);
    println!("{}", part1(&grid))
}

fn part1(grid: &Grid) -> usize {
    grid.iter()
        .filter(|pos| pos.value == '#')
        .map(|pos| count_formed_squares(grid, &pos))
        .sum()
}

fn forms_not_square(grid: &Grid, pos: &GridPosition) -> bool {
    for x in pos.x + 1..grid.width {
        //println!("Looking at {}, {}", x, pos.y);
        if grid[(x, pos.y)] != '#' {
            continue;
        }
        //println!("Edge candiate at {}, {}", x, pos.y);
        for y in pos.y + 1..grid.height {
            /*if grid[(pos.x, y)] != grid[(x, y)] {
                return false;
            }*/
            if grid[(pos.x, y)] == '#' && grid[(x, y)] == '#' {
                return true;
            }
        }
    }
    false
}

fn count_formed_squares(grid: &Grid, pos: &GridPosition) -> usize {
    let mut counter = 0;
    for hop in 1..min(grid.width - pos.x, grid.height - pos.y) {
        if grid[(pos.x + hop, pos.y)] == '#'
            && grid[(pos.x, pos.y + hop)] == '#'
            && grid[(pos.x + hop, pos.y + hop)] == '#'
        {
            counter += 1;
        }
    }

    counter
}
