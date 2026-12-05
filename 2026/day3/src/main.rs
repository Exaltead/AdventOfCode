use std::cmp::min;

use aoc_lib::{
    gird::{Grid, GridPosition},
    vector::Vector2d,
};

fn main() {
    let grid = Grid::read_grid("input.txt");

    println!("Part 1: {}", part1(&grid));
    println!("Part 2: {}", part2(&grid))
}

fn part1(grid: &Grid) -> usize {
    grid.iter()
        .filter(|pos| pos.value == '#')
        .map(|pos| count_formed_squares(grid, &pos))
        .sum()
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

fn part2(grid: &Grid) -> i64 {
    let corners: Vec<GridPosition> = grid.iter().filter(|pos| pos.value == '#').collect();

    let mut counter = 0;
    for i in 0..corners.len() {
        for j in (i + 1)..corners.len() {
            let c1 = corners[i];
            let c2 = corners[j];
            if c1.x >= c2.x {
                continue;
            }
            let dir_vector = c2.vector() - c1.vector();

            let sq_vec = if dir_vector.y == 0 || dir_vector.x == 0 {
                Vector2d {
                    x: dir_vector.y.abs(),
                    y: dir_vector.x.abs(),
                }
            } else if dir_vector.x < 0 {
                Vector2d {
                    x: dir_vector.y,
                    y: -dir_vector.x,
                }
            } else {
                Vector2d {
                    x: -dir_vector.y,
                    y: dir_vector.x,
                }
            };

            let c3 = c1.vector() + sq_vec;
            let c4 = c2.vector() + sq_vec;
            if c3.x < 0 || c4.y < 0 {
                continue;
            }

            if grid.inbounds(c3.into())
                && grid.inbounds(c4.into())
                && grid[c3.into()] == '#'
                && grid[c4.into()] == '#'
            {
                counter += 1;
                continue;
            }
        }
    }

    counter
}
