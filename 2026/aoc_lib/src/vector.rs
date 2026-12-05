use std::{
    fmt::Display,
    ops::{Add, Sub},
};

#[derive(Debug, Clone, Copy)]
pub struct Vector2d {
    pub x: i64,
    pub y: i64,
}

pub enum Axis {
    Vertical,
    Horizontal,
}

impl Vector2d {
    pub fn from(x: usize, y: usize) -> Vector2d {
        Vector2d {
            x: i64::try_from(x).unwrap(),
            y: i64::try_from(y).unwrap(),
        }
    }

    pub fn mirror(&self, axis: Axis) -> Vector2d {
        return match axis {
            Axis::Vertical => Vector2d {
                x: self.x,
                y: -self.y,
            },
            Axis::Horizontal => Vector2d {
                x: -self.x,
                y: self.y,
            },
        };
    }
}

impl Sub for Vector2d {
    type Output = Self;

    fn sub(self, rhs: Self) -> Self::Output {
        Vector2d {
            x: self.x - rhs.x,
            y: self.y - rhs.y,
        }
    }
}

impl Add for Vector2d {
    type Output = Self;

    fn add(self, rhs: Self) -> Self::Output {
        Vector2d {
            x: self.x + rhs.x,
            y: self.y + rhs.y,
        }
    }
}

impl Into<(usize, usize)> for Vector2d {
    fn into(self) -> (usize, usize) {
        if self.x < 0 || self.y < 0 {
            panic!("Trying to convert {self}");
        }
        (self.x.try_into().unwrap(), self.y.try_into().unwrap())
    }
}
impl Display for Vector2d {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "({0},{1})", self.x, self.y)
    }
}
