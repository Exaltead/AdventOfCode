use std::ops::Sub;

pub struct Vector {
    values: Vec<i64>,
}

impl Vector {
    pub fn from(vals: &[i64]) -> Vector {
        Vector {
            values: vals.to_vec(),
        }
    }

    pub fn dot_product(&self, other: &Vector) {
        if self.values.len() != other.values.len() {
            panic!("Vector sizes must match")
        }

        let mut acc = 0;
        for i in 0..self.values.len() {
            acc += self.values[i] * other.values[i]
        }
    }
}

impl Sub for Vector {
    type Output = Vector;

    fn sub(self, rhs: Self) -> Self::Output {
        let mut result = vec![0; self.values.len()];

        for i in 0..self.values.len() {
            result[i] = self.values[i] - rhs.values[i]
        }

        Vector { values: result }
    }
}
