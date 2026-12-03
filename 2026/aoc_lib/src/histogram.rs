use core::fmt;
use std::{
    collections::HashMap,
    hash::Hash,
    ops::{Index, IndexMut},
};
#[derive(Debug)]
pub struct Histogram<'a, T>
where
    T: Eq,
    T: Hash,
{
    hashmap: HashMap<&'a T, u64>,
}
impl<'a, T: std::cmp::Eq + std::hash::Hash> Histogram<'_, T> {
    pub fn from(values: &[T]) -> Histogram<'_, T> {
        let map = values.iter().fold(HashMap::new(), |mut hist, cur| {
            match hist.get(cur) {
                Some(value) => hist.insert(cur, value + 1),
                None => hist.insert(cur, 1),
            };

            hist
        });
        Histogram { hashmap: map }
    }

    pub fn ordered_iter(&self) -> HistogramIterator<'_, T> {
        let mut copy: Vec<(&T, u64)> = self.hashmap.iter().map(|(k, v)| (*k, *v)).collect();
        copy.sort_by(|f, s| f.1.cmp(&s.1));

        HistogramIterator {
            end_index: copy.len(),
            histogram: copy,
            index: 0,
        }
    }
    pub fn clear_at(&mut self, index: &T) {
        if let Some(count) = self.hashmap.get_mut(index) {
            *count = 0;
        }
    }
}

pub struct HistogramIterator<'a, T> {
    histogram: Vec<(&'a T, u64)>,
    index: usize,
    end_index: usize,
}

impl<'a, T> Iterator for HistogramIterator<'a, T> {
    type Item = (&'a T, u64);

    fn next(&mut self) -> Option<Self::Item> {
        if self.index < self.end_index {
            let value = self.histogram[self.index];
            self.index += 1;
            Some(value)
        } else {
            None
        }
    }
}
impl<'a, T> DoubleEndedIterator for HistogramIterator<'a, T> {
    fn next_back(&mut self) -> Option<Self::Item> {
        if self.end_index > self.index {
            self.end_index -= 1;
            Some(self.histogram[self.end_index])
        } else {
            None
        }
    }
}

impl<'a, T: std::cmp::Eq + std::hash::Hash> Index<T> for Histogram<'a, T> {
    type Output = u64;

    fn index(&self, index: T) -> &Self::Output {
        return match self.hashmap.get(&index) {
            Some(val) => val,
            None => &0,
        };
        //return &'a self.hashmap.get(&index).map(|f|*f);
    }
}

/*impl <'a, T: std::cmp::Eq + std::hash::Hash> IndexMut<T> for Histogram<'a, T> {
    //type Idx = T
    fn index_mut(&mut self, index: T) -> &mut Self::Output {
        return &mut self.hashmap.get_mut(&index).unwrap();
    }
}*/

/*pub fn create_histogram<T>(input: &[T]) -> HashMap<&T, u64>
where
    T: Eq,
    T: Hash,
{
    input.iter().fold(HashMap::new(), |mut hist, cur| {
        match hist.get(cur) {
            Some(value) => hist.insert(cur, value + 1),
            None => hist.insert(cur, 1),
        };

        hist
    })
}*/
