pub mod gird;
pub mod histogram;
pub mod parse;
pub mod timer;
pub mod vector;

// Optional: one-line import for day crates
pub mod prelude {
    pub use crate::gird::*;
    pub use crate::histogram::*;
    pub use crate::parse::*;
    pub use crate::timer::*;
    pub use crate::vector::*;
}
