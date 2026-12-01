pub mod parse;
pub mod histogram;
pub mod timer;

// Optional: one-line import for day crates
pub mod prelude {
    pub use crate::parse::*;
    pub use crate::histogram::*;
    pub use crate::timer::*;
}
