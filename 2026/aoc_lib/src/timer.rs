use std::time::Instant;

pub fn with_timing<T>(f: impl Fn() -> T) -> T {
    let now = Instant::now();
    let result = f();
    let timed = now.elapsed();
    if timed.as_secs() > 0 {
        print!("Execution time {}s ", now.elapsed().as_secs());
    } else if timed.as_millis() > 0 {
        print!("Execution time {}ms ", now.elapsed().as_millis());
    } else {
        print!("Execution time {}µs ", now.elapsed().as_micros());
    }
    result
}
