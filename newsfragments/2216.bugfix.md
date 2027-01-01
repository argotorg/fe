An untyped integer passed to `println!` or another format macro now gets a hint to give the integer a type, as in `0 as u256`, instead of a function type that cannot be written there.
