# Printing Pointer Addresses

To print the memory address that a reference points to, use the `{:p}` ("pointer") format specifier. It works directly on references and raw pointers.

```rust
let x = 42;
let r = &x;
println!("{:p}", r);        // e.g. 0x7ffd5a8c3b4c - the address of x
println!("{:p}", &x);       // same thing
```

The one thing to watch for is double references. `{:p}` prints the address of whatever the pointer points at, so if `r` is already a `&T` and I pass `&r`, I get the address of the reference variable `r` itself, not the address of the underlying value.

```rust
let x = 42;
let r = &x;
println!("{:p}", r);        // address of x
println!("{:p}", &r);       // address of r itself - a different address
```

## Slices and Vecs

`{:p}` on `&some_slice` gives the address of the slice reference, which usually isn't what I want. To get the address of the underlying buffer, use `.as_ptr()`. This is the cleanest way to confirm that a sub-slice is just an offset into the same backing array rather than a fresh allocation - exactly the kind of thing I want to verify in a recursive binary search or quicksort.

```rust
let vals = vec![1, 2, 3];
println!("{:p}", vals.as_ptr());   // address of the heap buffer

let sub = &vals[1..];
println!("{:p}", sub.as_ptr());    // points one element into the same buffer
```

## Getting the address as a number

`{:p}` is great for a quick visual, but if I want to do arithmetic with the address (e.g. compute the byte offset between two elements), I cast through a raw pointer to `usize`.

```rust
let addr = r as *const i32 as usize;
println!("{}", addr);           // decimal
println!("{:#x}", addr);        // hex with the 0x prefix
```

## Summary

- `{:p}` - quick visual print of a reference or raw pointer.
- `.as_ptr()` - the address of a slice's or Vec's underlying buffer (not the slice reference).
- cast `as *const T as usize` - when I need the address as a number to compute with.
