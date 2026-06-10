# Functional Features

## Lambda Funcions aka Closures

No need to annotate params or return types. Because these are short lived functions, their types are inferred from usage.

```rust
fn  add_one_v1   (x: u32) -> u32 { x + 1 }
let add_one_v2 = |x: u32| -> u32 { x + 1 };
let add_one_v3 = |x|             { x + 1 };
let add_one_v4 = |x|               x + 1  ;
```

For unannotated closures, the first usage determines the param/return types, I cannot change it later with a different usage.

```rust
let example_closure = |x| x;

// this usage tells the compiler that input and return types are String
let s = example_closure(String::from("hello"));

// I cannot now change the types to i32 
let n = example_closure(5);  // ERROR: [E0308]: mismatched types
```

Depending on the lambda implementation, the compiler picks the least restrictive capture mode the body can get away with.

1. Tries by shared reference (`&T`). The closure will be said to implement the `Fn` trait.
2. Upgrades to mutable reference (`&mut T`) if the implementation mutates the value. The closure implements the `FnMut` trait.
3. Upgrades to by-value (`T`) if the implementation needs ownership, i.e., it consumes, returns, or internally moves the value. The closure implements the `FnOnce` trait. These lambdas can only be called once because after that they have already consumed the value.

<img src="./imgs/fn.png" alt="fn" style="zoom:80%;" />

```rust
let list = vec![1, 2, 3];
println!("Before defining closure: {list:?}");

// byref: impl Fn() borrows a reference to list
let byref = || println!("From closure: {list:?}");

println!("Before calling closure: {list:?}");
byref();
println!("After calling closure: {list:?}");
```

The very act of defining the closure implies that I have already taken a mutable reference, which in effect locks the variable.

```rust
let mut list = vec![1, 2, 3];
println!("Before defining lambda: {list:?}");

// bymutref: impl FnMut() borrows a mutable reference to list
// because of that I have to declare it with a `let mut`
let mut bymutref = || list.push(4);

// [E0502]: cannot borrow `list` as immutable because it is also borrowed as mutable
// println!("Before calling closure: {list:?}");
bymutref();
println!("After calling closure: {list:?}");
```

In the example below I am consuming the `up` variable by pushing it into the vector, this means I am consuming it and it needs to be moved. Even though `FnOnce()` has `FnMut()` as its supertrait, I don't need to declare the closure with a `let mut`.

```rust
let mut quarks = vec![String::from("Strange"), String::from("Charmed")];
let up = String::from("Up");

let bymove = || quarks.push(up);

bymove();
println!("After calling closure: {quarks:?}");

// [E0382]: borrow of moved value: `up`
// println!("After calling closure: {up}");
```

Here is another simple example where the closure moves the captured value out.

```rust
let name = String::from("APTG");

let bymoveout = || name;

let newname = bymoveout();
// name has been consume because it was returned by the closure
// println!("{name}");
println!("{newname}");
```

Here is a real world example of this pattern in action:

```rust
impl<T> Option<T> {
    pub fn unwrap_or_else<F>(self, f: F) -> T
    where
        F: FnOnce() -> T
    {
        match self {
            Some(x) => x,
            None => f(),
        }
    }
}
```

Lets look at the [definition of the `sort_by_key()` method on slices](https://doc.rust-lang.org/std/primitive.slice.html#method.sort_by_key):

```rust 
pub fn sort_by_key<K, F>(&mut self, f: F)
where
    F: FnMut(&T) -> K,
    K: Ord,
```

I might wonder why `F` is `FnMut()` even though it is not mutating its input, which is a read-only reference (`&T`).  It reveals an important distinction: the closure's **argument type** and what the closure will do with the closured variables from its environment. When I write `FnMut(&T) -> K` I am specifying two things:

1. `(&T) -> K`: The closure receives a shared reference to each element. This is about how the closure will interact with its params.
1. `FnMut`: The closure may mutate its own captured environment. This is about the closure will interact with its environment.

These are orthogonal. The closure can read its argument while simultaneously mutating its own capture. It does not have to, i.e., it can be `Fn(&T) -> K` but that is fine because traits are covariant. Making this `FnMut` just makes it very permissive. If `F` had been declared as `Fn` then the following code would be an error:

```rust
let mut call_count = 0;
let mut nums = vec![3, 1, 4, 1, 5, 9, 2, 6];
data.sort_by_key(|x| {
  call_count += 1;
  -*x  // sort descending
});
```

This closure receives a read-only reference `&i32` but increments `call_count` a captured mutable reference. Thus it only implements `FnMut` and not `Fn`.

Even though `FnOnce` is even more permissive than `FnMut` it does have the restriction that it can be called only once. The closure inside `sort_by_key` needs to be called multiple times, possibly N log(N) times.

By declaring `F` as `FnMut`, `sort_by_key` is saying "I'll give you each element through a read-only reference, but feel free to do whatever you want with your own captured state."

## Iterator

There are two traits - `Iterator` and `IntoIterator`. `Iterator` is the actual iterator that yields values in a collection. `IntoIterator` converts a collection into an iterator.

```rust
// Ref: https://doc.rust-lang.org/std/iter/trait.IntoIterator.html
pub trait IntoIterator {
    type Item;
    type IntoIter: Iterator<Item = Self::Item>;

    // Required method
    fn into_iter(self) -> Self::IntoIter;
}

// https://doc.rust-lang.org/std/iter/trait.Iterator.html
pub trait Iterator {
    type Item;
    
    // 76 more methods
}
```

As can be seen, `IntoIterator` has only one "free" (my term) associated type, `Item`, the second associated type `IntoIter` is declared in terms of `Item`. The only method on this trait `into_iter()` returns the `Iterator ` implementation. Most collections including `Vec` implement this trait. For `Vec`, the concrete type `into_iter()` returns is, confusingly enough, [`IntoIter<T>`](https://doc.rust-lang.org/std/vec/struct.IntoIter.html) which implements the `Iterator` trait.

```rust
impl<T, A> Iterator for IntoIter<T, A>
    where A: Allocator,
    type Item = T
```

As can be seen, the items yielded by `IntoIter<T>` are of type `T`. This means, that after I have consumed `IntoIter<T>`, the original `Vec` is no longer usable.

```rust
let quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Up"),
    String::from("Down"),
    String::from("Top"),
    String::from("Bottom"),
];
// calling .into_iter() here will consume all the elements of quarks
// rendering it unsable.
let totlen: usize = quarks.into_iter().map(|q| q.len()).sum();
println!("Total Length: {totlen}");
println!("{quarks:?}");  // ERROR: [E0382]: borrow of moved value: `quarks`
```

As part of the `Deref<Target=[T]>` implementation, `Vec` also has an `iter()` method that returns a [`Iter<'_, T>`](https://doc.rust-lang.org/std/slice/struct.Iter.html) struct. This also implements the `Iterator` trait:

```rust
impl<'a T> Iterator for Iter<'a, T>
    type Item = &'a T
```

As can be seen, here the iterator yields a read-only reference to the contained elements. Using this iterator is more downstream friendly.

```rust
// call .iter() will keep the vector usable for later
let totlen: usize = quarks.iter().map(|q| q.len()).sum();
println!("Total Length: {totlen}");
println!("{quarks:?}");
```

To borrow mutable references, I can use the `iter_mut()` method.

> The reason I have to specify the type of `totlen` in the above example is because this is how the `sum` method is defined:
> ```rust
> fn sum<S>(self) -> S
> where
>     S: Sum<Self::Item>
> ```
>
> The return type `S` is a generic trait, and the only constraint it has is that `S` must be summable from the items of `Self::Item`. Technically speaking, I can implement the `Sum<usize>` trait for any concrete type, the compiler has no way of knowing which concrete implementation I want. Of course practically speaking, in the `std` module, the only type that has implemented `Sum<usize>` is `usize`, but it is not a guaruntee. I'll hit this with several other "polymorphic return" iterator methods.

There are some `Iterator` methods that accept an `IntoIterator` param. Fortunately, all `Iterator`s implement `IntoIterator` where the `into_iter()` methods returns itself. So I can just pass in iterators that borrow values instead of into-iterators that consume values to such methods.

```rust
impl<I: Iterator> IntoIterator for I {
    type Item = I::Item;
    type IntoIter = I;
    fn into_iter(self) -> I { self }
}
```

> This kind of code where a trait implements another trait is called a "blanket" implementation in Rustland.

### Reusing the Buffer: In-Place Collect

When I do `vec.into_iter().collect::<Vec<T>>()` I might expect a fresh allocation and a copy of every element. But the standard library is cleverer than that - it often reuses the exact same heap buffer. I can see this directly by printing the buffer addresses with `.as_ptr()`.

```rust
let quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Up"),
    String::from("Down"),
];
println!("{:p}", quarks.as_ptr());

let q: Vec<String> = quarks.into_iter().collect();
println!("{:p}", q.as_ptr());  // SAME address as before
```

First, I have to be precise about what `as_ptr()` points at. A `Vec<String>` is a 3-word `(ptr, len, cap)` struct on the stack. The `ptr` points to a **heap buffer** holding the `String` elements laid out contiguously. Each `String` is *itself* a 3-word `(ptr, len, cap)` struct whose `ptr` points to a *separate* heap allocation holding the actual characters. `as_ptr()` returns the address of the **outer buffer** - the array of `String` structs - not the character data.

```
quarks (stack)          heap buffer (as_ptr points here)
[ptr, len=4, cap=4] --> [ String, String, String, String ]
                            |
                            +--> "Strange" (separate heap alloc)
```

The reason the addresses match is a stdlib specialization (`SpecFromIter`). `into_iter()` produces a `vec::IntoIter<T>` that **takes ownership of the original buffer** rather than copying it. When I `collect()` it *back into a `Vec<T>` of the same type*, the specialization recognizes it already owns a perfectly good `Vec<T>` buffer and just hands the original allocation straight back. Ownership of the buffer simply passes `quarks` $\rightarrow$ `IntoIter` $\rightarrow$ `q`. No allocation, no copy.

The surprising part is that this still holds when I chain adapters like `map` or `filter`. Those types implement `InPlaceIterable`, and the in-place collect writes each result **back into the same buffer** as it goes (as long as the output element type has layout - size and alignment - compatible with the input, e.g. `String` $\rightarrow$ `String`). If I mapped `String` $\rightarrow$ `u8` (different size), the buffer couldn't be reused and the address would change.

**How does `filter` stay in-place when it removes elements?** This was my main confusion - the result `Vec` still needs its `String` structs contiguous in memory. The trick is a **two-cursor** walk over the same buffer: a **read index** that advances on every element, and a **write index** that advances only when an element is *kept*. For `filter` the write index always falls behind the read index, so the invariant `write_idx <= read_idx` always holds - I never clobber an element I haven't read yet. The survivors get compacted toward the front, written sequentially from index 0, so they end up contiguous exactly as a `Vec` requires.

```
slot:        0    1    2    3
initial:   [ S ][ C ][ U ][ D ]      (keep S and U)

read=0  S kept  -> write slot 0  (write 0->1)
read=1  C drop  -> run C's destructor, write stays 1
read=2  U kept  -> write slot 1  (write 1->2)
read=3  D drop  -> run D's destructor, write stays 2

final:     [ S ][ U ][ ? ][ ? ]      len = 2, cap = 4
```

Two things to note from the trace. The filtered-out elements (`C`, `D`) are `String`s with their own heap allocations - when `filter` drops them their destructors run right then, freeing the inner character buffers, so there's no leak. And the result keeps the original `cap = 4` with `len = 2`; the trailing slots are just unused excess capacity. Same outer buffer, so `as_ptr()` is unchanged.

This is why `InPlaceIterable` is only implemented for adapters where **each input yields at most one output, consumed in lockstep** - `map`, `filter`, `filter_map`, `enumerate`, `take`, `skip`, etc. It is *not* implemented for adapters that can produce *more* outputs than inputs, like `flat_map` / `flatten`, because there the write cursor could overtake the read cursor and clobber unread elements. Those fall back to a normal allocate-and-fill collect.

> This reuse is a library optimization, not a language guarantee. It is a great window into how `Vec` and its iterators work, but I should never write code that *depends* on the addresses being equal.

### Useful Methods

* `chain(other: IntoIterator)` (not rust syntax)

* `zip(other: IntoIterator)`

* `map(f: F) where F: FnMut(Self::Item) -> B`

* `flatten()`

* `for_each(f: F) where F: FnMut(Self::Item)`

* `filter(predicate: P) where P: FnMut(&Self::Item) -> bool`

* `enumerate()`

* `skip(n)`

* `take(n)`

* `scan(init_state: St, f: F) where F: FnMut(&mut St, Self::Item) -> Option<B>`

* `inspect(f: F) where F: FnMut(&Self::Item)`

* `collect()`

* `fold(init: B, f: F) where F: FnMut(B, Self::Item) -> B`

* `reduce(f: F) where F: FnMut(Self::Item, Self::Item) -> Self::Item`

* `all(f: F) where F: FnMut(Self::Item) -> bool`

* `any(f: F) where F: FnMut(Self::Item) -> bool`

* `find(predicate: P) where P: FnMut(&Self::Item) -> bool`

* `max()`, `min()`, `max_by_key()`, `max_by()`, `min_by_key()`, `min_by()`

* `rev()`

* `sum()`

* `product()`

* `cmp(other)`, `partial_cmp(other)`, `eq(other)`, `ne(other)`, `lt(other)`, `le(other)`, `gt(other)`, `ge(other)` where `other: IntoIterator`

* `is_sorted()`, `is_sorted_by(compare: F) where F: FnMut(&Self::Item, &Self::Item) -> bool`, `is_sorted_by_key(f)`

  

  There are some methods like `filter`, `find`, etc. whose closures take a reference to the contained item. This is because the iterator wants to retain ownership of the elements so that they can be yielded downstream. However, if I use these with an iterator that yields references to begin with, I'll end up with a double reference inside the closure. 

  ```rust
  // somequarks: impl Iterator<Item = &String>
  // quark inside the closure: &&String
  let somequarks = quarks.iter().filter(|quark| quark.len() <= 4);
  ```

  Because of auto-deref I can just say `quark.len()` and it "just works". This is good for movable types, but for copyable types I'll need to remember to deref.

  ```rust
  nums.iter().filter(|&&x| x > 3);  // x: i32
  nums.iter().filter(|&x| *x > 3);  // x: &i32
  ```
  
  ## Monads in Rust
  
  TODO
  
  `Option::map`, `Option::and_then`, `?` syntax, etc.
  
  * `Option::ok_or_else()`
  * `Option::map()`
  * `Option::and_then()`
  * `bool.ok_or()`
  * `bool.ok_or_else()`
  * `bool.then()`
  * `bool.then_some()`

## Worked Out Examples

```rust
trait SortedExt: Iterator + Sized
where
    Self::Item: Ord,
{
    fn sorted(self) -> std::vec::IntoIter<Self::Item> {
        let mut v: Vec<_> = self.collect();
        v.sort();
        v.into_iter()
    }
}

impl<I> SortedExt for I
where
    I: Iterator,
    I::Item: Ord,
{
}

// word: &str
let word = "HeLlo";
let target: String = word.to_lowercase().chars().sorted().collect();
```

The `.chars()` method returns a `Char<'_>` object that implements an `Iterator<char>`. The `sorted()` method `.collect()` this iterator into a some vector, sorts it inplace, and returns an `IntoIter<char>` object, which is also an `Iterator<char>`. Then I collect it all in a string because `String` implements an `FormIterator` trait that can take an iterator of chars and creates a string out of it.
