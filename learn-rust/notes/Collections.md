# Collections

## HashMap

#### Creating a new HashMap

No need to specify the key/value types, they will be inferred later on when data is inserted.

```rust
use std::collections::HashMap;

let mut cookies = HashMap::new();
```

#### Inserting Data

Inserting data into hashmaps will move the ownership to the hashmap. 

```rust
let name = String::from("Strange");
let value = 10;
let mut hsh = HashMap::new();
hsh.insert(name, value);  // ownership got moved here
println!("{value}");  // this works because the value got copied
println!("{name}");  // ERROR: [E0382] Error: borrow of moved value: `name`
```

Inserting the same key multiple times will **silently** overwrite the existing value.

```rust
hsh.insert(String::from("Strange"), 20);
// Now "Strange" will have value 20 instead of 10
```

#### Reading Data

```rust
// key has to be &String or &str
// strange: Option<&i32>
let strange = hsh.get("Strange");
```

If the contained value is a copy-type, I can convert it to an `Option<i32>` by using `Option`'s `copied()` method. After that just use `unwrap_or()` to ensure a default value in case the key was missing.

```rust
// strange: i32
let strange = hsh.get(&key).copied().unwrap_or(0);
```

Even though the wrapped value is a reference, it is not a mutable reference, so I cannot change it. To get a mutable reference I can use `get_mut`.

```rust
if let Some(strange) = hsh.get_mut("Strange") {
    *strange = 20;
}
// Now "Strange" will have value 20 instead of 10
```

#### Iterating

Most basic form is to iterate through the hash map which yields a tuple of key-value pairs.

```rust
// key: &String, value: &i32
for (key, value) in &hsh {
    println!("[{key}]: {value}");
}
```

I can iterate through only the keys or only the values:

```rust
// key: &String
for key in hsh.keys() {
    println!("{key}");
}

// value: &i32
for value in hsh.values() {
    println!("{value}");
}
```

#### Querying

```rust
// sz: usize
let sz = hsh.len();

// empty: bool
let empty = hsh.is_empty();

// haskey: bool
let haskey = hsh.contains_key("Charmed");
```

#### Updating

The `Entry` object is available on bunch of different collections and can be used for updating. It is an enum with two variants `Occupied` and `Vacant`. Getting the entry requires the actual key object, not just a reference.

```rust
let strange = hsh.entry(String::from("Strange"));
```

Typically this is chained with `or_insert` or `and_modify` or both. `or_insert` will act on a `Vacant` entry to insert a new value for the given key. If the entry is `Occupied`, it does nothing.

```rust
let strange_key = String::from("Strange");
// I have to pass strange_key and **not** &strange_key
// the key already exists, so this is a noop.
// value of Strange remains unchanged.
// strange: &mut i32
let strange = hsh.entry(strange_key).or_insert(20);
println!("strange: {strange}");

// Up is inserted with a value of 12
let up_key = String::from("Up");
// up: &mut i32
let up = hsh.entry(up_key).or_insert(12);
println!("up: {up}");
```

`or_insert()` returns a mutable reference to the original or the newly inserted value, so it can be further changed if needed. Here is a typical pattern for using this:

```rust
let mut count = HashMap::new();
let message = "she sells sea shells by the sea shore";

for letter in message.chars() {
    *count.entry(letter).or_insert(0) += 1;
}
```

I can also use `or_insert_with(func)` which will evaluate the function only if the key does not exist. This  is useful if the value I want to insert is expensive to compute or has some side-effects.

```rust
// will run every time this code is run, regardless of whether the user already existed!
users.entry(user_id).or_insert(insert_into_db(User::new(user_id)));

// instead do this
users.entry(user_id).or_insert_with(|| insert_into_db(User::new(user_id)));
```

`and_modify` is kind of an inverse of `or_insert_with`, it works on an `Occupied` entry, the difference is that it returns the entry object. This makes it possible to have code that looks like `if entry exists then modify it this way, otherwise insert a new entry like this.`. The other difference is that it provides a mutable reference of the value to the function.

```rust
users.entry(user_id)
    .and_modify(|u| u.last_seen = now)
    .or_insert_with(|| User::new(user_id, now))
```

`or_default()` will insert the default value for the value. This is useful when the value type is a struct.

```rust
let mut map: HashMap<&str, Option<u32>> = HashMap::new();
map.entry("poneyland").or_default();

assert_eq!(map["poneyland"], None);
```

#### Deleting

The `remove` method returns the actual value object that was present in the dict (not a reference) wrapped in an `Option`. If the key is not present, it returns `None` variant.

```rust
let mut hsh = HashMap::new();
hsh.insert(1, String::from("one"));
let tp = hsh.remove(&1);
assert_eq!(Some(String::from("one")), tp);
assert_eq!(None, hsh.remove(&2));
```

## Vectors

#### Creating

Can use the `vec!` macro or the `Vec<T>::new()` associated method to create new vectors.

```rust
let mut quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Top"),
    String::from("Bottom"),
];

let mut spins = vec![0.5; 6];

// Type will be inferred after an element is added to the vector.
let mut gluons = Vec::new();

assert_eq!([1, 2].repeat(3), vec![1, 2, 1, 2, 1, 2]);
```

All elements in a vector must be of the same type.

#### Writing Data

```rust
// .push()
gluons.push(String::from("Red"));
// .push_mut()
let sp: &mut f64 = spins.push_mut(0.5);

// .extend()
quarks.extend([
  String::from("Up"),
  String::from("Down")
]);

// insert element 1.0 at index [2]
spins.insert(2, 1.0);

// Get a mutable reference and change it
let sp: &mut f64 = &mut spins[1];
*sp = *sp * -1.0;
// spins: [ 0.5 -0.5 0.5 0.5 0.5 0.5 ]

let mut quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Up"),
    String::from("Bottom"),
];
// quark: &mut String
let quark = &mut quarks[2];
*quark = String::from("Top");
// quarks: [ Strange Charmed Top Bottom ]

let strange = &mut quarks[0];
strange.push_str("_Very");
// quarks: [ Strange_Very Charmed Top Bottom ]

// safely get mutable reference
let mut quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Up"),
    String::from("Bottom"),
];
// quark: &mut String
if let Some(quark) = quarks.get_mut(2) {
    *quark = String::from("Top");
}

// .append()
let mut vec = vec![1, 2, 3];
let mut vec2 = vec![4, 5, 6];
vec.append(&mut vec2);
assert_eq!(vec, [1, 2, 3, 4, 5, 6]);
assert_eq!(vec2, []);
```

#### Reading Data

```rust
// This will not work because it will require a move of the first element rendering the
// vector useless
let strange = quarks[0];  // ERROR

// Use a reference to the vector to get back a reference to the element
// this is equivalent to &(quarks[0])
let strange: &String = &quarks[0]; 

// get is safe and get both individual elements as well as range slices
let mut quarks = vec![
    String::from("Strange"),
    String::from("Charmed"),
    String::from("Up"),
    String::from("Bottom"),
];
// maybe_strange: Option<&String>
let maybe_strange = quarks.get(0);
assert_eq!(Some(&String::from("Strange")), maybe_strange);

let mut nums = vec![0, 1, 2, 3, 4, 5];
let somenums: Option<&[i32]> = nums.get(2..4);
assert_eq!(Some(&[2, 3][..]), somenums);

let num: Option<&i32> = nums.get(1);
assert_eq!(Some(&1), num);
```

#### Iterating

```rust
// Yield immutable references to the elements
for quark: &String in &quarks {
  println!("{quark}");
}

// For copy types I can strip the reference and get a copy of the element
// nums: Vec<i32>
let nums = vec![1, 2, 3, 4, 5];
// &num: i32
for &num in &nums {
    println!("{num}");
}
// This obviously won't work for strings because it is not copyable

// Yield mutable references to the elements
for spin: &mut f64 in &mut spins {
  *spin = -1.0 * (*spin);
}

// .iter() returns the iterator
let x = &[1, 2, 4];
let mut iterator = x.iter();

assert_eq!(iterator.next(), Some(&1));
assert_eq!(iterator.next(), Some(&2));
assert_eq!(iterator.next(), Some(&4));
assert_eq!(iterator.next(), None);

// .iter_mut() returns an iterator with mutable elements
let x = &mut [1, 2, 4];
for elem in x.iter_mut() {
    *elem += 2;
}
assert_eq!(x, &[3, 4, 6]);

// .windows() returns a sliding window over the elements
let slice = ['l', 'o', 'r', 'e', 'm'];
let mut iter = slice.windows(3);
assert_eq!(iter.next().unwrap(), &['l', 'o', 'r']);
assert_eq!(iter.next().unwrap(), &['o', 'r', 'e']);
assert_eq!(iter.next().unwrap(), &['r', 'e', 'm']);
assert!(iter.next().is_none());

// no windows_mut() because of ownership reasons

// .chunks() similar to a windows but not a sliding window
let slice = ['l', 'o', 'r', 'e', 'm'];
let mut iter = slice.chunks(2);
assert_eq!(iter.next().unwrap(), &['l', 'o']);
assert_eq!(iter.next().unwrap(), &['r', 'e']);
assert_eq!(iter.next().unwrap(), &['m']);
assert!(iter.next().is_none());

// .chunks_mut()
let v = &mut [0, 0, 0, 0, 0];
let mut count = 1;

for chunk in v.chunks_mut(2) {
    for elem in chunk.iter_mut() {
        *elem += count;
    }
    count += 1;
}
assert_eq!(v, &[1, 1, 2, 2, 3]);

// chunks_exact(), chunks_exact_mut()
```

#### Slicing

The slice type is `&[T]` and `&mut [T]`. I can get a slice of the vector by using the range operator - `&nums[2..5]` will give me references elements at indices 2, 3, and 4. I can get mutable references in a mutable slice `&mut nums[2..5]`. The mutable slice is not a vector, so I cannot `push()` any elements in it, but I can change existing elements.

```rust
let mut nums: Vec<i32> = vec![0, 1, 2, 3, 4, 5];
let somenums: &mut [i32] = &mut nums[1..4];
somenums[2] = 100 * somenums[2];
// nums = [ 0 1 2 300 4 5 ]
```

The index operator does is a complex syntax sugar. The last line desguars to -

```rust
*somenums.index_mut(2) = 100 * *somenums.index(2);
```

`index_mut()` retruns a `&mut T`, and `index()` returns a `&T`. Rust compiler will call the right one based on the context. Then it will automatically dereference it, so `somenums[2]` in the LHS will desguar into `*(somenums.index_mut(2))`, which in turn will become `*(&mut i32)`, which can be assigned to. Similarly `*(somenums.index(2))` will become `*(&i32)` which will read the value at the reference. This is why when I try to do -

```rust
*somenums[1] = *somenums[1] * -1;  // ERROR: [E0614]: type `i32` cannot be dereferenced
```

will error out saying I am trying to dereference `i32`, because here is what is happening -

```rust
*somenums[1]
=> *(*somenums.index(1))
=> *(*(&i32))
=> *(i32)
```

As a general rule, I should not use the deref op with the index op because the index op already does dereffing for me. If I don't use the index op, then I have to use the deref op -

```rust
let n: &mut i32 = &mut somenums[0];
*n = *n * -1;
```

When passing to functions, prefer taking in a slice, that way, both arrays and vectors will work with the function.

```rust
use std::fmt::Display;

fn print_slice<T: Display>(vals: &[T]) {
    for val in vals {
        println!("{val}");
    }
}

// nums: Vec<i32>
let nums = vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9];
print_slice(&nums[2..5]);

// names: [String; 2]
let names = [String::from("Strange"), String::from("Charmed")];
print_slice(&names);
```

> 💣 The type of `&[1, 2, 3]` is **not** a slice, it is a reference to a 3-element array `&[i32; 3]` ! So I cannot do something like:
>
> ```rust
> let mut nums = vec![0, 1, 2, 3, 4, 5];
> let somenums: Option<&[i32]> = nums.get(2..4);
> assert_eq!(Some(&[2, 3]), somenums);  // ERROR: [E0308]: mismatched types
> ```
>
> Instead I have to do the following:
>
> ```rust
> assert_eq!(Some(&[2, 3][..]), somenums);
> ```
>
> Of course if I unwrap the values then I can compare because the deref trait will do its magic.
>
> ```rust
> let somenums: &[i32] = nums.get(2..4).unwrap();
> assert_eq!(&[2, 3], somenums);
> ```

#### Deleting

```rust
spins.remove(idx);

let down = quarks.pop();
assert_eq!(Some(String::from("Down")), down);

let mut nums = vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9];
let last: Option<i32> = nums.pop_if(|n: &mut i32| *n % 3 == 0);
assert_eq!(Some(9), last);

// removes all elements in the array
spins.clear();

let v = &[10, 40, 30];
assert_eq!(v.strip_prefix(&[10]), Some(&[40, 30][..]));
assert_eq!(v.strip_prefix(&[10, 40]), Some(&[30][..]));
assert_eq!(v.strip_prefix(&[10, 50]), None);

let v = &[10, 40, 30];
assert_eq!(v.strip_suffix(&[30]), Some(&[10, 40][..]));
assert_eq!(v.strip_suffix(&[50]), None);
```

#### Querying

```rust
let mut nums = vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9];
assert_eq!(10, nums.len());

nums.clear();
assert!(nums.is_empty());

let v = [10, 40, 30];
assert!(v.contains(&30));
assert!(!v.contains(&50));

let v = [10, 40, 30];
assert!(v.starts_with(&[10]));
assert!(v.starts_with(&[10, 40]));
assert!(!v.starts_with(&[50]));

let v = [10, 40, 30];
assert!(v.ends_with(&[30]));
assert!(v.ends_with(&[40, 30]));
assert!(!v.ends_with(&[50, 30]));

assert!([1, 2, 2, 9].is_sorted());
assert!(![1, 3, 2, 4].is_sorted());

assert!([1, 2, 2, 9].is_sorted_by(|a, b| a <= b));

assert!(["c", "bb", "aaa"].is_sorted_by_key(|s| s.len()));
```

#### head & tail

I can do `let (head, tail) = (&nums[0], &nums[1..]);` to get the head and tail of a sequence, or `let (init, last) = (&nums[..nums.len() - 1], &nums[nums.len() - 1]);` but it is not safe with empty sequences. For head and tail, Rust has `first()` and `split_first()` along with their mutable counterparts `first_mut()` and `split_first_mut()` all of which return `Option<T>`, with `Some(T)` if the sequence is not empty and `None` for empty sequences.

```rust
if let Some(head) = quarks.first() {
    assert_eq!(&quarks[0], head);
} else {
    assert!(false);
}

if let Some((head, tail)) = quarks.split_first() {
    assert_eq!(&String::from("Strange"), head);
    assert_eq!(&quarks[1..], tail);
} else {
    assert!(false);
}
```

```rust
if let Some(head) = quarks.first_mut() {
    head.push_str("st");
    assert_eq!(&String::from("Strangest"), &quarks[0]);
} else {
    assert!(false);
}

if let Some((head, tail)) = quarks.split_first_mut() {
    head.push_str(" yet");
    // tail.push("Bottom");  Will not work because tail is a slice reference
    tail[1] = String::from("Up");
    assert_eq!(&String::from("Strangest yet"), &quarks[0]);
    assert_eq!(
        &[
            String::from("Charmed"),
            String::from("Up"),
            String::from("Down"),
        ],
        &quarks[1..]
    );
}
```

For init and last we can use `last()` and `split_last()` along with `last_mut()` and `split_last_mut()` in a similar fashion. If I want to modify the original slice, I can use the `split_off_*` variants of these methods.

There are a bunch of more general splitting functions.

```rust
let mut nums = vec![0, 1, 2, 3, 4, 5];
// left: &[i32], right: &[i32]
let (left, right) = nums.split_at(3);
// left = [0, 1, 2]
// right = [3, 4, 5]

let mut nums = vec![0, 1, 2, 3, 4, 5];
// left: &mut [i32], right: &mut [i32]
let (left, right) = nums.split_at_mut(3);
right[0] = 10 * right[0];
// left = [0, 1, 2]
// right = [30, 4, 5]

let mut nums = vec![10, 40, 30, 20, 60, 50];
for group in nums.split(|n| n % 3 == 0) {
    print_slice("Group: ", group);
}
// Output:
// Group: : [ 10 40 ]
// Group: : [ 20 ]
// Group: : [ 50 ]

let mut v = [10, 40, 30, 20, 60, 50];
for group in v.split_mut(|num| *num % 3 == 0) {
    group[0] = 1;
}
assert_eq!(v, [1, 40, 30, 1, 60, 1]);
```

Similar to `split()` which takes in a predicate, there are also `split_inclusive()` if I want to include the matched elements in the group, `splitn()` if I want at most n groups.

#### Chunking

We already saw `chunk()` method in the iterating section, which returns an iterator of fixed length chunks. There the chunk size was given as a method param and could be determined at runtime. There are a bunch of other chunking methods which return the chunks at once, but for these the chunk size must be known at compile time.

```rust
let nums = vec![1, 2, 3, 4, 5, 6, 7];
let (chunks, remainder) = nums.as_chunks::<3>();
for chunk in chunks {
    println!("Chunk: {chunk:?}");
}
println!("Remainder: {remainder:?}");

// Outputs:
// Chunk: [1, 2, 3]
// Chunk: [4, 5, 6]
// Remainder: [7]
```

Generalizing `first()` and `split_first()` we also have `first_chunk()` and `split_first_chunk()` along with their mutable counterparts `first_chunk_mut()` and `split_first_chunk_mut()` to get the first N elements and the rest. And similarly we have `last_chunk()` and `split_last_chunk()` along with `last_chunk_mut()` and `split_last_chunk_mut()`. 

There are more chunking methods including chunking by a function.

#### Sorting

```rust
// sort
let mut v = [4, -5, 1, -3, 2];
v.sort();
assert_eq!(v, [-5, -3, 1, 2, 4]);

// sort_by
let mut v = [4, -5, 1, -3, 2];
v.sort_by(|a, b| a.cmp(b));
assert_eq!(v, [-5, -3, 1, 2, 4]);

// reverse sorting
v.sort_by(|a, b| b.cmp(a));
assert_eq!(v, [4, 2, 1, -3, -5]);

// sort_by_key
let mut v = [4i32, -5, 1, -3, 2];
v.sort_by_key(|k| k.abs());
assert_eq!(v, [1, 2, -3, 4, -5]);
```

#### Misc

```rust
let mut nums = vec![0, 1, 2, 3, 4, 5, 6, 7, 8, 9];
let newnums = vec![20, 30, 40];
let oldnums: Vec<i32> = nums.splice(2..7, newnums).collect();

// nums = [0, 1, 20, 30, 40, 7, 8, 9]
// oldnums = [2, 3, 4, 5, 6]
```

```rust
let mut v = ["a", "b", "c", "d", "e"];
v.swap(2, 4);
assert!(v == ["a", "b", "e", "d", "c"]);
```

```rust
let mut v = [1, 2, 3];
v.reverse();
assert!(v == [3, 2, 1]);
```

```rust
let mut buf = vec![0; 10];
buf.fill(1);
assert_eq!(buf, vec![1; 10]);

let mut buf = vec![1; 10];
buf.fill_with(Default::default);
assert_eq!(buf, vec![0; 10]);
```

```rust
assert_eq!(["hello", "world"].concat(), "helloworld");
assert_eq!([[1, 2], [3, 4]].concat(), [1, 2, 3, 4]);
```

```rust
assert_eq!(["hello", "world"].join(" "), "hello world");
assert_eq!([[1, 2], [3, 4]].join(&0), [1, 2, 0, 3, 4]);
assert_eq!([[1, 2], [3, 4]].join(&[0, 0][..]), [1, 2, 0, 0, 3, 4]);
```

## Strings

One way to initialize a string is `let x = "Avilay";` this makes it of type `&str`, which is a reference to the type `str`. This is different from `String`. I am not sure if this goes on the heap or the stack but my hunch is that it goes on the heap because the author of `str` data type did not know the size in bytes to allocate. When I am using it, of course the compiler does know the size but that does not help in stack allocation. Here is my mental model of what this looks like -

<img src="./imgs/str.png" alt="copy" style="zoom:80%;" />

When I slice a `String` I get back a `&str`, my mental model is that I get reference to the heap address. Not sure if this is correct or not. In general, whenever I am passing strings as input params to functions, I should use `&str` so it will work with everything. Whenever I am returning a string created inside the function, it will have to a `String` type because the value will have to be `move` d to the caller.

### Useful methods

* `into_bytes() -> Vec<u8>`

* `as_bytes() -> &[u8]`

* `chars() -> Chars<'_>`

* `bytes() -> Bytes<'_>`

* `as_str()`

* `as_mut_str()`

* `push_str(string: &str)`

* `push(ch: char)`

* `pop() -> Option<char>`

* `remove(idx: usize) -> char`

* `insert(idx: usize, ch: char)`

* `insert_str(idx; usize, string: &str)`

* `len()` - gives the number of bytes, not the number of grapheme clusters

* `is_empty()`

* `contains(pat: P) where P: Pattern`

* `starts_with(pat: P)`

* `ends_with(pat: P)`

* `find(pat: P)`

* `split(pat: P)`

* `matches(pat: P)`

* `trim_matches(pat: P)`

* `split_off(at: usize) -> String`

* `split_at(mid: usize) -> (&str, &str)`

* `split_at_mut(mid: usize) -> (&mut str, &mut str)`

* `split_whitespace() -> SplitWhiteSPace<'_>`

* `lines() -> Lines<'_>`

* `trim()`, `trim_start()`, `trim_end()`

* `strip_prefix(prefix: P) -> Option<&str>`

* `strip_suffix(prefix: P) -> Option<&str>`

* `clear()`

* `replace_range(range: R, replace_with: &str)`

* `replace(from: P, to: &str) -> String`

* `into_boxed_str() -> Box<str>`

* `is_char_boundary(index: usize)`

* `get(i: I) -> Option<&<I as SliceIndex<str>>::Output> where I: SliceIndex<str>`

* `get_mut(i: I)`

* `parse() -> Result<F, <F as FromStr>::Err> where F: FromStr`

* `escape_default()`

* `to_lowercase() -> String`, `to_uppercase()`

* `repeat(n: usize)`

  
