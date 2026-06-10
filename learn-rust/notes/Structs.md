# Structs

To make my structs printable I can decorate them with the `Debug` trait.

```rust
#[derive(Debug)]
struct Cookie {
  flavor: String,
  calories: i32
}

println!("{cookie:?}")
// Output: Cookie { flavor: "Chocolate Chip", calories: 200 }
```

### Field Init Shorthand

```rust
struct Cookie {
    flavor: String,
    calories: i32
}

struct CookieJar {
    num_cookies: i32,
    cookie: Cookie
}

fn filljar(flavor: String) -> CookieJar {
	let calories = 220;
	if flavor == "Choclate Chip" {
  	let calories = 200;
	}
  // Using the so-called "field init" shorthand to set the value of flavor
  // but the value will now move from the input param to the struct
  // which is why I cannot use `String&` as the input param.
	CookieJar { num_cookies: 12, cookie: Cookie { flavor, calories: calories } }
}
```

### Struct Update Syntax

When I want to copy the values from one object to another, I can use the struct update syntax, but with the same caveat as field init, any move-style fields will be moved, and any copy-style fields will be copied. If I only copy coyp-style fields, I can still use the original struct. If I copy move-style values, then the original struct will be unusable.

```rust
let chocolate = Cookie { flavor: String::from("Chocolate Chip"), calories: 200 };
let snicker = Cookie {
  flavor: "Snicker Doodle",
  ..chocolate  // will copy all remaining fields, i.e., calories
};
println!("{chocolate:?}");
println!("{snicker:?}");

let cookie = Cookie {
  calories: 220,
  ..chocolate  // willy copy all remaining fields, i.e., flavor
};	
println!("{cookie:?}");
println!("{chocolate:?}");
// [E0382] Error: borrow of partially moved value: `chocolate`
```

### Tuple Structs

The fields don't have names, the entire object is a type, but with a tag.

```rust
struct Color(i32, i32, i32);
struct Point(i32, i32, i32);

let black = Color(0, 0, 0);
let origin = Point(0, 0, 0);

// Destructuring works slightly differently.
let Point(x, y, z) = origin;
```

### Methods

```rust
#[derive(Debug)]
struct Rectangle {
    width: u32,
    height: u32
}

impl Rectangle {
    // Associated function aka classmethod
    // new often shows up like this
    fn square(side: u32) -> Self {
        Self {
            width: side,
            height: side
        }
    }

    // Methods
    // can take in immutable ref
    fn area(&self) -> u32 {
        self.width * self.height
    }

    // can take in mutable ref
    fn transform(&mut self, delta: u32) {
        self.width += delta;
        self.height += delta;
    }

    // can also return Self
    fn duplicate(&self) -> Self {
        Self {
            width: self.width,
            height: self.height
        }
    }

    // can move self
    fn transpose(self) -> Self {
        Self {
            width: self.height,
            height: self.width
        }
    }
}

let sq = Rectangle::square(5);
println!("{sq:?}");

// Even though the input to area is &self
// Compiler will do the magic of calling this as (&sq).area()
let a = sq.area();
// let a = (&sq).area();
println!("Area of the square is {a}");

let mut rect = Rectangle { width: 10, height: 5 };
// Compiler magic in action
rect.transform(3);
println!("{rect:?}");

let fixedrect = rect.duplicate();
// Even though rect is mut, fixedrect is not
// fixedrect.width = 0;  ERROR
println!("Transformed rectangle {fixedrect:?}");

let t = fixedrect.transpose();
println!("{t:?}");
// fixedrect was moved, is not usable anymore
// println!("{fixedrect:?}"); ERROR
```

