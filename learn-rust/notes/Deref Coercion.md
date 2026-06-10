# Deref Coercion

Deref coercion is why `&String` works where `&str` is expected, why `&Vec<T>` works where `&[T]` is expected. The `Deref` trait looks like this:

```rust
pub trait Deref {
  type Target: ?Sized;
  fn deref(&self) -> &Self::Target;
}
```

A type that implements `Deref` is saying: "I can be viewed as a reference to some other type." `String` implements `Deref<Target = str>`, meaning a `String` knows how to hand out a `&str` view of itself. `Vec<T>` implements `Deref<Target = [T]>`. `Box<T>` implements `Deref<Target = T>`. When I pass `&T` to a function that is expecting `&U`, the compiler will automatically insert calls to `deref()` to bridge the gap, as long as a chain of `Deref` impls connects them. So `&String` $\rightarrow$ `&str` is one deref step, `&Box<String>` $\rightarrow$ `&str` is two steps. The compiler figures out the chain at compile time and inserts the calls - there is no runtime cost.

This is also why I can use the deref op on a `Box` object, even though it is not actually a reference to anything, it is a struct. But calling `*box` will cause the compiler to call `box.deref()` which will return a reference (aka pointer) to the contained type `&T`. The compiler will then apply the builtin `*` operator which gives the place of the actual object `T`.

The canonical use for deref is as a wrapper for smart pointers, e.g., `MyBox<T>`, `Rc<T>`, `Arc<T>`, `Mutex<T>`, etc. These are all types that are pointer to `T` in some sense. What I should not do is implement deref to fake inheritance. If I have a `struct Dog { name: String }` and I implement `Deref<Target = Animal>` so that `dog.bark()` (an `Animal` method) "just works". The Rust API guidelines are explicit: `Deref` is for smart pointers, not for code reuse between unrelated types. All at compile time, zero runtime overhead, and you didn't have to write `&xs[..]` or  `xs.as_slice()` — though both of those would also work and produce identical machine code. Deref  coercion is just the version where you don't have to say it out loud.

