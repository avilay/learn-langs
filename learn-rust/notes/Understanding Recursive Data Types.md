# Understanding Recursive Data Types

Notes on building self-referencing / recursive data structures in Rust —
linked lists, trees, and graphs — and the ownership tools each one needs.

## Self-referencing with references (the hard way)

A linked list defined with references rather than owning pointers:

```rust
enum RefList<'a, T> {
    Node { data: T, next: &'a RefList<'a, T> },
    Empty,
}
```

Here a node only **borrows** the next node — something *else* must own each
node and keep it alive. This is great for *learning lifetimes* but awkward in
practice.

### Why the naive instantiation fails

```rust
let reflist = RefList::Node {
    data: 10,
    next: &RefList::Node { data: 20, next: &RefList::Empty },  // ❌
};
```

`&RefList::Node { ... }` takes a reference to a **temporary** that is dropped at
the end of the statement → the reference would dangle. Compiler error:
*"temporary value dropped while borrowed."*

### How to actually build it: tail-first

A reference can't outlive its referent, so create each node as its own binding,
starting from the tail. Locals drop in **reverse** declaration order, so each
referent outlives the reference pointing to it:

```rust
let empty  = RefList::Empty;
let third  = RefList::Node { data: 30, next: &empty };
let second = RefList::Node { data: 20, next: &third };
let first  = RefList::Node { data: 10, next: &second };
```

You literally cannot build this head-first the way you can with an owning
`Box<List<T>>`. That's the constraint references impose — which is why for real
data structures we reach for owning pointers or the arena pattern instead.

## Owning lists with Box

```rust
enum List<T> {
    Node { data: T, next: Box<List<T>> },
    Empty,
}
```

Each node **owns** the next node (a heap allocation it's responsible for). The
list is self-contained and lives as long as the head. `Box` provides the
indirection that makes the recursive type finitely sized.

| Approach | Ownership | Notes |
|---|---|---|
| `Box<List<T>>` | node owns next | self-contained, lives as long as head |
| `&'a RefList`  | node borrows next | something else must own each node |

## Struct + Option vs. enum + Empty variant

```rust
// Enum design
enum List<T> { Node { data: T, next: Box<List<T>> }, Empty }

// Struct design  (better for lists)
struct Node<T> { data: T, next: Option<Box<Node<T>>> }
```

These are **isomorphic**: `Option<Box<Node<T>>>` *is* a two-variant enum —
`Some` (a node) and `None` (empty). The struct version just reuses the standard
library's `Option` instead of a hand-rolled `Empty`.

**Why the struct wins for a list:**

1. **Reuse the whole `Option` ecosystem** — `is_some()`, `map`, `as_ref`,
   `as_deref`, `while let Some(..)`, and crucially `Option::take()` (move a
   `next` out while leaving `None` behind — the central trick for
   insert/remove/reverse).
2. **`Node<T>` is always a real node** — if you hold one, you have data,
   guaranteed by the type. The "maybe-ness" is pushed to the edges.
3. **No size cost** — `Option<Box<...>>` is one pointer (see niche below).

**Representing the empty list** — a bare `Node<T>` must contain data, so
emptiness lives one level up in a wrapper. This is how the std lib and most
tutorials structure it, and it carries over to trees:

```rust
struct LinkedList<T> { head: Option<Box<Node<T>>> }  // None = empty list
struct Node<T>       { data: T, next: Option<Box<Node<T>>> }
```

**When the enum is better:** when variants are genuinely *different shapes*, not
just "thing vs. nothing" — e.g. an expression AST:

```rust
enum Expr { Num(f64), Add(Box<Expr>, Box<Expr>), Neg(Box<Expr>) }
```

For a list, the only two cases are "a node" and "nothing" — and "nothing" is
exactly what `Option` exists for. Don't hand-roll what `Option` already does.

## Trees with Box

A tree maps perfectly onto `Box` because **each node has exactly one parent** —
single ownership. Drop recursively cleans up the whole subtree, no lifetimes.

```rust
// N-ary tree: Vec already heap-allocates, so no Box needed
struct TreeNode<T> {
    data: T,
    children: Vec<TreeNode<T>>,
}

// Binary tree: fixed left/right fields need Box to break infinite size,
// and Option for the "no child" case (replaces an Empty variant)
struct BinTree<T> {
    data: T,
    left:  Option<Box<BinTree<T>>>,
    right: Option<Box<BinTree<T>>>,
}
```

### The dividing line

It isn't really "tree vs. graph". It's:

- **Single ownership / one direction of links** → `Box` (or `Vec`).
- **Multiple owners, back-pointers, or cycles** → `Rc`/`RefCell`/`Weak`, or
  arena + indices.

A plain top-down tree (traverse from root, never walk back up) is in the easy
camp. The moment you want **parent pointers**, a node is referenced from two
directions → shared ownership → you need the graph-style tools.

## Why `Option<Box<T>>`, not `Box<Option<T>>`

Both compile and both break the infinite-size recursion, but layout and
semantics differ:

- **`Option<Box<T>>`** — `None` is the *absence of a node*: no heap allocation,
  just a null pointer. Gets the niche optimization (8 bytes total).
- **`Box<Option<T>>`** — **always** allocates heap memory that *might* hold
  `None`. Every leaf drags an allocation around storing "nothing." For a tree
  (mostly leaves) this roughly doubles allocations for zero benefit.

> **Rule of thumb:** put `Option` on the **outside** of `Box`/`Rc`/`&`. The
> maybe-ness wraps the pointer, so `None` is the cheap, allocation-free case
> *and* you get the niche for free.

## The null-pointer niche (niche optimization)

A normal enum stores an extra **discriminant** tag to know which variant it is,
so naively `Option<T>` is bigger than `T`.

But some types can't use all their bit patterns — the leftover illegal pattern
is a **niche**. If one exists, Rust represents `None` with it and needs **no
separate tag** → zero extra space.

A `Box<T>` (and `&T`, `Rc`, `Arc`, `NonZeroU32`, …) is guaranteed **non-null**,
so the all-zeros address is illegal → that's the niche:

```
None        →  pointer bits all zero (0x0)
Some(box)   →  the real address
```

```rust
size_of::<Box<T>>()          == 8
size_of::<Option<Box<T>>>()  == 8   // Option is FREE
```

Contrast `Option<u8>` == **2** bytes: a `u8` legitimately uses all 256 patterns,
so there's no spare pattern to steal → a separate tag byte is required.

**Takeaway:** a single `Option` around a non-null pointer type is always free.

## Memory layout of a linked list

```rust
let head = Node {
    data: 10,
    next: Some(Box::new(Node { data: 20, next: None })),
};
```

- The **head node lives entirely on the stack** — both its `data` and its `next`
  field. `next` is a `Some(Box)`, which is just an 8-byte pointer (niche); only
  what it *points to* is on the heap.
- Every **other node lives entirely on the heap**, each in its **own separate
  allocation**, each holding its own `data` and its own `next` pointer.

There is **no single place where "all subsequent nodes" live.** A list of N
nodes is N−1 independent heap allocations, linked pointer-to-pointer:

```
STACK                  HEAP (independent allocations, possibly far apart)
┌────────────┐
│ head       │
│ data: 10   │
│ next: ●────┼──────►┌────────────┐
└────────────┘       │ data: 20   │
                     │ next: ●────┼──────►┌────────────┐
                     └────────────┘       │ data: 30   │
                                          │ next: None │
                                          └────────────┘
```

### Why this favors Vec

- **`Vec<Node>`** — all elements in one contiguous allocation; linear traversal
  loves the CPU cache prefetcher.
- **Linked list** — each `.next` jumps to an unpredictable heap address →
  frequent **cache misses**; traversal can be many times slower despite the same
  Big-O.

This is also why the arena pattern is attractive: linked structure *with*
contiguous storage.

## DAGs with the arena pattern (no Rc/RefCell needed)

Instead of nodes pointing at each other with pointers, put **all nodes in one
`Vec`** and refer to each other by **index**. The index plays the role the
pointer used to.

```rust
type NodeId = usize;                  // replaces "a pointer to a node"

struct Node<T> {
    data: T,
    children: Vec<NodeId>,            // edges: indices this node points to
}

struct Arena<T> {                     // owns every node; nothing else owns anything
    nodes: Vec<Node<T>>,
}

impl<T> Arena<T> {
    fn new() -> Self { Arena { nodes: Vec::new() } }

    fn add_node(&mut self, data: T) -> NodeId {
        let id = self.nodes.len();
        self.nodes.push(Node { data, children: Vec::new() });
        id
    }

    fn add_edge(&mut self, from: NodeId, to: NodeId) {
        self.nodes[from].children.push(to);
    }

    fn get(&self, id: NodeId) -> &Node<T> { &self.nodes[id] }
}
```

### Building the diamond — smallest DAG that isn't a tree

```
      a
     / \
    b   c
     \ /
      d        <- d has TWO parents (b and c)
```

```rust
fn main() {
    let mut arena = Arena::new();

    let a = arena.add_node("a");
    let b = arena.add_node("b");
    let c = arena.add_node("c");
    let d = arena.add_node("d");

    arena.add_edge(a, b);
    arena.add_edge(a, c);
    arena.add_edge(b, d);   // d shared...
    arena.add_edge(c, d);   // ...by two parents

    let mut visited = Vec::new();
    dfs(&arena, a, &mut visited);
}

fn dfs<T: std::fmt::Debug>(arena: &Arena<T>, id: NodeId, visited: &mut Vec<NodeId>) {
    if visited.contains(&id) { return; }   // already seen — handles shared `d`
    visited.push(id);

    let node = arena.get(id);
    println!("{:?}", node.data);
    for &child in &node.children {
        dfs(arena, child, visited);
    }
}
```

### Why this sidesteps everything

1. **"Two parents" vanishes** — neither `b` nor `c` owns `d`; the *arena* does.
   They just hold the number `3`. No ownership transfer.
2. **Borrow checker relaxes** — a `NodeId` is a `Copy` `usize`, no lifetime, no
   borrow. Store it anywhere, any number of times.
3. **Cycles become possible** — with `Box` a cycle is unrepresentable (infinite
   size). With indices, `add_edge(d, a)` would form one — freedom *and*
   responsibility. The `visited` set guards against infinite recursion.
4. **Cache-friendly** — all nodes contiguous in one `Vec`.

### The one tradeoff

A `NodeId` is just a number, so the compiler won't catch a stale or wrong one.

- **Add-only** structures (typical DAGs/trees) — indices valid forever, safe.
- **With removal** — a freed slot's index can dangle or point at a different
  node. Fixes: tombstones (mark a slot dead) or **generational indices**
  (`slotmap`, `generational-arena` crates).

This pattern scales: it's how `petgraph`, many compilers (AST/IR), and ECS game
engines work.

## Summary cheat-sheet

| Structure | Tool | Why |
|---|---|---|
| Linked list | `struct Node { data, next: Option<Box<Node>> }` + wrapper | single ownership; reuse `Option` |
| N-ary tree | `Vec<TreeNode>` children | `Vec` already heap-allocates |
| Binary tree | `Option<Box<BinTree>>` left/right | `Box` breaks infinite size; `Option` for no-child |
| Tree + parent pointers | `Rc`/`RefCell`/`Weak` *(later)* | shared ownership |
| DAG / graph | arena `Vec<Node>` + `NodeId` indices | shared refs, cycles, cache locality |
