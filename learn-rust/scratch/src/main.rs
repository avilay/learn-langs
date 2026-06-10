use std::fmt::Display;
use std::fmt::Formatter;
use std::fmt::Result;

#[derive(Debug)]
struct Node<T> {
    data: T,
    next: Option<Box<Node<T>>>,
}

impl<T: Display> Display for Node<T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(node) = &self.next {
            write!(f, "{} -> {}", self.data, &node)
        } else {
            write!(f, "{}", self.data)
        }
    }
}

fn reverse<T>(node: Option<Box<Node<T>>>, acc: Option<Box<Node<T>>>) -> Option<Box<Node<T>>> {
    match node {
        None => acc,
        Some(mut head) => {
            let tail = head.next.take();
            head.next = acc;
            reverse(tail, Some(head))
        }
    }
}

struct LinkedList<T> {
    head: Option<Node<T>>,
}

impl<T> LinkedList<T> {
    fn from_vec(vals: Vec<T>) -> Self {
        let mut list = LinkedList { head: None };
        for val in vals.into_iter().rev() {
            list.insert_head(val);
        }
        list
    }

    fn insert_head(&mut self, data: T) {
        let head = self.head.take();
        self.head = Some(Node {
            data: data,
            next: head.map(Box::new),
        });
    }

    fn reverse(&mut self) {
        let head = self.head.take().map(Box::new);
        let reversed = reverse(head, None);
        self.head = reversed.map(|r| *r);
    }
}

impl<T: Display> Display for LinkedList<T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> Result {
        if let Some(head) = &self.head {
            write!(f, "head -> {head}")
        } else {
            write!(f, "head -> ")
        }
    }
}

fn main() {
    let mut list = LinkedList::from_vec(vec!["A", "B", "C"]);
    println!("{list}");
    list.reverse();
    println!("{list}");
}
