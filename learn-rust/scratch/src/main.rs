use std::collections::VecDeque;

type Child<T> = Option<Box<BinaryNode<T>>>;
struct BinaryNode<T> {
    data: T,
    left: Child<T>,
    right: Child<T>,
}

impl<T> BinaryNode<T> {
    fn leaf(data: T) -> Self {
        BinaryNode {
            data,
            left: None,
            right: None,
        }
    }

    fn add_left(&mut self, data: T) -> &mut BinaryNode<T> {
        assert!(self.left.is_none());
        self.left.insert(Box::new(BinaryNode::leaf(data))).as_mut()
    }

    fn add_right(&mut self, data: T) -> &mut BinaryNode<T> {
        assert!(self.right.is_none());
        self.right.insert(Box::new(BinaryNode::leaf(data))).as_mut()
    }

    fn preorder<'a>(&'a self, mut repr: Vec<&'a T>) -> Vec<&'a T> {
        repr.push(&self.data);
        let leftrepr = match &self.left {
            None => repr,
            Some(leftchild) => leftchild.preorder(repr),
        };
        let rightrepr = match &self.right {
            None => leftrepr,
            Some(rightchild) => rightchild.preorder(leftrepr),
        };
        rightrepr
    }

    fn inorder<'a>(&'a self, repr: Vec<&'a T>) -> Vec<&'a T> {
        let mut leftrepr = match &self.left {
            None => repr,
            Some(leftchild) => leftchild.inorder(repr),
        };
        leftrepr.push(&self.data);
        let rightrepr = match &self.right {
            None => leftrepr,
            Some(rightchild) => rightchild.inorder(leftrepr),
        };
        rightrepr
    }

    fn postorder<'a>(&'a self, repr: Vec<&'a T>) -> Vec<&'a T> {
        let leftrepr = match &self.left {
            None => repr,
            Some(leftchild) => leftchild.postorder(repr),
        };
        let mut rightrepr = match &self.right {
            None => leftrepr,
            Some(rightchild) => rightchild.postorder(leftrepr),
        };
        rightrepr.push(&self.data);
        rightrepr
    }

    fn levelorder(&self) -> Vec<&T> {
        let mut repr = Vec::new();
        let mut queue = VecDeque::new();
        queue.push_back(self);
        while !queue.is_empty() {
            let node = queue.pop_front().unwrap();
            let val = &node.data;
            repr.push(val);
            if let Some(leftchild) = &node.left {
                queue.push_back(leftchild.as_ref());
            }
            if let Some(rightchild) = &node.right {
                queue.push_back(rightchild.as_ref());
            }
        }
        repr
    }

    fn contains(&self, target: &BinaryNode<T>) -> bool {
        std::ptr::eq(self, target)
            || self
                .left
                .as_ref()
                .is_some_and(|leftchild| leftchild.contains(target))
            || self
                .right
                .as_ref()
                .is_some_and(|rightchild| rightchild.contains(target))
    }
}

fn ex1() {
    let root = BinaryNode {
        data: "G",
        left: Some(Box::new(BinaryNode {
            data: "B",
            left: Some(Box::new(BinaryNode {
                data: "A",
                left: None,
                right: None,
            })),
            right: Some(Box::new(BinaryNode {
                data: "C",
                left: None,
                right: None,
            })),
        })),
        right: Some(Box::new(BinaryNode {
            data: "E",
            left: Some(Box::new(BinaryNode {
                data: "D",
                left: None,
                right: None,
            })),
            right: Some(Box::new(BinaryNode {
                data: "F",
                left: None,
                right: None,
            })),
        })),
    };
    let nodes = root.preorder(Vec::new());
    println!("Preorder: {nodes:?}");

    let nodes = root.inorder(Vec::new());
    println!("Inorder: {nodes:?}");

    let nodes = root.postorder(Vec::new());
    println!("Postorder: {nodes:?}");

    // root.left.as_ref(): Option<&Box<BinaryNode<&str>>>
    // (root.left.as_ref()).unwrap(): &Box<BinaryNode<&str>>
    // (root.left.as_ref().unwrap()).as_ref(): &BinaryNode<&str>
    let b = root.left.as_ref().unwrap().as_ref();
    println!("{}", b.data);
    let exists = root.contains(b);
    println!("{exists}");

    let nodes = root.levelorder();
    println!("Levelorder: {nodes:?}");
}

fn ex2() -> Option<()> {
    let mut x = BinaryNode::leaf("X");
    let y = x.add_right("Y");
    y.add_left("P");
    y.add_right("Q");
    println!("{:?}", x.levelorder());

    // let p = x.get_right_or_die().get_left_or_die();
    let p = x.right.as_deref()?.left.as_deref()?;
    println!("{}", p.data);
    println!("Does x contain p? {}", x.contains(p));
    Some(())
}

fn main() {
    ex1();
    ex2();
}
