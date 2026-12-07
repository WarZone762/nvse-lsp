use std::{iter, sync::Arc};

use super::{Node, NodeOrToken, NodeOrTokenRef, Token};

impl NodeOrTokenRef<'_> {
    pub fn prev_sibling(&self) -> Option<NodeOrToken> {
        let parent = self.parent()?;
        let idx = parent.children.iter().position(|x| NodeOrTokenRef::from(x) == *self)?;
        Some(parent.children[idx.checked_sub(1)?].clone())
    }

    #[expect(dead_code)]
    pub fn next_sibling(&self) -> Option<NodeOrToken> {
        let parent = self.parent()?;
        let idx = parent.children.iter().position(|x| NodeOrTokenRef::from(x) == *self)?;
        parent.children.get(idx.checked_add(1)?).cloned()
    }
}

impl Node {
    pub fn dfs(&self) -> Iter<'_> {
        Iter::new(self)
    }

    pub fn first_token(&self) -> Option<&Arc<Token>> {
        let mut parent = self;
        loop {
            match parent.children.first()? {
                NodeOrToken::Node(x) => parent = x,
                NodeOrToken::Token(x) => return Some(x),
            }
        }
    }

    pub fn last_token(&self) -> Option<&Arc<Token>> {
        let mut parent = self;
        loop {
            match parent.children.last()? {
                NodeOrToken::Node(x) => parent = x,
                NodeOrToken::Token(x) => return Some(x),
            }
        }
    }

    pub fn leaves(&self) -> impl Iterator<Item = &Token> {
        self.dfs().filter_map(|x| x.token())
    }

    pub fn token_at_offset(&self, offset: u32) -> Option<&Token> {
        self.leaves().find(|x| x.offset <= offset && offset < x.offset + x.len)
    }
}

impl Token {
    pub fn ancestors(&self) -> impl Iterator<Item = Arc<Node>> {
        iter::successors(self.parent(), |x| x.parent())
    }

    #[expect(dead_code)]
    pub fn next_token(&self) -> Option<Arc<Token>> {
        // What is after the token in its node, and then after each of the
        // nodes that it is in.
        let mut next = NodeOrTokenRef::from(self).next_sibling();
        let mut parent = self.parent();
        loop {
            match next {
                Some(NodeOrToken::Token(x)) => return Some(x),
                Some(NodeOrToken::Node(x)) => match x.first_token() {
                    Some(token) => return Some(token.clone()),
                    // A node that is empty has the same parent.
                    None => next = NodeOrTokenRef::from(x.as_ref()).next_sibling(),
                },
                None => {
                    let node = parent?;
                    next = NodeOrTokenRef::from(node.as_ref()).next_sibling();
                    parent = node.parent();
                }
            }
        }
    }

    pub fn prev_token(&self) -> Option<Arc<Token>> {
        // What is before the token in its node, and then before each of the
        // nodes that it is in.
        let mut prev = NodeOrTokenRef::from(self).prev_sibling();
        let mut parent = self.parent();
        loop {
            match prev {
                Some(NodeOrToken::Token(x)) => return Some(x),
                Some(NodeOrToken::Node(x)) => match x.last_token() {
                    Some(token) => return Some(token.clone()),
                    // A node that is empty has the same parent.
                    None => prev = NodeOrTokenRef::from(x.as_ref()).prev_sibling(),
                },
                None => {
                    let node = parent?;
                    prev = NodeOrTokenRef::from(node.as_ref()).prev_sibling();
                    parent = node.parent();
                }
            }
        }
    }
}

#[derive(Debug)]
pub struct Iter<'a> {
    stack: Vec<NodeOrTokenRef<'a>>,
}

impl<'a> Iter<'a> {
    pub fn new(root: &'a Node) -> Self {
        Self { stack: vec![root.into()] }
    }
}

impl<'a> Iterator for Iter<'a> {
    type Item = NodeOrTokenRef<'a>;

    fn next(&mut self) -> Option<Self::Item> {
        let top = self.stack.pop()?;
        if let Some(top) = top.node() {
            self.stack.extend(top.children.iter().rev().map(|x| x.into()));
        }
        Some(top)
    }
}
