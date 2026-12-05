//! World matrices of board spaces, shared by the shapes inside them.
//!
//! In a board-space file each shape stores its geometry in the space of
//! its nearest board. Each board owns a [`BoardSpace`] and the shapes in
//! it link to that space instead of holding a copy of its matrix, so
//! moving a board sets one matrix: the shapes inside it read their world
//! matrix through the link, nested boards included.

use std::cell::{Cell, RefCell};
use std::rc::Rc;

use crate::math::Matrix;

thread_local! {
    /// Moves on every change to a board space. A space checked in the
    /// current epoch returns its world matrix without asking its parent.
    static EPOCH: Cell<u64> = const { Cell::new(1) };
    /// Source of the stamps that tell world matrices apart.
    static LAST_STAMP: Cell<u64> = const { Cell::new(0) };
}

fn epoch() -> u64 {
    EPOCH.with(|epoch| epoch.get())
}

fn next_epoch() {
    EPOCH.with(|epoch| epoch.set(epoch.get() + 1));
}

/// A stamp no world matrix had before. Zero stands for the page.
pub fn next_stamp() -> u64 {
    LAST_STAMP.with(|last| {
        let stamp = last.get() + 1;
        last.set(stamp);
        stamp
    })
}

/// The space a board opens for its contents.
#[derive(Debug)]
pub struct BoardSpace {
    /// The space the board itself is stored in; `None` is the page.
    parent: RefCell<Option<Rc<BoardSpace>>>,
    /// The board's space matrix, in the space of its parent.
    local: Cell<Matrix>,
    /// A page-space move a gesture previews on the board, applied after
    /// `local` and the parent's world matrix: the shapes inside follow it
    /// without a modifier each.
    moved: Cell<Option<Matrix>>,
    /// `local` then the parent's world matrix; `None` for the identity.
    world: Cell<Option<Matrix>>,
    /// Stamp of `world`; zero until it is computed for the current
    /// `local` and parent.
    stamp: Cell<u64>,
    /// Stamp of the parent world `world` was computed from.
    parent_stamp: Cell<u64>,
    /// Epoch in which `world` was last checked.
    checked: Cell<u64>,
}

impl BoardSpace {
    pub fn new(local: Matrix, parent: Option<Rc<BoardSpace>>) -> Rc<Self> {
        Rc::new(Self {
            parent: RefCell::new(parent),
            local: Cell::new(local),
            moved: Cell::new(None),
            world: Cell::new(None),
            stamp: Cell::new(0),
            parent_stamp: Cell::new(0),
            checked: Cell::new(0),
        })
    }

    /// The world matrix of the space, `None` for the identity, with its
    /// stamp: the stamp changes whenever the matrix may have.
    pub fn resolve(&self) -> (Option<Matrix>, u64) {
        let now = epoch();
        if self.checked.get() != now {
            let (parent_world, parent_stamp) = match &*self.parent.borrow() {
                Some(parent) => parent.resolve(),
                None => (None, 0),
            };
            if self.stamp.get() == 0 || parent_stamp != self.parent_stamp.get() {
                let local = self.local.get();
                let world = match parent_world {
                    Some(parent_world) => Matrix::concat(&parent_world, &local),
                    None => local,
                };
                let world = match self.moved.get() {
                    Some(moved) => Matrix::concat(&moved, &world),
                    None => world,
                };
                self.world.set(Some(world).filter(|m| !m.is_identity()));
                self.parent_stamp.set(parent_stamp);
                self.stamp.set(next_stamp());
            }
            self.checked.set(now);
        }
        (self.world.get(), self.stamp.get())
    }

    pub fn set_local(&self, local: Matrix) {
        if self.local.get() != local {
            self.local.set(local);
            self.stamp.set(0);
            next_epoch();
        }
    }

    /// Moves the space, and the spaces inside it, by the page-space
    /// `moved` on top of where the board stores it; `None` takes the move
    /// back.
    pub fn set_moved(&self, moved: Option<Matrix>) {
        if self.moved.get() != moved {
            self.moved.set(moved);
            self.stamp.set(0);
            next_epoch();
        }
    }

    /// Stores the board in `parent`. A parent inside this space would
    /// make a cycle, so it stands for the page instead.
    pub fn set_parent(self: &Rc<Self>, parent: Option<Rc<BoardSpace>>) {
        let parent = parent.filter(|parent| !parent.is_within(self));
        let same = match (&*self.parent.borrow(), &parent) {
            (Some(current), Some(next)) => Rc::ptr_eq(current, next),
            (None, None) => true,
            _ => false,
        };
        if !same {
            *self.parent.borrow_mut() = parent;
            self.stamp.set(0);
            next_epoch();
        }
    }

    /// True when `space` is this space or one of its ancestors.
    fn is_within(self: &Rc<Self>, space: &Rc<BoardSpace>) -> bool {
        let mut current = Some(Rc::clone(self));
        while let Some(node) = current {
            if Rc::ptr_eq(&node, space) {
                return true;
            }
            current = node.parent.borrow().clone();
        }
        false
    }
}

/// Where a shape's stored geometry lives.
#[derive(Debug, Clone, Default)]
pub enum BoardLink {
    /// The page.
    #[default]
    Page,
    /// The space of a board, shared with the other shapes in it.
    Space(Rc<BoardSpace>),
    /// A matrix of the shape's own, with its stamp, as on a moved copy.
    Fixed(Matrix, u64),
}

impl BoardLink {
    /// The world matrix of the space, `None` for the identity, and its
    /// stamp.
    pub fn resolve(&self) -> (Option<Matrix>, u64) {
        match self {
            BoardLink::Page => (None, 0),
            BoardLink::Space(space) => space.resolve(),
            BoardLink::Fixed(matrix, stamp) => (Some(*matrix), *stamp),
        }
    }

    pub fn matrix(&self) -> Option<Matrix> {
        self.resolve().0
    }

    /// A link to `matrix` alone, `None` being the page.
    pub fn fixed(matrix: Option<Matrix>) -> Self {
        match matrix.filter(|m| !m.is_identity()) {
            Some(matrix) => BoardLink::Fixed(matrix, next_stamp()),
            None => BoardLink::Page,
        }
    }

    pub fn space(&self) -> Option<&Rc<BoardSpace>> {
        match self {
            BoardLink::Space(space) => Some(space),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn close(a: Option<Matrix>, b: Matrix) -> bool {
        let a = a.unwrap_or_default();
        (0..9).all(|i| (a[i] - b[i]).abs() < 1e-4)
    }

    #[test]
    fn a_nested_space_composes_its_parent() {
        let outer = BoardSpace::new(Matrix::translate((100.0, 50.0)), None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 5.0)), Some(Rc::clone(&outer)));
        assert!(close(inner.resolve().0, Matrix::translate((110.0, 55.0))));
    }

    #[test]
    fn moving_a_space_moves_the_spaces_inside_it() {
        let outer = BoardSpace::new(Matrix::translate((100.0, 50.0)), None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 5.0)), Some(Rc::clone(&outer)));
        let (_, before) = inner.resolve();
        outer.set_local(Matrix::translate((200.0, 50.0)));
        let (world, after) = inner.resolve();
        assert_ne!(before, after);
        assert!(close(world, Matrix::translate((210.0, 55.0))));
    }

    #[test]
    fn an_unchanged_space_keeps_its_stamp() {
        let outer = BoardSpace::new(Matrix::translate((100.0, 50.0)), None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 5.0)), Some(Rc::clone(&outer)));
        let other = BoardSpace::new(Matrix::translate((1.0, 1.0)), None);
        let (_, before) = inner.resolve();
        other.set_local(Matrix::translate((2.0, 2.0)));
        assert_eq!(inner.resolve().1, before);
    }

    #[test]
    fn a_moved_space_moves_the_spaces_inside_it_until_the_move_is_taken_back() {
        let outer = BoardSpace::new(Matrix::translate((100.0, 50.0)), None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 5.0)), Some(Rc::clone(&outer)));
        let (_, before) = inner.resolve();
        outer.set_moved(Some(Matrix::translate((7.0, -3.0))));
        let (world, moved) = inner.resolve();
        assert_ne!(before, moved);
        assert!(close(world, Matrix::translate((117.0, 52.0))));
        assert!(close(outer.resolve().0, Matrix::translate((107.0, 47.0))));
        outer.set_moved(None);
        let (world, after) = inner.resolve();
        assert_ne!(moved, after);
        assert!(close(world, Matrix::translate((110.0, 55.0))));
    }

    #[test]
    fn a_move_applies_in_page_space_after_a_rotated_space() {
        let mut rotate = Matrix::rotate_deg(90.0);
        rotate.post_translate((100.0, 50.0));
        let outer = BoardSpace::new(rotate, None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 0.0)), Some(Rc::clone(&outer)));
        outer.set_moved(Some(Matrix::translate((5.0, 0.0))));
        // (10, 0) turns to (0, 10), lands on (100, 60) and moves to (105, 60)
        let point = inner.resolve().0.expect("world").map_point((0.0, 0.0));
        assert!((point.x - 105.0).abs() < 1e-4 && (point.y - 60.0).abs() < 1e-4);
    }

    #[test]
    fn the_identity_space_is_none() {
        let space = BoardSpace::new(Matrix::default(), None);
        assert_eq!(space.resolve().0, None);
    }

    #[test]
    fn a_parent_inside_the_space_stands_for_the_page() {
        let outer = BoardSpace::new(Matrix::translate((100.0, 50.0)), None);
        let inner = BoardSpace::new(Matrix::translate((10.0, 5.0)), Some(Rc::clone(&outer)));
        outer.set_parent(Some(Rc::clone(&inner)));
        assert!(close(outer.resolve().0, Matrix::translate((100.0, 50.0))));
    }
}
