//! What the view checker knows on one path through a body.

use std::collections::BTreeSet;

/// Names the storage a view points into, or one of the markers below.
pub(super) type SlotId = u32;

/// Set in the slot that stands for what a local `&mut` refers to, and in those
/// of its fields. A view taken through the reference also views that slot, so
/// that a use of the reference finds it. It is no storage: the reference's own
/// roots say where the value lives.
pub(super) const REFERENT: SlotId = 0x8000_0000;
/// The first `const` global; the i-th is `CONST_GLOBAL + i`. Every id from
/// here on is a marker that stands for no local.
pub(super) const CONST_GLOBAL: SlotId = 0xF000_0000;
/// A writable global's or a `static` local's storage: it outlives the body
/// and may not keep a view a parameter lends.
pub(super) const GLOBAL: SlotId = 0xFFFF_FFFC;
/// Storage a parameter lends: it outlives the call, so a view of it may be
/// returned or stored through a parameter, but not kept in a global.
pub(super) const CALLER: SlotId = 0xFFFF_FFFD;
/// Storage behind a shared reference: it may be returned, never written.
pub(super) const READONLY: SlotId = 0xFFFF_FFFE;

/// A write to a slot, in the order the walker met them.
pub(super) type ConflictId = usize;

/// Whether `slot` is not storage of the body.
pub(super) fn is_marker(slot: SlotId) -> bool {
    slot >= REFERENT
}

pub(super) fn is_referent(slot: SlotId) -> bool {
    (REFERENT..CONST_GLOBAL).contains(&slot)
}

/// Indexes the walker's loans. Of the markers, only a referent has one.
pub(super) type LoanId = u32;

/// Storage a value may view, and the borrow that gave it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Root {
    pub(super) slot: SlotId,
    pub(super) loan: LoanId,
}

impl Root {
    pub(super) fn marker(slot: SlotId) -> Self {
        Root { slot, loan: 0 }
    }

    pub(super) fn is_marker(self) -> bool {
        is_marker(self.slot)
    }

    pub(super) fn is_borrow(self) -> bool {
        self.slot < CONST_GLOBAL
    }
}

/// The bounds of every root, to range over a holder's.
pub(super) const FIRST: Root = Root { slot: 0, loan: 0 };
pub(super) const LAST: Root = Root { slot: SlotId::MAX, loan: LoanId::MAX };

/// Roots in the order they were found, without repeats.
pub(super) type Roots = Vec<Root>;

pub(super) fn add_root(roots: &mut Roots, root: Root) {
    if !roots.contains(&root) {
        roots.push(root);
    }
}

pub(super) fn add_roots(roots: &mut Roots, more: &[Root]) {
    more.iter().for_each(|root| add_root(roots, *root));
}

/// `edges` pairs a holder with a slot its value may view; `dead` lists the
/// slots moved, dropped or out of scope on some path reaching here. `stale`
/// lists the edges a later write to the viewed slot conflicts with, and that
/// write: using the holder again is the error.
#[derive(Clone, Default, PartialEq)]
pub(super) struct State {
    pub(super) edges: BTreeSet<(SlotId, Root)>,
    pub(super) dead: BTreeSet<SlotId>,
    pub(super) stale: BTreeSet<(SlotId, Root, ConflictId)>,
    pub(super) reachable: bool,
}

impl State {
    pub(super) fn roots_of(&self, holder: SlotId) -> impl Iterator<Item = Root> + '_ {
        self.edges.range((holder, FIRST)..=(holder, LAST)).map(|(_, root)| *root)
    }

    /// A view taken again is fresh.
    pub(super) fn add(&mut self, holder: SlotId, roots: &[Root]) {
        self.stale.retain(|(from, root, _)| *from != holder || !roots.contains(root));
        self.edges.extend(roots.iter().map(|root| (holder, *root)));
    }

    pub(super) fn forget(&mut self, holder: SlotId) {
        self.edges.retain(|(from, _)| *from != holder);
        self.stale.retain(|(from, ..)| *from != holder);
    }

    /// A fact on either path holds after both. Returns whether this state
    /// learned anything.
    pub(super) fn join(&mut self, other: &State) -> bool {
        if !other.reachable {
            return false;
        }
        if !self.reachable {
            self.clone_from(other);
            return true;
        }
        let facts = |state: &State| (state.edges.len(), state.dead.len(), state.stale.len());
        let before = facts(self);
        self.edges.extend(other.edges.iter().copied());
        self.dead.extend(other.dead.iter().copied());
        self.stale.extend(other.stale.iter().copied());
        before != facts(self)
    }
}
