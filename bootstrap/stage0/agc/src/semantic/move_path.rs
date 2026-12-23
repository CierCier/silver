//! Init states of an owned place in the drop plan.

/// Init state of a place.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Copy, Default)]
pub enum InitState {
    #[default]
    Initialized,          // live
    Uninitialized,        // moved / never init
    PartiallyInitialized, // descendant uninit, sibling live (e.g. `x` after `move x.a`)
}
