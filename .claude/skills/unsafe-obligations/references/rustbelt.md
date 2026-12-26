# RustBelt

Ralf Jung, Jacques-Henri Jourdan, Robbert Krebbers and Derek Dreyer. "RustBelt: Securing
the Foundations of the Rust Programming Language", POPL 2018, article 66.
<https://doi.org/10.1145/3158154>, author copy at
<https://plv.mpi-sws.org/rustbelt/popl18/paper.pdf>

These notes are in our own words, with the paper's section numbers.

## What it is

A machine-checked proof that a core of Rust is safe, **including** libraries that use unsafe
code. The usual proof method assumes a closed set of typing rules, which unsafe
code breaks (section 1.1). So a type is given a meaning, and a library is correct if its code
satisfies the meaning of its interface.

The proof has three parts (section 1.2):

1. each typing rule holds for the meanings (Theorem 7.1);
2. a program that is well-typed by meaning has no undefined behaviour;
3. each library with unsafe code meets the condition that its interface sets.

Together: if all unsafe code sits in libraries that meet their conditions, a well-typed program is
safe. Part 3 can be extended to a new library without redoing the rest.

## The meaning of a type (section 4)

A size and two predicates:

- **own(thread, bytes)**: what it means to hold a value.
- **shr(lifetime, thread, address)**: what it means to hold a `&T`. Each type picks its own.

Laws for `shr` (section 4.3):

- it can be copied freely, because `&T` can;
- a `&mut T` can become a `&T` while its lifetime is alive;
- if it holds for a lifetime, it holds for any shorter one.

**Send** means that `own` does not depend on the thread. **Sync** means that `shr` does not.
These are two facts about a type, and one does not give the other.

## Two worked types (section 6)

**Cell.** Owning a `Cell<T>` is the same as owning a `T`. Sharing one gives full access for the
length of one call, and only on one thread. So `Cell` is never Sync, and is Send if `T`
is. It is safe because it gives out no reference to its content (section 2.5.1).

**Mutex.** Sharing one gives access to an atomic flag. Whoever flips the flag gets the
content. The detail to remember: the content comes as a **borrow** and not as ownership.
If the guard is leaked, its destructor never runs and never gives the content back. The owner of
the mutex must still get it back when the sharing ends. `Mutex<T>` is Send and Sync if `T` is Send.

## The lifetime logic (section 5)

A borrow splits ownership in time: the borrower has it until the lifetime ends, and the lender
has the right to it afterwards. While the lifetime is alive, a token proves it, and is needed to
open the borrow. The different kinds of sharing in section 6 are kinds of borrow with
different rules for opening them.

## What was verified

Ports of `Arc`, `Rc`, `Cell`, `RefCell`, `Mutex`, `RwLock`, `mem::swap`, `thread::spawn`,
`rayon::join` and `take_mut` (section 1.2). The work also found a real bug in Rust's own library.

The introduction also gives the warning behind our rule about destructors: the "Leakpocalypse", where
libraries that were each safe alone were unsafe together, because one of them could leak a value whose
destructor another one needed.

## Limits

- It is about a core language and not surface Rust, with ports of the libraries.
- Atomics are sequentially consistent only. Rust's library uses weaker ones.
- No traits, no unwinding after a panic, no automatic destruction (sections 1.2, 6 and 9).
- **It proves nothing about Silver.** Our version is a written argument, checked by a
  reader. What we take is the list of questions.

## Check of our earlier summary

We described it as what each unsafe type has to guarantee for its safe API to be sound. That holds.
Two points to add: the conditions concern the type as a whole, and sharing needs its own answer that does not follow from owning.
