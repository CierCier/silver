---
name: unsafe-obligations
description: Use when writing or reviewing Silver std code or any type with raw pointers behind a safe API (Rc, Arc, Mutex, Vec, Cell-like types, `#[safe]`, Send checks, SAFETY comments). Working notes from the RustBelt paper.
---

# Unsafe obligations

What Silver takes from RustBelt: a safe API over raw pointers is a claim, and the claim
can be written down and checked one type at a time. Type rules do not cover this code. Its
author has to.

These are working notes, not rules. [docs/spec](../../../docs/spec/README.md) decides
what Silver means; rule IDs below point there. The paper notes are in
[references/rustbelt.md](references/rustbelt.md). What the compiler does was checked
at `4fe4933`.

## When a type owes you something

Any of these:

- it has a `T*` field, or gets one from a call;
- it uses an operation from `safe.ops`, or silences the warning for one;
- it changes something through `&self`;
- it is marked `#[safe]` (`safe.marker`), or added to the lists in `send_check.rs`;
- a public function of it returns a `T*`, or a reference made from one.

## The five questions

Answer them for the type, not for one function.

1. **Owned.** What is true of the fields when somebody holds the value? Which memory
   does it own, how long is it, and who frees it?
2. **Shared.** What may somebody do with `&T`? The answer has to hold for any number of
   copies of that reference, at once, for as long as the borrow lasts. If `&self` can change something, say what
   stops two users from meeting.
3. **Send.** Would "owned" still be true if another thread held it? A plain counter shared by
   handles says no.
4. **Sync.** Would "shared" still be true with the references on two threads? This is a
   separate question from Send. `Cell` is Send and not Sync.
5. **Every public function.** Given 1 and 2 on entry, are they true on exit, on every
   path? And is each returned reference good for as long as the caller can use it?

## Rules to follow

1. **A returned reference is tied to what keeps it valid**: the receiver's borrow, or
   the guard. If the API cannot say so, it does not return a safe reference.
2. **Never rely on a destructor running.** A value can be leaked. The API has to be
   safe if `drop` never happens.
3. **A shared handle never gives out `&mut`.** Neither `Rc` nor `Arc` can, however many
   handles there are today, unless the count is checked.
4. **A `Cell` never gives out a reference to its inside.** It copies values in and out.
5. **Safe alone is not safe together.** Two APIs can each be fine and break each other. When you add a
   kind of sharing, look again at the types that assumed it could not happen.
6. **Raw pointers do not cross a safe border unnoticed.** If the caller must keep a
   promise, using the function has to give a warning.
7. **Write the claim next to the code**, in the form below.

## The comment to write

Issue [#120](https://github.com/CierCier/silver/issues/120) asks for a `SAFETY:` line
on every boundary function. `std/` has none yet. Put the claim on the type once, and let functions refer to it:

```silver ignore
/// SAFETY:
/// - Owned: `ptr` and `count` point into one live RcBox. `count` is the number of
///   handles. The last handle drops the value and frees the box.
/// - Shared: `&Rc` gives read access to the handle and to the value.
/// - Send: no. `count` is changed without synchronization.
/// - Sync: no, for the same reason. `clone(&self)` changes it.
struct Rc<T> { T* ptr; i32* count; }
```

If a line is hard to write, that is the finding.

## Reading Silver's types this way

| Type | Where the claim stands at `4fe4933` |
| --- | --- |
| `Rc<T>` | Owned holds. `get` returns `T*`, so nothing ties the pointer to a handle, and two handles can both write. Not Send, by name in `send_check.rs` |
| `Mutex<T>` | Holds through `lock` blocks, except that a view can leave the block. `Guard.get_ptr` returns `T*` |
| `#[safe]` structs | Trusted, as `safe.marker` says. `std/` has two in `std.kernel` and two in `net/http.ag` |
| `&T` on two threads | `send_check.rs` asks if `T` is Send and takes that for Sync. Its reason: nothing safe changes through `&T` without a lock |

The last row is true today and is the one to watch. **A safe `Cell` or `RefCell`
([#143](https://github.com/CierCier/silver/issues/143)) makes it false.** `Cell<i64>` is
Send, so the present check would let two threads share `&Cell<i64>` and race. Split Send and Sync
([#134](https://github.com/CierCier/silver/issues/134)) before adding either type.

## Known gaps

The first two compile with no unsafe warning, and AddressSanitizer reports a
heap-use-after-free for both once the vector grows enough to move.

**A method call through a raw pointer gives no warning.** `safe.ops` lists reading and
writing through one, and a field access does warn. A method call does the same work and
says nothing, so a reference with no origin appears in code that looks safe.

```silver accepted
import std.mem.rc;
import std.mem.vec;
Vec<i64> v;
v.push(1);
Rc<Vec<i64>> a = Rc.new(move v);
Rc<Vec<i64>> b = a.clone();
&i64 first = a.get().get_ref(0);
b.get().push(2);
i64 _used = *first;
```

**A view can leave its `lock` block.** `lock x { }` becomes a guard and a `T*` from
`get_ptr`, so a reference taken inside has no roots, and nothing ties it to the guard.
`thread.shared` says the value can only be used inside `lock`.

```silver accepted
import std.sync;
import std.mem.vec;
shared Vec<i64> x = Vec<i64>.new();
i64 zero = 0;
&i64 kept = &zero;
lock x { x.push(1); kept = x.get_ref(0); }
lock x { x.push(2); }
i64 _used = *kept;
```

The same happens with `shared i64 x` and `kept = &x`, where a second thread could be
writing while `*kept` reads without the lock.

A fix has two halves. The method call has to warn like a field access. And `get`
on a handle or guard has to return a reference tied to it
([#135](https://github.com/CierCier/silver/issues/135)), so that the borrow checker has an
origin to follow. The code for `lock` blocks needs the second half, since a warning on
every `lock` would be noise.

**Documented, not new:** `safe.propagate` does not follow method calls, so a method
that dereferences a raw pointer parameter does not make its caller unsafe.

## Before a pull request

- Answer the five questions in the type's `SAFETY:` comment.
- Write a program that breaks each answer, and check that it is rejected or warns. Try: keep a
  returned reference and change the source, use two handles, never drop the guard, send it to a thread,
  share `&T` with a thread.
- Build with `--sanitize=address` for memory. For threads, a passing run proves little.
- Run `python3 tests/run_safety_tests.py unsafe_ sanitize_`, and
  `python3 scripts/check_spec.py --notes .claude/skills`.

## What waits on Q9

`Q9` ([#137](https://github.com/CierCier/silver/issues/137), how Silver becomes memory safe) is not decided. The five
questions hold on every path. What changes is how question 5 is answered:

- **Path A**: the returned reference has a lifetime that the compiler checks.
- **Path B1**: the reference is second-class, so it cannot be kept. `Rc` and `Arc` carry
  most sharing, which makes their claims the ones that matter most.
- **Path B2**: "who frees it" goes away for collected memory. Threads, C code and views into a
  buffer that moves do not.
