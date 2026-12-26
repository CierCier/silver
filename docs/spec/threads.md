# Threads

**`thread.launch`** `launch f(args)` calls `f` on a new operating system thread and gives
a `Task<T>`, where `T` is the result type of `f`. By-value arguments move or copy
into the thread.

**`thread.wait`** `wait t` waits for the thread, gives its result, and takes the task
out of `t`, as `move t` does. The same task cannot be waited for twice, whether `t` is
a variable, a field or an element. A global keeps its value (`own.global`), so it
cannot be waited for: keep the task in a global `Vec` and wait for `pop()`.

```silver error="use of moved value 't'"
i32 work(i32 n) { return n * 2; }
i32 main() {
    Task<i32> t = launch work(4);
    i32 first = wait t;
    return wait t;
}
```

```silver error="a global keeps its value"
i32 work(i32 n) { return n * 2; }
Task<i32> shared;
i32 main() {
    shared = launch work(4);
    return wait shared;
}
```

Tests: `wait_*`

**`thread.start`** A launch can fail to start a thread. `t.started()` says whether it
did. Waiting for a task that did not start traps.

**`thread.detach`** Dropping a task without waiting lets the thread run on, if it
borrows nothing. The program waits for every such thread before it exits.

**`thread.borrow`** `launch f(&x)` lends `x` to the thread. The task must stay in a local
variable or a local `Vec<Task<T>>`, or be waited for directly. The compiler waits
for it at the end of its block if the program did not. Until then `x` is
borrowed, as `borrow.exclusive` says.

**`thread.send`** A value can cross to another thread only if its type is safe to
share. Raw pointers, slices, `Rc`, lock guards and references inside a by-value argument are not, and
neither is a type that contains one, unless it is marked `#[safe]`.

```silver error="is not Send"
i32 read(i32* p) { return *p; }
i32 main() {
    i32 x = 1;
    Task<i32> t = launch read(&x);
    return wait t;
}
```

**`thread.shared`** `shared T x = v;` declares a `Mutex<T>` that holds `v`. It works for
locals, fields and reference parameters. The value can only be used inside `lock`.

```silver error="read or change it inside"
import std.sync;
shared i64 total = 0;
total += 1;
```

**`thread.lock`** `lock x { ... }` holds the lock for the block, where `x` is the value
itself. `lock place as name { ... }` names it. The lock is released on every way
out of the block. The value cannot be moved out, and the same place cannot be
locked again inside.

```silver prints="12"
import std.sync;
void add(&shared i64 total, i64 n) { lock total { total += n; } }
i32 main() {
    shared i64 total = 0;
    Task<void> a = launch add(&total, 5);
    Task<void> b = launch add(&total, 7);
    wait a;
    wait b;
    lock total { @println("{}", total); }
    return 0;
}
```

**`thread.deadlock`** The compiler does not detect two threads that take two locks in
opposite orders. That is a deadlock, not undefined behaviour.
