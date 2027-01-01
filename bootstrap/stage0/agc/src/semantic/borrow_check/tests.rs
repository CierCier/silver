use super::check_program;
use crate::{lexer, parser::parse_tokens, semantic::typeck, symbol_table::CompilerSymbolTable};

const ESCAPES: &str = "returned reference does not outlive";
const EXPIRED: &str = "reference to a block-local value escapes its scope";

/// Asserts that checking `source` reports exactly `expected`: the line of
/// each error and a part of its message.
#[track_caller]
fn check(source: &str, expected: &[(u32, &str)]) {
    let tokens = lexer::lex(source).expect("probe should lex");
    let mut program = parse_tokens(tokens).expect("probe should parse");
    typeck::TypeChecker::resolve_type_aliases_in_program(&mut program);
    let mut checker = typeck::TypeChecker::new();
    let (errors, _) = checker.check_program_with_table(&program, &mut CompilerSymbolTable::new());
    assert!(errors.is_empty(), "probe should type check: {errors:?}");
    typeck::populate_inferred_let_types(&mut program, &checker.take_inferred_lets());
    let mut errors = check_program(
        &program,
        program.items.len(),
        &[],
        checker.resolved_callables(),
        checker.consuming_method_calls(),
        None,
    )
    .errors;
    errors.sort_by_key(|error| error.span.start);
    let matches = errors.len() == expected.len()
        && errors.iter().zip(expected).all(|(error, (line, part))| {
            error.span.start_line == *line && error.message.contains(part)
        });
    assert!(matches, "expected {expected:?}, got {errors:#?}\n{source}");
}

const TOK: &str = "struct Tok { i64 id; } Tok mk(i64 id) { Tok t; t.id = id; return t; } i64 peek(&Tok t) { return t.id; }\n";

#[test]
fn a_borrowed_call_result_lives_in_its_block() {
    check(&format!("{TOK}&Tok bad() {{ return &mk(6); }}"), &[(2, ESCAPES)]);
    check(
        &format!(
            "{TOK}&Tok ident(&Tok t) {{ return t; }}\n\
             &Tok reborrowed() {{ Tok x = mk(1); return &ident(&x); }}\n\
             i64 demo() {{ &Tok r = &mk(6); return peek(&mk(5)) + r.id; }}"
        ),
        &[(3, ESCAPES)],
    );
    // The first `make` returns a copy; the borrowed calls pick the second.
    check(
        &format!(
            "{TOK}i64 make(i64 id) {{ return id; }}\n\
             Tok make(i64 id, i64 extra) {{ return mk(id + extra); }}\n\
             &Tok bad() {{ return &make(1, 2); }}\n\
             i64 demo() {{ &Tok r = &make(1, 2); i64 n = 0;\n\
             while (peek(&make(n, 1)) < 3) {{ n += 1; }}\n\
             return peek(r) + make(4) + n; }}"
        ),
        &[(4, ESCAPES)],
    );
}

#[test]
fn a_slice_keeps_its_container_borrowed_while_it_is_used() {
    check(
        "struct Buf { i64* data; i64 len; }\n\
         impl Buf { [i64] __slice_get(&self, i64 start, i64 end) { [i64] s; return s; }\n\
         void push(&mut self, i64 value) { self.len += 1; } }\n\
         i64 kept() { Buf v; v.len = 0; [i64] s = v[:]; v.push(1); return s.len; }\n\
         i64 assigned() { Buf v; v.len = 0; [i64] s; s = v[:]; v.push(1); return s.len; }\n\
         i64 finished() { Buf v; v.len = 0; [i64] s = v[0:1]; i64 n = s.len; v.push(1); return n; }",
        &[(4, "cannot borrow 'v' as mutable"), (5, "cannot borrow 'v' as mutable")],
    );
}

#[test]
fn a_call_returns_only_the_parameters_its_callee_does() {
    check(
        "struct A { i32 value; } struct B { i32 value; } type AliasA = A;\n\
         impl A { &i32 select(&self, i32 n) { return &self.value; } }\n\
         impl B { &i32 select(&self, &i32 n) { return n; } }\n\
         &i32 scalar(&A owner) { i32 count = 1; return owner.select(count); }\n\
         &i32 aliased(&AliasA owner) { i32 count = 1; return owner.select(count); }\n\
         &i32 bad(&B owner) { i32 count = 1; return owner.select(&count); }",
        &[(6, ESCAPES)],
    );
    check(
        "struct B { i32 value; }\n\
         impl B { &i32 first(&self, &i32 a, &i32 b) { return a; } &i32 second(&self, &i32 a, &i32 b) { return b; }\n\
         &i32 to_first(&self, &i32 a, &i32 b) { return self.first(a, b); }\n\
         &i32 to_second(&self, &i32 a, &i32 b) { return self.second(a, b); } }\n\
         &i32 bad(&B owner, &i32 kept) { i32 local = 4; return owner.to_first(&local, kept); }\n\
         &i32 good(&B owner, &i32 kept) { i32 local = 4; return owner.to_second(&local, kept); }",
        &[(5, ESCAPES)],
    );
    check(
        "struct Holder<T> { T value; }\n\
         impl<T> Holder<T> { &T select(&self, i32 n) { return &self.value; } }\n\
         &i32 generic(&Holder<i32> owner) { i32 count = 1; return owner.select(count); }\n\
         &i32 pick(i32 n, &i32 owner) { return owner; }\n\
         &i32 pick(&i32 n, i32 owner) { return n; }\n\
         &i32 overloaded(&i32 owner) { i32 local = 3; return pick(local, owner); }\n\
         &i32 forward(&i32 value, bool done) { if (done) { return value; } return forward(value, true); }\n\
         &i32 recursive(&i32 owner) { return forward(owner, false); }",
        &[],
    );
    // An external function may return any reference it is given.
    check(
        "extern \"C\" { &i32 foreign(&i32 value); } struct RefBox { &i32 value; }\n\
         &i32 bad() { i32 owner = 149; return foreign(&owner); }\n\
         &i32 choose(&i32 value, bool flag) { if (flag) { return foreign(value); } return value; }\n\
         &i32 branched() { i32 owner = 151; return choose(&owner, true); }\n\
         i32 main() { RefBox box; { i32 owner = 8; box.value = foreign(&owner); }\n\
         return *box.value; }",
        &[(2, ESCAPES), (4, ESCAPES), (6, EXPIRED)],
    );
}

#[test]
fn a_type_parameter_carries_a_reference() {
    check(
        "struct Tok { i64 id; }\n\
         T same<T>(T x) { return x; }\n\
         T left<T>(T a, T b) { return a; }\n\
         &T addr<T>(T x) { return &x; }\n\
         &Tok through() { Tok t; return same(&t); }\n\
         &Tok inferred() { Tok t; let r = same(&t); return r; }\n\
         &Tok kept(&Tok p) { Tok t; return left(p, &t); }\n\
         &Tok forwarded(&Tok p) { return same(p); }\n\
         i64 value() { return same(5); }",
        &[(4, ESCAPES), (5, ESCAPES), (6, ESCAPES)],
    );
}

#[test]
fn a_container_uses_its_references_only_where_it_reads_them() {
    let bag = "trait Drop { void drop(&mut self); } trait Show { i64 show(&self); }\n\
        struct Tok { i64 id; } struct Bag<T> { T item; }\n\
        impl<T> Bag<T> { void put(&mut self, T item) { self.item = item; } bool holds(&self, &T item) { return true; }\n\
        &T get(&self) { return &self.item; } }\n";
    check(
        &format!(
            "{bag}i64 read() {{ Bag<&Tok> bag; {{ Tok t; bag.put(&t); }}\n\
             return bag.get().id; }}\n\
             i64 unread() {{ Bag<&Tok> bag; {{ Tok t; bag.put(&t); bool seen = bag.holds(&t); }} return 0; }}"
        ),
        &[(6, EXPIRED)],
    );
    let destroyed = "i64 demo() { Bag<&Tok> bag; { Tok t;\nbag.put(&t); } return 0; }";
    // A destructor cannot use a value of an unbounded type parameter.
    check(
        &format!("{bag}impl<T> Drop for Bag<T> {{ void drop(&mut self) {{ }} }}\n{destroyed}"),
        &[],
    );
    check(
        &format!(
            "{bag}impl<T{{Show}}> Drop for Bag<T> {{ void drop(&mut self) {{ self.item.show(); }} }}\n{destroyed}"
        ),
        &[(7, "before the destructor of 'bag'")],
    );
    check(
        &format!(
            "{bag}struct Look {{ &Tok t; }} impl Drop for Look {{ void drop(&mut self) {{ i64 id = self.t.id; }} }}\n\
             void late(&Tok p) {{ Look l = {{ .t = p }}; Tok t; l.t = &t; }}\n\
             void dropped(&Tok p) {{ Look l = {{ .t = p }}; {{ Tok t; l.t = &t; }}\n\
             l.drop(); }}\n\
             void fine() {{ Tok t; Look l = {{ .t = &t }}; }}"
        ),
        &[(6, "before the destructor of 'l'"), (7, "before the destructor of 'l'")],
    );
}

/// Each function returns a `View` after storing `&t`, a local, on some path.
#[test]
fn a_returned_struct_holds_a_local_reference_on_some_path() {
    let bad = [
        "View bad(&Tok p) { Tok t; View w; w.r = &t; return w; }",
        "View rebound(&Tok p) { Tok t; View w = { .r = p, .s = p }; w = { .r = p, .s = p }; w.s = &t; return w; }",
        "View skipped(bool flag, &Tok p) { Tok t; View w; w.r = &t; w.s = p; i64 n = match flag { true, keep(w.r = p): 0, _: 1, }; w.s = p; return w; }",
        "View maybe(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = &t; } return w; }",
        "View looped(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; while (flag) { w.r = &t; } return w; }",
        "View rejoined(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; w.r = &t; if (flag) { w.r = p; } else { w = { .r = &t, .s = p }; } return w; }",
        "View elsed(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = &t; } else { return { .r = p, .s = p }; } return w; }",
        "View broke(i64 n, &Tok p) { Tok t; View w = { .r = p, .s = p }; while (n > 0) { if (n == 1) { w.r = &t; break; } n = n - 1; } return w; }",
        "View stopped(bool flag, bool stop, &Tok p) { Tok t; View w = { .r = p, .s = p }; while (flag) { if (flag) { w.r = &t; if (stop) { break; } return { .r = p, .s = p }; } } return w; }",
        "View assigned(&Tok p) { Tok t; View w; w = { .r = &t, .s = p }; return w; }",
        "View chosen(bool flag, &Tok p) { Tok t; View w; if (flag) { w = { .r = &t, .s = p }; } else { w = { .r = p, .s = p }; } return w; }",
        "View lapped(i64 n, &Tok p) { Tok t; View w = { .r = p, .s = p }; while (n > 0) { if (n == 1) { return w; } w.r = &t; n = n - 1; } return { .r = p, .s = p }; }",
        "View fallen(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; w.r = &t; match flag { true, keep(w.r = p): {}, _: { return w; }, }; return { .r = p, .s = p }; }",
        "View bypassed(bool flag, bool stop, &Tok p) { Tok t; View w = { .r = p, .s = p }; while (flag) { match flag { true: { w.r = &t; if (stop) { continue; } return { .r = p, .s = p }; }, _: {}, }; } return w; }",
    ];
    let good = [
        "View good(&Tok p) { View w; w.r = p; return w; }",
        "View replaced(&Tok p) { Tok t; View w; w.r = &t; w.r = p; return w; }",
        "View shadowed(&Tok p) { View w; w.r = p; { View w; Tok t; w.r = &t; } w.r = p; return w; }",
        "View whole(&Tok p) { Tok t; View w; w.r = &t; w = { .r = p, .s = p }; w.s = p; return w; }",
        "View branched(bool flag, &Tok p) { Tok t; View w; w.r = &t; w.s = p; if (flag) { w = { .r = p, .s = p }; } w.r = p; return w; }",
        "View guarded(&Tok p) { Tok t; View w = { .r = p, .s = p }; i64 n = match 1 { 1, keep(w.r = &t): 0, _: 1, }; w.r = p; return w; }",
        "View cleared(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = &t; } if (flag) { w.r = p; } else { w.r = p; } return w; }",
        "View returned(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = &t; return { .r = p, .s = p }; } return w; }",
        "View armed(i64 k, &Tok p) { Tok t; View w = { .r = p, .s = p }; match k { 0: { w.r = &t; return { .r = p, .s = p }; }, _: {}, }; return w; }",
        "View settled(bool flag, &Tok p) { Tok t; View w; if (flag) { w = { .r = &t, .s = p }; } w = { .r = p, .s = p }; return w; }",
        "View early_else(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = p; } else { w.r = &t; return { .r = p, .s = p }; } return w; }",
        "View inner_loop(bool flag, &Tok p) { Tok t; View w = { .r = p, .s = p }; if (flag) { w.r = &t; while (flag) { break; } return { .r = p, .s = p }; } return w; }",
    ];
    let items = "struct Tok { i64 id; } struct View { &Tok r; &Tok s; } bool keep(&Tok x) { return true; }\n";
    for function in bad {
        check(&format!("{items}{function}"), &[(2, ESCAPES)]);
    }
    check(&format!("{items}{}", good.join("\n")), &[]);
}

#[test]
fn a_reference_to_a_pointer_borrows_the_pointer_not_its_pointee() {
    check(
        "i32 global = 7; i32* global_pointer = &global; struct Value { i32 value; }\n\
         &i32* identity(&i32* value) { return value; }\n\
         &i32* returned() { i32* slot = &global; return &slot; }\n\
         &i32* forwarded() { let slot = &global; return identity(&slot); }\n\
         &i32* parameter(i32* slot) { return &slot; }\n\
         &i32* in_arm() { match 0 { _: { i32* slot = &global; return &slot; } }; }\n\
         &i32 shadowed(i32* slot) { if (true) { Value slot; return &slot.value; } return &*slot; }\n\
         &i32 shadow_ended() { Value slot; if (true) { i32* slot; } return &slot.value; }\n\
         void block() { &i32* escaped; if (true) { i32* slot = &global; escaped = &slot; }\n\
         i32* loaded = *escaped; }",
        &[
            (3, ESCAPES),
            (4, ESCAPES),
            (5, ESCAPES),
            (6, ESCAPES),
            (7, ESCAPES),
            (8, ESCAPES),
            (10, EXPIRED),
        ],
    );
    check(
        "i32 global = 7; i32* global_pointer = &global;\n\
         &i32 index() { i32* raw = &global; return &raw[0]; }\n\
         &i32 dereference() { i32* raw = &global; return &*raw; }\n\
         &i32 unchecked() { i32 local = 9; i32* raw = &local; return &*raw; }\n\
         void moved_on() { i32 local = 9; i32* raw = &local; let view = &raw[0]; raw = &global; i32 value = *view; }\n\
         void outlived() { i32* raw = &global; if (true) { i32 local = 9; raw = &local; } }\n\
         void read_slot(&i32* slot) { i32* loaded = *slot; i32 value = *loaded; }\n\
         void written() { i32* slot = &global; read_slot(&slot); &mut i32* writable = &mut slot; *writable = &global; }",
        &[],
    );
    check(
        "i32 first = 7; i32 second = 8; struct Holder { &mut i32* slot; }\n\
         void held() { i32* slot = &first; Holder holder = { .slot = &mut slot }; slot = &second; i32* loaded = *holder.slot; }\n\
         void local() { i32* slot = &first; let held = &mut slot; slot = &second; i32* loaded = *held; }\n\
         void compound() { i32 n = 1; &i32 view = &n; n += 1; i32 seen = *view; }",
        &[
            (2, "cannot assign to 'slot'"),
            (3, "cannot assign to 'slot'"),
            (4, "cannot assign to 'n'"),
        ],
    );
}

#[test]
fn a_field_expires_with_what_it_refers_to() {
    let items = "struct RefBox { &i32 value; i32 tag; } struct Outer { RefBox inner; } &i32 identity(&i32 v) { return v; }\n\
        &i32 either(&i32 a, &i32 b) { if (true) { return a; } return b; }\n";
    // The body of `main` up to the read of the field.
    let bad = [
        "RefBox box; { i32 owner = 8; box.value = &owner; }",
        "RefBox box; { i32 owner = 8; box.value = identity(&owner); }",
        "i32 outer = 1; RefBox box; { i32 inner = 2; &i32 one = either(&outer, &inner); box.value = identity(one); }",
        "RefBox box; { i32 owner = 8; box.value = &owner; RefBox box; box.value = &owner; }",
        "RefBox box; { i32 owner = 8; box.value = &owner; } { RefBox box; i32 other = 4; box.value = &other; }",
        "RefBox box; { i32 owner = 8; box.value = &owner; } if (true) { RefBox box; i32 other = 4; box.value = &other; }",
    ];
    let good = [
        "i32 owner = 8; RefBox box; box.value = &owner;",
        "i32 owner = 8; RefBox box = { .value = &owner, .tag = 1 };",
        "i32 outer = 3; RefBox box; { i32 inner = 8; box.value = &inner; box.value = &outer; }",
        "i32 outer = 3; RefBox box; { i32 inner = 8; box.value = &inner; } box.value = &outer;",
    ];
    for body in bad {
        check(&format!("{items}i32 main() {{ {body}\nreturn *box.value; }}"), &[(4, EXPIRED)]);
    }
    for body in good {
        check(&format!("{items}i32 main() {{ {body}\nreturn *box.value; }}"), &[]);
    }
    check(
        &format!(
            "{items}i32 nested() {{ Outer box; {{ i32 owner = 8; box.inner.value = &owner; }}\n\
             return *box.inner.value; }}\n\
             i32 inside() {{ RefBox box; {{ i32 owner = 8; box.value = &owner; return *box.value; }} }}\n\
             i32 unread() {{ RefBox box; i32 owner = 1; {{ i32 owner = 2; box.value = &owner; }} return 0; }}\n\
             i32 sibling() {{ RefBox box; box.tag = 9; {{ i32 owner = 8; box.value = &owner; }} return box.tag; }}"
        ),
        &[(4, EXPIRED)],
    );
}

#[test]
fn a_lock_block_keeps_the_place_it_locks_borrowed() {
    // sync_sugar's lowering of `lock owner.get() as n { ... }`.
    let program = |body: &str| {
        format!(
            "trait Drop {{ void drop(*self); }} struct Mutex {{ i64 value; }} struct Owner {{ Mutex inner; }}\n\
             impl Mutex {{ i64 lock(&self) {{ return self.value; }} }}\n\
             impl Owner {{ &Mutex get(&self) {{ return &self.inner; }} }}\n\
             impl Drop for Owner {{ void drop(*self) {{ }} }}\n\
             i64 demo() {{ Owner owner; owner.inner.value = 1; {{ let __lock_0__n_guard = owner.get().lock();\n\
             {body} }}\n\
             owner.drop(); return 0; }}"
        )
    };
    check(&program("i64 v = owner.inner.value;"), &[]);
    check(&program("owner.drop();"), &[(6, "'owner'")]);
    check(&program("Owner moved = move owner;"), &[(6, "cannot move out of 'owner'")]);
    // Through a view, and for an owner without a destructor.
    let program = |lock: &str| {
        format!(
            "struct Mutex {{ i64 value; }} struct Owner {{ Mutex inner; }}\n\
             impl Mutex {{ i64 lock(&self) {{ return self.value; }} }} void take(Owner owner) {{}}\n\
             &Mutex get(&Owner owner) {{ return &owner.inner; }}\n\
             i64 demo() {{ Owner owner; owner.inner.value = 1;\n\
             {lock} take(move owner); return 0; }}"
        )
    };
    for lock in [
        "let __lock_0__n_guard = get(&owner).lock();",
        "&Mutex view = &owner.inner; let __lock_0__n_guard = view.lock();",
    ] {
        check(&program(lock), &[(5, "cannot move out of 'owner'")]);
    }
}

#[test]
fn a_task_keeps_its_arguments_borrowed_until_it_is_waited_for() {
    check(
        "i64 read(&i64 value) { return *value; } void bump(&mut i64 value) { *value += 1; }\n\
         i64 bad() { i64 x = 1; Task<i64> t = launch read(&x);\n\
         wait launch bump(&mut x); return wait t; }\n\
         i64 good() { i64 x = 1; wait launch bump(&mut x); return x; }",
        &[(3, "cannot borrow 'x' as mutable")],
    );
    // An element write changes what the task reads.
    check(
        "i64 read(&i64[2] pair) { return pair[1]; }\n\
         i64 bad() { i64 pair[2] = { 1, 2 }; Task<i64> t = launch read(&pair);\n\
         pair[0] = 2; return wait t; }",
        &[(3, "cannot assign to 'pair'")],
    );
    // Waiting for the task after the move is not a second error.
    check(
        "trait Drop { void drop(&mut self); } struct Data { i64 n; } impl Drop for Data { void drop(&mut self) {} }\n\
         void consume(Data data) {} i64 first(&Data data) { return data.n; }\n\
         i64 bad() { Data data = { .n = 1 }; Task<i64> t = launch first(&data);\n\
         consume(data); return wait t; }",
        &[(4, "cannot move out of 'data'")],
    );
}

#[test]
fn a_result_can_borrow_from_more_parameters_than_are_kept_apart() {
    let each = |part: &dyn Fn(usize) -> String, separator: &str| {
        (0..60).map(part).collect::<Vec<_>>().join(separator)
    };
    let parameters = each(&|n| format!("&i64 p{n}"), ", ");
    let choices = each(&|n| format!("if (which == {n}) {{ found = p{n}; }}"), " ");
    let arguments = each(&|_| "&x".to_string(), ", ");
    check(
        &format!(
            "&i64 any(i64 which, {parameters}) {{ &i64 found = p0; {choices} return found; }}\n\
             &i64 bad() {{ i64 x = 1; return any(3, {arguments}); }}"
        ),
        &[(2, ESCAPES)],
    );
}
