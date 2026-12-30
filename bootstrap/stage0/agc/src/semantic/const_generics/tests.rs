use super::*;
use crate::parser::parse_tokens;

fn lower_source(source: &str) -> Result<Program> {
    let tokens = crate::lexer::lex(source).unwrap();
    let mut program = parse_tokens(tokens).expect("probe should parse");
    lower(&mut program, &[], 8, 0, &Default::default())?;
    Ok(program)
}

#[test]
fn specialization_uses_values_and_preserves_the_runtime_abi() {
    let program = lower_source(
        r#"
const i32 KERNEL_SIZE = 1024;
i64 extent<const i64 N>() { return N; }
i64 use_it() {
    i32 n = KERNEL_SIZE;
    i64 first = extent<n>();
    n /= 2;
    return first + extent<n>() + extent<512 * 2>() + extent<1024>();
}
"#,
    )
    .unwrap();
    assert_eq!(extent_values(&program), [512, 1024]);
}

/// The sorted values of every `extent<N>` instance, whose body is `return N;`.
fn extent_values(program: &Program) -> Vec<i128> {
    let mut values = vec![];
    for i in &program.items {
        if let ItemKind::Function(f) = &i.kind
            && f.name.name.starts_with("extent__")
        {
            assert!(f.generics.is_none() && f.parameters.is_empty());
            let StatementKind::Return(Some(e)) = &f.body.statements[0].kind else {
                panic!()
            };
            let E::Cast { expression, .. } = e.kind.as_ref() else {
                panic!()
            };
            let E::Literal(Literal::Integer(n)) = *expression.kind else {
                panic!()
            };
            values.push(n);
        }
    }
    values.sort();
    values
}

#[test]
fn a_function_parameter_calls_its_argument_not_a_global_of_its_name() {
    let program = lower_source(
        "i64 extent<const i64 N>(){return N;} i64 pick(){return 3;} i64 other(){return 5;} i64 apply(i64() pick){return pick();} i64 run(){return extent<apply(other)>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [5]);
}

#[test]
fn a_ternary_checks_the_arm_it_does_not_run_by_type_only() {
    let program = lower_source(
        "i64 extent<const i64 N>(){return N;} i64 run(){return extent<(true ? 3 : 1/0)>() + extent<(false ? 5 : (i32)4)>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [3, 4]);
    // `*r` has the referenced type, and a call arm takes its declared
    // return type without running, so `work` does not recurse.
    let program = lower_source(
        "const i64 G = 7; i64 pick(&i64 r){return true ? 6 : *r;} \
         i64 work(){i64 a = true ? 1 : work(); i64 b = true ? 1 : work(); return a + b + 6;} \
         i64 extent<const i64 N>(){return N;} i64 run(){return extent<pick(&G)>() + extent<work()>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [6, 8]);
    // A function parameter hides the global function of the same name.
    let program = lower_source(
        "bool pick(){return true;} i64 other(){return 5;} \
         i64 apply(i64() pick){return true ? 3 : pick();} \
         i64 extent<const i64 N>(){return N;} i64 run(){return extent<apply(other)>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [3]);
    // A type spelled through an alias matches its target: in a return type
    // whichever arm runs, inside a tuple, and as an array initializer's type.
    let program = lower_source(
        "type Num = i64; type Pair = Array<i64, 2>; Num pick(){return 5;} \
         [Num, i64] both(){return [6, 2];} \
         i64 extent<const i64 N>(){return N;} \
         i64 run(){Pair p = {8, 9}; return extent<(true ? 3 : pick())>() + extent<(false ? 3 : pick())>() \
         + extent<((true ? [4, 0] : both())[0])>() + extent<((false ? [4, 0] : both())[0])>() \
         + extent<((true ? p : p)[0])>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [3, 4, 5, 6, 8]);
}

#[test]
fn lambda_locals_do_not_hide_an_outer_value() {
    let program = lower_source(
        "i64 extent<const i64 N>(){return N;} i64 run(){i64 n=3; let f=() => { i64 n=0; n=2; }; let g=(i64 n) => { n+=1; return n; }; f(); g(1); return extent<n>();}",
    )
    .unwrap();
    assert_eq!(extent_values(&program), [3]);
}

#[test]
fn agree_at_join_and_restore_a_known_value() {
    lower_source(
        r#"
i64 extent<const i64 N>() { return N; }
i64 test(bool cond, i32 input) {
    i32 n = input;
    if (cond) { n = 1024; } else { n = 512 * 2; }
    i64 r = extent<n>();
    n = input;
    n = 64;
    return r + extent<n>();
}
"#,
    )
    .unwrap();
}

#[test]
fn matching_lengths_and_anonymous_slots() {
    let p = lower_source(
        r#"
struct Matrix<T, const i64 W, const i64 H> { T rows[H][W]; }
i64 width<const i64 W>(&Matrix<f64, W> a, &Matrix<f64, W, _> b) { return W; }
i64 height(&Matrix<_, _, 6> m){return 6;}
i64 run(){
    Matrix<f64, 4, 5> a;
    Matrix<f64, 4, 6> b;
    return width(&a,&b) + width<4>(&a,&b) + height(&b);
}
"#,
    )
    .unwrap();
    assert_eq!(
        p.items
            .iter()
            .filter(
                |i| matches!(&i.kind,ItemKind::Function(f) if f.name.name.starts_with("width__"))
            )
            .count(),
        1
    );
    let shapes: Vec<_> = p
        .items
        .iter()
        .filter_map(|i| match &i.kind {
            ItemKind::Struct(d) => Some(key(&d.fields[0].field_type)),
            _ => None,
        })
        .collect();
    assert_eq!(
        shapes,
        ["Array<Array<f64, 4>, 5>", "Array<Array<f64, 4>, 6>"]
    );
}

#[test]
fn rejects_unknown_and_incompatible_arguments_at_the_use() {
    for (body, message) in [
        ("return extent<input>();", msg::UNKNOWN),
        (
            "i32 n=1; if(input==1){n=2;} return extent<n>();",
            msg::UNKNOWN,
        ),
        ("i32 n=1; change(&mut n); return extent<n>();", msg::UNKNOWN),
        (
            "i32 n=1; while(n<4){extent<n>();n+=1;} return 0;",
            msg::UNKNOWN,
        ),
        ("i32 n=2147483647; return extent<n+1>();", msg::RANGE),
        ("return extent<1/0>();", msg::ZERO),
        ("return extent<true>();", msg::CONVERSION),
        ("return extent<(true ? 3 : false)>();", msg::CONVERSION),
        ("return extent<i32>();", msg::VALUE),
        ("Array<f64,-1> a;return 0;", msg::LENGTH),
        ("Array<u8,4294967296> a;return 0;", msg::LENGTH),
        ("Array<f64,_> a;return 0;", msg::HOLE),
        (
            "i32 a[3]; i32 b[4]; return same(&a,&b);",
            "expected 3, found 4",
        ),
        // Writes that run later, repeatedly or through another binding.
        (
            "i32 n=1; { defer { n=2; } } return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=0; for (i32 i=0; (n+=1)<3; i+=1) {} return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=1; { let f=() => { n=2; }; f(); } return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=1; let f=() => { { i32 n=0; n=1; } n=2; }; f(); return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=1; let f=() => { let g=() => { n=2; }; g(); }; f(); return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=3; while ((n=3) > 0) { n=4; break; } return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i64 t=0; for (i32 n=1; n<3; t+=1) { t+=extent<n>(); n+=1; } return t;",
            msg::UNKNOWN,
        ),
        (
            "i32 n=0; for (i32 i=0; i<3; i+=extent<n>()) { if (input==1) { n=1; continue; } n=2; } return 0;",
            msg::UNKNOWN,
        ),
        (
            "i32 n=3; { i32 n=set(&mut n); } return extent<n>();",
            msg::UNKNOWN,
        ),
        (
            "i32 n=3; for (i32 i=set(&mut n); false; i+=1) {} return extent<n>();",
            msg::UNKNOWN,
        ),
        // A guard that fails has still run before the next arm.
        (
            "i32 n=3; return match (input) { 1, set(&mut n) == 1 : 0, _ : extent<n>() };",
            msg::UNKNOWN,
        ),
        // A new binding hides the outer value.
        (
            "i32 n=1; { let [n, m] = [input, 3]; return extent<n>(); }",
            msg::UNKNOWN,
        ),
        (
            "let pick = () => input; return extent<pick()>();",
            msg::UNKNOWN,
        ),
        (
            "return extent<340282366920938463463374607431768211455>();",
            msg::RANGE,
        ),
    ] {
        let source = format!(
            "i64 extent<const i64 N>(){{return N;}} void change(&mut i32 n){{*n=2;}} i32 set(&mut i32 n){{*n=4;return 0;}} i64 pick(){{return 3;}} i64 same<const i64 N>(&i32[N] a,&i32[N] b){{return N;}} i64 use_it(i32 input){{{body}}}"
        );
        let err = lower_source(&source).unwrap_err();
        assert!(err.message.contains(message), "{body}: {}", err.message);
        assert!(
            err.span.start >= source.find(body).unwrap(),
            "{body}: {:?}",
            err.span
        );
    }
}

#[test]
fn equivalent_array_parameters_are_duplicate_signatures() {
    for source in [
        "i64 f(&Array<f64> a){return 1;} i64 f<const i64 N>(&Array<f64,N> b){return N;}",
        "i64 f(&Array<f64,5> a){return 1;} i64 f(&f64[5] b){return 2;}",
    ] {
        assert_eq!(lower_source(source).unwrap_err().message, msg::DUPLICATE);
    }
}

#[test]
fn typed_identity_distinguishes_signed_zero_and_embedded_bytes() {
    let p = lower_source(
        r#"
f64 scale<const f64 G>(f64 x){return x * G;}
str label<const str S>(){return S;}
void run(){
    scale<0.5>(2.0); scale<1.0/2.0>(3.0);
    scale<0.0>(1.0); scale<-0.0>(1.0);
    label<"a\0b">(); label<"a">();
}
"#,
    )
    .unwrap();
    let instances = |name: &str| {
        p.items
            .iter()
            .filter(|i| matches!(&i.kind,ItemKind::Function(f) if f.name.name.starts_with(name)))
            .count()
    };
    assert_eq!(instances("scale__"), 3);
    assert_eq!(instances("label__"), 2);
}

#[test]
fn explicit_scalar_casts_follow_ordinary_conversions() {
    let p = lower_source(
        r#"
bool flag<const bool B>(){return B;}
i64 extent<const i64 N>(){return N;}
u128 wide<const u128 N>(){return N;}
void run(){
    flag<(bool)2>(); flag<true>();
    extent<(i64)3.75>(); extent<3>(); extent<(i64)true>(); extent<1>();
    wide<(u128)(100000000000000000000.0 * 100000000000000000000.0)>();
    wide<(u128)(-1)>();
}
"#,
    )
    .unwrap();
    let instances = |name: &str| {
        p.items
            .iter()
            .filter(|i| matches!(&i.kind,ItemKind::Function(f) if f.name.name.starts_with(name)))
            .count()
    };
    assert_eq!(instances("flag__"), 1);
    // 3.75 truncates to 3, and true converts to 1.
    assert_eq!(instances("extent__"), 2);
    // Saturating float-to-u128 matches u128::MAX in a const generic argument.
    assert_eq!(instances("wide__"), 1);
}

#[test]
fn methods_specialize_only_for_their_own_owner() {
    // An owner over type parameters only must match the receiver too.
    for declared in ["impl Array<i32, 2>", "impl<T> Array<T, 2>"] {
        let calls = |owner: &str| {
            let p = lower_source(&format!(
                "{declared} {{ i64 m<const i64 M>(&i32[M] a){{return M;}} }} void run(){{ i32 b[4]; {owner}.m(&b); }}"
            ))
            .unwrap();
            function_names(&p, "m__const").len()
        };
        assert_eq!(calls("Array<i32, 2>"), 1, "{declared}");
        assert_eq!(calls("Array<i32, 3>"), 0, "{declared}");
    }
}

#[test]
fn a_local_shadows_an_outer_parameter_in_every_spelling() {
    for decl in ["i32 a[N];", "Array<i32, N> a;"] {
        let p = lower_source(&format!(
            "struct Holder<N>{{ N v; }} impl<N> Holder<N> {{ i64 f(&self){{ i64 N = 3; {decl} return 0; }} }}"
        ));
        assert!(p.is_ok(), "{decl}: {:?}", p.err());
    }
}

#[test]
fn where_clauses_bound_the_concrete_type() {
    let tokens = crate::lexer::lex(
        "trait Gate { i64 g(&self); } i64 f<const i64 N>(&i32[N] a) where i32[N]{Gate} { return N; } void run(){ i32 b[4]; f(&b); }",
    )
    .unwrap();
    let mut program = parse_tokens(tokens).expect("probe should parse");
    let lowered = lower(&mut program, &[], 8, 0, &Default::default()).unwrap();
    let bounded = lowered
        .obligations
        .iter()
        .flat_map(|o| o.generics.where_clause.iter().flat_map(|w| &w.predicates))
        .map(|w| match w {
            WherePredicate::Type { bounded_type, .. } => key(bounded_type),
            _ => String::new(),
        })
        .collect::<Vec<_>>();
    assert_eq!(bounded, ["Array<i32, 4>"]);
}

#[test]
fn ever_deeper_field_instances_do_not_converge() {
    let err =
        lower_source("struct Node<const i64 N>{ Node<N + 1>* next; } void run(){ Node<0> n; }")
            .unwrap_err();
    assert!(err.message.contains("did not converge"), "{}", err.message);
}

#[test]
fn existing_type_and_expression_forms_still_parse() {
    lower_source(
        r#"
struct Out { i32 v; }
struct Holder<T> { T f; }
i32 bump(){return 1;}
bool flag<const bool B>(){return B;}
trait Bound {}
impl Bound for i32 {}
struct Shifted<const i32[(8 >> 1)] A, T{Bound}> { T v; }
bool run(){
    Holder<Out(i32)> h;
    Shifted<{1, 2, 3, 4}, i32> shifted;
    i32 a[2];
    i32 i = 0;
    a[i] * bump();
    return flag<(true && false)>();
}
"#,
    )
    .unwrap();
}

fn function_names(p: &Program, prefix: &str) -> Vec<String> {
    let mut names = vec![];
    for i in &p.items {
        match &i.kind {
            ItemKind::Function(f) if f.name.name.starts_with(prefix) => {
                names.push(f.name.name.clone())
            }
            ItemKind::Impl(d) => {
                for m in &d.items {
                    if let ImplItemKind::Function(f) = m
                        && f.name.name.starts_with(prefix)
                    {
                        names.push(f.name.name.clone())
                    }
                }
            }
            _ => {}
        }
    }
    names
}

#[test]
fn specialized_impls_inherit_lowered_instance_defaults() {
    // The impl is empty, and the inherited default calls a const template.
    let p = lower_source(
        "i64 extent<const i64 N>(){return N;} trait Tag { i64 tag(&self){ return extent<3>(); } } impl<const i64 N> Tag for i32[N] {} i64 run(){ i32 a[2]; return a.tag(); }",
    )
    .unwrap();
    let mut tags = vec![];
    for i in &p.items {
        if let ItemKind::Impl(d) = &i.kind {
            for m in &d.items {
                if let ImplItemKind::Function(f) = m
                    && f.name.name == "tag"
                    && d.trait_ref.is_some()
                {
                    tags.push(f);
                }
            }
        }
    }
    assert_eq!(tags.len(), 1, "{tags:?}");
    assert!(crate::semantic::monomorph::is_monomorph_instance(
        &tags[0].attributes
    ));
    assert_eq!(function_names(&p, "extent__").len(), 1);
}

#[test]
fn overloads_keep_their_own_identity() {
    // An ordinary overload still accepts a call that no template accepts.
    let p = lower_source(
        "i64 f(i32 x){return 1;} i64 f<const i64 N>(&i32[N] a){return N;} void run(){ i32 a[2]; f(1); f(&a); }",
    )
    .unwrap();
    assert_eq!(function_names(&p, "f__").len(), 1);
    // Distinct dependent bounds are distinct signatures; equal ones are not.
    lower_source(
        "i64 f<const i64 N>(&i32[N*2] a){return 1;} i64 f<const i64 N>(&i32[N*3] a){return 2;} void run(){ i32 a[6]; f<3>(&a); }",
    )
    .unwrap();
    assert_eq!(
        lower_source("i64 f<const i64 N>(&i32[N*2] a){return 1;} i64 f<const i64 M>(&i32[M * 2] a){return 2;}")
            .unwrap_err()
            .message,
        msg::DUPLICATE
    );
    // Method overloads that infer the same value differ in their symbol.
    let p = lower_source(
        r#"
struct S { i32 x; }
impl S {
    i64 m<const i64 N>(&self, &i32[N] a, &i32[1] b){return 1;}
    i64 m<const i64 N>(&self, &i32[N] a, &i32[2] b){return 2;}
}
void run(){ S s = { .x = 1 }; i32 a[3]; i32 b[1]; i32 c[2]; s.m(&a, &b); s.m(&a, &c); }
"#,
    )
    .unwrap();
    let mut methods = function_names(&p, "m__const_");
    methods.dedup();
    assert_eq!(methods.len(), 2);
    // A static call binds the impl's parameters from the receiver.
    lower_source(
        r#"
impl<T, const i64 N> Array<T, N> {
    i64 pair<const i64 M>(&Array<T, M> other){return N + M;}
}
void run(){ i32 b[5]; Array<i32, 3>.pair(&b); }
"#,
    )
    .unwrap();
}

#[test]
fn duplicate_templates_are_reported() {
    for source in [
        "struct B<const i64 N>{i32 x;} struct B<const i64 N>{i64 y;}",
        "struct B{i32 x;} enum B<const i64 N>{ One; }",
    ] {
        assert!(
            lower_source(source)
                .unwrap_err()
                .message
                .contains("duplicate symbol 'B'")
        );
    }
}

#[test]
fn every_signature_and_layout_sees_concrete_arrays() {
    let p = lower_source(
        r#"
struct Block<T, const i64 N> { T data[N]; }
struct Holder<T = Array<i32, 3>> { T data; }
trait Read { i32 read(&self, &i32[2 * 2] a); }
extern "C" { void take(&Array<i32, 4> a); }
i64 extent<const i64 N>(){return N;}
i64 count<const i64 N>(&i32[N] a){return N;}
void run(){ Block<i32, 3> b; count(&b.data); extent<@size(Array<i32, 4>)>(); }
"#,
    )
    .unwrap();
    let mut seen = vec![];
    for i in &p.items {
        match &i.kind {
            ItemKind::Struct(d) if d.name.name == "Holder" => {
                let Some(G::Type(t)) = d.generics.as_ref().map(|g| &g.params[0]) else {
                    panic!()
                };
                seen.push(key(t.default.as_ref().unwrap()));
            }
            ItemKind::Trait(d) => {
                let TraitItemKind::Function(f) = &d.items[0] else {
                    panic!()
                };
                seen.push(key(&f.parameters[1].param_type));
            }
            ItemKind::ExternBlock(b) => {
                seen.push(key(&b.functions[0].signature.parameters[0].param_type))
            }
            _ => {}
        }
    }
    seen.sort();
    assert_eq!(seen, ["&Array<i32, 4>", "&Array<i32, 4>", "Array<i32, 3>"]);
    assert_eq!(function_names(&p, "extent__").len(), 1);
}

#[test]
fn trait_associated_types_and_method_params_shadow_const_templates() {
    lower_source(
        r#"
struct Output<T, const i64 D> { T* data; i64 shape[D]; }
struct Extra<const i64 N> { i64 v[N]; }
trait SliceLike {
    type Output;
    Output slice(&self);
    Extra map<Extra>(&self, Extra x);
}
struct Boxed { i64 v; }
impl SliceLike for Boxed {
    type Output = i64;
    Output slice(&self) { return self.v; }
    Extra map<Extra>(&self, Extra x) { return x; }
}
void use_both(Output<i64, 2> out, Extra<3> e) { }
"#,
    )
    .unwrap();
}

#[test]
fn a_call_infers_from_unannotated_locals_and_defers_literals() {
    let program = lower_source(
        r#"
struct Grid<T, const i64 D> { T* data; }
impl<T, const i64 D> Grid<T, D> {
    Grid<T, D> make() { Grid<T, D> g; return g; }
    Self same(&self) { return Grid<T, D>.make(); }
}
Grid<i64, 1> line() { return Grid<i64, 1>.make(); }
Grid<i64, 1> line(i64 _step) { return line(); }
i64 rank<T, const i64 D>(T fill, &Grid<T, D> grid) { return D; }
i64 run() {
    let a = Grid<f32, 2>.make();
    let b = a.same();
    let c = line();
    return rank(0.5, &b) + rank(-1, &Grid<f64, 3>.make()) + rank(4, &c);
}
"#,
    )
    .unwrap();
    let mut fills: Vec<_> = program
        .items
        .iter()
        .filter_map(|i| match &i.kind {
            ItemKind::Function(f) if f.name.name.starts_with("rank__") => {
                Some(key(&f.parameters[0].param_type))
            }
            _ => None,
        })
        .collect();
    fills.sort();
    assert_eq!(fills, ["f32", "f64", "i64"]);
}

/// The type of `f.pass(2)` depends on the call, so it must not bind `T`.
#[test]
fn a_call_ignores_an_argument_typed_by_its_callee() {
    lower_source(
        r#"
struct Grid<T, const i64 D> { T* data; }
struct Relay { i64 v; }
impl Relay { T pass<T>(&self, T value) { return value; } }
T echo<T>(T value) { return value; }
i64 rank<T, const i64 D>(T _a, T _b, &Grid<T, D> _grid) { return D; }
i64 run(&Relay f, &Grid<i64, 2> grid) {
    return rank((i64)1, f.pass((i64)2), grid) + rank((i64)1, echo((i64)2), grid);
}
"#,
    )
    .unwrap();
}
