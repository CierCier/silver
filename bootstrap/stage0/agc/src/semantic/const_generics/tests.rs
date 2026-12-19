use super::*;
use crate::parser::Parser;

fn lower_source(source: &str) -> Result<Program> {
    let tokens = crate::lexer::lex(source).unwrap();
    let (mut program, errors) = Parser::new(tokens).parse_program();
    assert!(errors.is_empty(), "{errors:?}");
    lower(&mut program, &[], 8, 0)?;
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
    assert_eq!(values, [512, 1024]);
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
        ("return extent<i32>();", msg::VALUE),
        ("Array<f64,-1> a;return 0;", msg::LENGTH),
        ("Array<u8,4294967296> a;return 0;", msg::LENGTH),
        ("Array<f64,_> a;return 0;", msg::HOLE),
        (
            "i32 a[3]; i32 b[4]; return same(&a,&b);",
            "expected 3, found 4",
        ),
    ] {
        let source = format!(
            "i64 extent<const i64 N>(){{return N;}} void change(&mut i32 n){{*n=2;}} i64 same<const i64 N>(&i32[N] a,&i32[N] b){{return N;}} i64 use_it(i32 input){{{body}}}"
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
