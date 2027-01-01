//! Parser cases: const generics (docs/const-generics.md) and header keywords.

use super::{ParseError, ast, parse_tokens};
use crate::diagnostics::messages as msg;
use crate::lexer;

fn parse(source: &str) -> Result<ast::Program, ParseError> {
    parse_tokens(lexer::lex(source).expect("source should lex"))
}

fn program(source: &str) -> ast::Program {
    parse(source).expect("probe should parse")
}

#[test]
fn comparisons_and_shifts_do_not_end_an_initializer() {
    for source in [
        "i32 n = f(x > y, 7);",
        "i32 n = f(x < y, 7); i32 m = f(1, x >> 2);",
        "i32 n = a << (b); i32 m = a < b; i32 k = a > b;",
        "i32 n = g<i32, Vec<Vec<i64>>>(a >> 1, b); i32 m = match (x) { 1 : a >> 1, _ : b };",
    ] {
        let source = format!("i32 main() {{ {source} }}");
        assert!(parse(&source).is_ok(), "{source}: {:?}", parse(&source).err());
    }
}

/// The type of a field spelled `source`.
fn item_type(source: &str) -> String {
    let program = program(&format!("struct Probe {{ {source} field; }}"));
    match &program.items[0].kind {
        ast::ItemKind::Struct(item) => render_type(&item.fields[0].field_type),
        other => panic!("{source}: {other:?}"),
    }
}

fn render_types(types: &[ast::Type]) -> String {
    types.iter().map(render_type).collect::<Vec<_>>().join(", ")
}

fn render_exprs(exprs: &[ast::Expression]) -> String {
    exprs.iter().map(render_expr).collect::<Vec<_>>().join(", ")
}

/// Compact spelling: a value slot is `{expr}`, a concrete array `array(T, n)`.
fn render_type(ty: &ast::Type) -> String {
    match ty.kind.as_ref() {
        ast::TypeKind::Primitive(primitive) => format!("{primitive:?}").to_lowercase(),
        ast::TypeKind::Named(named) => {
            let path = named
                .path
                .iter()
                .map(|segment| segment.name.as_str())
                .collect::<Vec<_>>()
                .join("::");
            match &named.generics {
                Some(args) => format!("{path}<{}>", render_types(args)),
                None => path,
            }
        }
        ast::TypeKind::Value(value) => format!("{{{}}}", render_expr(value)),
        ast::TypeKind::Array(array) => {
            format!("array({}, {})", render_type(&array.element_type), array.size)
        }
        ast::TypeKind::Reference(reference) => format!(
            "&{}{}",
            if reference.is_mutable { "mut " } else { "" },
            render_type(&reference.inner)
        ),
        ast::TypeKind::Pointer(pointer) => format!("{}*", render_type(&pointer.inner)),
        ast::TypeKind::Slice(slice) => format!("slice({})", render_type(&slice.element_type)),
        ast::TypeKind::Tuple(items) => format!("[{}]", render_types(items)),
        ast::TypeKind::Function(function) => format!(
            "{}({})",
            render_type(&function.return_type),
            render_types(&function.parameters)
        ),
        other => format!("{other:?}"),
    }
}

fn render_expr(expr: &ast::Expression) -> String {
    use ast::ExpressionKind as E;
    match expr.kind.as_ref() {
        E::Literal(ast::Literal::Integer(value)) => value.to_string(),
        E::Literal(ast::Literal::Bool(value)) => value.to_string(),
        E::Literal(ast::Literal::Null) => "null".to_string(),
        E::Identifier(identifier) => identifier.name.clone(),
        E::TypeName(ty) => render_type(ty),
        E::Binary { left, operator, right } => {
            let operator = match operator {
                ast::BinaryOperator::Add => "+",
                ast::BinaryOperator::Subtract => "-",
                ast::BinaryOperator::Multiply => "*",
                ast::BinaryOperator::Divide => "/",
                ast::BinaryOperator::Less => "<",
                ast::BinaryOperator::Greater => ">",
                ast::BinaryOperator::RightShift => ">>",
                ast::BinaryOperator::LogicalAnd => "&&",
                ast::BinaryOperator::LogicalOr => "||",
                ast::BinaryOperator::Assign => "=",
                other => return format!("{other:?}"),
            };
            format!("({} {operator} {})", render_expr(left), render_expr(right))
        }
        E::Unary { operator, operand } => format!("({operator:?} {})", render_expr(operand)),
        E::Call { function, arguments } => {
            format!("{}({})", render_expr(function), render_exprs(arguments))
        }
        E::MethodCall { receiver, method, arguments } => {
            format!("{}.{}({})", render_expr(receiver), method.name, render_exprs(arguments))
        }
        E::FieldAccess { object, field } => format!("{}.{}", render_expr(object), field.name),
        E::Index { object, index } => format!("{}[{}]", render_expr(object), render_expr(index)),
        E::Ternary { condition, then_expr, else_expr } => format!(
            "({} ? {} : {})",
            render_expr(condition),
            render_expr(then_expr),
            render_expr(else_expr)
        ),
        E::Tuple(items) => format!("[{}]", render_exprs(items)),
        E::MacroCall { name, args } => {
            let args = args
                .iter()
                .map(|arg| match arg {
                    ast::MacroArg::Type(ty) => render_type(ty),
                    ast::MacroArg::Expression(expr) => render_expr(expr),
                    other => format!("{other:?}"),
                })
                .collect::<Vec<_>>()
                .join(", ");
            format!("@{}({args})", name.name)
        }
        other => format!("{other:?}"),
    }
}

/// The first item `pick` accepts.
fn find<'p, T>(program: &'p ast::Program, pick: impl Fn(&'p ast::ItemKind) -> Option<T>) -> T {
    program.items.iter().find_map(|item| pick(&item.kind)).expect("item")
}

fn function<'p>(program: &'p ast::Program, name: &str) -> &'p ast::FunctionItem {
    find(program, |kind| match kind {
        ast::ItemKind::Function(function) if function.name.name == name => Some(function),
        _ => None,
    })
}

/// The local types and expression values of a function body, in order.
fn body(program: &ast::Program, name: &str) -> Vec<String> {
    function(program, name)
        .body
        .statements
        .iter()
        .map(|statement| match &statement.kind {
            ast::StatementKind::Let(local) => local
                .type_annotation
                .as_ref()
                .map(render_type)
                .unwrap_or_else(|| "<inferred>".to_string()),
            ast::StatementKind::Expression(expr) => render_expr(expr),
            ast::StatementKind::Return(Some(expr)) => render_expr(expr),
            other => format!("{other:?}"),
        })
        .collect()
}

fn generic_params(generics: &Option<ast::Generics>) -> Vec<String> {
    generics
        .iter()
        .flat_map(|generics| &generics.params)
        .map(|param| match param {
            ast::GenericParam::Type(param) => param.name.name.clone(),
            ast::GenericParam::Const { name, ty } => {
                format!("const {} {}", render_type(ty), name.name)
            }
        })
        .collect()
}

#[test]
fn generic_slots_hold_types_and_values() {
    for (source, expected) in [
        ("Block<f64, 1024>", "Block<f64, {1024}>"),
        ("Block<f64, 512 * 2>", "Block<f64, {(512 * 2)}>"),
        // Ambiguous names, `_` and tuples of names stay types.
        ("Block<f64, KERNEL_SIZE>", "Block<f64, KERNEL_SIZE>"),
        ("Block<f64, n>", "Block<f64, n>"),
        ("Matrix<f64, _, 1024>", "Matrix<f64, _, {1024}>"),
        ("Block<[A, B], 3>", "Block<[A, B], {3}>"),
        ("Block<[i32, i32], shape.width>", "Block<[i32, i32], {shape.width}>"),
        ("Block<f64, wide ? 1024 : 512>", "Block<f64, {(wide ? 1024 : 512)}>"),
        ("Block<u8, @size(f64)>", "Block<u8, {@size(f64)}>"),
        ("Block<f64, tile_width()>", "Block<f64, tile_width()>"),
        ("Holder<Out(i32)>", "Holder<Out(i32)>"),
        ("Block<f64, tile(4, 2)>", "Block<f64, {tile(4, 2)}>"),
        ("Block<f64, true>", "Block<f64, {true}>"),
        ("Block<f64, -1>", "Block<f64, {(Minus 1)}>"),
        ("Block<f64, i32>", "Block<f64, i32>"),
        ("Block<1024, f64>", "Block<{1024}, f64>"),
        ("Block<f64, N * M + 1>", "Block<f64, {((N * M) + 1)}>"),
        ("Block<f64, a.b.c>", "Block<f64, {a.b.c}>"),
        ("Block<f64, dims[i]>", "Block<f64, Array<dims, {i}>>"),
        ("Block<f64, sizes.get(0)>", "Block<f64, {sizes.get(0)}>"),
        // A grouped shift; the closing `>` wins otherwise.
        ("Block<f64, (N >> 1)>", "Block<f64, {(N >> 1)}>"),
        ("Vec<Block<u8, N>>", "Vec<Block<u8, N>>"),
        ("Vec<Block<u8, N * 2>>", "Vec<Block<u8, {(N * 2)}>>"),
        (
            "Map<Vec<Block<u8, 4>>, Block<u8, 1 + 1>>",
            "Map<Vec<Block<u8, {4}>>, Block<u8, {(1 + 1)}>>",
        ),
        ("Vec<T*>", "Vec<T*>"),
        ("Vec<const T*>", "Vec<T*>"),
        ("Vec<void(i32)*>", "Vec<void(i32)*>"),
        ("Block<f64, extent<3>()>", "Block<f64, extent<{3}>()>"),
    ] {
        assert_eq!(item_type(source), expected, "{source}");
    }
}

#[test]
fn array_suffixes_name_the_builtin_array() {
    for (source, expected) in [
        ("i32[3]", "array(i32, 3)"),
        ("i32[2][3]", "array(array(i32, 3), 2)"),
        ("f64[N]", "Array<f64, {N}>"),
        ("f64[W * H]", "Array<f64, {(W * H)}>"),
        ("i32[2][N]", "array(Array<i32, {N}>, 2)"),
        ("i32[N][2]", "Array<array(i32, 2), {N}>"),
        ("&f64[N]", "&Array<f64, {N}>"),
        ("&mut f64[W * H]", "&mut Array<f64, {(W * H)}>"),
        ("Vec<u8[16]>", "Vec<array(u8, 16)>"),
        ("i32[3]*", "array(i32, 3)*"),
        ("i32*[3]", "array(i32*, 3)"),
        ("Block<f64, 4>[2]", "array(Block<f64, {4}>, 2)"),
        ("[i32]", "slice(i32)"),
    ] {
        assert_eq!(item_type(source), expected, "{source}");
    }
}

#[test]
fn declarations_take_const_parameters() {
    let program = program(
        "struct Block<T, const i64 N> { T data[N]; T grid[N][2]; i32 fixed[3]; }\n\
         enum Tag<const u8 K> { A; B; }\n\
         trait AsSlice<T> { i64 len(&self); }\n\
         impl<T, const i64 N> AsSlice<T> for Array<T, N> { i64 len(&self) { return N; } }\n\
         i64 length<T, const i64 N>(&Block<T, N> _block) { return N; }\n\
         i64 dot<const i64 N>(&i32[N] a, &Array<i32, N> b, &i32[3] c, &mut f64[N * 2] d) { return 0; }\n\
         Array<f64, N> reverse<const i64 N>(&Array<f64, N> values) { return *values; }\n\
         i64 extent<const i64 N>() { return N; }\n",
    );
    use ast::ItemKind as K;
    let block = find(&program, |kind| if let K::Struct(item) = kind { Some(item) } else { None });
    assert_eq!(generic_params(&block.generics), ["T", "const i64 N"]);
    let fields: Vec<_> = block.fields.iter().map(|f| render_type(&f.field_type)).collect();
    assert_eq!(fields, ["Array<T, {N}>", "Array<array(T, 2), {N}>", "array(i32, 3)"]);

    let tag = find(&program, |kind| if let K::Enum(item) = kind { Some(item) } else { None });
    assert_eq!(generic_params(&tag.generics), ["const u8 K"]);

    let imp = find(&program, |kind| if let K::Impl(item) = kind { Some(item) } else { None });
    assert_eq!(generic_params(&imp.generics), ["T", "const i64 N"]);
    assert_eq!(render_type(&imp.self_type), "Array<T, N>");

    let length = function(&program, "length");
    assert_eq!(generic_params(&length.generics), ["T", "const i64 N"]);

    let dot = function(&program, "dot");
    let params: Vec<_> = dot.parameters.iter().map(|p| render_type(&p.param_type)).collect();
    assert_eq!(
        params,
        ["&Array<i32, {N}>", "&Array<i32, N>", "&array(i32, 3)", "&mut Array<f64, {(N * 2)}>"]
    );
    let reverse = function(&program, "reverse");
    assert_eq!(reverse.return_type.as_ref().map(render_type).as_deref(), Some("Array<f64, N>"));
    assert_eq!(generic_params(&function(&program, "extent").generics), ["const i64 N"]);
}

#[test]
fn locals_and_globals_keep_symbolic_bounds() {
    let program = program(
        "struct Block<T, const i64 N> { T data[N]; }\n\
         const i64 SIZE = 4;\n\
         i32 table[SIZE * 2];\n\
         i32 main() {\n\
             Block<i32, 3> block = { .data = { 4, 5, 6 } };\n\
             Block<f64, 512 * 2> wide;\n\
             i32 grid[2][SIZE];\n\
             i32[SIZE] row;\n\
             Point[4] points;\n\
             return 0;\n\
         }\n",
    );
    let table = find(&program, |kind| match kind {
        ast::ItemKind::GlobalVariable(global) if global.name.name == "table" => Some(global),
        _ => None,
    });
    assert_eq!(render_type(&table.var_type), "Array<i32, {(SIZE * 2)}>");
    assert_eq!(
        body(&program, "main"),
        [
            "Block<i32, {3}>",
            "Block<f64, {(512 * 2)}>",
            "array(Array<i32, {SIZE}>, 2)",
            "Array<i32, {SIZE}>",
            "array(Point, 4)",
            "0",
        ]
    );
}

#[test]
fn explicit_calls_take_value_arguments() {
    let program = program(
        "i64 calls() {\n\
             extent<1024>();\n\
             extent<512 * 2>();\n\
             extent<(N >> 1)>();\n\
             extent<N * 2 + 1>();\n\
             tile_area<[16, 8]>();\n\
             pick<i32, 3>(x);\n\
             pick<i32, N>(x);\n\
             pick<i32, shape.width>(x);\n\
             pick<f64, wide ? 4 : 2>(x);\n\
             Block<f64, 4>.zeroed();\n\
             total = f(extent<4>(), 2);\n\
             return extent<dims[0]>();\n\
         }\n",
    );
    assert_eq!(
        body(&program, "calls"),
        [
            "extent<{1024}>()",
            "extent<{(512 * 2)}>()",
            "extent<{(N >> 1)}>()",
            "extent<{((N * 2) + 1)}>()",
            "tile_area<{[16, 8]}>()",
            "pick<i32, {3}>(x)",
            "pick<i32, N>(x)",
            "pick<i32, {shape.width}>(x)",
            "pick<f64, {(wide ? 4 : 2)}>(x)",
            "Block<f64, {4}>.zeroed()",
            "(total = f(extent<{4}>(), 2))",
            "extent<array(dims, 0)>()",
        ]
    );
}

#[test]
fn nested_value_calls_parse_once_per_level() {
    // A slot is read as a type, then as a value, and both readings parse the
    // lists nested in it. Without reuse, 24 levels take about 2^24 parses.
    for shape in ["f<{} + 1>()", "f<{} * n>()"] {
        let mut call = "f<1>()".to_string();
        for _ in 0..24 {
            call = shape.replace("{}", &call);
        }
        // Each level recurses through the whole expression grammar, so a
        // debug build needs more than the default test-thread stack.
        let (rendered, elapsed) = std::thread::Builder::new()
            .stack_size(64 << 20)
            .spawn(move || {
                let started = std::time::Instant::now();
                let deep = program(&format!("i64 deep() {{ return {call}; }}\n"));
                (body(&deep, "deep").join(""), started.elapsed())
            })
            .expect("spawn parser thread")
            .join()
            .expect("parse deep calls");
        assert_eq!(rendered.matches("f<").count(), 25, "{rendered}");
        assert!(elapsed.as_secs() < 10, "{shape}: {elapsed:?}");
    }
    assert_eq!(
        body(&program("i64 two() { return f<f<1>() * n>(); }\n"), "two"),
        ["f<{(f<{1}>() * n)}>()"]
    );
}

#[test]
fn comparisons_stay_comparisons() {
    let program = program(
        "i64 compare() {\n\
             ok = a < b;\n\
             ok = a < b && c > (d);\n\
             ok = x < 0 || strlen(m) > 0;\n\
             ok = f(a < 1, 2 > b);\n\
             ok = i < n && j > k;\n\
             ok = a < b ? c > d : e;\n\
             return a < b;\n\
         }\n",
    );
    assert_eq!(
        body(&program, "compare"),
        [
            "(ok = (a < b))",
            "(ok = ((a < b) && (c > d)))",
            "(ok = ((x < 0) || (strlen(m) > 0)))",
            "(ok = f((a < 1), (2 > b)))",
            "(ok = ((i < n) && (j > k)))",
            "(ok = ((a < b) ? (c > d) : e))",
            "(a < b)",
        ]
    );
}

#[test]
fn std_type_names_are_ordinary_names() {
    for name in ["Vec", "Optional"] {
        let source = "i64 use() {\n\
                 ok = (NAME) - 1;\n\
                 ok = (NAME) * (b);\n\
                 ok = NAME < b && c > (NAME);\n\
                 ok = NAME<i64>.new();\n\
                 return NAME;\n\
             }\n";
        let ordinary = body(&program(&source.replace("NAME", "Name")), "use");
        assert_eq!(ordinary[0], "(ok = (Name - 1))");
        let expected: Vec<_> = ordinary.iter().map(|line| line.replace("Name", name)).collect();
        assert_eq!(body(&program(&source.replace("NAME", name)), "use"), expected);
    }
}

#[test]
fn bad_generic_syntax_is_reported() {
    for (source, message, at) in [
        (
            "i64 f(&Matrix<f64, , 1024> m) { return 0; }",
            "expected a generic argument; empty slots are not allowed",
            ",",
        ),
        (
            "struct S { Matrix<f64,> m; }",
            "expected a generic argument; empty slots are not allowed",
            ">",
        ),
        (
            "struct S<const i64 N = 3> { i64 n; }",
            "const generic parameters cannot have defaults",
            "=",
        ),
        ("struct S<const N> { i64 n; }", "expected const generic parameter name", ">"),
        ("struct S<const> { i64 n; }", "expected type after 'const' in generic parameter", ">"),
        (
            "struct S<T = i32, const i64 N> { i64 n; }",
            "generic parameters with defaults must be trailing",
            "const",
        ),
        (
            "struct S<const i64 N M> { i64 n; }",
            "expected ',' or '>' after const generic parameter",
            "M",
        ),
        ("struct S { i32 data[]; }", "expected array size expression", "]"),
        ("struct S { i32 data[N =]; }", "expected array size expression", "N"),
        // Empty generic parameter lists.
        ("struct S<> { i32 x; }", "generic parameter list cannot be empty", "<>"),
        ("enum E<> { A; }", "generic parameter list cannot be empty", "<>"),
        ("trait Tr<> { i32 f(&self); }", "generic parameter list cannot be empty", "<>"),
        ("i32 f<>() { return 0; }", "generic parameter list cannot be empty", "<>"),
        ("impl<> S { void f(&self) {} }", "generic parameter list cannot be empty", "<>"),
        ("impl<> Box<T> { void f(&self) {} }", "generic parameter list cannot be empty", "<>"),
        ("trait Tr { void f<>(); }", "generic parameter list cannot be empty", "<>"),
        ("impl S { void f<>(&self) {} }", "generic parameter list cannot be empty", "<>"),
        ("macro <> m(x) { return x; }", "generic parameter list cannot be empty", "<>"),
        ("macro m<>(x) { return x; }", "generic parameter list cannot be empty", "<>"),
        ("macro [] m(x) { return x; }", "generic parameter list cannot be empty", "[]"),
        // Empty generic argument lists.
        ("struct W { S<> s; }", "expected a generic argument; empty slots are not allowed", ">"),
        ("i32 g<T{Tr<>}>(&T x) { return 0; }", "trait generic argument list cannot be empty", "<>"),
        ("impl Tr<> for S { }", "trait generic argument list cannot be empty", "<>"),
        ("trait B = A<>;", "trait generic argument list cannot be empty", "<>"),
        // The error in a type that is no name either.
        (
            "macro i32(Foo<, i32>) m() {}",
            "expected a generic argument; empty slots are not allowed",
            ",",
        ),
        (
            "trait Tr<T{i32(Foo<, i32>)}> {}",
            "expected a generic argument; empty slots are not allowed",
            ",",
        ),
        // Duplicate generic parameters, including type/const collisions.
        ("struct S<T, T> { T x; }", "duplicate generic parameter 'T'", "T"),
        ("struct S<const i64 N, const i64 N> { i64 x; }", "duplicate generic parameter 'N'", "N"),
        ("struct S<T, const i64 T> { T x; }", "duplicate generic parameter 'T'", "T"),
        ("struct S<const i64 N, N> { N x; }", "duplicate generic parameter 'N'", "N"),
        ("i32 f<T, const i64 T>(T x) { return 0; }", "duplicate generic parameter 'T'", "T"),
        ("enum E<T, T> { A(T); }", "duplicate generic parameter 'T'", "T"),
        ("trait Tr<T, T> { }", "duplicate generic parameter 'T'", "T"),
        ("impl<T, const i64 T> Box<T> { }", "duplicate generic parameter 'T'", "T"),
        ("macro [T, T] m(T x) { return x; }", "duplicate generic parameter 'T'", "T"),
        // Missing delimiters and trailing tokens in generic parameter lists.
        ("struct S<T U> { T x; U y; }", "expected ',' or '>' after generic parameter", "U"),
        ("struct S<T{A} U{A}> { T x; U y; }", "expected ',' or '>' after generic parameter", "U"),
        (
            "struct S<T = i32 U = i64> { T x; U y; }",
            "expected ',' or '>' after generic parameter",
            "U",
        ),
        (
            "struct S<T const i64 N> { T x; }",
            "expected ',' or '>' after generic parameter",
            "const",
        ),
        // Reserved `Self` generic parameter name.
        (
            "struct S<Self> { Self x; }",
            "'Self' is reserved and cannot be used as a generic parameter name",
            "Self",
        ),
        (
            "i32 f<Self>(Self x) { return 0; }",
            "'Self' is reserved and cannot be used as a generic parameter name",
            "Self",
        ),
        (
            "impl<Self> S { }",
            "'Self' is reserved and cannot be used as a generic parameter name",
            "Self",
        ),
        (
            "trait Tr<Self> { }",
            "type parameter 'Self' is implicit in trait declarations; remove it from the parameter list",
            "Self",
        ),
        // Misplaced where clauses and unterminated lists.
        ("impl<T> where T{A} Box<T> where T{B} { }", msg::WHERE_BEFORE_IMPL_TYPE, "where"),
        ("impl<T> where Self{A} Named for Box<T> { }", msg::WHERE_BEFORE_IMPL_TYPE, "where"),
        (
            "struct S<T;\ni32 main() { return 1 > 0 ? 0 : 1; }",
            "unterminated generic parameter list",
            "<",
        ),
    ] {
        let error = parse(source).expect_err(source);
        assert_eq!(error.message, message, "{source}");
        assert_eq!(&source[error.span.start..error.span.end], at, "{source}");
    }
    // Empty generic argument lists in calls and macro calls are also rejected.
    assert!(parse("i32 main() { return f<>(); }").is_err());
    assert!(parse("i32 main() { return @size<>(); }").is_err());
}

/// `n * tick();` is a declaration if `n` is a type. A type parameter is one in
/// its own declaration only, wherever that stands in the file.
#[test]
fn a_type_parameter_is_a_type_in_its_own_declaration_only() {
    let product = "i64 work(i64 n) { n * tick(); return n; }";
    let generic = "struct Box<n> { n value; }\ni64 other<n>(n x) { n*[2] p; return 0; }\n\
                   impl<n> Box<n> { i64 get(&self) { n*[2] p; return 0; } }";
    program(&format!("{product}\n{generic}"));
    program(&format!("{generic}\n{product}"));
    program(
        "struct Box<T> { T value; }\nimpl<T> Box<T> { i64 f<n>(&self) { n*[2] p; return 0; } }",
    );
    program("trait Reads<n> { i64 f<m>(&self) { n*[2] p; m*[2] q; return 0; } }");
    program("macro i64 zero<n>(n x) { n*[2] p; return 0; }");
    parse("i64 f<n>(n x) { return 0; }\ni64 g() { n*[2] p; return 0; }")
        .expect_err("`n` is not in scope");
}

#[test]
fn valid_generic_headers_parse() {
    let parsed = program(
        "trait A { i32 a(&self); }\n\
         struct Box<T> { T v; }\n\
         impl<T> Box<T> { T get(&self) { return self.v; } }\n\
         impl<T> Box<T> where Box<T>{A} { i32 check(&self) { return 0; } }\n\
         struct SameLetter<a> { &a v; }\n\
         struct Trailing<T,> { T v; }\n\
         struct TrailingBound<T{A,}> { T v; }\n\
         struct NestedDefault<T = Box<i32>> { T v; }\n\
         struct where { i32 v; }\n\
         impl where { }\n\
         impl where for where { }\n\
         struct GroupedShift<const i32[(8 >> 1)] N> { i32 v; }\n",
    );
    let impls: Vec<&ast::ImplItem> = parsed
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ast::ItemKind::Impl(imp) => Some(imp),
            _ => None,
        })
        .collect();
    assert_eq!(impls.len(), 4);
    assert!(impls[1].generics.as_ref().and_then(|g| g.where_clause.as_ref()).is_some());
}

/// An item named `where` is not a where clause: the item after it must still
/// parse (#179).
#[test]
fn an_item_named_where_keeps_the_next_item() {
    for (source, items) in [
        ("struct where { i64 n; }\nstruct Next { i64 m; }\n", 2),
        (
            "struct Box<T> { T v; }\nBox<i64> where(Box<i64> b) { return b; }\nstruct Next { i64 m; }\n",
            3,
        ),
        (
            "trait A { i64 id(&self); }\ni64 f<T>(&T t) where &T{A} { return 0; }\nstruct Next { i64 m; }\n",
            3,
        ),
        ("trait A { i64 a(&self); }\ntrait B = A;\nstruct Next { i64 m; }\n", 3),
        ("macro [T] T where(T value) { return value; }\nstruct Next { i64 m; }\n", 2),
    ] {
        assert_eq!(program(source).items.len(), items, "{source}");
    }
}

/// A retired form is an error at its first token that names the replacement.
#[test]
fn retired_forms_name_their_replacement() {
    use msg::retired::{self, CastForm};
    for (source, message, at) in [
        ("&i32 same<'a>(&'a i32 x) { return x; }", retired::LIFETIME.to_string(), "'a"),
        ("struct View { &'a i32 value; }", retired::LIFETIME.to_string(), "'a"),
        ("i64 f<T>(&T a) where 'a: 'a, T{A} { return 0; }", retired::LIFETIME.to_string(), "'a"),
        (
            "i64 f<T>(T x) where T{A, B} { return 0; }",
            retired::own_parameter_where("T", "T{A, B}"),
            "T{A, B}",
        ),
        (
            "trait A { i64 a(&self); }\nimpl<T> A for Box<T> where Box<T>{A}, T{A} { }",
            retired::own_parameter_where("T", "T{A}"),
            "T{A}",
        ),
        (
            "struct S<K, V> where V{Hash<K>} { K k; }",
            retired::own_parameter_where("V", "V{Hash<K>}"),
            "V{Hash<K>}",
        ),
        (
            "trait It { type Item; i64 f<U>(&self, U u) where Item{A}, U{A} { return 0; } }",
            retired::own_parameter_where("U", "U{A}"),
            "U{A}",
        ),
        (
            "struct C { i64 n; }\nimpl C {\n    #[cfg(os.linux)]\n    i64 f(&self) { return 1; }\n}",
            retired::cfg_attribute(&["os.linux".to_string()]),
            "cfg",
        ),
        ("#[cfg]\nimport std.io;", retired::cfg_attribute(&[]), "cfg"),
        ("#[serialise]\nstruct S { i64 n; }", retired::SERIALISE.to_string(), "serialise"),
        (
            "#[serialize(json, yaml)]\nstruct S { i64 n; }",
            retired::serialize_format("yaml"),
            "serialize",
        ),
        ("#[export]\ni32 shim() { return 0; }", retired::keep_attribute("export"), "export"),
        ("#[volatile]\ni32 shim() { return 0; }", retired::keep_attribute("volatile"), "volatile"),
        ("void f() { i32 a = 1, b; }", retired::declarator_list("i32"), ","),
        ("struct P { Vec<i64> x, y; }", retired::declarator_list("Vec<i64>"), ","),
        (
            "void f() { for (i64 i = 0, j = 0; i < 1; i += 1) {} }",
            retired::declarator_list("i64"),
            ",",
        ),
        ("void f() { let a, b = g(); }", retired::let_list("a, b"), "a"),
        (
            "void f() { static const u8(i64, const u8*) op = g; }",
            retired::function_pointer("u8", "(i64, const u8*)", "op"),
            "op",
        ),
        (
            "Result<i64, E>() op = null;",
            retired::function_pointer("Result<i64, E>", "()", "op"),
            "op",
        ),
        ("void f() { while (true) { break 1 + 2; } }", retired::BREAK_VALUE.to_string(), "1"),
        ("void f(i32[2] v) { for *x in v {} }", retired::POINTER_BINDING.to_string(), "*"),
        ("void f(i32[2] v) { for const *x in v {} }", retired::POINTER_BINDING.to_string(), "*"),
        ("void f(i32[4] v) { let s = v[0:4:2]; }", retired::SLICE_STEP.to_string(), ":"),
        (
            "void f() { let g = (move i64 a, b) => a + b; }",
            retired::MOVE_PARAMETER.to_string(),
            "move",
        ),
        ("u8 f(&str s) { return s[0]; }", retired::STR_VIEW.to_string(), "&str"),
        ("void f(str s) { &str held = &s; }", retired::STR_VIEW.to_string(), "&str"),
        ("static i64 count = 0;", retired::STATIC_ITEM.to_string(), "static"),
        ("const static i64 count = 0;", retired::STATIC_ITEM.to_string(), "static"),
        ("static i64 f() { return 0; }", retired::STATIC_ITEM.to_string(), "static"),
        ("void f(i32 n) { n++; }", retired::INCREMENT.to_string(), "++"),
        ("void f(i32 n) { ++n; }", retired::INCREMENT.to_string(), "++"),
        ("i32 f(i32 n) { return --n; }", retired::DECREMENT.to_string(), "--"),
        ("void f(i32 n) { for (i32 i = 0; i < n; i--) {} }", retired::DECREMENT.to_string(), "--"),
        ("u8 f(i32 n) { return (u8)n; }", retired::cast("u8", CastForm::Integer), "(u8)"),
        ("bool f(i32 n) { return (bool)n; }", retired::cast("bool", CastForm::Bool), "(bool)"),
        ("f32 f(f64 x) { return (f32)-x; }", retired::cast("f32", CastForm::Other), "(f32)"),
        (
            "void f(i64 at) { let p = (const Node*)at; }",
            retired::cast("const Node*", CastForm::Pointer("const Node".into())),
            "(const Node*)",
        ),
        (
            "void f(i64* p) { let r = (&i64)p; }",
            retired::cast("&i64", CastForm::Reference),
            "(&i64)",
        ),
        (
            "void f(i64 at) { let g = (i32(u8*, i32))at; }",
            retired::cast("i32(u8*, i32)", CastForm::Function),
            "(i32(u8*, i32))",
        ),
    ] {
        let error = parse(source).expect_err(source);
        assert_eq!(error.message, message, "{source}");
        assert_eq!(&source[error.span.start..error.span.end], at, "{source}");
    }
}

/// `R name(A) = value;` declares a variable of type `R(A)` (`decl.callable`).
#[test]
fn a_callable_declaration_has_the_parameter_types_after_its_name() {
    let local = |source: &str| {
        let parsed = parse(&format!("void f() {{ {source} }}"))?;
        let ast::StatementKind::Let(local) = &function(&parsed, "f").body.statements[0].kind else {
            panic!("{source}: not a declaration");
        };
        Ok::<_, ParseError>((
            render_type(local.type_annotation.as_ref().expect("a type")),
            local.is_mutable,
        ))
    };
    for (source, ty, is_mutable) in [
        ("i64 add(i64) = (x) => x;", "i64(i64)", true),
        ("void run() = null;", "void()", true),
        ("&i64 pick(&i64, Name) = first;", "&i64(&i64, Name)", true),
        ("Name make(Vec<Name*>, i64(i64)) = g;", "Name(Vec<Name*>, i64(i64))", true),
        ("Name* make(i64) = g;", "Name*(i64)", true),
        ("Name[2] make(i64) = g;", "array(Name, 2)(i64)", true),
        ("const i64 fixed(i64) = g;", "i64(i64)", false),
    ] {
        assert_eq!(local(source), Ok((ty.to_string(), is_mutable)), "{source}");
    }
    for (source, message) in [
        ("i64 add(i64 x) = (x) => x;", msg::CALLABLE_PARAMETER_NAMED),
        ("i64 add(i64 x) { return x; } add(1);", msg::LOCAL_FUNCTION),
        ("void run() { } run();", msg::LOCAL_FUNCTION),
        ("i64 add(i64);", msg::CALLABLE_NEEDS_VALUE),
        ("i64 add(i64)[2] = null;", msg::CALLABLE_NEEDS_VALUE),
        ("i64 add(1) = null;", msg::CALLABLE_PARAMETER_TYPE),
        ("i64 add(i64 * 2) = null;", msg::CALLABLE_PARAMETER_TYPE),
    ] {
        assert_eq!(local(source).expect_err(source).message, message, "{source}");
    }
    // A product or a call is still an expression.
    for source in ["a * b(c);", "a(b);", "a[b] * c(d);"] {
        let parsed = program(&format!("void f() {{ {source} }}"));
        let statement = &function(&parsed, "f").body.statements[0].kind;
        assert!(matches!(statement, ast::StatementKind::Expression(_)), "{source}");
    }
}

#[test]
fn a_lambda_lists_its_captures() {
    use ast::CaptureMode as Mode;
    let captures = |list: &str| {
        let parsed = parse(&format!("void f() {{ let g = (i64 x) {list}=> x; }}"))?;
        let ast::StatementKind::Let(local) = &function(&parsed, "f").body.statements[0].kind else {
            panic!("{list}: not a declaration");
        };
        let value = local.initializer.as_ref().expect("an initializer");
        let ast::ExpressionKind::Lambda { captures, .. } = value.kind.as_ref() else {
            panic!("{list}: {value:?}");
        };
        let named = |capture: &ast::LambdaCapture| (capture.mode, render_expr(&capture.value));
        Ok::<_, ParseError>(captures.iter().map(named).collect::<Vec<_>>())
    };
    let named = |mode, name: &str| (mode, name.to_string());
    assert_eq!(captures("").unwrap(), []);
    assert_eq!(
        captures("[copy a, move b, &c, &mut self] ").unwrap(),
        [
            named(Mode::Copy, "a"),
            named(Mode::Move, "b"),
            named(Mode::Shared, "c"),
            named(Mode::Mutable, "self")
        ]
    );
    // `copy` is a name everywhere else.
    assert_eq!(captures("[copy copy] ").unwrap(), [named(Mode::Copy, "copy")]);
    for (list, message) in [
        ("[] ", msg::CAPTURE_LIST_EMPTY.to_string()),
        ("[a] ", msg::capture_needs_mode("a")),
        ("[copy] ", msg::capture_needs_mode("copy")),
        ("[&a.b] ", msg::CAPTURE_IS_A_NAME.to_string()),
        ("[3] ", msg::CAPTURE_EXPECTED.to_string()),
    ] {
        assert_eq!(captures(list).expect_err(list).message, message, "{list}");
    }
    // Without `=>` it is an index.
    assert_eq!(body(&program("i64 f() { return (b)[c]; }"), "f"), ["b[c]"]);
}

/// Supertraits follow `=`; the old `:` spelling names the new one (#179).
#[test]
fn supertraits_use_equals() {
    let error = parse("trait A { i64 a(&self); }\ntrait B: A { }\n").expect_err("the old spelling");
    assert!(error.message.contains("supertraits are written `trait X = A + B`"), "{error}");
    let program = program("trait where { }\ntrait Alias = where;\n");
    let alias = find(&program, |kind| match kind {
        ast::ItemKind::Trait(item) if item.name.name == "Alias" => Some(item),
        _ => None,
    });
    assert!(alias.is_alias);
    assert_eq!(alias.super_traits.len(), 1);
}

#[test]
fn stray_semicolons_are_empty_statements() {
    let program =
        program("i32 f(bool c) { ; if (c) { return 1; }; match c { _: {} };; return 0; }");
    assert_eq!(function(&program, "f").body.statements.len(), 3);
}

#[test]
fn ptr_types_casts_and_null_parse() {
    let program = program(
        "struct Node { i32 v; }
         Ptr<Node> f(Ptr<const u8> a, Ptr<volatile u32> b, Ptr<Ptr<const Node>> c, Ptr<const Ptr<Node>> d) {
             Ptr<Node> p = null;
             let q = Ptr<Node>(a);
             let r = Ptr<const Node>(p);
             let prod = Node*(a);
             return p;
         }",
    );
    let func = function(&program, "f");
    let ret = func.return_type.as_ref().expect("return type");
    assert!(matches!(
        ret.kind.as_ref(),
        ast::TypeKind::Pointer(ptr) if ptr.is_mutable && !ptr.is_volatile
    ));
    assert!(matches!(
        func.parameters[0].param_type.kind.as_ref(),
        ast::TypeKind::Pointer(ptr) if !ptr.is_mutable && !ptr.is_volatile
    ));
    assert!(matches!(
        func.parameters[1].param_type.kind.as_ref(),
        ast::TypeKind::Pointer(ptr) if ptr.is_mutable && ptr.is_volatile
    ));
    // Ptr<Ptr<const Node>>: outer mutable, inner const
    assert!(matches!(
        func.parameters[2].param_type.kind.as_ref(),
        ast::TypeKind::Pointer(outer) if outer.is_mutable
            && matches!(outer.inner.kind.as_ref(), ast::TypeKind::Pointer(inner) if !inner.is_mutable)
    ));
    // Ptr<const Ptr<Node>>: outer const, inner mutable
    assert!(matches!(
        func.parameters[3].param_type.kind.as_ref(),
        ast::TypeKind::Pointer(outer) if !outer.is_mutable
            && matches!(outer.inner.kind.as_ref(), ast::TypeKind::Pointer(inner) if inner.is_mutable)
    ));
    // `let p = null`
    let ast::StatementKind::Let(p_stmt) = &func.body.statements[0].kind else { panic!("let p") };
    assert!(matches!(
        p_stmt.initializer.as_ref().map(|e| e.kind.as_ref()),
        Some(ast::ExpressionKind::Literal(ast::Literal::Null))
    ));
    // `let q = Ptr<Node>(a)` parses as Cast
    let ast::StatementKind::Let(q_stmt) = &func.body.statements[1].kind else { panic!("let q") };
    assert!(matches!(
        q_stmt.initializer.as_ref().map(|e| e.kind.as_ref()),
        Some(ast::ExpressionKind::Cast { target_type, .. })
            if matches!(target_type.kind.as_ref(), ast::TypeKind::Pointer(ptr) if ptr.is_mutable)
    ));
    // `let r = Ptr<const Node>(p)` parses as const pointer Cast
    let ast::StatementKind::Let(r_stmt) = &func.body.statements[2].kind else { panic!("let r") };
    assert!(matches!(
        r_stmt.initializer.as_ref().map(|e| e.kind.as_ref()),
        Some(ast::ExpressionKind::Cast { target_type, .. })
            if matches!(target_type.kind.as_ref(), ast::TypeKind::Pointer(ptr) if !ptr.is_mutable)
    ));
    // `Node*(a)` parses as multiplication, NOT a cast
    let ast::StatementKind::Let(prod_stmt) = &func.body.statements[3].kind else {
        panic!("let prod")
    };
    assert!(matches!(
        prod_stmt.initializer.as_ref().map(|e| e.kind.as_ref()),
        Some(ast::ExpressionKind::Binary { operator: ast::BinaryOperator::Multiply, .. })
    ));
}

#[test]
fn nesting_beyond_the_limit_is_an_error_not_a_stack_overflow() {
    let body = |code: String| format!("void f() {{ {code} }}");
    let shapes: [fn(usize) -> String; 10] = [
        |n| "{".repeat(n) + &"}".repeat(n),
        |n| "if (a) {} else ".repeat(n) + "{}",
        |n| format!("let a = {}1{};", "(".repeat(n), ")".repeat(n)),
        |n| format!("let a = {}1{};", "f(".repeat(n), ")".repeat(n)),
        |n| format!("let a = {}1;", "1 + ".repeat(n)),
        |n| format!("let a = {}1;", "- ".repeat(n)),
        |n| format!("let a = b{};", ".c".repeat(n)),
        |n| format!("i32{} a;", "*".repeat(n)),
        |n| format!("i32 a{};", "[1]".repeat(n)),
        |n| format!("let {}a{} = b;", "[".repeat(n), "]".repeat(n)),
    ];
    std::thread::Builder::new()
        .stack_size(crate::driver::STACK_BYTES)
        .spawn(move || {
            for shape in shapes {
                let shallow = body(shape(1000));
                assert!(parse(&shallow).is_ok(), "{:.60}: {:?}", shallow, parse(&shallow).err());
                let deep = body(shape(100_000));
                let error = parse(&deep).expect_err("too deep").message;
                assert_eq!(error, "nesting exceeds maximum depth (2000)", "{deep:.60}");
            }
            let blocks = |n: usize| "if (@cfg(a)) {".repeat(n) + &"}".repeat(n);
            assert!(parse(&blocks(1000)).is_ok());
            assert_eq!(
                parse(&blocks(100_000)).expect_err("too deep").message,
                "nesting exceeds maximum depth (2000)"
            );
            let generic =
                format!("void f({}i32{} a) {{}}", "B<".repeat(100_000), ">".repeat(100_000));
            assert_eq!(
                parse(&generic).expect_err("too deep").message,
                "nesting exceeds maximum depth (2000)"
            );
            // The levels of an operand or an element count in what wraps it.
            let twice = |n: usize| {
                [
                    body(format!("let a = {}1{};", "- ".repeat(n), " + 1".repeat(n))),
                    body(format!("let a = (b{0}){0};", ".c".repeat(n))),
                    body(format!("B<i32{0}>{0} a;", "*".repeat(n))),
                    body(format!("i32{} a{};", "*".repeat(n), "[1]".repeat(n))),
                    body(format!("let a = f<B<i32{0}>{0}>();", "*".repeat(n))),
                    format!("i32{} a{};", "*".repeat(n), "[1]".repeat(n)),
                    body(format!("i32 a{}[{}1];", "[1]".repeat(n), "- ".repeat(n))),
                    format!("i32 a{}[{}1];", "[1]".repeat(n), "- ".repeat(n)),
                ]
            };
            for (shallow, deep) in twice(900).iter().zip(twice(1500)) {
                assert!(parse(shallow).is_ok(), "{:.60}: {:?}", shallow, parse(shallow).err());
                assert_eq!(
                    parse(&deep).expect_err("too deep").message,
                    "nesting exceeds maximum depth (2000)",
                    "{deep:.60}"
                );
            }
            // Binary operands share the same enclosing depth; their heights merge by max.
            let chain = ".c".repeat(1100);
            let bare_sum = body(format!("let a = x{chain} + y{chain};"));
            let paren_sum = body(format!("let a = x{chain} + (y{chain});"));
            assert!(parse(&bare_sum).is_ok(), "{:?}", parse(&bare_sum).err());
            assert!(parse(&paren_sum).is_ok(), "{:?}", parse(&paren_sum).err());
        })
        .unwrap()
        .join()
        .unwrap();
}
