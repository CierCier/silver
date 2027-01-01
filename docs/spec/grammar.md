# Grammar

`[ x ]` is optional, `{ x }` repeats zero or more times, and quoted text is
literal. A list accepts a trailing comma. This grammar shows structure. The
chapters add the rules, and the
[tree-sitter grammar](../../tools/tree-sitter-silver/README.md) is for editors
only.

## Items

```text
file        = { item } .
item        = { attribute } [ "private" ] ( import | function | global | struct
            | enum | trait | impl | alias | extern | macro ) | cfg_if .
attribute   = "#" "[" NAME [ "(" args ")" ] { "," NAME [ "(" args ")" ] } "]" .
import      = "import" NAME { "." NAME } [ "{" NAME [ "as" NAME ] { "," ... } "}" ] ";" .
cfg_if      = "if" "(" condition ")" "{" { item } "}" [ "else" ( cfg_if | "{" { item } "}" ) ] .

function    = type NAME [ generics ] "(" [ params ] ")" [ where ] block .
params      = param { "," param } [ "," "..." ] .
param       = type [ "..." ] NAME | receiver .
receiver    = "self" | "&" "self" | "&" "mut" "self" | "*" "self" .
global      = [ "volatile" ] [ "const" ] ( declarator | callable ) ";" .
alias       = "type" NAME "=" type ";" .
extern      = "extern" [ STRING ] ( prototype | "{" { prototype } "}" ) .
prototype   = type NAME [ "(" [ type [ NAME ] { "," ... } ] [ "..." ] ")" ] ";" .

struct      = "struct" NAME [ generics ] [ where ] "{" { [ "private" ] declarator ";" } "}" .
enum        = "enum" NAME [ generics ] [ where ] "{" { variant } "}" .
variant     = NAME [ "(" type { "," type } ")" | "{" { type NAME ";" } "}" ] [ "=" [ "-" ] INT ] [ STRING ] ";" .
trait       = "trait" NAME [ generics ] [ "=" bound { "+" bound } ] [ where ] ( ";" | "{" { member } "}" ) .
member      = "type" NAME [ "=" type ] ";" | type NAME [ generics ] "(" [ params ] ")" [ where ] ( ";" | block ) .
impl        = "impl" [ generics ] [ bound "for" ] type [ where ] "{" { impl_member } "}" .
impl_member = [ "private" ] function | "type" NAME "=" type ";" | "cast" type "(" type NAME ")" block .

generics    = "<" generic { "," generic } ">" .
generic     = "const" type NAME | NAME [ bounds ] [ "=" type ] .
bounds      = "{" bound { "," bound } "}" .
bound       = NAME [ "<" generic_args ">" ] | type "(" [ type { "," type } ] ")" .
where       = "where" type bounds { "," type bounds } .
```

## Types

```text
type        = "&" [ "mut" ] type
            | { "const" | "volatile" | "shared" } base [ "(" [ type { "," type } ] ")" ] { "*" | "[" expr "]" } .
base        = PRIMITIVE | "Self" | NAME [ "<" generic_args ">" ]
            | "Ptr" "<" [ "const" | "volatile" ] type ">"
            | "[" type "]"                       (* slice *)
            | "[" type "," [ type { "," type } [ "," ] ] "]" .   (* tuple *)
generic_args = ( type | expr | "_" ) { "," ( type | expr | "_" ) } .
```

`[A, B]` is a tuple with or without a last comma. `[A]` is a slice.

## Statements

```text
block       = "{" { statement } "}" .
statement   = declaration ";" | expr ";" | ";" | block
            | "let" ( NAME | tuple_pattern ) "=" expr ";"
            | "if" "(" expr ")" block [ "else" ( if | block ) ]
            | "if" "let" pattern "=" expr block [ "else" ( if | block ) ]
            | "while" "(" expr ")" block
            | "for" "(" declaration ";" [ expr ] ";" [ expr ] ")" block
            | "for" ( [ "const" ] NAME | tuple_pattern ) "in" expr block
            | "match" expr "{" arms "}"
            | "lock" place [ "as" NAME ] block
            | "defer" ( statement | block )
            | "return" [ expr ] ";" | "break" ";" | "continue" ";" .
declaration = [ "static" ] [ "volatile" ] [ "const" | "shared" ] ( declarator | callable ) .
declarator  = type NAME { "[" expr "]" } [ "=" expr ] .
callable    = type NAME "(" [ type { "," type } ] ")" "=" expr .
```

A statement that starts with `Type name` is a declaration. In `a * b;`, where
`a` could be either, `a` is a type if a type with that name is visible.

## Expressions

The operators are in `expr.precedence`.

```text
primary     = LITERAL | "null" | NAME [ "<" generic_args ">" ] | ptr_cast
            | "(" expr ")" | tuple | initializer | lambda | match | macro_call | asm .
tuple       = "[" expr { "," expr } "]" .
initializer = "{" [ init { "," init } ] "}" .
init        = expr | "." NAME "=" expr | "[" expr "]" "=" expr .
postfix     = primary { "(" [ expr { "," expr } ] ")" | "[" expr "]" | "[" [ expr ] ":" [ expr ] "]"
            | "." NAME [ "(" ... ")" ] } .
ptr_cast    = "Ptr" "<" [ "const" | "volatile" ] type ">" "(" expr ")" .
lambda      = "(" [ lambda_param { "," lambda_param } ] ")" [ captures ] "=>" ( expr | block ) .
captures    = "[" capture { "," capture } "]" .
capture     = ( "copy" | "move" | "&" [ "mut" ] ) NAME .
lambda_param = [ "&" [ "mut" ] ] [ type ] NAME .
macro_call  = "@" NAME [ "<" type { "," type } ">" ] [ "(" [ expr { "," expr } ] ")" ] .
asm         = "asm" "(" STRING { STRING } [ "," "[" [ expr { "," expr } ] "]" [ "," "[" STRING { "," STRING } "]" ] ] ")" .

match       = "match" expr "{" arms "}" .
arms        = { pattern [ "," expr ] ":" ( expr | block ) [ "," ] } .
pattern     = "_" | [ "-" ] LITERAL | [ "-" ] "inf" | "nan" | NAME | "move" NAME | [ "move" ] tuple_pattern
            | unary ( ".." | "..=" ) unary
            | [ NAME "." ] NAME [ "(" pattern { "," pattern } ")" ] .
tuple_pattern = "[" ( NAME | "_" | tuple_pattern ) { "," ... } "]" .
```

In a generic argument list, a `>` closes the list. Put a comparison or shift
in parentheses: `extent<(N >> 1)>()`.
