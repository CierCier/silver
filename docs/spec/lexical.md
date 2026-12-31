# Lexical structure

**`lex.file`** A source file is UTF-8 text with the extension `.ag`.

**`lex.comment`** `//` starts a comment that ends with the line. `/*` starts one
that ends at the matching `*/`, and these nest. Comments separate tokens and
have no other meaning.

**`lex.doc`** `///` and `/** */` are documentation comments. One documents the
item directly below it. A blank line in between detaches it. A line
`$1 : text` inside it describes the first parameter, `$2` the second, and so on.

**`lex.ident`** A name is an ASCII letter or `_`, then ASCII letters, digits or
`_`. Case matters. `_` alone is not a name: it ignores a value in a pattern.

```silver error="names use only ASCII letters"
i32 café = 1;
```

Tests: `lex_name_*`

**`lex.keyword`** These words are reserved and cannot be names:

```text
as asm break cast comptime const continue defer else enum extern false for if
impl import in launch let macro match move mut null private return Self static
struct trait true type volatile wait while
bool char str void  i8 i16 i32 i64 i128  u8 u16 u32 u64 u128
f32 f64 f80
```

The names of standard library types, such as `Vec` and `Optional`, are not
reserved.

```silver prints="3"
i32 Vec = 1;
i32 Optional = 2;
@println("{}", Vec + Optional);
```

Tests: `lex_std_type_names_ok`

**`lex.contextual`** `shared`, `lock`, `where` and `self` are words with a
meaning only where the grammar expects them. Elsewhere they are ordinary names.
New syntax uses contextual words, so that it does not take a name away from
existing programs (`C3` in [Changing Silver](changing-silver.md)).

**`lex.int`** An integer literal is decimal, or hexadecimal after `0x`, octal
after `0o`, binary after `0b`. The prefix is lowercase: `0X`, `0O` and `0B` are
errors that name it. `_` may separate digits. There are no type suffixes. The
largest literal is 2^128 - 1.

**`lex.float`** A floating-point literal has digits on both sides of a `.`.
There is no exponent form.

```silver prints="255 493 10 1000000 0.5"
i32 hex = 0xff;
i32 octal = 0o755;
i32 binary = 0b1010;
i32 grouped = 1_000_000;
f64 half = 0.5;
@println("{} {} {} {} {}", hex, octal, binary, grouped, half);
```

```silver error="a radix prefix is lowercase"
i32 hex = 0XFF;
```

Tests: `retired_uppercase_radix`

**`lex.string`** A string literal is in double quotes and has type `str`. Its
bytes must be valid UTF-8. Adjacent string literals join into one.

**`lex.char`** A character literal is one Unicode scalar value in single quotes
and has type `char`.

**`lex.escape`** Both kinds of literal accept `\n`, `\r`, `\t`, `\0`, `\\`, `\"`
and `\'`. Strings also accept `\xNN`, one byte in hexadecimal, and `\u{...}`, a
Unicode scalar value of one to six hexadecimal digits. Any other escape is an
error.

```silver prints="silver é 233"
str text = "sil" "v\x65r";
char letter = 'é';
@println("{} {} {}", text, letter, i32(letter));
```

```silver error="Invalid escape sequence"
str bad = "\q";
```
