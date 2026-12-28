use super::support::*;
use zelkova_syntax::parser;
use zelkova_syntax::parser::*;
use zelkova_syntax::tuple::Tuple;

// module

test_parse_ok!(
    module_foreign,
    r#"
    module foreign Maybe exposing ( map )
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: true,
        exposing: Exposing::Explicit(vec![Exposed::bare(ExposedKind::Lower(name("map")))]),
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

/// `foreign` is the only modifier a module header takes, so an unrecognised word in
/// that slot is a plain identifier the `Header` production has no place for.
///
/// Verified to fail by pointing the tokenizer's soft-keyword entry for `Token::Foreign`
/// back at `"javascript"`, which reds this test and `module_foreign` together.
#[test]
fn module_javascript_modifier_is_rejected() {
    use codespan_reporting::files::SimpleFile;

    let source = indoc::indoc! {r#"
    module javascript Maybe exposing ( map )
    "#}
    .to_string();
    let file = SimpleFile::new("module_javascript_modifier_is_rejected".to_owned(), source);

    let error = parser::parse(&file).expect_err("`javascript` is not a module modifier");

    match error {
        parser::Error::UnexpectedToken { .. } => {}
        other => panic!("expected UnexpectedToken, got {:?}", other),
    }
}

/// `foreign` is a keyword only in a module header, and an ordinary lowercase
/// identifier in every other position — the same terms `left`, `right` and `non`
/// stand on. `javascript` is not a keyword anywhere.
///
/// Verified to fail two ways, each red on its own: removing
/// `"foreign" => Name::new("foreign")` from `VarIdent` (the `foreign` half), and giving
/// the tokenizer's keyword table an entry for `"javascript"` mapped to a token
/// `VarIdent` does not admit (the `javascript` half).
#[test]
fn foreign_and_javascript_are_identifiers_outside_a_module_header() {
    use codespan_reporting::files::SimpleFile;

    let source = indoc::indoc! {r#"
    module Example exposing ( foreign, javascript )

    foreign = 1

    javascript = 2

    f foreign javascript = foreign
    "#}
    .to_string();
    let file = SimpleFile::new(
        "foreign_and_javascript_are_identifiers_outside_a_module_header".to_owned(),
        source,
    );

    parser::parse(&file).expect("both words are ordinary identifiers here");
}

// exposing

test_parse_ok!(
    exposing,
    r#"
    module Maybe exposing
        ( Maybe(..), Option
        , andThen
        , map, map2, map3
        , withDefault
        )
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Explicit(vec![
            Exposed::bare(ExposedKind::Upper(name("Maybe"), Privacy::Public)),
            Exposed::bare(ExposedKind::Upper(name("Option"), Privacy::Private)),
            Exposed::bare(ExposedKind::Lower(name("andThen"))),
            Exposed::bare(ExposedKind::Lower(name("map"))),
            Exposed::bare(ExposedKind::Lower(name("map2"))),
            Exposed::bare(ExposedKind::Lower(name("map3"))),
            Exposed::bare(ExposedKind::Lower(name("withDefault"))),
        ]),
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

// imports

test_parse_ok!(
    import_private,
    r#"
    module Maybe exposing (..)

    import List
    import List as L
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![
            Import {
                span: no_span(),
                name: name("List"),
                alias: None,
                exposing: Exposing::Explicit(vec![]),
            },
            Import {
                span: no_span(),
                name: name("List"),
                alias: Some(name("L")),
                exposing: Exposing::Explicit(vec![]),
            }
        ],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

test_parse_ok!(
    import_open,
    r#"
    module Maybe exposing (..)

    import List exposing (..)
    import List as L exposing (..)
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![
            Import {
                span: no_span(),
                name: name("List"),
                alias: None,
                exposing: Exposing::Open,
            },
            Import {
                span: no_span(),
                name: name("List"),
                alias: Some(name("L")),
                exposing: Exposing::Open,
            }
        ],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

test_parse_ok!(
    import_selective,
    r#"
    module Maybe exposing (..)

    import List exposing ( map, foldl )
    import Maybe exposing ( Maybe )
    import Maybe exposing ( Maybe(..) )
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![
            Import {
                span: no_span(),
                name: name("List"),
                alias: None,
                exposing: Exposing::Explicit(vec![
                    Exposed::bare(ExposedKind::Lower(name("map"))),
                    Exposed::bare(ExposedKind::Lower(name("foldl"))),
                ]),
            },
            Import {
                span: no_span(),
                name: name("Maybe"),
                alias: None,
                exposing: Exposing::Explicit(vec![Exposed::bare(ExposedKind::Upper(
                    name("Maybe"),
                    Privacy::Private
                ))]),
            },
            Import {
                span: no_span(),
                name: name("Maybe"),
                alias: None,
                exposing: Exposing::Explicit(vec![Exposed::bare(ExposedKind::Upper(
                    name("Maybe"),
                    Privacy::Public
                ))]),
            }
        ],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

// infixes

test_parse_ok!(
    infix_right,
    r#"
    module Maybe exposing (..)

    infix right 0 (<|) = apL    
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![Infix {
            span: no_span(),
            operator: name("<|"),
            associativity: Associativity::Right,
            precedence: 0,
            function_name: name("apL"),
        }],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

test_parse_ok!(
    infix_left,
    r#"
    module Maybe exposing (..)

    infix left  7 (//) = idiv
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![Infix {
            span: no_span(),
            operator: name("//"),
            associativity: Associativity::Left,
            precedence: 7,
            function_name: name("idiv"),
        }],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

test_parse_ok!(
    infix_non,
    r#"
    module Maybe exposing (..)

    infix non   4 (==) = eq
    "#,
    Module {
        name: name("Maybe"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![Infix {
            span: no_span(),
            operator: name("=="),
            associativity: Associativity::None,
            precedence: 4,
            function_name: name("eq"),
        }],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
);

/// An `infix` precedence is `0` through `9` (`docs/spec/declarations.md`, *Precedence is
/// 0 through 9*). The grammar reports `parser::Error::InfixPrecedenceOutOfRange` for
/// anything else, carrying the literal as written: `10` just past the ceiling, `255` the
/// edge of a `u8`, and `300` and `9223372036854775807` beyond it (`BUG-12`, `LANG-24`).
/// `0` and `9` are the accepted ends.
///
/// Verified to fail by dropping the `.filter(..)` from the `Infix` production in
/// `grammar.lalrpop`: `10` and `255` are then accepted.
#[test]
fn infix_precedence_outside_0_to_9_is_an_error() {
    use codespan_reporting::files::SimpleFile;

    fn parse(precedence: &str) -> Result<parser::Module, parser::Error> {
        let source = format!("module Maybe exposing (..)\n\ninfix left {precedence} (<|) = apL\n");
        let file = SimpleFile::new("infix_precedence".to_owned(), source);
        parser::parse(&file)
    }

    for accepted in ["0", "9"] {
        let module = parse(accepted)
            .unwrap_or_else(|e| panic!("a precedence of {} should parse, got {:?}", accepted, e));
        assert_eq!(module.infixes[0].precedence.to_string(), accepted);
    }

    for (rejected, value) in [
        ("10", 10),
        ("255", 255),
        ("256", 256),
        ("300", 300),
        ("9223372036854775807", i64::MAX),
    ] {
        match parse(rejected) {
            Err(parser::Error::InfixPrecedenceOutOfRange { precedence }) => {
                assert_eq!(precedence.value, value);
            }
            other => panic!(
                "a precedence of {} should be out of range, got {:?}",
                rejected, other
            ),
        }
    }
}

/// The diagnostic for an out-of-range precedence names the range in its label and its
/// note, and its caret is under the literal and nothing else (`LANG-24`: "report the
/// range in the message").
///
/// Verified to fail by changing `MAX_INFIX_PRECEDENCE` to `8` in `parser/mod.rs` (the
/// `9`s here are then `8`s) and, separately, by rewording the label in
/// `Error::InfixPrecedenceOutOfRange`'s `as_diagnostic` arm.
#[test]
fn infix_precedence_out_of_range_diagnostic_names_the_range() {
    use codespan_reporting::files::SimpleFile;

    let source = "module Maybe exposing (..)\n\ninfix left 10 (<|) = apL\n";
    let file = SimpleFile::new("infix_precedence".to_owned(), source.to_owned());
    let error = parser::parse(&file).expect_err("a precedence of 10 is out of range");
    let diagnostic = error.diagnostic(());

    let start = source.find("10").expect("the literal is in the source");
    assert_eq!(diagnostic.labels.len(), 1);
    assert_eq!(diagnostic.labels[0].range, start..start + 2);
    assert_eq!(diagnostic.labels[0].message, "10 is not between 0 and 9");
    assert_eq!(
        diagnostic.notes,
        vec!["a precedence is a number from 0 to 9: 0 binds loosest and 9 tightest".to_string()]
    );
}

/// `=>` separates a constraint context from a type, so it is a token of the
/// language and no longer an operator name: `infix left 5 (=>) = f` compiled
/// before `LANG-37` and is deliberately a parse error now
/// ([`docs/spec/type-classes.md`](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#the-words-this-reserves)).
/// The parser stops on the `=>` itself, where an operator name was expected.
///
/// Verified to fail by deleting the `"=>" => Token::FatArrow` arm of the
/// tokenizer's operator table: `=>` is then an ordinary `Operator` and the module
/// parses.
#[test]
fn fat_arrow_cannot_be_declared_as_an_infix_operator() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
    module Main exposing (..)

    infix left 5 (=>) = f

    f : Int -> Int -> Int
    f a b =
      a
    "#}
    .to_string();
    let file = SimpleFile::new(
        "fat_arrow_cannot_be_declared_as_an_infix_operator".to_owned(),
        source.clone(),
    );

    let error = parser::parse(&file).expect_err("`=>` is not an operator name");

    match error {
        parser::Error::UnexpectedToken { token, .. } => {
            assert_eq!(token.value, Token::FatArrow);
            let start = source.find("=>").expect("source has the `=>`");
            assert_eq!(token.span.to_range(), start..start + 2);
        }
        other => panic!("expected UnexpectedToken at `=>`, got {:?}", other),
    }
}

/// A constraint context belongs to a signature and is written once, at its
/// front. `ConstrainedType` is reachable only from an annotation, so a context
/// nested inside a type is a parse error at its `=>`.
///
/// Verified to fail by replacing `AtomicType`'s `"(" <Type> ")"` alternative with
/// `"(" <c:ConstrainedType> ")" => c.1`, which lets the nested context parse.
#[test]
fn constraint_context_nested_in_a_type_is_a_parse_error() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
    module Main exposing (..)

    f : Int -> (Comparable a => a)
    "#}
    .to_string();
    let file = SimpleFile::new(
        "constraint_context_nested_in_a_type_is_a_parse_error".to_owned(),
        source,
    );

    match parser::parse(&file).expect_err("a nested context must not parse") {
        parser::Error::UnexpectedToken { token, .. } => assert_eq!(token.value, Token::FatArrow),
        other => panic!("expected UnexpectedToken at `=>`, got {:?}", other),
    }
}

// spans

/// `ERR-3`: the one parser test that pins a position rather than a shape.
///
/// Every `test_parse_ok!` above compares a whole `Module` against a hand-built
/// literal, and `NodeSpan`'s `PartialEq` always returns `true` — so those assertions
/// verify nothing at all about where anything parsed: they pass whether the spans are
/// right, wrong or absent. That blindness is a deliberate trade (see `NodeSpan`'s
/// documentation), and this test is the other half of it. Without it the whole span
/// plumbing would be green and unverified.
///
/// It checks the merge in particular: a `Function` is assembled from a `FunType` and
/// a `FunBinding` the grammar saw as separate declarations, and its span has to cover
/// both. It also checks the span was captured *inside* the declaration productions
/// rather than around the `Decl` wrapper — the layout pass emits `OpenBlock` and
/// `CloseBlock` zero-width at the start of the block, so a span taken there would
/// begin before the annotation's first character.
///
/// Mutation-checked three ways, each red on its own: making `FunBinding` emit
/// `NodeSpan::none()` (the end collapses onto the annotation); making `FunType` emit
/// `NodeSpan::none()` (the start jumps to the body); and starting a run for every piece in
/// `DeclarationSpans::gather` (the end is the annotation's).
#[test]
fn function_span_covers_annotation_and_body() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        answer : Int
        answer = 42
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    assert_eq!(module.functions.len(), 1);

    // Computed from the text rather than written as literals, so editing the source
    // above cannot silently turn this into an assertion about the wrong bytes.
    let start = source.find("answer : Int").unwrap() as u32;
    let body = "answer = 42";
    let end = (source.find(body).unwrap() + body.len()) as u32;

    assert_eq!(
        module.functions[0].spans.first().span(),
        Some(Span {
            start: BytePos(start),
            end: BytePos(end),
        })
    );
}

/// `ERR-3`, commit 2: the parser test that pins where a *sub-expression* parsed.
///
/// `function_span_covers_annotation_and_body` above pins a declaration's span; this
/// is the same job one level down, and it exists for the same reason: every
/// `test_parse_ok!` in this directory compares a whole `Module`, `NodeSpan`'s
/// `PartialEq` always returns `true`, and so none of them can tell a correct span
/// from a missing one. Only a direct `.span` assertion can.
///
/// Three nested nodes are checked at once, because a single one would not catch a
/// span that is merely *present*: the application covers `negate 42`, its function
/// covers `negate`, and its argument covers `42`. The three ranges are distinct and
/// computed from the source text.
///
/// Mutation-checked three ways, each red on its own: making the `AtomicExpr`
/// `QualVarIdent` production emit `NodeSpan::none()`; making its `Lit` production do
/// the same; and replacing the `AppExpr` application's `NodeSpan::new(l, r)` with
/// `NodeSpan::none()`.
#[test]
fn expression_spans_cover_each_sub_expression() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main = negate 42
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    // Computed from the text, so editing the source above cannot silently turn
    // these into assertions about the wrong bytes.
    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let body = &module.functions[0].bindings[0].body;
    assert_eq!(body.span.span(), at("negate 42"));

    let ExpressionKind::Application(function, argument) = &body.kind else {
        panic!("expected an application, got {:?}", body.kind);
    };

    assert_eq!(function.span.span(), at("negate"));
    assert_eq!(argument.span.span(), at("42"));
}

/// A prefix negation's spans: the node covers `-value`, the `-` it keeps covers the `-`
/// alone, and its operand covers `value`. The `-` is what canonicalization gives the
/// reference to `Basics.negate`, so it is where a type error blamed on the negation is
/// underlined.
///
/// Mutation-checked by giving the `Negate` node `NodeSpan::new(l, l)` for the `-` in
/// `grammar.lalrpop` (red on the second assertion), and `NodeSpan::new(l, m)` for the
/// whole (red on the first).
#[test]
fn negation_spans_cover_the_minus_and_the_operand() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main = -value
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let body = &module.functions[0].bindings[0].body;
    let ExpressionKind::Negate(minus, operand) = &body.kind else {
        panic!("expected a negation, got {:?}", body.kind);
    };

    assert_eq!(body.span.span(), at("-value"));
    assert_eq!(minus.span(), at("-"));
    assert_eq!(operand.span.span(), at("value"));
}

/// `ERR-3`: the `case … of` expression's own span, asserted directly.
///
/// A `case` is the one expression whose production ends by consuming a layout token,
/// and the layout pass positions an implicitly-closed block at the token that closed
/// it — the first token of the *next* declaration, or `EndOfFile` (`BytePos(0)`) at
/// the end of the file. Taking `@R` after `CaseBranch+` therefore produced spans that
/// ran into the following declaration, or inverted outright. Nothing in the suite
/// could see it: every `test_parse_ok!` compares whole `Module`s and `NodeSpan`'s
/// `PartialEq` is blind, and the two `.span` tests above use one-line bodies.
///
/// The source deliberately puts a declaration *after* the case, so an end taken one
/// token too far shows up as a range overrunning into `other`.
///
/// Mutation-checked two ways, each red on its own: restoring `<r:@R>` after
/// `<branches: CaseBranch+>` in the `case` production with `NodeSpan::new(l, r)` (the
/// case's end jumps to the end of `other`), and making `CaseBranch` take its span
/// from an `@R` after `<expression: Expr>` instead of from `expression.span`.
#[test]
fn case_expression_span_stops_at_its_last_branch() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        classify c =
          case c of
            Red -> 1
            Blue -> 2

        other = 3
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    // Computed from the text, so editing the source above cannot silently turn
    // these into assertions about the wrong bytes.
    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let classify = module
        .functions
        .iter()
        .find(|f| f.name == name("classify"))
        .expect("the module declares `classify`");

    let body = &classify.bindings[0].body;
    let ExpressionKind::Case(scrutinee, branches) = &body.kind else {
        panic!("expected a case expression, got {:?}", body.kind);
    };

    assert_eq!(
        scrutinee.span.span(),
        at("c of").map(|s| Span {
            start: s.start,
            end: BytePos(s.start.0 + 1),
        })
    );
    assert_eq!(branches.len(), 2);
    assert_eq!(branches[0].span.span(), at("Red -> 1"));
    assert_eq!(branches[1].span.span(), at("Blue -> 2"));

    // The case runs from its own `case` keyword to the last byte of the last
    // branch — not to the layout token that closed the block, and not into `other`.
    let start = source.find("case c of").expect("source has the case");
    let last = "Blue -> 2";
    let end = source.find(last).expect("source has a second branch") + last.len();
    assert_eq!(
        body.span.span(),
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos(end as u32),
        })
    );

    // The declaration around it inherits that end rather than the layout token's.
    assert_eq!(
        classify.spans.first().span(),
        Some(Span {
            start: BytePos(source.find("classify c =").expect("source has the binding") as u32),
            end: BytePos(end as u32),
        })
    );
}

/// `ERR-3`: a `parser::Type`'s span, asserted directly.
///
/// No other test observes one, and none can do so indirectly:
/// `canonical::Type::from_parser_type` drops the span by design (`ERR-5`), so no
/// pipeline diagnostic ever carries a type position. Combined with the blind
/// `PartialEq`, the `test_parse_ok!`s in `types.rs` say nothing about where a type
/// was written.
///
/// A tuple followed by an arrow is two nodes built by two productions: the tuple
/// by `AtomicType`, closing at its `)`, and the `Arrow` by `Type`, running on past
/// the result. So the `Tuple` and the `Arrow` around it start at the same byte and
/// end at different ones. That split is what this pins.
///
/// Mutation-checked three ways, each red on its own: making `AtomicType`'s
/// two-element tuple production emit `NodeSpan::none()`; making `Type`'s arrow
/// production do the same; and making `AtomicType`'s `QualTypeIdent` production do
/// the same.
#[test]
fn type_annotation_spans_cover_each_component() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};
    use zelkova_syntax::tuple::Tuple;

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        f : (Int, Char) -> Int
        f x = 1
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let annotation = module.functions[0]
        .tpe
        .as_ref()
        .expect("`f` carries an annotation");

    // The arrow covers the whole annotation, including its result.
    assert_eq!(annotation.span.span(), at("(Int, Char) -> Int"));

    let TypeKind::Arrow(left, right) = &annotation.kind else {
        panic!("expected an arrow, got {:?}", annotation.kind);
    };

    // The tuple stops at its `)`: `AtomicType` built it, and the arrow around it
    // is a separate node.
    assert_eq!(left.span.span(), at("(Int, Char)"));
    let result = source.rfind("Int").expect("source has a result type");
    assert_eq!(
        right.span.span(),
        Some(Span {
            start: BytePos(result as u32),
            end: BytePos((result + "Int".len()) as u32),
        }),
        "the result type"
    );

    let TypeKind::Tuple(Tuple::Two(a, b)) = &left.kind else {
        panic!("expected a two-element tuple, got {:?}", left.kind);
    };
    assert_eq!(
        a.span.span(),
        at("Int,").map(|s| Span {
            start: s.start,
            end: BytePos(s.end.0 - 1),
        })
    );
    assert_eq!(b.span.span(), at("Char"));
}

/// `ERR-3`: a tuple `parser::Pattern`'s span, asserted directly.
///
/// `unknown_constructor_labels_the_pattern` in `crates/zelkova/tests/pipeline.rs` covers the bare
/// constructor production; the tuple production takes its own `@L`/`@R` around the
/// parentheses and is otherwise unobserved, for the same `PartialEq` reason as the
/// types above.
///
/// Mutation-checked two ways, each red on its own: making the two-element tuple
/// production of `NonVariablePatternAtom` emit `NodeSpan::none()`, and making the
/// `PatternAtom` `VarIdent` production do the same.
#[test]
fn tuple_pattern_span_covers_the_parentheses() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};
    use zelkova_syntax::tuple::Tuple;

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        fst (a, b) = a
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = parser::parse(&file).expect("should parse");

    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let pattern = &module.functions[0].bindings[0].patterns[0];
    assert_eq!(pattern.span.span(), at("(a, b)"));

    let PatternKind::Tuple(Tuple::Two(a, b)) = &pattern.kind else {
        panic!(
            "expected a two-element tuple pattern, got {:?}",
            pattern.kind
        );
    };
    assert_eq!(
        a.span.span(),
        at("a,").map(|s| Span {
            start: s.start,
            end: BytePos(s.end.0 - 1),
        })
    );
    assert_eq!(
        b.span.span(),
        at("b)").map(|s| Span {
            start: s.start,
            end: BytePos(s.end.0 - 1),
        })
    );
}

// `unsafe`, the soft keyword before a facade signature
//
// Three readings share the word, and the grammar tells them apart by the token
// *after* it. Each of the three is pinned below, because the LALR(1) factoring
// that makes them distinguishable (see `FunType`/`FunBinding` in
// `grammar.lalrpop`) is easy to write in a way that silently loses one.

// `unsafe f : T` — the modifier, marking the signature of `f`.
//
// Verified to fail by making the marked production set `marked_unsafe: false`.
test_parse_ok!(
    unsafe_marks_a_facade_signature,
    r#"
    module foreign Prim exposing ( idiv )

    unsafe idiv : Int -> Int
    "#,
    Module {
        name: name("Prim"),
        binding_foreign: true,
        exposing: Exposing::Explicit(vec![Exposed::bare(ExposedKind::Lower(name("idiv")))]),
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: name("idiv"),
            tpe: Some(type_arrow(
                type_unqualified(name("Int")),
                type_unqualified(name("Int")),
            )),
            context: None,
            marked_unsafe: true,
            bindings: vec![],
            positions: Positions {
                annotation: Some(0),
                bindings: vec![],
                placement: Placement::default(),
            },
            spans: no_span().into(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
        }],
        failed: vec![],
    }
);

// `unsafe : T` — a signature for a value *named* `unsafe`, not a modifier with
// nothing after it.
//
// Verified to fail by deleting the `"unsafe" ":" Type` alternative from
// `FunType`, which makes this a parse error.
test_parse_ok!(
    unsafe_alone_is_a_name,
    r#"
    module foreign Prim exposing ( unsafe )

    unsafe : Int
    "#,
    Module {
        name: name("Prim"),
        binding_foreign: true,
        exposing: Exposing::Explicit(vec![Exposed::bare(ExposedKind::Lower(name("unsafe")))]),
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: name("unsafe"),
            tpe: Some(type_unqualified(name("Int"))),
            context: None,
            marked_unsafe: false,
            bindings: vec![],
            positions: Positions {
                annotation: Some(0),
                bindings: vec![],
                placement: Placement::default(),
            },
            spans: no_span().into(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
        }],
        failed: vec![],
    }
);

// `unsafe = …` — an ordinary binding of that name, which is what
// [Reserved words](https://francois.monniot.eu/zelkova-lang/spec/lexical-structure.html#reserved-words)
// promises a soft keyword leaves available.
//
// Verified to fail by deleting the `"unsafe"`-led alternative from `FunBinding`.
test_parse_ok!(
    unsafe_is_an_ordinary_binding_name,
    r#"
    module Main exposing (..)

    unsafe = 6
    "#,
    Module {
        name: name("Main"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: name("unsafe"),
            tpe: None,
            context: None,
            marked_unsafe: false,
            bindings: vec![Match {
                patterns: vec![],
                body: expr_lit(Literal::Int(6)),
                span: no_span(),
            }],
            positions: Positions {
                annotation: None,
                bindings: vec![0],
                placement: Placement::default(),
            },
            spans: no_span().into(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
        }],
        failed: vec![],
    }
);

// And it still takes parameters: `unsafe x = x` is a one-argument function of
// that name, not a modifier over a nameless signature. This is the reading the
// modifier is closest to stealing — the two differ only at the `=` against the
// `:`, three tokens in.
//
// Verified to fail by passing `Vec::new()` in place of `patterns` in
// `FunBinding`'s `"unsafe"` alternative.
test_parse_ok!(
    unsafe_is_an_ordinary_function_name,
    r#"
    module Main exposing (..)

    unsafe x = x
    "#,
    Module {
        name: name("Main"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: name("unsafe"),
            tpe: None,
            context: None,
            marked_unsafe: false,
            bindings: vec![Match {
                patterns: vec![Pattern::new(no_span(), PatternKind::Variable(name("x")))],
                body: expr_var(name("x")),
                span: no_span(),
            }],
            positions: Positions {
                annotation: None,
                bindings: vec![0],
                placement: Placement::default(),
            },
            spans: no_span().into(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
        }],
        failed: vec![],
    }
);

/// Away from that one position the word is a name like any other: a parameter
/// pattern, an expression, a type variable. `VarIdent` is what re-admits it, and
/// the declaration productions above are careful not to be the only place it can
/// be spelled.
///
/// Verified to fail by removing `"unsafe" => Name::new("unsafe")` from `VarIdent`.
#[test]
fn unsafe_is_an_identifier_away_from_a_signature() {
    use codespan_reporting::files::SimpleFile;

    let source = indoc::indoc! {r#"
    module Example exposing ( f )

    f : unsafe -> unsafe

    f unsafe = unsafe
    "#}
    .to_string();
    let file = SimpleFile::new(
        "unsafe_is_an_identifier_away_from_a_signature".to_owned(),
        source,
    );

    parser::parse(&file).expect("`unsafe` is an ordinary identifier here");
}

// import placement (`LANG-5`)

/// What `parse` makes of `source`, as a `Result`.
fn parse_str(source: &str) -> Result<parser::Module, parser::Error> {
    use codespan_reporting::files::SimpleFile;

    parser::parse(&SimpleFile::new(
        "imports.zel".to_owned(),
        source.to_owned(),
    ))
}

/// Every `import` between the header and the first other declaration is read, in the
/// order written, however many there are.
///
/// Verified to fail by emptying the `Imports` entry point's result in `parse_chunks`.
#[test]
fn imports_before_the_first_declaration_are_read_in_order() {
    let module = parse_str(indoc::indoc! {r#"
        module Main exposing (x)

        import Widget
        import Other as O

        x = 1
    "#})
    .expect("the imports are above every declaration");

    let imported: Vec<_> = module.imports.iter().map(|i| i.name.to_string()).collect();
    assert_eq!(imported, vec!["Widget".to_owned(), "Other".to_owned()]);
    assert_eq!(module.functions.len(), 1);
}

/// An `import` written after a value declaration is a syntax error naming the `import`
/// token, and it points at that `import`.
///
/// Verified to fail by letting `parse_chunks` read every `import` chunk with the
/// `Imports` entry point whether or not a declaration came before it.
#[test]
fn an_import_after_a_value_is_an_unexpected_token() {
    let source = indoc::indoc! {r#"
        module Main exposing (x)

        x = 1

        import Widget
    "#};

    match parse_str(source) {
        Err(parser::Error::UnexpectedToken { token, .. }) => {
            assert_eq!(token.value, tokenizer::Token::Import);
            assert_eq!(token.span.start.0 as usize, source.find("import").unwrap());
        }
        other => panic!("expected an unexpected `import`, got {:?}", other),
    }
}

/// The same holds after a type, an `infix` declaration and an annotation alone: each
/// ends the run of imports.
///
/// Verified to fail by never setting `declared_something` in `parse_chunks`; the
/// last case, a declaration that does not parse, is the one a parsed-only flag would miss.
#[test]
fn an_import_after_any_other_declaration_is_rejected() {
    for declaration in [
        "type T = A",
        "infix left 6 (+++) = f",
        "f : Int",
        "f = 1",
        "x = ",
    ] {
        let source = format!("module Main exposing ()\n\n{declaration}\n\nimport Widget\n");

        let file =
            codespan_reporting::files::SimpleFile::new("imports.zel".to_owned(), source.clone());
        let error = parser::parse_recovering(&file)
            .failures
            .into_iter()
            .find(|failure| failure.span.start.0 as usize == source.find("import").unwrap())
            .unwrap_or_else(|| panic!("`import` after `{declaration}` was accepted"));

        assert!(
            matches!(
                error.error,
                parser::Error::UnexpectedToken { ref token, .. }
                    if token.value == tokenizer::Token::Import
            ),
            "after `{declaration}`: {:?}",
            error.error
        );
    }
}

/// The error for a misplaced `import` says what the rule is, not what a declaration may
/// start with.
///
/// Verified to fail by deleting the `Token::Import` arm of `Error::diagnostic`.
#[test]
fn a_misplaced_import_is_explained() {
    let error = parse_str("module Main exposing ()\n\nx = 1\n\nimport Widget\n")
        .expect_err("the `import` is misplaced");
    let diagnostic = error.diagnostic(());

    assert_eq!(diagnostic.message, "an `import` is not allowed here");
    assert!(
        diagnostic
            .notes
            .iter()
            .any(|note| note.contains("right after the module header")),
        "{:?}",
        diagnostic.notes
    );
}

/// The diagnostic for an `import` the grammar rejects holds for an `import` that is
/// between the header and the first declaration but does not begin a line, as well as for
/// one below a declaration: its label must not claim the `import` is outside that stretch.
///
/// Verified to fail by restoring the label to "this `import` is not between the module
/// header and the first declaration".
#[test]
fn the_import_diagnostic_does_not_misplace_a_well_placed_import() {
    for source in [
        "module Main exposing (x)\n\nimport Widget import Widget as W\n\nx = 1\n",
        "module Main exposing (x) import Widget\n\nx = 1\n",
        "module Main exposing (x)\n\nx = 1 import Widget\n",
    ] {
        let error = parse_str(source).expect_err("the second `import` cannot be read");
        let diagnostic = error.diagnostic(());

        assert_eq!(diagnostic.message, "an `import` is not allowed here");
        let label = &diagnostic.labels[0];
        assert_eq!(
            label.message,
            "an `import` can only begin a line, between the module header and the first declaration",
            "{source:?}"
        );
        assert_eq!(&source[label.range.clone()], "import", "{source:?}");
    }
}

/// A misplaced `import` is one failed chunk: the declarations around it survive.
///
/// Verified to fail by the same change as `an_import_after_a_value_is_an_unexpected_token`.
#[test]
fn a_misplaced_import_fails_only_its_own_chunk() {
    use codespan_reporting::files::SimpleFile;

    let source = "module Main exposing ()\n\nx = 1\n\nimport Widget\n\ny = 2\n";
    let parsed = parser::parse_recovering(&SimpleFile::new(
        "imports.zel".to_owned(),
        source.to_owned(),
    ));
    let module = parsed.module.expect("the header parsed");

    assert_eq!(parsed.failures.len(), 1);
    assert_eq!(module.imports.len(), 0);
    assert_eq!(module.functions.len(), 2);
}

// type aliases (`LANG-86`)

/// `type alias` is a declaration of its own, and `alias` stays an ordinary name
/// everywhere else, a type's name after it included.
///
/// Mutation-checked by dropping `"alias"` from `NameIdent` in the grammar, which refuses
/// `alias = 1`.
#[test]
fn a_type_alias_is_its_own_declaration() {
    let module = parse_str(
        "module Main exposing (..)\n\ntype alias Pair a = (a, Size)\n\n\
         type alias Alias = Size\n\nalias = 1\n",
    )
    .expect("should parse");

    assert!(module.types.is_empty());
    let [pair, named] = module.aliases.as_slice() else {
        panic!("expected two aliases, got {:?}", module.aliases);
    };
    assert_eq!(pair.name.as_str(), "Pair");
    assert_eq!(pair.type_arguments, vec![name("a")]);
    assert_eq!(
        pair.tpe,
        Type::bare(TypeKind::Tuple(Tuple::two(
            Type::bare(TypeKind::Variable(name("a"))),
            Type::unqualified(no_span(), name("Size")),
        )))
    );
    assert_eq!(named.name.as_str(), "Alias");
    assert!(named.type_arguments.is_empty());
    assert_eq!(module.functions[0].name.as_str(), "alias");
}
