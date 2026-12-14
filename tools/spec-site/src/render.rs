//! Renders one `docs/spec/*.md` chapter to HTML.
//!
//! Reuses `spec-doc`'s scanner rather than `pulldown-cmark`'s own fence and header
//! detection for anything the `expect=` badge or an anchor link depends on: the point
//! of sharing that crate with `crates/zelkova-compiler/tests/spec.rs` is that a chapter's badges and its
//! checked examples come from the exact same read of the file, so the two can never
//! quietly disagree about what a block or a header is.

use std::fmt;

use pulldown_cmark::{CodeBlockKind, CowStr, Event, Options, Parser, Tag, TagEnd};
use spec_doc::{Block, Expect, extract_zel_blocks, header_anchors};

const GITHUB_BLOB_BASE: &str = "https://github.com/fmonniot/zelkova-lang/blob/main/";

/// A chapter that could not be rendered: an `expect=` tag this harness cannot read, or
/// the block scan and `pulldown-cmark`'s own fence scan disagreeing about where a fence
/// is. Either is a hard failure — a silently-unstyled block is the drift this crate
/// exists to prevent.
#[derive(Debug)]
pub(crate) struct RenderError(pub(crate) String);

impl fmt::Display for RenderError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// One rendered chapter: the HTML fragment, and the local images it references.
#[derive(Debug)]
pub(crate) struct RenderedChapter {
    /// The chapter's HTML (no `<html>`/`<body>` wrapper — the caller lays that around it).
    pub(crate) html: String,
    /// Every local image destination a `![alt](dest)` in the chapter names, exactly as
    /// written and in first-use order, each once. `dest` is relative to the chapter's own
    /// directory and free of `..` (see [`leaves_chapter_directory`]); the caller copies
    /// each one to the same relative path beside the rendered page, which is why the
    /// page's `src` can stay as written. A scheme or `/`-rooted destination is not listed.
    pub(crate) local_images: Vec<String>,
}

/// Render one chapter's markdown to a [`RenderedChapter`].
///
/// `label` is the chapter's display name, used only in a [`RenderError`] to say which
/// file a bad block came from.
///
/// A `![alt](dest)` is deliberately not sent through [`rewrite_link`]: that function
/// turns a sibling destination into `<stem>.html`, which for `diagram.png` produces
/// `diagram.png.html`. An image's `src` is left as written instead, and a local one is
/// reported in [`RenderedChapter::local_images`] so the build can copy it to where that
/// `src` resolves.
pub(crate) fn render_chapter(label: &str, content: &str) -> Result<RenderedChapter, RenderError> {
    let anchors = header_anchors(content);
    let zel_blocks = extract_zel_blocks(content, label);

    // A block this harness cannot read is a hard failure here exactly as it is in
    // `crates/zelkova-compiler/tests/spec.rs` — checked up front, before any HTML is produced, so the file and
    // line named in the error are the only output this run produces.
    for block in &zel_blocks {
        if let Err(reason) = &block.expect {
            return Err(RenderError(format!(
                "{}:{}: {}",
                block.file, block.line, reason
            )));
        }
    }

    let mut options = Options::empty();
    options.insert(Options::ENABLE_TABLES);

    let mut source: Vec<Event> = Parser::new_ext(content, options).collect();
    let heading_count = source
        .iter()
        .filter(|event| matches!(event, Event::Start(Tag::Heading { .. })))
        .count();
    if heading_count != anchors.len() {
        return Err(RenderError(format!(
            "{}: pulldown-cmark found {} heading(s) but the shared scanner found {} — the \
             two disagree about where a header is",
            label,
            heading_count,
            anchors.len()
        )));
    }

    let mut anchor_iter = anchors.into_iter();
    let mut block_iter = zel_blocks.into_iter();
    let mut events: Vec<Event> = Vec::new();
    let mut local_images: Vec<String> = Vec::new();
    let mut source = source.drain(..);

    while let Some(event) = source.next() {
        match event {
            Event::Start(Tag::Heading {
                level,
                id: _,
                classes,
                attrs,
            }) => {
                let anchor = anchor_iter.next().map(CowStr::from);
                events.push(Event::Start(Tag::Heading {
                    level,
                    id: anchor,
                    classes,
                    attrs,
                }));
            }
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(ref info))) if is_zel_fence(info) => {
                // The block's text was already extracted by `extract_zel_blocks`, the
                // same scan `crates/zelkova-compiler/tests/spec.rs` runs the compiler against, so the events
                // between here and the matching `End` are dropped rather than
                // re-rendered from `pulldown-cmark`'s own `Text` events.
                for ev in source.by_ref() {
                    if matches!(ev, Event::End(TagEnd::CodeBlock)) {
                        break;
                    }
                }
                let block = block_iter.next().ok_or_else(|| {
                    RenderError(format!(
                        "{}: a `zel` fence in the rendered output has no matching block \
                         from the shared scanner — the two disagree about where a fence is",
                        label
                    ))
                })?;
                events.push(Event::Html(render_zel_block(&block).into()));
            }
            Event::Start(Tag::Link {
                link_type,
                dest_url,
                title,
                id,
            }) => {
                let rewritten = rewrite_link(&dest_url);
                events.push(Event::Start(Tag::Link {
                    link_type,
                    dest_url: rewritten.into(),
                    title,
                    id,
                }));
            }
            Event::Start(Tag::Image { ref dest_url, .. }) => {
                if is_local_destination(dest_url) {
                    if leaves_chapter_directory(dest_url) {
                        return Err(RenderError(format!(
                            "{}: image `{}` leaves the chapter's directory; only an image \
                             beside the chapter can be published",
                            label, dest_url
                        )));
                    }
                    if !local_images.iter().any(|seen| seen == dest_url.as_ref()) {
                        local_images.push(dest_url.to_string());
                    }
                }
                events.push(event);
            }
            other => events.push(other),
        }
    }

    let mut html = String::new();
    pulldown_cmark::html::push_html(&mut html, events.into_iter());
    Ok(RenderedChapter { html, local_images })
}

/// Whether an image destination names a file shipped with the chapters: relative, with
/// no URL scheme (`https:`, `data:`, …) and not rooted (`/…`, which includes `//host/…`)
/// or a bare fragment (`#…`). Anything else is somebody else's address and is left alone.
fn is_local_destination(dest: &str) -> bool {
    if dest.starts_with('/') || dest.starts_with('#') {
        return false;
    }
    // RFC 3986: a scheme is a letter, then letters, digits, `+`, `-` or `.`, then `:`;
    // a `:` after a `/`, `?` or `#` belongs to the path or query instead.
    let head = dest.split(['/', '?', '#']).next().unwrap_or(dest);
    let Some((scheme, _)) = head.split_once(':') else {
        return true;
    };
    let mut chars = scheme.chars();
    let is_scheme = chars.next().is_some_and(|c| c.is_ascii_alphabetic())
        && chars.all(|c| c.is_ascii_alphanumeric() || matches!(c, '+' | '-' | '.'));
    !is_scheme
}

/// Whether a local image destination has a `..` component, so names a file outside the
/// chapter's own directory, which the site does not carry.
fn leaves_chapter_directory(dest: &str) -> bool {
    dest.split('/').any(|segment| segment == "..")
}

/// A fence opens a `zel` block when the first whitespace-delimited token of its info
/// string is exactly `zel` — the same rule [`spec_doc::extract_zel_blocks`] uses, so a
/// fence this function skips is a fence that scan skips too.
fn is_zel_fence(info: &str) -> bool {
    info.split_whitespace().next() == Some("zel")
}

/// The badge family a `zel` block's tag renders as: which visual language the reader
/// sees, of the four this feature exists to distinguish.
///
/// An exhaustive match over [`Expect`], deliberately: a new variant fails this file to
/// compile rather than rendering unstyled, the same guarantee `crates/zelkova-compiler/tests/spec.rs` gets from
/// its own explicit matches over `canonical::Error` and `typer::ErrorKind`.
fn expect_family(expect: &Expect) -> &'static str {
    match expect {
        Expect::Ok => "expect-accepted",
        Expect::ParseError(_)
        | Expect::CanonicalError(_)
        | Expect::TypeError(_)
        | Expect::ExhaustivenessError
        | Expect::DependencyError => "expect-rejected",
        Expect::Unimplemented => "expect-pending",
        Expect::Fragment => "expect-unchecked",
    }
}

/// The badge's literal text — always the tag exactly as a chapter author would write
/// it, so the distinction a reader sees never rests on colour alone.
///
/// Exhaustive for the same reason [`expect_family`] is.
fn expect_badge_text(expect: &Expect) -> String {
    match expect {
        Expect::Ok => "expect=ok".to_string(),
        Expect::ParseError(None) => "expect=parse-error".to_string(),
        Expect::ParseError(Some(reason)) => format!("expect=parse-error:{}", reason),
        Expect::CanonicalError(variant) => format!("expect=canonical-error:{}", variant),
        Expect::TypeError(None) => "expect=type-error".to_string(),
        Expect::TypeError(Some(kind)) => format!("expect=type-error:{}", kind),
        Expect::ExhaustivenessError => "expect=exhaustiveness-error".to_string(),
        Expect::Unimplemented => "expect=unimplemented".to_string(),
        Expect::DependencyError => "expect=dependency-error".to_string(),
        Expect::Fragment => "expect=fragment".to_string(),
    }
}

/// Render one `zel` block as the badge-wrapped HTML `render_chapter` splices in place
/// of `pulldown-cmark`'s own code-block rendering.
fn render_zel_block(block: &Block) -> String {
    // Checked by `render_chapter` before any block reaches here.
    let expect = block
        .expect
        .as_ref()
        .expect("a block with an unreadable tag is rejected before rendering starts");

    let mut html = String::new();
    html.push_str("<div class=\"zel-block ");
    html.push_str(expect_family(expect));
    html.push_str("\">");
    html.push_str("<div class=\"zel-block-tags\">");
    html.push_str("<span class=\"zel-tag\">");
    html.push_str(&escape_html(&expect_badge_text(expect)));
    html.push_str("</span>");
    if let Some(package) = &block.package {
        html.push_str("<span class=\"zel-package\">package=");
        html.push_str(&escape_html(package));
        html.push_str("</span>");
    }
    html.push_str("</div>");
    html.push_str("<pre><code>");
    html.push_str(&escape_html(&block.source));
    html.push_str("</code></pre>");
    html.push_str("</div>");
    html
}

pub(crate) fn escape_html(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            _ => out.push(c),
        }
    }
    out
}

/// Rewrite one link destination as written in a chapter to its address on the site.
///
/// A same-directory `.md` link (a chapter, or `README.md`) becomes a sibling `.html`
/// page; anything reached only by walking `..` out of `docs/spec/` — a ticket, a
/// decision entry — becomes an absolute link to that file's GitHub blob, since the site
/// renders neither directory. An anchor carries through unchanged either way. A bare
/// `#anchor`, a scheme link (`https://…`) or a `mailto:` link is left exactly as
/// written.
fn rewrite_link(dest: &str) -> String {
    if dest.starts_with('#') || dest.contains("://") || dest.starts_with("mailto:") {
        return dest.to_string();
    }

    let (path, anchor) = match dest.split_once('#') {
        Some((path, anchor)) => (path, Some(anchor)),
        None => (dest, None),
    };

    let resolved = resolve_relative(path);

    let rewritten = match resolved.strip_prefix("docs/spec/") {
        Some(sibling) => {
            let stem = sibling.strip_suffix(".md").unwrap_or(sibling);
            let stem = if stem == "README" { "index" } else { stem };
            format!("{}.html", stem)
        }
        None => format!("{}{}", GITHUB_BLOB_BASE, resolved),
    };

    match anchor {
        Some(anchor) => format!("{}#{}", rewritten, anchor),
        None => rewritten,
    }
}

/// Resolve `path`, written relative to `docs/spec/`, to a path rooted at the repo.
///
/// Every chapter lives directly under `docs/spec/` with no subdirectories, so this
/// only ever has to walk `..` segments off that one fixed base — `../tickets/lang-47.md`
/// becomes `docs/tickets/lang-47.md`.
fn resolve_relative(path: &str) -> String {
    let mut parts: Vec<&str> = vec!["docs", "spec"];
    for segment in path.split('/') {
        match segment {
            "" | "." => {}
            ".." => {
                parts.pop();
            }
            other => parts.push(other),
        }
    }
    parts.join("/")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn render(content: &str) -> String {
        render_chapter("chapter.md", content)
            .expect("chapter should render")
            .html
    }

    /// Each of the seven `Expect` variants renders its own family class and its
    /// literal tag text — the whole point of the badge is that the family is never
    /// the only thing distinguishing two blocks.
    #[test]
    fn each_expect_variant_renders_its_own_family_and_literal_tag() {
        let cases: &[(&str, &str, &str)] = &[
            ("expect=ok", "expect-accepted", "expect=ok"),
            (
                "expect=parse-error",
                "expect-rejected",
                "expect=parse-error",
            ),
            (
                "expect=parse-error:IndentationError",
                "expect-rejected",
                "expect=parse-error:IndentationError",
            ),
            (
                "expect=canonical-error:VariantNotFound",
                "expect-rejected",
                "expect=canonical-error:VariantNotFound",
            ),
            ("expect=type-error", "expect-rejected", "expect=type-error"),
            (
                "expect=type-error:UnificationFailed",
                "expect-rejected",
                "expect=type-error:UnificationFailed",
            ),
            (
                "expect=dependency-error",
                "expect-rejected",
                "expect=dependency-error",
            ),
            (
                "expect=unimplemented",
                "expect-pending",
                "expect=unimplemented",
            ),
            ("expect=fragment", "expect-unchecked", "expect=fragment"),
        ];

        for (tag, class, text) in cases {
            let source = format!("```zel {}\nmodule Main exposing (..)\n```\n", tag);
            let html = render(&source);
            assert!(
                html.contains(&format!("zel-block {}", class)),
                "tag `{}` should render family `{}`, got: {}",
                tag,
                class,
                html
            );
            assert!(
                html.contains(&format!("<span class=\"zel-tag\">{}</span>", text)),
                "tag `{}` should render its literal text `{}`, got: {}",
                tag,
                text,
                html
            );
        }
    }

    /// A `package=` chip renders alongside the `expect=` tag, carrying the scanner's
    /// label rather than a hand-written one.
    #[test]
    fn package_chip_renders_the_scanners_label() {
        let html = render("```zel expect=ok package=widgets\nmodule Main exposing (..)\n```\n");
        assert!(
            html.contains("<span class=\"zel-package\">package=widgets</span>"),
            "got: {}",
            html
        );
    }

    /// `escape_html` neutralises the three characters that would otherwise be read as
    /// markup by the browser, and leaves everything else — including `"`, since the
    /// only sink is element text, never an attribute — untouched.
    #[test]
    fn escape_html_escapes_ampersand_and_angle_brackets_but_not_quotes() {
        assert_eq!(
            escape_html("a -> b <| c |> d & \"e\""),
            "a -&gt; b &lt;| c |&gt; d &amp; \"e\""
        );
    }

    /// A header renders the `id` `header_anchors` would give it — `let … in` among the
    /// cases, because it is the one that slugs to two hyphens rather than one.
    #[test]
    fn header_renders_the_shared_scanners_anchor() {
        let html = render("# let … in\n\nsome prose\n");
        assert!(
            html.contains("<h1 id=\"let--in\">"),
            "expected the `let--in` anchor, got: {}",
            html
        );
    }

    /// A same-directory chapter link becomes a sibling `.html` page, anchor carried
    /// through.
    #[test]
    fn sibling_chapter_link_becomes_sibling_html() {
        let html = render("[see](types.md#some-anchor)\n");
        assert!(
            html.contains("href=\"types.html#some-anchor\""),
            "got: {}",
            html
        );
    }

    /// `README.md` is the chapter directory's index, so it becomes `index.html`.
    #[test]
    fn readme_link_becomes_index_html() {
        let html = render("[see](README.md)\n");
        assert!(html.contains("href=\"index.html\""), "got: {}", html);
    }

    /// A link that walks out of `docs/spec/` becomes an absolute GitHub blob link,
    /// since the site renders neither `docs/tickets/` nor `docs/decisions/`.
    #[test]
    fn ticket_link_becomes_a_github_blob_link() {
        let html = render("[see](../tickets/lang-47.md)\n");
        assert!(
            html.contains(
                "href=\"https://github.com/fmonniot/zelkova-lang/blob/main/docs/tickets/lang-47.md\""
            ),
            "got: {}",
            html
        );
    }

    /// A decision-entry link carries its anchor through to the blob link too.
    #[test]
    fn decision_link_with_anchor_becomes_a_github_blob_link_with_anchor() {
        let html = render("[see](../decisions/dec-2.md#7-dictionaries)\n");
        assert!(
            html.contains(
                "href=\"https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-2.md#7-dictionaries\""
            ),
            "got: {}",
            html
        );
    }

    /// A bare `#anchor` link is left exactly as written.
    #[test]
    fn bare_anchor_link_is_unchanged() {
        let html = render("[see](#some-anchor)\n");
        assert!(html.contains("href=\"#some-anchor\""), "got: {}", html);
    }

    /// An absolute URL is left exactly as written.
    #[test]
    fn absolute_url_is_unchanged() {
        let html = render("[see](https://example.com/page)\n");
        assert!(
            html.contains("href=\"https://example.com/page\""),
            "got: {}",
            html
        );
    }

    /// A `zel` fence with an unrecognised tag is a hard failure that names the file
    /// and line, exactly as it is in `crates/zelkova-compiler/tests/spec.rs`.
    ///
    /// Pins: the fence below carries `expect=bogus`. Neutralised by making
    /// `is_zel_fence` return `false` unconditionally (so the block never reaches the
    /// tag check): with that change this test goes red because the block instead
    /// renders as a plain, unstyled code block and `render_chapter` returns `Ok`.
    /// Restored afterwards.
    #[test]
    fn unrecognised_tag_is_a_hard_failure_naming_file_and_line() {
        let source = "prose\n\n```zel expect=bogus\nmodule Main exposing (..)\n```\n";
        let err = render_chapter("chapter.md", source).expect_err("should fail to render");
        assert!(
            err.0.contains("chapter.md:3"),
            "error should name the file and line, got: {}",
            err.0
        );
        assert!(
            err.0.contains("bogus"),
            "error should name the unrecognised value, got: {}",
            err.0
        );
    }

    /// A non-`zel` fence renders as an ordinary code block, with no badge — the badge
    /// is `expect=`'s, and a `sh` fence makes no claim it exists to carry.
    #[test]
    fn non_zel_fence_renders_plain_with_no_badge() {
        let html = render("```sh\necho hello\n```\n");
        assert!(!html.contains("zel-block"), "got: {}", html);
        assert!(html.contains("<pre><code"), "got: {}", html);
        assert!(html.contains("echo hello"), "got: {}", html);
    }

    /// A setext heading is a heading `pulldown-cmark` emits but `header_anchors` (ATX-only)
    /// never sees, desynchronising the anchor zip. This must be a hard failure rather than
    /// the setext heading silently wearing the next ATX heading's anchor.
    ///
    /// Pins: the source below has one setext heading (uncounted by the scanner) and one ATX
    /// heading (counted). Neutralised by replacing the heading-count guard's `!=` with
    /// `false` (so the mismatch is never checked): with that change this test goes red
    /// because `render_chapter` instead returns `Ok` with the setext heading wearing the
    /// ATX heading's anchor. Restored afterwards.
    #[test]
    fn setext_heading_desync_is_a_hard_failure() {
        let source = "A setext heading\n================\n\nprose\n\n## Later heading\n\nmore\n";
        let err = render_chapter("chapter.md", source).expect_err("should fail to render");
        assert!(
            err.0.contains("chapter.md"),
            "error should name the file, got: {}",
            err.0
        );
        assert!(
            err.0.contains("2 heading") && err.0.contains("1"),
            "error should name both counts, got: {}",
            err.0
        );
    }

    /// A same-directory image keeps its `src` as written, and is reported so the build
    /// copies it. Routing it through `rewrite_link` would give `diagram.png.html`.
    ///
    /// Pins: the `Tag::Image` arm of `render_chapter`. Neutralised by deleting that
    /// arm: this test goes red because `local_images` is empty. (The `src` assertion
    /// pins the other half of the ticket, that the destination is not `.html`-rewritten;
    /// it was seen red by sending `Tag::Image` through `rewrite_link`.) Restored afterwards.
    #[test]
    fn local_image_keeps_its_src_and_is_reported() {
        let chapter = render_chapter("chapter.md", "![a diagram](diagram.png)\n")
            .expect("chapter should render");
        assert!(
            chapter
                .html
                .contains("<img src=\"diagram.png\" alt=\"a diagram\""),
            "got: {}",
            chapter.html
        );
        assert_eq!(chapter.local_images, vec!["diagram.png".to_string()]);
    }

    /// An image named twice is reported once; a path with a subdirectory is reported as
    /// written.
    #[test]
    fn local_images_are_reported_once_each_in_first_use_order() {
        let chapter = render_chapter(
            "chapter.md",
            "![a](img/a.svg) ![b](b.png) ![again](img/a.svg)\n",
        )
        .expect("chapter should render");
        assert_eq!(
            chapter.local_images,
            vec!["img/a.svg".to_string(), "b.png".to_string()]
        );
    }

    /// An image with a scheme, or a rooted path, is left exactly as written and nothing
    /// is reported for it.
    ///
    /// Pins: `is_local_destination`. Neutralised by making it return `true`
    /// unconditionally: this test goes red because the destinations are reported (and
    /// the `/` one is not even a path the build could copy). Restored afterwards.
    #[test]
    fn scheme_and_rooted_images_are_untouched_and_not_reported() {
        let source = "![a](https://example.com/a.png) ![b](data:image/png;base64,AAAA) \
                      ![c](/static/c.png) ![d](//cdn.example.com/d.png)\n";
        let chapter = render_chapter("chapter.md", source).expect("chapter should render");
        assert!(
            chapter.local_images.is_empty(),
            "got: {:?}",
            chapter.local_images
        );
        for src in [
            "https://example.com/a.png",
            "data:image/png;base64,AAAA",
            "/static/c.png",
            "//cdn.example.com/d.png",
        ] {
            assert!(
                chapter.html.contains(&format!("src=\"{}\"", src)),
                "`{}` should be left as written, got: {}",
                src,
                chapter.html
            );
        }
    }

    /// A `:` after the first `/` is part of the path, not a scheme: `a/b:c.png` is local.
    #[test]
    fn colon_after_a_slash_is_not_a_scheme() {
        assert!(is_local_destination("a/b:c.png"));
        assert!(is_local_destination("diagram.png"));
        assert!(!is_local_destination("mailto:x@example.com"));
        assert!(!is_local_destination("data:image/png;base64,AAAA"));
    }

    /// An image reaching outside the chapter's directory is a hard failure naming the
    /// chapter and the path, not a silently broken `<img>`.
    ///
    /// Pins: `leaves_chapter_directory`. Neutralised by making it return `false`: this
    /// test goes red because the chapter renders `Ok`. Restored afterwards.
    #[test]
    fn image_leaving_the_chapter_directory_is_a_hard_failure() {
        let err = render_chapter("chapter.md", "![x](../secret.png)\n")
            .expect_err("should fail to render");
        assert!(
            err.0.contains("chapter.md") && err.0.contains("../secret.png"),
            "got: {}",
            err.0
        );
    }
}
