//! Renders one `docs/spec/*.md` chapter to HTML.
//!
//! Reuses `spec-doc`'s scanner rather than `pulldown-cmark`'s own fence and header
//! detection for anything the `expect=` badge or an anchor link depends on: the point
//! of sharing that crate with `crates/zelkova-compiler/tests/spec.rs` is that a chapter's badges and its
//! checked examples come from the exact same read of the file, so the two can never
//! quietly disagree about what a block or a header is.

use std::fmt;

use pulldown_cmark::{CodeBlockKind, CowStr, Event, Options, Parser, Tag, TagEnd};
use spec_doc::{Block, Expect, extract_zel_blocks, header_anchors, is_external_target};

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
    /// Every local image a `![alt](dest)` in the chapter names, in first-use order, each
    /// once. An entry is the file's path relative to `docs/spec/`, normalised lexically
    /// by [`local_image_path`] (so `./d.png` and `a/../d.png` are both `d.png`, one
    /// entry); the caller copies each to the same
    /// relative path beside the rendered page, which is why the page's `src` can stay as
    /// written. A destination [`is_external_target`] accepts is not listed.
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
/// `src` resolves. "Local" is the spec harness's rule, [`is_external_target`], so a
/// chapter passes `cargo test --test spec` and this build for the same images; a local
/// destination that is empty or that resolves outside `docs/spec/` is a [`RenderError`].
///
/// Images are recognised only in markdown syntax, as `Tag::Image`. A raw `<img>` in the
/// chapter's HTML passes through as `Event::Html`, unscanned: it is neither copied nor
/// checked, so one naming a local file would not be published.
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
                if !is_external_target(dest_url) {
                    let path = local_image_path(dest_url).map_err(|reason| {
                        RenderError(format!("{}: image `{}` {}", label, dest_url, reason))
                    })?;
                    if !local_images.contains(&path) {
                        local_images.push(path);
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

/// The path, relative to `docs/spec/`, of the file a local image destination names, or
/// why it names none the build can copy. A `#fragment` or `?query` is not cut off: it is
/// part of the file name, so the file is not found, which is also what the harness's
/// check of an image's `#anchor` reports.
///
/// `.` and `..` are resolved lexically, as `crates/zelkova-compiler/tests/spec.rs` does
/// before it looks the file up, so `a/../d.png` and `./d.png` are both `d.png`. Chapters
/// sit directly under `docs/spec/`, so a `..` with nothing left to pop, or a `/`-rooted
/// destination, leaves it: the site carries nothing from there, so that is an error
/// rather than a silently broken `<img>`.
fn local_image_path(dest: &str) -> Result<String, &'static str> {
    if dest.is_empty() {
        return Err("names no file");
    }
    if dest.starts_with('/') {
        return Err(
            "is rooted at `/`, outside docs/spec/; only an image under docs/spec/ can be published",
        );
    }
    let mut parts: Vec<&str> = Vec::new();
    for segment in dest.split('/') {
        match segment {
            "" | "." => {}
            ".." => {
                if parts.pop().is_none() {
                    return Err(
                        "leaves docs/spec/; only an image under docs/spec/ can be published",
                    );
                }
            }
            other => parts.push(other),
        }
    }
    if parts.is_empty() {
        return Err("names the directory docs/spec/, not a file");
    }
    Ok(parts.join("/"))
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
    if dest.starts_with('#') || is_external_target(dest) {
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

    /// An image named twice is reported once, in first-use order; a path with a
    /// subdirectory is reported as written. `./d.png`, `a/../d.png` and `d.png` are one
    /// file after normalisation, so one entry, while each `src` stays as written.
    ///
    /// Pins: the `contains` dedupe and the normalisation of `local_image_path`.
    /// Neutralised by pushing every path unconditionally: this test goes red because
    /// `img/a.svg` and `d.png` are listed more than once. Restored afterwards.
    #[test]
    fn local_images_are_reported_once_each_in_first_use_order() {
        let chapter = render_chapter(
            "chapter.md",
            "![a](img/a.svg) ![b](b.png) ![again](img/a.svg) ![c](./d.png) ![d](a/../d.png) \
             ![e](d.png)\n",
        )
        .expect("chapter should render");
        assert_eq!(
            chapter.local_images,
            vec![
                "img/a.svg".to_string(),
                "b.png".to_string(),
                "d.png".to_string()
            ]
        );
        assert!(
            chapter.html.contains("src=\"./d.png\""),
            "got: {}",
            chapter.html
        );
        assert!(
            chapter.html.contains("src=\"a/../d.png\""),
            "got: {}",
            chapter.html
        );
    }

    /// Whether an image is local is the spec harness's rule, `spec_doc::is_external_target`
    /// (`cross_reference_failures` skips a link target exactly when it holds `://` or
    /// starts with `mailto:`), not RFC 3986's. Every destination below is one the harness
    /// would not skip and so would look up as a file: the renderer must either normalise
    /// it to a path under `docs/spec/` or reject it, never leave it untouched and unchecked
    /// the way a scheme rule would for `data:`.
    ///
    /// Pins: the `is_external_target` test in `render_chapter`'s `Tag::Image` arm.
    /// Neutralised by replacing it with an RFC 3986 scheme check: this test goes red
    /// because `data:image/png;base64,AAAA` is then external and unreported. Restored
    /// afterwards.
    #[test]
    fn local_images_follow_the_spec_harnesss_rule() {
        let local = |dest: &str| {
            render_chapter("chapter.md", &format!("![x]({})\n", dest))
                .map(|chapter| chapter.local_images)
        };
        // External, exactly as the harness skips them: untouched, nothing to copy.
        for dest in ["https://x/y.png", "mailto:x@example.com"] {
            assert_eq!(
                local(dest).expect("external"),
                Vec::<String>::new(),
                "{}",
                dest
            );
        }
        // Local, as the harness looks them up: normalised the way it normalises them.
        for (dest, path) in [
            ("d.png", "d.png"),
            ("./d.png", "d.png"),
            ("a/../d.png", "d.png"),
            ("a/b:c.png", "a/b:c.png"),
            ("d.png#frag", "d.png#frag"),
            ("data:image/png;base64,AAAA", "data:image/png;base64,AAAA"),
        ] {
            assert_eq!(
                local(dest).expect("local"),
                vec![path.to_string()],
                "{}",
                dest
            );
        }
        // Local but not a file the site can carry from `docs/spec/`.
        for dest in [
            "/static/c.png",
            "//cdn.example.com/d.png",
            "../x.png",
            "a/../../x.png",
            "",
            "img/..",
        ] {
            let err = local(dest).expect_err(dest);
            assert!(
                err.0.contains("chapter.md") && err.0.contains(&format!("`{}`", dest)),
                "got: {}",
                err.0
            );
        }
    }

    /// An image inside a link keeps both: the link is rewritten to its `.html` page and
    /// the image keeps its `src` and is reported. They share one event stream, which is
    /// where an image first broke the `Tag::Link` arm.
    ///
    /// Pins: the `Tag::Image` arm's `events.push(event)` against the `Tag::Link` arm.
    /// Neutralised by sending the image's `dest_url` through `rewrite_link` (`src` becomes
    /// `d.png.html`): this test goes red. Restored afterwards.
    #[test]
    fn image_inside_a_link_keeps_both_destinations() {
        let chapter = render_chapter("chapter.md", "[![a](d.png)](other.md)\n")
            .expect("chapter should render");
        assert!(
            chapter.html.contains("href=\"other.html\""),
            "got: {}",
            chapter.html
        );
        assert!(
            chapter.html.contains("src=\"d.png\""),
            "got: {}",
            chapter.html
        );
        assert_eq!(chapter.local_images, vec!["d.png".to_string()]);
    }

    /// An image is recognised only in markdown syntax: a raw `<img>` passes through as
    /// HTML, unreported and unchecked. A limitation, pinned so it is changed on purpose.
    ///
    /// Pins: the limitation `render_chapter`'s doc comment states. There is no
    /// behaviour to neutralise, since it describes an arm that does not exist; the test
    /// goes red if raw HTML starts being scanned.
    #[test]
    fn raw_html_img_is_not_scanned() {
        let chapter =
            render_chapter("chapter.md", "<img src=\"raw.png\">\n").expect("chapter should render");
        assert!(chapter.local_images.is_empty());
        assert!(
            chapter.html.contains("src=\"raw.png\""),
            "got: {}",
            chapter.html
        );
    }

    /// A `..` that leaves `docs/spec/` is a hard failure naming the chapter and the path,
    /// not a silently broken `<img>`; one that comes back in is not.
    ///
    /// Pins: the empty-stack `..` arm of `local_image_path`. Neutralised by ignoring a
    /// `..` with nothing to pop (`let _ = parts.pop();`): this test goes red because the
    /// chapter renders `Ok`. Restored afterwards.
    #[test]
    fn image_leaving_the_chapter_directory_is_a_hard_failure() {
        let err = render_chapter("chapter.md", "![x](../secret.png)\n")
            .expect_err("should fail to render");
        assert!(
            err.0.contains("chapter.md") && err.0.contains("../secret.png"),
            "got: {}",
            err.0
        );
        assert!(render_chapter("chapter.md", "![x](a/../secret.png)\n").is_ok());
    }
}
