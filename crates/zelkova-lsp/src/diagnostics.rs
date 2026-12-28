//! One check of one package, as the protocol's diagnostics.
//!
//! Each error is a diagnostic of its own ([`CompilationError::reports`]), and goes to one
//! file:
//!
//! - the file its primary label is in, which is also its range;
//! - with no primary label, the start of the file its module was read from, or a label it
//!   has in that file;
//! - with no module either, the start of the path it names, when that is a file: a manifest,
//!   or a source that could not be read;
//! - and otherwise the start of the checked package's own `zelkova.toml`.
//!
//! Every other label becomes the diagnostic's related information, in whichever file it is.
//! The message is the headline, then what the label at the range says, then the notes.
//!
//! A range is found in the text the check read, by the byte offsets the compiler reports.
//! In a file whose lines end in `\r\n` those offsets count each ending as one byte
//! ([`BUG-57`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/tickets/bug-57.md)),
//! so there a range is off by a byte per line above it, as the caret `zelkova compile`
//! draws is.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};

use codespan_reporting::diagnostic::{Diagnostic, Label, LabelStyle, Severity};
use lsp_types::{DiagnosticRelatedInformation, DiagnosticSeverity, Location, Uri};
use zelkova_compiler::manifest::MANIFEST_FILE_NAME;
use zelkova_compiler::source::files::SourceFileId;
use zelkova_compiler::source::overlay::normalise;
use zelkova_compiler::source::{Overlay, SourceFiles};
use zelkova_compiler::{CompilationError, Place, Report, check_package_with_tests};

use crate::position::{self, Encoding};
use crate::uri;

/// Diagnostics by the file they are about, each path as [`normalise`] spells it. A file with
/// none is not here.
pub(crate) type ByFile = BTreeMap<PathBuf, Vec<lsp_types::Diagnostic>>;

/// The URIs the client opened each file under, by the file's path as [`normalise`] spells it.
///
/// A file is published under the client's own URI for it, since the client matches a URI by
/// its text and there is more than one way to write one.
#[derive(Default)]
pub(crate) struct OpenUris(HashMap<PathBuf, Vec<Uri>>);

impl OpenUris {
    pub(crate) fn insert(&mut self, path: PathBuf, uri: Uri) {
        self.0.entry(path).or_default().push(uri);
    }

    /// Every URI to publish the file at `path` under: the ones it is open under, or the one
    /// its path makes. Empty only for a path no URI can be made of.
    pub(crate) fn of(&self, path: &Path) -> Vec<Uri> {
        match self.0.get(path) {
            Some(uris) => uris.clone(),
            None => uri::from_path(path).into_iter().collect(),
        }
    }
}

/// Check the package in `package_dir`, its tests included, and everything it depends on.
pub(crate) fn check(
    package_dir: &Path,
    overlay: &Overlay,
    encoding: Encoding,
    open: &OpenUris,
) -> ByFile {
    let nothing_read = SourceFiles::new();
    let mut converter = Converter {
        manifest: normalise(&package_dir.join(MANIFEST_FILE_NAME)),
        sources: &nothing_read,
        encoding,
        open,
        found: ByFile::new(),
    };

    match check_package_with_tests(package_dir, overlay) {
        Err(error) => {
            converter.add_error(&error);
            converter.found
        }
        Ok(check) => {
            converter.sources = &check.sources;
            for error in &check.errors {
                converter.add_error(error);
            }
            for warning in &check.warnings {
                converter.add(Report {
                    diagnostic: warning.as_diagnostic(),
                    place: warning.file.map_or(Place::Build, Place::Module),
                });
            }
            converter.found
        }
    }
}

struct Converter<'a> {
    /// The checked package's `zelkova.toml`.
    manifest: PathBuf,
    sources: &'a SourceFiles,
    encoding: Encoding,
    open: &'a OpenUris,
    found: ByFile,
}

impl Converter<'_> {
    fn add_error(&mut self, error: &CompilationError) {
        for report in error.reports() {
            self.add(report);
        }
    }

    fn add(&mut self, Report { diagnostic, place }: Report) {
        let Diagnostic {
            severity,
            message,
            labels,
            notes,
            ..
        } = diagnostic;

        let in_module = |label: &&Label<SourceFileId>| Place::Module(label.file_id) == place;
        let main = labels
            .iter()
            .find(|label| label.style == LabelStyle::Primary)
            .or_else(|| labels.iter().find(in_module));

        let (path, range) = match main.and_then(|label| self.locate(label)) {
            Some(located) => located,
            None => (self.path_of(&place), lsp_types::Range::default()),
        };

        let related: Vec<DiagnosticRelatedInformation> = labels
            .iter()
            .filter(|label| !main.is_some_and(|main| std::ptr::eq(main, *label)))
            .filter_map(|label| {
                let (path, range) = self.locate(label)?;
                Some(DiagnosticRelatedInformation {
                    location: Location {
                        uri: self.open.of(&path).into_iter().next()?,
                        range,
                    },
                    message: label.message.clone(),
                })
            })
            .collect();

        let label = main.map(|label| label.message.clone());
        let lines = std::iter::once(message)
            .chain(label.filter(|label| !label.is_empty()))
            .chain(notes);

        self.found
            .entry(path)
            .or_default()
            .push(lsp_types::Diagnostic {
                range,
                severity: Some(match severity {
                    Severity::Bug | Severity::Error => DiagnosticSeverity::ERROR,
                    Severity::Warning => DiagnosticSeverity::WARNING,
                    Severity::Note => DiagnosticSeverity::INFORMATION,
                    Severity::Help => DiagnosticSeverity::HINT,
                }),
                source: Some("zelkova".to_string()),
                message: lines.collect::<Vec<_>>().join("\n"),
                related_information: (!related.is_empty()).then_some(related),
                ..lsp_types::Diagnostic::default()
            });
    }

    /// The file `label` is in and the range it covers there.
    fn locate(&self, label: &Label<SourceFileId>) -> Option<(PathBuf, lsp_types::Range)> {
        let path = self.sources.path(label.file_id)?;
        let text = self.sources.get(label.file_id).ok()?.source();
        Some((
            normalise(path),
            position::range(text, label.range.clone(), self.encoding),
        ))
    }

    /// The file an error with no label is shown at the start of.
    fn path_of(&self, place: &Place) -> PathBuf {
        let path = match place {
            Place::Module(id) => self.sources.path(*id),
            Place::Path(path) => Some(path.as_path()).filter(|path| path.is_file()),
            Place::Build => None,
        };
        path.map_or_else(|| self.manifest.clone(), normalise)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Where an error is shown when it has no primary label. Few errors the compiler reports
    /// today have none, so the reports here are written out.
    ///
    /// Mutation-checked by answering `Place::Build` for either error's place in
    /// `CompilationError::reports`, by looking for no label but the primary one, and by
    /// showing every report with no label on the manifest.
    #[test]
    fn an_error_with_no_primary_label_is_shown_in_its_module() {
        let package =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/fixtures/package_lets");
        let source = package.join("src/Loops.zel");
        let open = OpenUris::default();

        for text in [
            // One a phase finds, and one the parser does.
            "module Loops exposing (x)\n\nx = nope\n",
            "module Loops exposing (x)\n\nx = )\n",
        ] {
            let mut overlay = Overlay::new();
            overlay.insert(&source, text.to_string());
            let check = check_package_with_tests(&package, &overlay).unwrap();
            let place = check
                .errors
                .iter()
                .flat_map(CompilationError::reports)
                .map(|report| report.place)
                .find(|place| matches!(place, Place::Module(_)))
                .unwrap();
            let Place::Module(id) = place else {
                unreachable!()
            };
            assert_eq!(
                normalise(check.sources.path(id).unwrap()),
                normalise(&source)
            );

            let shown = |place: &Place, labels: Vec<Label<SourceFileId>>| {
                let mut converter = Converter {
                    manifest: normalise(&package.join(MANIFEST_FILE_NAME)),
                    sources: &check.sources,
                    encoding: Encoding::Utf16,
                    open: &open,
                    found: ByFile::new(),
                };
                converter.add(Report {
                    diagnostic: Diagnostic::error().with_labels(labels),
                    place: place.clone(),
                });
                let (path, list) = converter.found.pop_first().unwrap();
                (path, list[0].range.start.line)
            };
            let start = text.find("x =").unwrap();
            let label = Label::secondary(id, start..start + 1);

            assert_eq!(shown(&place, vec![]), (normalise(&source), 0));
            assert_eq!(shown(&place, vec![label]), (normalise(&source), 2));
            let manifest = normalise(&package.join(MANIFEST_FILE_NAME));
            assert_eq!(shown(&Place::Build, vec![]), (manifest, 0));
        }
    }
}
