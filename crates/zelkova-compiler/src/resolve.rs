//! The packages a build is made from, and the module names each of them sees.
//!
//! A package is compiled against its own modules and the public modules of the packages
//! its manifest lists — [*Imports across a package
//! boundary*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#imports-across-a-package-boundary). This
//! module answers the two questions that has to be settled before any module of any
//! package is compiled:
//!
//! 1. **Which packages are in the build**, and in what order they can be compiled.
//!    [`resolve`] walks the manifests from the root package outwards and hands back the
//!    set it reached, dependencies first.
//! 2. **What each module is called** inside the package that imports it.
//!    [`visible_modules`] builds that one map — the package's own modules, plus each
//!    direct dependency's public ones under [the namespace](PackageName::namespace) or,
//!    for an unwrapped dependency, under their own names — and reports a name two
//!    modules both answer to.
//!
//! The collision check is here, rather than in the phase that would trip over the
//! ambiguity, because the manifest is what creates it and the manifest is what has to
//! change. A package with no coherent answer for a name is stopped before any of its
//! modules is canonicalized — its files are read and parsed first, since the map is
//! keyed by the names the module headers declare.
//!
//! # What this obtains, and what it does not
//!
//! A `path` dependency is read where it lies and compiled from source like any other
//! package. A `git` dependency is not obtained at all — fetching a source, caching it
//! and recording the result in `zelkova.lock` is [the toolchain
//! appendix](https://francois.monniot.eu/zelkova-lang/spec/toolchain.html#where-a-dependency-comes-from)'s, and none
//! of it is written yet — so an entry naming one is
//! [`Error::UnsupportedSource`] rather than a package quietly
//! missing from the build.
//!
//! `zelkova-core` is a dependency of every package and [is not written in
//! `dependencies`](https://francois.monniot.eu/zelkova-lang/spec/packages.html#zelkova-core-is-a-dependency-of-every-package);
//! nothing here supplies it, because a compiler that ships its own core has to know
//! where that copy sits and nothing yet says where. What is honoured is the other half
//! of that rule: a package named `zelkova-core` is seen unwrapped whatever the entry
//! naming it says, so `Basics` is `Basics`. What makes `Basics.Int` the scalar is not
//! that spelling but the package that declares it: [`scalars`](super::scalars) knows a
//! scalar by a qualified name that includes [`CORE_PACKAGE`] ([`DEC-15` decision
//! 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md#1--a-scalar-type-is-known-by-its-qualified-name)).

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use super::default_imports;
use super::manifest::{MANIFEST_FILE_NAME, Manifest, ManifestError, Source, Version};
use super::name::Name;
use super::source::files::SourceFileId;
use super::{PackageName, PhaseError, SpanLabel};
use zelkova_syntax::parser::tokenizer::{self, Token};
use zelkova_syntax::position::{BytePos, Span};

/// The package every other package is seen through, and the one package name the
/// compiler knows on its own.
///
/// It is [seen unwrapped in every
/// package](https://francois.monniot.eu/zelkova-lang/spec/packages.html#zelkova-core-is-a-dependency-of-every-package),
/// which is what makes `Basics` `Basics` everywhere, and it is the package every
/// [scalar](super::scalars) is declared in — [`PackageName::core`] is this name.
pub const CORE_PACKAGE: &str = "zelkova-core";

/// One package of the resolved build: its name, the directory holding its
/// `zelkova.toml`, and that manifest.
#[derive(Debug, Clone)]
pub struct ResolvedPackage {
    pub name: PackageName,
    pub root: PathBuf,
    pub manifest: Manifest,
}

impl ResolvedPackage {
    /// The path of this package's manifest, which is the location every error about it
    /// names.
    pub fn manifest_path(&self) -> PathBuf {
        self.root.join(MANIFEST_FILE_NAME)
    }

    /// Whether this package's modules are seen by their own names in a package that
    /// depends on it, given what that package's entry for it says.
    ///
    /// `wrapped` is the entry's own flag; `zelkova-core` overrides it, since it is seen
    /// unwrapped in every package whatever any manifest says.
    fn seen_unwrapped(&self, wrapped: bool) -> bool {
        !wrapped || self.name.as_str() == CORE_PACKAGE
    }
}

/// How a module came to be visible in the package being compiled, which is the whole of
/// what a collision diagnostic has to say about each of the two modules claiming one
/// name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OriginKind {
    /// Declared by the package being compiled, in the file named — `src/Model.zel`.
    ///
    /// The file is part of the answer because a package's two source roots share one
    /// set of module names, so naming the package is not enough to say which of two
    /// local modules a collision is about.
    ///
    /// `file` is the display path a message quotes; `file_id` is the same file in the
    /// build's file database, which is what a [`SpanLabel`] needs to underline it.
    Local { file: String, file_id: SourceFileId },
    /// A public module of a dependency seen unwrapped, so it is named by its own name.
    Unwrapped,
    /// A public module of a wrapped dependency, named through that package's namespace.
    Namespaced,
}

/// One entry of the map of names a package can import: which package the module belongs
/// to, what that package calls it, and how it came to be visible here.
///
/// `package` and `module` together are the module's identity — the pair an
/// [`Interface`](super::Interface) is found by, and `module` is always the module's
/// name *within its own package*. The spelling this entry is keyed under is a different
/// thing, and belongs to the importing package alone.
#[derive(Debug, Clone)]
pub struct ModuleOrigin {
    pub package: PackageName,
    pub version: Version,
    pub module: Name,
    pub kind: OriginKind,
}

impl ModuleOrigin {
    /// This origin as one line of a collision diagnostic — the package it is in, that
    /// package's version, and how it reached the package being compiled.
    ///
    /// The namespaced case names the module as its own package calls it, because that
    /// is the one thing the collision's headline — which quotes the spelling — does not
    /// already say.
    fn describe(&self) -> String {
        let how = match &self.kind {
            OriginKind::Local { file, .. } => format!("`{}`, a module of this package", file),
            OriginKind::Unwrapped => "imported unwrapped".to_string(),
            OriginKind::Namespaced => {
                format!("module `{}`, imported under its namespace", self.module)
            }
        };

        format!("{} {}, {}", self.package, self.version, how)
    }

    /// The file this origin was declared in, as a message quotes it, or the module's
    /// name for an origin that is not a file of this build.
    fn file_description(&self) -> String {
        match &self.kind {
            OriginKind::Local { file, .. } => format!("`{}`", file),
            OriginKind::Unwrapped | OriginKind::Namespaced => format!("`{}`", self.module),
        }
    }

    /// Where a file would have to sit for the name this origin declares to match its
    /// path: the root the file is in, then the declared name with `/` for each `.` and
    /// `.zel` appended. A name that is not a file of this build has no such place and
    /// reads as the module's own name.
    fn path_for_declared_name(&self) -> String {
        match &self.kind {
            OriginKind::Local { file, .. } => {
                let root = file.split_once('/').map_or("src", |(root, _)| root);
                format!("{}/{}.zel", root, self.module.as_str().replace('.', "/"))
            }
            OriginKind::Unwrapped | OriginKind::Namespaced => self.module.to_string(),
        }
    }

    /// A label on the file this origin was declared in, or `None` when the origin is not
    /// a file this build parsed.
    ///
    /// The span is zero-width at byte 0: the module header's position is not recorded
    /// (`parser::Module::name` is a bare [`Name`]), so the label says which file and
    /// nothing about which line. A dependency's module — unwrapped or namespaced — is
    /// known only by its public interface and has no file of this build to point into.
    fn label(&self, primary: bool, message: &str) -> Option<SpanLabel> {
        match &self.kind {
            OriginKind::Local { file_id, .. } => Some(SpanLabel {
                span: Span {
                    start: BytePos(0),
                    end: BytePos(0),
                },
                message: message.to_owned(),
                primary,
                file: Some(*file_id),
            }),
            OriginKind::Unwrapped | OriginKind::Namespaced => None,
        }
    }
}

/// A dependency as the package being compiled sees it: the resolved package, whether
/// this package sees it wrapped, and the modules it offers.
///
/// `modules` holds the dependency's **public** modules only, by their names within it —
/// [what a package exposes](https://francois.monniot.eu/zelkova-lang/spec/packages.html#what-a-package-exposes) is
/// every module of `src/` except the ones `private-modules` names and every `module
/// foreign` facade. A name that would have reached one of those is absent from the map
/// this builds, so it fails as a module that does not exist rather than as one that is
/// refused.
pub struct DependencyModules<'a> {
    pub package: &'a ResolvedPackage,
    pub wrapped: bool,
    pub modules: Vec<Name>,
}

/// One module the package being compiled declares: the name its header gives it, the
/// name its path gives it, and the file it was written in as [`SourceFile::package_path`](super::source::SourceFile::package_path)
/// renders it — `src/Model.zel` — and its place in the build's file database.
///
/// The file travels with the name because the package's two source roots share one set
/// of names: `src/Model.zel` and `tests/Model.zel` are both `Model`, and that is the
/// same error as declaring one name twice under one root. Saying which files claimed
/// the name is the whole of what makes that error actionable.
#[derive(Debug, Clone)]
pub struct LocalModule {
    pub name: Name,
    /// The name the file's path under its source root gives it
    /// ([`SourceFile::module_name`](super::source::SourceFile::module_name)). A module's
    /// declared name has to equal it
    /// ([*The name and the file*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-name-and-the-file));
    /// [`visible_modules`] reports one that does not.
    pub path_name: Name,
    pub file: String,
    /// The same file as `file`, as the database holds it: what a label on the file
    /// carries.
    pub file_id: SourceFileId,
}

/// Every way resolving a build, or naming the modules in one, can fail.
///
/// Most of these are about a `zelkova.toml`, which is not a file the
/// [`SourceFiles`](super::source::SourceFiles) database holds, so those variants have
/// no label and name the manifest they were found in inside their own message. The
/// three about a `.zel` file — [`ModuleNameCollision`](Error::ModuleNameCollision),
/// [`ModuleNameMismatch`](Error::ModuleNameMismatch) and
/// [`ReservedModuleName`](Error::ReservedModuleName) — label each local module's file
/// at byte 0 of it: the module header carries no position, so a label says which file
/// and not which line.
#[derive(Debug)]
pub enum Error {
    /// A dependency's own manifest is missing, malformed, or fails one of its rules.
    ///
    /// The root package's manifest never reaches here — `compile_package` reads it
    /// before resolution starts and reports it as
    /// [`CompilationError::Manifest`](super::CompilationError::Manifest).
    Manifest {
        /// The dependency entry that led here, so the error names a package the reader
        /// wrote rather than only a path they may never have seen.
        package: PackageName,
        error: ManifestError,
    },
    /// A dependency entry names a source this compiler cannot obtain.
    UnsupportedSource {
        manifest_path: PathBuf,
        package: PackageName,
    },
    /// A `path` source names a directory that could not be reached.
    SourceUnreachable {
        manifest_path: PathBuf,
        package: PackageName,
        path: PathBuf,
        message: String,
    },
    /// The package found at a source declares a name other than the one the entry asked
    /// for. A dependent derives a namespace from the key it wrote, so a package
    /// answering to another name would have that namespace put on modules it has never
    /// heard of.
    NameMismatch {
        manifest_path: PathBuf,
        expected: PackageName,
        declared: PackageName,
        path: PathBuf,
    },
    /// One package name given two different directories in one build. A name is a
    /// package's identity for the whole build, not a label local to the manifest that
    /// writes it.
    ConflictingSources {
        package: PackageName,
        first: PathBuf,
        second: PathBuf,
    },
    /// A package depends on itself, directly or through a chain. The members of a cycle
    /// have no order they could be compiled in.
    Cycle(Vec<PackageName>),
    /// A package was not compiled because one of its dependencies was not.
    ///
    /// This never stands alone: whatever went wrong in the dependency is already
    /// reported, and this says which package was left uncompiled as a result — so a
    /// user reading a dependency's diagnostics knows why nothing was said about the
    /// package they pointed the compiler at.
    DependencyNotCompiled {
        package: PackageName,
        dependency: PackageName,
    },
    /// Two modules answer to one name in one package.
    ///
    /// Reported when the build is resolved, before any module of that package is
    /// compiled, naming both modules and the packages they come from — [*Two modules
    /// under one
    /// name*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#two-modules-under-one-name-is-an-error).
    ModuleNameCollision {
        package: PackageName,
        name: Name,
        first: ModuleOrigin,
        second: ModuleOrigin,
    },
    /// A module's declared name is not the one its file's path gives it: `module
    /// Elsewhere` in `src/Sub/Thing.zel`, where the path says `Sub.Thing`
    /// ([*The name and the file*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-name-and-the-file)).
    ///
    /// Reported when the build is resolved, with the collisions and before any module of
    /// the package is compiled. The module is still claimed under the name it declares,
    /// so a clash that mismatch causes is reported beside it; which of the two to change
    /// is the error's notes' to say.
    ModuleNameMismatch {
        package: PackageName,
        /// The module as its header declares it, with the file it is in.
        module: ModuleOrigin,
        /// The name the file's path gives it.
        expected: Name,
        /// Whether another local module declares the same name. Moving this file to
        /// where its declared name puts it is then no way out, since the other's would
        /// be moved there too or already sits there, and the notes do not offer it.
        move_is_taken: bool,
    },
    /// A package other than `zelkova-core` declares a local module named after one
    /// of [the eight default imports](default_imports::DEFAULT_IMPORTS) —
    /// `default_imports::is_default` — under either source root.
    ///
    /// Reported when the build is resolved, before any module of the package is
    /// compiled, the same as [`ModuleNameCollision`](Error::ModuleNameCollision):
    /// this is what makes [`DEC-17`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-17.md)'s premise
    /// true rather than assumed, ahead of `LANG-62` giving the rest of
    /// `zelkova-core`'s module names the same protection. The module is reported
    /// and not claimed, so a build that also contains `zelkova-core` does not
    /// additionally report a [`ModuleNameCollision`](Error::ModuleNameCollision)
    /// for the same name.
    ReservedModuleName {
        package: PackageName,
        module: ModuleOrigin,
    },
}

impl Error {
    /// The manifest this error is about, for the variants that are about one of them.
    ///
    /// The others are about several manifests, about a package by name, or about a `.zel`
    /// file, which their labels name.
    pub fn manifest_path(&self) -> Option<&Path> {
        match self {
            Error::Manifest { error, .. } => Some(error.manifest_path()),
            Error::UnsupportedSource { manifest_path, .. }
            | Error::SourceUnreachable { manifest_path, .. }
            | Error::NameMismatch { manifest_path, .. } => Some(manifest_path),
            Error::ConflictingSources { .. }
            | Error::Cycle(_)
            | Error::DependencyNotCompiled { .. }
            | Error::ModuleNameCollision { .. }
            | Error::ModuleNameMismatch { .. }
            | Error::ReservedModuleName { .. } => None,
        }
    }
}

impl PhaseError for Error {
    fn message(&self) -> String {
        match self {
            Error::Manifest { package, error } => {
                format!("`{}` could not be read: {}", package, error.message())
            }
            Error::UnsupportedSource {
                manifest_path,
                package,
            } => format!(
                "`{}` in `{}` names a `git` source, which this compiler cannot obtain",
                package,
                manifest_path.display()
            ),
            Error::SourceUnreachable {
                manifest_path,
                package,
                path,
                message,
            } => format!(
                "`{}` in `{}` names the directory `{}`, which could not be read: {}",
                package,
                manifest_path.display(),
                path.display(),
                message
            ),
            Error::NameMismatch {
                manifest_path,
                expected,
                declared,
                path,
            } => format!(
                "the dependency `{}` in `{}` resolves to `{}`, which declares the name `{}`",
                expected,
                manifest_path.display(),
                path.display(),
                declared
            ),
            Error::ConflictingSources { package, .. } => {
                format!("`{}` is given two different sources in this build", package)
            }
            Error::Cycle(packages) => format!(
                "{} package{} depend on each other in a circle",
                packages.len(),
                if packages.len() == 1 { "" } else { "s" }
            ),
            Error::ModuleNameCollision { package, name, .. } => {
                format!("two modules are named `{}` in package `{}`", name, package)
            }
            Error::DependencyNotCompiled {
                package,
                dependency,
            } => format!(
                "`{}` was not compiled, because its dependency `{}` was not",
                package, dependency
            ),
            Error::ModuleNameMismatch {
                package,
                module,
                expected,
                ..
            } => format!(
                "{} of package `{}` declares `module {}`, but its path names the module `{}`",
                module.file_description(),
                package,
                module.module,
                expected
            ),
            Error::ReservedModuleName { package, module } => format!(
                "`{}` is reserved for `{}`, and `{}` declares a module of that name",
                module.module, CORE_PACKAGE, package
            ),
        }
    }

    fn notes(&self) -> Vec<String> {
        match self {
            Error::Manifest { error, .. } => error.notes(),
            Error::UnsupportedSource { .. } => vec![
                "a `git` dependency is fetched by the toolchain, which is not written yet; \
                 a `path` dependency is read where it lies and needs no fetching"
                    .to_string(),
            ],
            Error::ConflictingSources { first, second, .. } => vec![
                format!("one entry resolves to `{}`", first.display()),
                format!("another resolves to `{}`", second.display()),
            ],
            Error::Cycle(packages) => {
                let mut path: Vec<String> = packages.iter().map(|p| p.to_string()).collect();
                if let Some(first) = path.first().cloned() {
                    path.push(first);
                }
                vec![format!("cycle: {}", path.join(" -> "))]
            }
            Error::ModuleNameCollision { first, second, .. } => {
                vec![
                    first.describe(),
                    second.describe(),
                    "wrap one of the two, or rename this package's own module".to_string(),
                ]
            }
            Error::ModuleNameMismatch {
                module,
                expected,
                move_is_taken,
                ..
            } => {
                let mut notes = Vec::new();
                // Offered only where the header it asks for can be written: a path that
                // is not a legal module name (`js.Basics`) names a module no header
                // parses as, so the file has to move and cannot stay.
                if is_legal_module_name(expected.as_str()) {
                    notes.push(format!(
                        "to keep the file where it is, declare `module {}`",
                        expected
                    ));
                }
                // Offered only where it is a way out: two files that declare one name,
                // or a file already at the destination, would be put back into the
                // collision this error sits beside.
                if !move_is_taken {
                    notes.push(format!(
                        "to keep the name, move the file to `{}`",
                        module.path_for_declared_name()
                    ));
                }
                notes
            }
            Error::ReservedModuleName { .. } => {
                vec!["it is one of the modules every package imports by default".to_string()]
            }
            _ => Vec::new(),
        }
    }

    /// A collision labels the file of each local module involved, the rejected one
    /// (`second`) as primary; a reserved name labels its own file. When exactly one
    /// of two files declaring one name has a path that gives it that name, the other
    /// is `second`, which [`visible_modules`] arranges. An origin that is not a file
    /// of this build — a dependency's module — gets no label.
    fn labels(&self) -> Vec<SpanLabel> {
        match self {
            Error::ModuleNameCollision {
                name,
                first,
                second,
                ..
            } => first
                .label(false, &format!("`{}` is first declared here", name))
                .into_iter()
                .chain(second.label(true, &format!("`{}` is declared again here", name)))
                .collect(),
            Error::ModuleNameMismatch {
                module, expected, ..
            } => module
                .label(
                    true,
                    &format!(
                        "this file's path names the module `{}`, not `{}`",
                        expected, module.module
                    ),
                )
                .into_iter()
                .collect(),
            Error::ReservedModuleName { module, .. } => module
                .label(true, &format!("`{}` is declared here", module.module))
                .into_iter()
                .collect(),
            _ => Vec::new(),
        }
    }
}

/// Whether `name` is spelled as a module header can spell a module's name: one or more
/// uppercase-initial identifiers, each pair joined by a `.`
/// ([*Packages and source layout*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#source-roots)).
///
/// The answer is the tokenizer's, not a second statement of what an identifier is: `name`
/// is read as source text, and is legal when it comes out as `UpperIdentifier`, `Dot`,
/// `UpperIdentifier`, … and nothing else, which is what the grammar's `QualTypeIdent` is
/// made of. The tokenizer drops whitespace and comments, so the tokens' spans must also
/// tile `name` end to end: a name with trailing whitespace or a comment (`"Foo "`,
/// `"Foo -- x"`) is not one, since a header written from it would declare `Foo`. A name
/// with a lowercase segment (`js.Basics`), an empty one, a space or a character that is no
/// part of an identifier is not legal either.
fn is_legal_module_name(name: &str) -> bool {
    let mut tokens = tokenizer::make_tokenizer(name);
    let mut expecting_segment = true;
    // Where the previous token ended: the next one has to start right there.
    let mut covered = 0usize;
    loop {
        match tokens.next() {
            None => return !expecting_segment && covered == name.len(),
            Some(Ok(spanned)) => {
                let fits = match spanned.value {
                    Token::UpperIdentifier(_) => expecting_segment,
                    Token::Dot => !expecting_segment,
                    _ => false,
                };
                if !fits || spanned.span.start.absolute.0 as usize != covered {
                    return false;
                }
                covered = spanned.span.end.absolute.0 as usize;
                expecting_segment = !expecting_segment;
            }
            Some(Err(_)) => return false,
        }
    }
}

/// Walk the build's manifests, starting from the root package, and hand back every
/// package in it — each one after the packages it depends on, so they can be compiled
/// in that order.
///
/// `root` is the directory holding `manifest`; `manifest` is already read and validated
/// by the caller, which is why the root package's own manifest errors are not among
/// what this can report.
///
/// The root package's `test-dependencies` are part of the build, and no other
/// package's are: a package listed there is available to that package's `tests/` and is
/// [not resolved by anyone depending on
/// it](https://francois.monniot.eu/zelkova-lang/spec/packages.html#test-dependencies). The rest of the rules apply to
/// the union of the two maps, so one version of each package and an acyclic graph are
/// settled once for the whole build rather than again when the tests are run.
///
/// A package reached through the root's `test-dependencies` may depend on the root
/// itself. That edge names the root's `src/`, which the graph counts apart from its
/// `tests/`, so it is not a cycle. The order handed back still ends with the root, after
/// such a package; putting the root's `src/` ahead of it is the build loop's job, since
/// only the build loop compiles the two roots apart.
///
/// Every failure is collected rather than returned at the first one: a build whose
/// manifests name three missing directories says so once.
pub fn resolve(root: &Path, manifest: Manifest) -> Result<Vec<ResolvedPackage>, Vec<Error>> {
    let mut resolver = Resolver {
        order: Vec::new(),
        resolved: HashMap::new(),
        errors: Vec::new(),
    };

    let root_package = ResolvedPackage {
        name: manifest.name.clone(),
        root: canonical_dir(root),
        manifest,
    };

    resolver.visit(root_package, true, false, &mut Vec::new());

    if resolver.errors.is_empty() {
        Ok(resolver.order)
    } else {
        Err(resolver.errors)
    }
}

/// The packages of `build` that nothing but a `test-dependencies` entry reaches.
///
/// [`resolve`] walks the union of the two maps whether or not the tests are being
/// compiled, because one version of each package and an acyclic graph are properties of
/// the whole build rather than of one entry point
/// ([*`test-dependencies`*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#test-dependencies)). What
/// comes back here is the other half of that: which of the packages it found are in the
/// build for the tests alone, so a build that did not ask for the tests can leave them
/// uncompiled instead of parsing, checking and reporting on a package it cannot import.
///
/// Reachability is followed through `dependencies` only, starting from `root`, so a
/// package reached through `test-dependencies` that depends on the root stays in this
/// set: nothing on the walk names it. A package written in both maps is not possible — the manifest rejects that — but a package
/// reached through both, as a `test-dependency` here and an ordinary dependency of
/// something else, is: it comes back out of this set, because an ordinary build needs it.
pub fn test_only_packages<'a>(
    build: &'a [ResolvedPackage],
    root: &'a PackageName,
) -> std::collections::HashSet<PackageName> {
    let by_name: HashMap<&PackageName, &ResolvedPackage> = build
        .iter()
        .map(|package| (&package.name, package))
        .collect();

    let mut reached: std::collections::HashSet<&PackageName> = std::collections::HashSet::new();
    let mut queue: Vec<&'a PackageName> = vec![root];
    while let Some(name) = queue.pop() {
        if !reached.insert(name) {
            continue;
        }
        if let Some(package) = by_name.get(name) {
            queue.extend(package.manifest.dependencies.keys());
        }
    }

    build
        .iter()
        .filter(|package| !reached.contains(&package.name))
        .map(|package| package.name.clone())
        .collect()
}

/// The directory as it will be compared against every other directory in the build.
///
/// Two entries reaching one package by different relative paths are the same package,
/// and `..` segments are what makes that common: `../acme-parser` from two siblings is
/// one directory. Canonicalizing is what makes them compare equal — and a path that
/// cannot be canonicalized (it does not exist yet) is kept as written, so the failure
/// is reported where the directory is actually read rather than here.
fn canonical_dir(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

struct Resolver {
    /// Every package resolved so far, in the order they can be compiled: a package is
    /// pushed only once every package it depends on already is.
    order: Vec<ResolvedPackage>,
    /// The directory each resolved package name was found in, which is what a second
    /// entry for that name is checked against.
    resolved: HashMap<PackageName, PathBuf>,
    errors: Vec<Error>,
}

impl Resolver {
    /// Resolve `package` and everything it depends on, appending each to `order`.
    ///
    /// `stack` is the chain of packages currently being visited, each with the
    /// directory it was found in. Meeting a name already on it is what stops the
    /// recursion — either because the chain closes on the same package, which is a
    /// cycle, or because it closes on a *different* package of the same name, which is
    /// one name given two sources. Either way the walk stops here rather than following
    /// the chain round forever.
    ///
    /// `with_test_dependencies` is true for the root package alone, because only that
    /// package's tests are ever compiled. A dependency's `test-dependencies` are none of
    /// this build's business and are not followed.
    ///
    /// `through_test_dependency` is true when the chain left the root through one of its
    /// `test-dependencies`. Such a chain meeting the root at the root's own directory has
    /// reached the root's `src/`, which is already being resolved, so it stops there
    /// without an error
    /// ([*`test-dependencies`*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#test-dependencies)). The
    /// root is always `stack[0]`, which is how it is told apart from any other package on
    /// the stack.
    ///
    /// The root's `dependencies` are all visited before its `test-dependencies`, and that
    /// order is what keeps the exemption to test-only chains. Every package the plain
    /// graph reaches is resolved by the time a test chain starts, so a test chain that
    /// meets one stops at the `resolved` check below instead of walking on to the root —
    /// and a plain chain that closes on the root has already been reported as a cycle.
    fn visit(
        &mut self,
        package: ResolvedPackage,
        with_test_dependencies: bool,
        through_test_dependency: bool,
        stack: &mut Vec<(PackageName, PathBuf)>,
    ) {
        if let Some(at) = stack.iter().position(|(name, _)| name == &package.name) {
            if stack[at].1 == package.root {
                if at == 0 && through_test_dependency {
                    return;
                }
                self.errors.push(Error::Cycle(
                    stack[at..].iter().map(|(name, _)| name.clone()).collect(),
                ));
            } else {
                self.errors.push(Error::ConflictingSources {
                    package: package.name.clone(),
                    first: stack[at].1.clone(),
                    second: package.root.clone(),
                });
            }
            return;
        }

        if let Some(previous) = self.resolved.get(&package.name) {
            if previous != &package.root {
                self.errors.push(Error::ConflictingSources {
                    package: package.name.clone(),
                    first: previous.clone(),
                    second: package.root.clone(),
                });
            }
            return;
        }

        stack.push((package.name.clone(), package.root.clone()));

        // Each map sorted, so that a build with two broken entries reports them in the
        // same order every run — a `HashMap`'s iteration order is not one a user should
        // see. `dependencies` first, then `test-dependencies`: see this function's doc
        // comment for why the order of the two maps matters.
        fn sorted(
            map: &HashMap<PackageName, super::manifest::Dependency>,
        ) -> Vec<(&PackageName, &Source)> {
            let mut entries: Vec<(&PackageName, &Source)> = map
                .iter()
                .map(|(name, dependency)| (name, &dependency.source))
                .collect();
            entries.sort_by(|left, right| left.0.as_str().cmp(right.0.as_str()));
            entries
        }

        let mut entries: Vec<(&PackageName, &Source, bool)> =
            sorted(&package.manifest.dependencies)
                .into_iter()
                .map(|(name, source)| (name, source, through_test_dependency))
                .collect();
        if with_test_dependencies {
            entries.extend(
                sorted(&package.manifest.test_dependencies)
                    .into_iter()
                    .map(|(name, source)| (name, source, true)),
            );
        }

        for (name, source, through_test_dependency) in entries {
            if let Some(dependency) = self.obtain(&package, name, source) {
                self.visit(dependency, false, through_test_dependency, stack);
            }
        }

        stack.pop();

        self.resolved
            .insert(package.name.clone(), package.root.clone());
        self.order.push(package);
    }

    /// Read the package one dependency entry names, or report why it could not be.
    ///
    /// `None` means the entry produced an error, which is already recorded: resolution
    /// carries on with the rest of the build rather than stopping, so one unreachable
    /// directory does not hide the next.
    fn obtain(
        &mut self,
        dependent: &ResolvedPackage,
        name: &PackageName,
        source: &Source,
    ) -> Option<ResolvedPackage> {
        let manifest_path = dependent.manifest_path();

        let path = match source {
            // A `path` is relative to the manifest that names it
            // (`docs/spec/packages.md#where-a-dependency-comes-from`).
            Source::Path { path } => dependent.root.join(path),
            Source::Git { .. } => {
                self.errors.push(Error::UnsupportedSource {
                    manifest_path,
                    package: name.clone(),
                });
                return None;
            }
        };

        let path = match std::fs::canonicalize(&path) {
            Ok(path) => path,
            Err(err) => {
                self.errors.push(Error::SourceUnreachable {
                    manifest_path,
                    package: name.clone(),
                    path,
                    message: err.to_string(),
                });
                return None;
            }
        };

        let manifest = match super::manifest::load(&path) {
            Ok(manifest) => manifest,
            Err(errors) => {
                self.errors
                    .extend(errors.into_iter().map(|error| Error::Manifest {
                        package: name.clone(),
                        error,
                    }));
                return None;
            }
        };

        // The key is the package's identity for the whole build, so a package answering
        // to another name is refused rather than being taken under the name that was
        // asked for — the namespace a dependent derives from the key would otherwise
        // name modules this package has never heard of.
        if &manifest.name != name {
            self.errors.push(Error::NameMismatch {
                manifest_path,
                expected: name.clone(),
                declared: manifest.name.clone(),
                path,
            });
            return None;
        }

        Some(ResolvedPackage {
            name: manifest.name.clone(),
            root: path,
            manifest,
        })
    }
}

/// Every module name the package being compiled can import, and what each one names.
///
/// The map holds one entry per *spelling*: the package's own modules under their own
/// names, a wrapped dependency's under `<Namespace>.<module>`, and an unwrapped
/// dependency's under their own names. That is the whole of what an `import` can
/// reach — [*Imports across a package
/// boundary*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#imports-across-a-package-boundary) — and
/// a module has exactly one spelling in it, never two.
///
/// A name claimed twice, a local module whose declared name is not the one its file's
/// path gives it, and a local module named after a default import are errors, and no
/// map comes back, because there is no coherent answer to give the modules about to be
/// compiled. Every one is reported, not just the first.
pub fn visible_modules(
    package: &ResolvedPackage,
    local_modules: &[LocalModule],
    dependencies: &[DependencyModules<'_>],
) -> Result<HashMap<Name, ModuleOrigin>, Vec<Error>> {
    let mut names: HashMap<Name, ModuleOrigin> = HashMap::new();
    let mut errors = Vec::new();

    let mut claim =
        |name: Name, origin: ModuleOrigin, errors: &mut Vec<Error>| match names.get(&name) {
            Some(first) => errors.push(Error::ModuleNameCollision {
                package: package.name.clone(),
                name,
                first: first.clone(),
                second: origin,
            }),
            None => {
                names.insert(name, origin);
            }
        };

    // The package's own modules first, so that a collision between one of them and a
    // dependency's reads with the local module as the name already claimed. Within one
    // name, a module whose declared name is its path's name is claimed before one that
    // is not: the first is the name's legitimate holder, so the collision's primary
    // label lands on the file that has to change. The sort is stable, so two modules
    // equal on both keys — both matching their paths, or neither — keep the order they
    // were given: `src/` before `tests/`, which is the order a collision between the
    // two roots reads best in.
    let mut local: Vec<&LocalModule> = local_modules.iter().collect();
    local.sort_by(|left, right| {
        left.name
            .as_str()
            .cmp(right.name.as_str())
            .then_with(|| (right.name == right.path_name).cmp(&(left.name == left.path_name)))
    });
    for module in local {
        let origin = ModuleOrigin {
            package: package.name.clone(),
            version: package.manifest.version.clone(),
            module: module.name.clone(),
            kind: OriginKind::Local {
                file: module.file.clone(),
                file_id: module.file_id,
            },
        };

        // A declared name that is not the path's name is reported and the module is
        // still claimed under it, below: the header is what every other phase calls the
        // module by, and a clash the mismatch causes is true whichever of the two is
        // changed.
        if module.name != module.path_name {
            let move_is_taken = local_modules
                .iter()
                .any(|other| other.file_id != module.file_id && other.name == module.name);
            errors.push(Error::ModuleNameMismatch {
                package: package.name.clone(),
                module: origin.clone(),
                expected: module.path_name.clone(),
                move_is_taken,
            });
        }

        // The eight default imports' names are `zelkova-core`'s alone
        // (`docs/spec/packages.md#zelkova-core-is-a-dependency-of-every-package`):
        // reported here, ahead of any collision, and not claimed — a build that
        // also contains `zelkova-core` then finds this spelling unclaimed and
        // reports no `ModuleNameCollision` on top of it.
        if !package.name.is_core() && default_imports::is_default(&module.name) {
            errors.push(Error::ReservedModuleName {
                package: package.name.clone(),
                module: origin,
            });
            continue;
        }

        claim(module.name.clone(), origin, &mut errors);
    }

    let mut dependencies: Vec<&DependencyModules<'_>> = dependencies.iter().collect();
    dependencies.sort_by(|left, right| left.package.name.as_str().cmp(right.package.name.as_str()));

    for dependency in dependencies {
        let unwrapped = dependency.package.seen_unwrapped(dependency.wrapped);
        let namespace = dependency.package.name.namespace();

        let mut modules: Vec<&Name> = dependency.modules.iter().collect();
        modules.sort_by(|left, right| left.as_str().cmp(right.as_str()));

        for module in modules {
            let (spelling, kind) = if unwrapped {
                (module.clone(), OriginKind::Unwrapped)
            } else {
                (
                    module.clone().qualify_with(namespace.to_string()),
                    OriginKind::Namespaced,
                )
            };

            claim(
                spelling,
                ModuleOrigin {
                    package: dependency.package.name.clone(),
                    version: dependency.package.manifest.version.clone(),
                    module: module.clone(),
                    kind,
                },
                &mut errors,
            );
        }
    }

    if errors.is_empty() {
        Ok(names)
    } else {
        Err(errors)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::manifest::Dependency;

    fn version(major: u64) -> Version {
        Version {
            major,
            minor: 0,
            patch: 0,
        }
    }

    fn package(name: &str, dependencies: Vec<(&str, bool)>) -> ResolvedPackage {
        let dependencies = dependencies
            .into_iter()
            .map(|(name, wrapped)| {
                (
                    PackageName::new(name).unwrap(),
                    Dependency {
                        source: Source::Path {
                            path: format!("../{}", name),
                        },
                        wrapped,
                    },
                )
            })
            .collect();

        ResolvedPackage {
            name: PackageName::new(name).unwrap(),
            root: PathBuf::from("/tmp").join(name),
            manifest: Manifest {
                name: PackageName::new(name).unwrap(),
                version: version(1),
                main: None,
                private_modules: vec![],
                dependencies,
                test_dependencies: HashMap::new(),
            },
        }
    }

    /// The same package, with `names` written in its `test-dependencies`. What the
    /// entries say does not matter to `test_only_packages`, which follows
    /// `dependencies` alone — they are here so the manifest reads the way the one
    /// `resolve` walked did.
    fn with_test_dependencies(mut package: ResolvedPackage, names: Vec<&str>) -> ResolvedPackage {
        package.manifest.test_dependencies = names
            .into_iter()
            .map(|name| {
                (
                    PackageName::new(name).unwrap(),
                    Dependency {
                        source: Source::Path {
                            path: format!("../{}", name),
                        },
                        wrapped: true,
                    },
                )
            })
            .collect();
        package
    }

    /// A package the root reaches only through `test-dependencies` is in the build for
    /// the tests alone. One that an ordinary `dependencies` chain also reaches is not,
    /// whichever map named it first — an ordinary build needs it.
    ///
    /// Mutation-checked by seeding the walk with every package of the build rather than
    /// with the root: the first assertion then comes back empty.
    #[test]
    fn a_package_only_the_test_dependencies_reach_is_test_only() {
        let root = with_test_dependencies(
            package("todo", vec![("acme-widgets", true)]),
            vec!["acme-expect"],
        );
        let widgets = package("acme-widgets", vec![]);
        let expect = package("acme-expect", vec![]);

        let build = vec![widgets, expect, root.clone()];
        let test_only = test_only_packages(&build, &root.name);

        let expected: std::collections::HashSet<PackageName> =
            std::iter::once(PackageName::new("acme-expect").unwrap()).collect();
        assert_eq!(test_only, expected);

        // The same build, with the ordinary dependency reaching `acme-expect` too.
        let widgets = package("acme-widgets", vec![("acme-expect", true)]);
        let expect = package("acme-expect", vec![]);
        let build = vec![expect, widgets, root.clone()];

        assert!(test_only_packages(&build, &root.name).is_empty());
    }

    /// The package's own modules, as `visible_modules` takes them: a name and the file
    /// it was declared in. The file is only ever read back out of a collision note.
    fn local(modules: &[&str]) -> Vec<LocalModule> {
        modules
            .iter()
            .enumerate()
            .map(|(index, name)| LocalModule {
                name: Name::new(*name),
                path_name: Name::new(*name),
                file: format!("src/{}.zel", name),
                file_id: SourceFileId::for_test(index),
            })
            .collect()
    }

    /// `ERR-27`: of two local modules declaring one name, the one whose path gives it
    /// that name is claimed first, whichever order the files are handed over in — the
    /// walk's order is the filesystem's, so the sort has to hold for both. The other is
    /// the collision's `second`.
    ///
    /// Mutation-checked by sorting on declared name alone: the slice with the
    /// mismatched module first then claims it first, and the assertion goes red on that
    /// slice. The other slice is already in the right order, so it is the pair that
    /// pins the key; reversing the key goes red on both.
    #[test]
    fn a_collision_claims_the_module_that_matches_its_path_first() {
        let todo = package("todo", vec![]);
        let matching = LocalModule {
            name: Name::new("Same"),
            path_name: Name::new("Same"),
            file: "src/Same.zel".to_string(),
            file_id: SourceFileId::for_test(0),
        };
        let mismatched = LocalModule {
            name: Name::new("Same"),
            path_name: Name::new("Other"),
            file: "src/Other.zel".to_string(),
            file_id: SourceFileId::for_test(1),
        };

        for modules in [
            [matching.clone(), mismatched.clone()],
            [mismatched.clone(), matching.clone()],
        ] {
            let errors = visible_modules(&todo, &modules, &[])
                .expect_err("two modules declare `Same`, and one is in the wrong file");

            let (first, second) = errors
                .iter()
                .find_map(|error| match error {
                    Error::ModuleNameCollision { first, second, .. } => Some((first, second)),
                    _ => None,
                })
                .expect("the collision is reported");
            assert_eq!(
                first.kind,
                OriginKind::Local {
                    file: "src/Same.zel".to_string(),
                    file_id: matching.file_id
                },
                "got {:?}",
                errors
            );
            assert_eq!(
                second.kind,
                OriginKind::Local {
                    file: "src/Other.zel".to_string(),
                    file_id: mismatched.file_id
                },
                "got {:?}",
                errors
            );
        }
    }

    fn dependency<'a>(
        package: &'a ResolvedPackage,
        wrapped: bool,
        modules: &[&str],
    ) -> DependencyModules<'a> {
        DependencyModules {
            package,
            wrapped,
            modules: modules.iter().map(|m| Name::new(*m)).collect(),
        }
    }

    /// A wrapped dependency's modules are reachable only under its namespace, and an
    /// unwrapped one's only under their own names. Both halves matter: a module has
    /// exactly one spelling in any file.
    ///
    /// Mutation-checked by ignoring `unwrapped` in `visible_modules` and always
    /// qualifying: the `Size` lookup for the unwrapped dependency goes red.
    #[test]
    fn a_dependency_is_named_through_its_namespace_unless_unwrapped() {
        let widgets = package("acme-widgets", vec![]);
        let todo = package("todo", vec![]);

        let wrapped = visible_modules(
            &todo,
            &local(&["Model"]),
            &[dependency(&widgets, true, &["Size", "Style.Dark"])],
        )
        .expect("no collision");

        assert!(wrapped.contains_key(&Name::new("AcmeWidgets.Size")));
        assert!(wrapped.contains_key(&Name::new("AcmeWidgets.Style.Dark")));
        assert!(!wrapped.contains_key(&Name::new("Size")));
        assert!(wrapped.contains_key(&Name::new("Model")));

        let unwrapped = visible_modules(
            &todo,
            &local(&["Model"]),
            &[dependency(&widgets, false, &["Size", "Style.Dark"])],
        )
        .expect("no collision");

        assert!(unwrapped.contains_key(&Name::new("Size")));
        assert!(unwrapped.contains_key(&Name::new("Style.Dark")));
        assert!(!unwrapped.contains_key(&Name::new("AcmeWidgets.Size")));
    }

    /// `zelkova-core` is seen unwrapped whatever the entry naming it says, which is
    /// what keeps `Basics` spelled `Basics`.
    ///
    /// Mutation-checked by dropping the `CORE_PACKAGE` arm of `seen_unwrapped`:
    /// `Basics` is then only reachable as `ZelkovaCore.Basics`.
    #[test]
    fn core_is_unwrapped_whatever_its_entry_says() {
        let core = package("zelkova-core", vec![]);
        let todo = package("todo", vec![]);

        let names = visible_modules(&todo, &[], &[dependency(&core, true, &["Basics"])])
            .expect("no collision");

        assert!(names.contains_key(&Name::new("Basics")));
        assert!(!names.contains_key(&Name::new("ZelkovaCore.Basics")));
    }

    /// Two unwrapped dependencies claiming one name is an error naming both packages,
    /// and so is an unwrapped dependency claiming a local module's name.
    ///
    /// Mutation-checked by making `claim` overwrite instead of reporting: both
    /// `expect_err` calls then come back `Ok`.
    #[test]
    fn a_name_claimed_twice_names_both_packages() {
        let widgets = package("acme-widgets", vec![]);
        let ui = package("fmonniot-ui", vec![]);
        let todo = package("todo", vec![]);

        let errors = visible_modules(
            &todo,
            &[],
            &[
                dependency(&widgets, false, &["Size"]),
                dependency(&ui, false, &["Size"]),
            ],
        )
        .expect_err("both dependencies claim `Size`");

        assert_eq!(errors.len(), 1, "got {:?}", errors);
        let notes = errors[0].notes();
        assert!(
            errors[0].message().contains("`Size`") && errors[0].message().contains("`todo`"),
            "got {:?}",
            errors[0].message()
        );
        assert!(
            notes.iter().any(|n| n.contains("acme-widgets"))
                && notes.iter().any(|n| n.contains("fmonniot-ui")),
            "both packages must be named, got {:?}",
            notes
        );

        let errors = visible_modules(
            &todo,
            &local(&["Size"]),
            &[dependency(&widgets, false, &["Size"])],
        )
        .expect_err("the local module and the dependency both claim `Size`");

        assert_eq!(errors.len(), 1, "got {:?}", errors);
        let notes = errors[0].notes();
        assert!(
            notes.iter().any(|n| n.contains("a module of this package")),
            "the local module must be named as one, got {:?}",
            notes
        );
    }

    /// Two *wrapped* dependencies cannot collide, whatever they contain — that is what
    /// the namespace is for.
    #[test]
    fn two_wrapped_dependencies_never_collide() {
        let widgets = package("acme-widgets", vec![]);
        let ui = package("fmonniot-ui", vec![]);
        let todo = package("todo", vec![]);

        let names = visible_modules(
            &todo,
            &local(&["Size"]),
            &[
                dependency(&widgets, true, &["Size"]),
                dependency(&ui, true, &["Size"]),
            ],
        )
        .expect("wrapped dependencies keep out of each other's way");

        assert!(names.contains_key(&Name::new("Size")));
        assert!(names.contains_key(&Name::new("AcmeWidgets.Size")));
        assert!(names.contains_key(&Name::new("FmonniotUi.Size")));
    }

    /// The eight default imports' names are `zelkova-core`'s alone: `zelkova-core`
    /// declaring `List` is claimed like any other local module, and a package of any
    /// other name declaring it is reported as `ReservedModuleName` instead of being
    /// claimed.
    ///
    /// Mutation-checked by dropping the `is_core` check ahead of `claim` in
    /// `visible_modules`'s local-module loop: `acme-widgets` then claims `List`
    /// instead of being reported for it, and the second `expect_err` panics.
    #[test]
    fn only_core_may_declare_a_default_imports_name() {
        let core = package("zelkova-core", vec![]);
        let names =
            visible_modules(&core, &local(&["List"]), &[]).expect("zelkova-core may declare List");
        assert!(names.contains_key(&Name::new("List")));

        let widgets = package("acme-widgets", vec![]);
        let errors = visible_modules(&widgets, &local(&["List"]), &[])
            .expect_err("a package other than zelkova-core may not declare List");

        assert_eq!(errors.len(), 1, "got {:?}", errors);
        match &errors[0] {
            Error::ReservedModuleName { package, module } => {
                assert_eq!(package.as_str(), "acme-widgets");
                assert_eq!(module.module.as_str(), "List");
            }
            other => panic!("expected ReservedModuleName, got {:?}", other),
        }
    }

    /// A collision between two local modules labels both files, the rejected one as the
    /// primary label, each at byte 0 of the file `LocalModule::file_id` names.
    ///
    /// Mutation-checked by deleting `labels`' `ModuleNameCollision` arm: the label list
    /// is then empty and the length assertion goes red.
    #[test]
    fn a_collision_between_local_modules_labels_both_files() {
        let widgets = package("acme-widgets", vec![]);
        let mut modules = local(&["Size", "Size"]);
        modules[0].file = "src/Size.zel".to_string();
        modules[1].file = "tests/Size.zel".to_string();

        let errors = visible_modules(&widgets, &modules, &[])
            .expect_err("`Size` is declared under both roots");
        assert_eq!(errors.len(), 1, "got {:?}", errors);

        let labels = errors[0].labels();
        assert_eq!(labels.len(), 2, "got {:?}", labels);

        let zero = Span {
            start: BytePos(0),
            end: BytePos(0),
        };
        assert!(labels.iter().all(|label| label.span == zero));
        assert_eq!(
            labels
                .iter()
                .map(|label| (label.file, label.primary))
                .collect::<Vec<_>>(),
            vec![
                (Some(SourceFileId::for_test(0)), false),
                (Some(SourceFileId::for_test(1)), true),
            ],
            "the first claimant is secondary and the rejected one primary"
        );
    }

    /// A collision between a local module and a dependency's labels only the local half:
    /// the dependency's module is a public interface, not a file this build parsed.
    ///
    /// Mutation-checked by labelling `second` alone in `labels`' collision arm: the local
    /// module is the first claimant here, so no label is left and the length assertion
    /// goes red.
    #[test]
    fn a_collision_with_a_dependency_labels_only_the_local_module() {
        let widgets = package("acme-widgets", vec![]);
        let size = package("acme-size", vec![]);

        let errors = visible_modules(
            &widgets,
            &local(&["Size"]),
            &[dependency(&size, false, &["Size"])],
        )
        .expect_err("an unwrapped dependency's `Size` is the local `Size`");
        assert_eq!(errors.len(), 1, "got {:?}", errors);

        let labels = errors[0].labels();
        assert_eq!(labels.len(), 1, "got {:?}", labels);
        assert_eq!(labels[0].file, Some(SourceFileId::for_test(0)));
        assert!(!labels[0].primary, "the local module was claimed first");
    }

    /// A reserved name labels the file that declares it, at byte 0.
    ///
    /// Mutation-checked by deleting `labels`' `ReservedModuleName` arm: the label list is
    /// then empty and the length assertion goes red.
    #[test]
    fn a_reserved_module_name_labels_its_file() {
        let widgets = package("acme-widgets", vec![]);

        let errors = visible_modules(&widgets, &local(&["Model", "List"]), &[])
            .expect_err("`List` is reserved for `zelkova-core`");
        assert_eq!(errors.len(), 1, "got {:?}", errors);

        let labels = errors[0].labels();
        assert_eq!(labels.len(), 1, "got {:?}", labels);
        assert_eq!(labels[0].file, Some(SourceFileId::for_test(1)));
        assert!(labels[0].primary);
        assert_eq!(
            labels[0].span,
            Span {
                start: BytePos(0),
                end: BytePos(0)
            }
        );
    }

    /// A module name is `Upper(.Upper)*`, as a header spells it: what the
    /// `ModuleNameMismatch` note offering `declare `module X`` is gated on.
    ///
    /// Mutation-checked by making `is_legal_module_name` always `true` (the lowercase,
    /// empty and malformed cases go red), always `false` (the first loop goes red), and by
    /// dropping the span checks (the trailing-trivia cases go red).
    #[test]
    fn a_module_name_is_uppercase_initial_segments_joined_by_dots() {
        for legal in ["Main", "Sub.Thing", "A.B.C", "Model2", "Ünïcode.Thing"] {
            assert!(is_legal_module_name(legal), "{:?} is legal", legal);
        }
        for illegal in [
            "",
            "js.Basics",
            "Sub.thing",
            "main",
            ".Main",
            "Main.",
            "Sub..Thing",
            "Sub Thing",
            "Sub-Thing",
            "2Main",
            "Sub.Thing.zel.bak!",
            "Foo ",
            " Foo",
            "Foo\n",
            "Foo -- x",
            "Foo.Bar ",
            "{- x -}Foo",
        ] {
            assert!(!is_legal_module_name(illegal), "{:?} is not", illegal);
        }
    }
}
