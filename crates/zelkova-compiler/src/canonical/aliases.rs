//! Type aliases, which canonicalization resolves away
//! ([*Type aliases*](https://francois.monniot.eu/zelkova-lang/spec/types.html#type-aliases)).
//!
//! An alias is an entry of the type namespace that holds the type it names
//! ([`TypeArity::alias`](super::environment::TypeArity)). `Type::from_parser_type` puts that
//! type in place of each use, the arguments substituted for the parameters, so no canonical
//! type names an alias and no later phase sees one. [`do_aliases`] registers a module's own,
//! each after the ones it names, which is why a registered body names no alias either.
//!
//! Expansion copies the body at every use. A chain of aliases each naming the one before it
//! twice therefore doubles at each step, and nothing here shares the copies or bounds them.

use super::environment::RootEnvironment;
use super::{Error, Type, without_restated};
use crate::name::Name;
use petgraph::algo::tarjan_scc;
use petgraph::graph::{DiGraph, NodeIndex};
use std::collections::{BTreeMap, HashMap, HashSet};
use zelkova_syntax::parser;
use zelkova_syntax::position::NodeSpan;

/// A `type alias` declaration that canonicalized.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeAlias {
    pub variables: Vec<Name>,
    /// The type the alias names, over [`variables`](Self::variables). It names no alias.
    pub tpe: Type,
    /// Where the `type alias` declaration was written.
    pub span: NodeSpan,
}

/// Where the first `type` or `type alias` declaration of each name of the module was
/// written. The two share one namespace, so this is the declaration of a name the module
/// keeps, and every later one is [`Error::TypeDeclaredTwice`].
pub(super) fn first_declarations(source: &parser::Module) -> HashMap<&Name, NodeSpan> {
    let mut declarations: Vec<(&Name, NodeSpan)> = source
        .types
        .iter()
        .map(|tpe| (&tpe.name, tpe.span))
        .chain(source.aliases.iter().map(|alias| (&alias.name, alias.span)))
        .collect();
    declarations.sort_by_key(|(_, span)| span.span().map(|span| span.start.0));

    let mut first = HashMap::new();
    for (name, span) in declarations {
        first.entry(name).or_insert(span);
    }
    first
}

/// Whether the `type` or `type alias` declaration of `name` written at `span` is the one
/// the module keeps, `first` being [`first_declarations`].
pub(super) fn is_first(first: &HashMap<&Name, NodeSpan>, name: &Name, span: NodeSpan) -> bool {
    first
        .get(name)
        .is_none_or(|kept| kept.span() == span.span())
}

/// What [`do_aliases`] made of a module's `type alias` declarations.
pub(super) struct Aliases {
    /// The ones that canonicalized, by name.
    pub aliases: HashMap<Name, TypeAlias>,
    /// Why the others did not, in the source order of their declarations.
    pub errors: Vec<Error>,
    /// Whether a name the module keeps is left out of the scope.
    pub failed: bool,
}

/// Register every `type alias` of the module in `env`, expanded. Every `type` of the
/// module has to be registered already.
///
/// An alias that failed is left out of the scope altogether, so a use of it finds no type,
/// which the caller, marking the scope incomplete, does not report a second time. `first`
/// is [`first_declarations`].
pub(super) fn do_aliases(
    env: &mut RootEnvironment,
    aliases: &[parser::TypeAlias],
    first: &HashMap<&Name, NodeSpan>,
) -> Aliases {
    // Each error with the source position of the declaration it is about, since the
    // aliases are read in dependency order.
    let mut errors: Vec<(usize, Error)> = Vec::new();
    let mut graph: DiGraph<usize, ()> = DiGraph::new();
    let mut nodes: HashMap<&Name, NodeIndex> = HashMap::new();

    for (index, alias) in aliases.iter().enumerate() {
        if let Some(kept) = first.get(&alias.name)
            && !is_first(first, &alias.name, alias.span)
        {
            errors.push((
                index,
                Error::TypeDeclaredTwice(alias.name.clone(), alias.span, *kept),
            ));
            continue;
        }
        // An import's entry under the name must not answer for an alias that fails; the
        // clash with it is reported by `import_clashes`.
        env.remove_type(&alias.name);
        nodes.insert(&alias.name, graph.add_node(index));
    }

    for node in graph.node_indices().collect::<Vec<_>>() {
        let mut named = Vec::new();
        named_types(&aliases[graph[node]].tpe, &mut named);
        for name in named {
            if let Some(target) = nodes.get(name) {
                graph.update_edge(node, *target, ());
            }
        }
    }

    let incomplete = env.is_incomplete();
    let mut canonical = HashMap::new();
    let mut failed: HashSet<NodeIndex> = HashSet::new();

    // `tarjan_scc` yields a component after every component it has an edge to.
    for component in tarjan_scc(&graph) {
        let node = component[0];
        if component.len() > 1 || graph.contains_edge(node, node) {
            failed.extend(component.iter().copied());
            let mut members: Vec<usize> = component.iter().map(|node| graph[*node]).collect();
            members.sort_unstable();
            errors.push((
                members[0],
                Error::RecursiveAlias(
                    members
                        .iter()
                        .map(|&index| (aliases[index].name.clone(), aliases[index].span))
                        .collect(),
                ),
            ));
            continue;
        }

        let index = graph[node];
        let alias = &aliases[index];
        let mut alias_errors: Vec<Error> = super::classes::written_variables(&alias.tpe)
            .into_iter()
            .filter(|variable| !alias.type_arguments.contains(variable))
            .map(|variable| {
                Error::AliasVariableUnbound(variable.clone(), alias.name.clone(), alias.tpe.span)
            })
            .collect();

        match Type::from_parser_type(env, &alias.tpe) {
            Ok(tpe) if alias_errors.is_empty() => {
                env.insert_alias(&alias.name, alias.type_arguments.clone(), tpe.clone());
                canonical.insert(
                    alias.name.clone(),
                    TypeAlias {
                        variables: alias.type_arguments.clone(),
                        tpe,
                        span: alias.span,
                    },
                );
                continue;
            }
            Ok(_) => {}
            Err(error) => alias_errors.insert(0, error),
        }

        // A name this one did not find may be an alias that has just failed.
        let restates = graph.neighbors(node).any(|named| failed.contains(&named));
        failed.insert(node);
        errors.extend(
            without_restated(alias_errors, incomplete || restates)
                .into_iter()
                .map(|error| (index, error)),
        );
    }

    errors.sort_by_key(|(index, _)| *index);
    Aliases {
        aliases: canonical,
        errors: errors.into_iter().map(|(_, error)| error).collect(),
        failed: !failed.is_empty(),
    }
}

/// Every name `tpe` applies, at any depth.
fn named_types<'a>(tpe: &'a parser::Type, into: &mut Vec<&'a Name>) {
    match &tpe.kind {
        parser::TypeKind::Unqualified(name, args) => {
            into.push(name);
            args.iter().for_each(|arg| named_types(arg, into));
        }
        parser::TypeKind::Arrow(param, result) => {
            named_types(param, into);
            named_types(result, into);
        }
        parser::TypeKind::Tuple(tuple) => {
            tuple.iter().for_each(|element| named_types(element, into))
        }
        parser::TypeKind::Record(fields) => fields
            .iter()
            .for_each(|field| named_types(&field.value, into)),
        parser::TypeKind::Variable(_) | parser::TypeKind::Unit => {}
    }
}

/// The body of an alias over `variables`, applied to `arguments`: each variable replaced
/// by the argument in its place, all at once. Every variable of an alias's body is one of
/// its parameters.
pub(super) fn expand(body: &Type, variables: &[Name], arguments: &[Type]) -> Type {
    let with = |tpe: &Type| expand(tpe, variables, arguments);
    match body {
        Type::Variable(name) => variables
            .iter()
            .position(|variable| variable == name)
            .and_then(|index| arguments.get(index))
            .unwrap_or(body)
            .clone(),
        Type::Type(name, args) => Type::Type(name.clone(), args.iter().map(with).collect()),
        Type::Record(fields) => Type::Record(
            fields
                .iter()
                .map(|(label, tpe)| (label.clone(), with(tpe)))
                .collect::<BTreeMap<_, _>>(),
        ),
        Type::Arrow(param, result) => Type::Arrow(Box::new(with(param)), Box::new(with(result))),
        Type::Tuple(tuple) => Type::Tuple(tuple.map(|element| with(element))),
        Type::Unit => Type::Unit,
    }
}
