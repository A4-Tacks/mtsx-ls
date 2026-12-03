use std::{collections::HashSet, time::SystemTime};

use line_column::span::Span;
use lsp_types::{DiagnosticSeverity, InsertTextFormat};
use syntax::{AstNode, AstToken, Direction, NodeOrToken, SyntaxKind, SyntaxNode, SyntaxToken, T, TextRange, TextSize, ast::{self, Or}};
use defs::*;

mod defs;
mod actions;

pub struct Tracer {
    pub trace: bool,
    start_at: SystemTime,
    name: &'static str,
}

impl Tracer {
    pub fn new(name: &'static str) -> Self {
        Tracer { trace: false, start_at: SystemTime::now(), name }
    }

    pub fn trace(&self, s: impl std::fmt::Display) {
        if !self.trace {
            return;
        }
        let now = SystemTime::now()
            .duration_since(self.start_at)
            .unwrap_or_else(|_| std::time::Duration::from_secs(0));
        let now = now.as_secs_f64();
        let args = format_args!("{now:010.5} {s}\n");
        eprint!("{args}");
        let mut log = std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(format!("{}.log", self.name))
            .expect("cannot open log file");
        let _ = std::io::Write::write_fmt(&mut log, args);
    }
}

fn lsp_pos(span: &Span) -> lsp_types::Position {
    let (line, column) = span.line_column_ucs2();
    lsp_types::Position { line: line-1, character: column-1 }
}

fn lsp_range(span: &Span) -> lsp_types::Range {
    lsp_types::Range { start: lsp_pos(span), end: lsp_pos(&span.end()) }
}

pub fn srv_index(src: &str, pos: lsp_types::Position) -> TextSize {
    let index = line_column::index_ucs2(src, pos.line+1, pos.character+1);
    TextSize::new(index.try_into().unwrap_or(u32::MAX))
}

pub fn diagnostics(file: &str) -> Vec<lsp_types::Diagnostic> {
    let span = Span::new_full(file);
    let mut analysis = Analysis::new(span);
    analysis.collect_diagnostics();
    analysis.diagnostics()
}

pub fn completions(file: &str, at: lsp_types::Position, tracer: &Tracer) -> Vec<lsp_types::CompletionItem> {
    let index = srv_index(file, at);
    let for_complete = [
        &file[TextRange::up_to(index)],
        COMPLETE_MARKER,
        &file[TextRange::new(index, TextSize::of(file))],
    ].concat();
    let span = Span::new_full(for_complete);
    let analysis = Analysis::new(span);
    let cover_range = TextRange::at(index, TextSize::of(COMPLETE_MARKER));
    analysis.completions(cover_range, tracer)
}

pub fn hover_doc(file: &str, at: lsp_types::Position) -> Option<(String, lsp_types::Range)> {
    let index = srv_index(file, at);
    let span = Span::new_full(file);
    let analysis = Analysis::new(span);
    let cover_range = TextRange::empty(index);
    analysis.hover_doc(cover_range)
        .map(|(doc, sym)| {
            (doc, lsp_range(&analysis.source.slice(sym.range)))
        })
        .or_else(|| analysis.hover_doc_token(cover_range))
}

pub fn goto_define(file: &str, at: lsp_types::Position) -> Option<lsp_types::Range> {
    let index = srv_index(file, at);
    let span = Span::new_full(file);
    let analysis = Analysis::new(span);
    let cover_range = TextRange::empty(index);
    analysis.goto_define(cover_range).map(|sym| {
        lsp_range(&analysis.source.slice(sym.range))
    })
}

pub fn references(file: &str, at: lsp_types::Position) -> Option<Vec<lsp_types::Range>> {
    let index = srv_index(file, at);
    let span = Span::new_full(file);
    let analysis = Analysis::new(span);
    let cover_range = TextRange::empty(index);
    analysis.references(cover_range).map(|ranges| {
        ranges.into_iter().map(|sym| {
            lsp_range(&analysis.source.slice(sym.range))
        }).collect()
    })
}

pub fn rename(file: &str, at: lsp_types::Position, new_name: String) -> Option<Vec<lsp_types::TextEdit>> {
    let index = srv_index(file, at);
    let span = Span::new_full(file);
    let analysis = Analysis::new(span);
    let cover_range = TextRange::empty(index);
    let ranges = analysis
        .references(cover_range)?;
    let new_text = new_name.trim_matches('"');
    Some(ranges.into_iter().map(|sym| {
        let range = lsp_range(&analysis.source.slice(sym.range));
        lsp_types::TextEdit { range, new_text: new_text.to_owned() }
    }).collect())
}

pub fn code_action(file: &str, range: lsp_types::Range) -> Option<Vec<ActionResult>> {
    let start = srv_index(file, range.start);
    let end = srv_index(file, range.end);
    let cover_range = TextRange::new(start, end);
    let span = Span::new_full(file);
    let analysis = Analysis::new(span);
    analysis.code_action(cover_range)
}

pub struct ActionResult {
    pub title: String,
    pub edits: Vec<lsp_types::TextEdit>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Location {
    Manifest,
    Styles,
    Syntax,
    CommentDef,
    Defines,
    IncludeRegex,
    IncludeMatcher,
    IncludeLanguage,
    VarGroupRef,
    VarGroupDef,
    Color,
    Value,
    Group,
    BuiltinMatcher,
    BuiltinFormatter,
    BuiltinShrinker,
    Boolean,
    Pattern,
    Disabled,
}

struct Analysis {
    source: Span,
    root: ast::SourceFile,
    diagnostics: Vec<(Span, String)>,
}

impl Analysis {
    fn new(source: Span) -> Self {
        let (source_file, diagnostics) = syntax::parse_file(source.clone());

        Self {
            source,
            root: source_file,
            diagnostics,
        }
    }

    fn error(&mut self, range: TextRange, msg: impl std::fmt::Display) {
        self.diagnostics.push((self.source.create(range), msg.to_string()));
    }

    fn element(&self, at: TextRange) -> NodeOrToken<SyntaxNode, SyntaxToken> {
        let elem = self.root.syntax().covering_element(at);
        if let NodeOrToken::Token(t) = &elem
            && (t.kind().is_trivia() || t.kind().is_open_delim())
            && t.text_range().end() == at.start()
            && at.is_empty()
            && at.end() < self.root.syntax().text_range().end()
            && let Some(next_token) = t.next_token()
        {
            next_token.into()
        } else {
            elem
        }
    }

    fn location(&self, node: &SyntaxNode) -> Location {
        fn include_analysis(p: &ast::Pair) -> Location {
            let is_langs = p.syntax().parent().and_then(ast::Table::cast)
                .and_then(|it| ast::Pair::cast(it.syntax().parent()?))
                .and_then(|it| it.key()?.into_ident())
                .is_some_and(|it| it.text() == "childrenSyntax");
            if is_langs {
                Location::IncludeLanguage
            } else {
                Location::IncludeMatcher
            }
        }
        if ast::Export::can_cast(node.kind()) {
            return Location::VarGroupDef;
        }

        node.ancestors()
            .filter_map(Or::<Or<ast::Pair, ast::Item>, Or<ast::Call, ast::Table>>::cast)
            .find_map(|it| Some(match it {
                Or::A(Or::A(p)) => match p.key()? {
                    ast::Key::NUMBER(_) => match p.value() {
                        Some(ast::Value::Table(_)) => Location::Value,
                        _ => Location::Color,
                    },
                    ast::Key::IDENT(name) => match name.text() {
                        "contains" => Location::Value,
                        "comment" => Location::CommentDef,
                        "styles" => Location::Styles,
                        "colors" => Location::Styles,
                        "style" => Location::Color,
                        "color" => Location::Color,
                        "childrenStyle" => Location::Color,
                        "missingStyle" => Location::Color,
                        "name" => Location::Disabled,
                        "defines" => Location::Defines,
                        "match" => Location::Pattern,
                        "start" | "end" => Location::Value,
                        "include" => include_analysis(&p),
                        "group" => Location::Group,
                        "builtin" => Location::BuiltinMatcher,
                        "codeFormatter" => Location::BuiltinFormatter,
                        "codeShrinker" => Location::BuiltinShrinker,
                        "hide" | "recordAllGroups" | "matchEndFirst" |
                        "mustMatchEnd" | "ignoreCase" | "insertSpace" |
                        "addToContains" => Location::Boolean,
                        _ => return None,
                    },
                },
                Or::A(Or::B(item)) => {
                    let assoc = item.assoc()?;
                    if !assoc.syntax().text_range().contains_range(node.text_range()) {
                        return None;
                    }
                    match item.sep()?.kind() {
                        T![:] if def::is_regex(&assoc) => Location::Pattern,
                        T![:] => Location::Value,
                        T![>] => Location::Color,
                        _ => return None,
                    }
                },
                Or::B(Or::A(call)) => {
                    if let Some(name) = call.name() {
                        match name.syntax().text() {
                            "include" => Location::IncludeRegex,
                            "var" => Location::VarGroupRef,
                            _ => Location::Disabled,
                        }
                    } else {
                        Location::Disabled
                    }
                },
                Or::B(Or::B(table)) => {
                    if table.syntax().parent().and_then(ast::SourceFile::cast).is_some() {
                        Location::Manifest
                    } else if let Some(pair) = table.syntax().parent().and_then(ast::Pair::cast)
                        && let Some(key) = pair.key().and_then(ast::Key::into_ident)
                    {
                        match key.text() {
                            "comment" => Location::CommentDef,
                            "childrenSyntax" => Location::Syntax,
                            _ => Location::Value,
                        }
                    } else {
                        Location::Value
                    }
                },
            }))
            .unwrap_or(Location::Disabled)
    }

    fn diagnostics(&self) -> Vec<lsp_types::Diagnostic> {
        self.diagnostics
            .iter()
            .map(|(span, lint)| (lsp_range(span), lint))
            .map(|(range, lint)| lsp_types::Diagnostic {
                range,
                message: lint.replace('$', "$$"),
                severity: Some(DiagnosticSeverity::ERROR),
                ..Default::default()
            })
            .collect()
    }

    fn completions(&self, at: TextRange, tracer: &Tracer) -> Vec<lsp_types::CompletionItem> {
        let elem = self.element(at);
        let loc = match &elem {
            NodeOrToken::Node(node) => self.location(node),
            NodeOrToken::Token(t) => self.location(&t.parent().unwrap()),
        };
        tracer.trace(format_args!("complete location: {loc:?}"));
        let ws = {
            if let NodeOrToken::Token(tok) = &elem
                && tok.kind() == SyntaxKind::IDENT
                && let Some(prev_token) = tok.prev_token()
                && matches!(prev_token.kind(), T![:] | T![>])
            {
                " "
            } else {
                ""
            }
        };
        let make_item = |label: &str, mut snip: &str, detail: &str| {
            if let Some(tok) = elem.as_token() {
                let text = tok.text();
                let side = ['"', '#', '<', '>'];
                if text.starts_with(side) && snip.starts_with(&text[..1]) {
                    snip = &snip[1..]
                }
                if text.ends_with(side) && snip.ends_with(text.chars().next_back().unwrap()) {
                    snip = &snip[..snip.len()-1]
                }
            }
            lsp_types::CompletionItem {
                label: label.to_owned(),
                detail: Some(detail.to_owned()),
                insert_text: Some(format!("{ws}{snip}")),
                insert_text_format: Some(InsertTextFormat::SNIPPET),
                ..Default::default()
            }
        };
        match loc {
            Location::Manifest => {
                let manifest = self.root.table();
                MANIFEST_ATTRS.iter()
                    .filter(|(name, _)| retain_attrs(name, manifest.as_ref()))
                    .map(|(name, snip)| make_item(*name, *snip, ""))
                    .collect()
            },
            Location::BuiltinMatcher => {
                BUILTIN_MATCHERS.iter().map(|(name, detail)| {
                    make_item(*name, &format!("#{name}#"), *detail)
                }).collect()
            },
            Location::BuiltinFormatter => {
                BUILTIN_FORMATTERS.iter().map(|name| {
                    make_item(*name, &format!("#{name}#"), "")
                }).collect()
            },
            Location::BuiltinShrinker => {
                BUILTIN_SHINKERS.iter().map(|name| {
                    make_item(*name, &format!("#{name}#"), "")
                }).collect()
            },
            Location::Syntax => {
                let table = elem.ancestors().find_map(ast::Table::cast);
                SYNTAX_ATTRS.iter()
                    .filter(|_| elem.kind() != SyntaxKind::STRING)
                    .filter(|(name, _)| retain_attrs(name, table.as_ref()))
                    .map(|(name, snip)| make_item(*name, *snip, ""))
                    .collect()
            },
            Location::Color => {
                let user_colors = self.styles().map(|(name, qualifiers)| {
                    let mut range = name.token.text_range();
                    if let Some(last) = qualifiers.last() {
                        range = range.cover(last.syntax().text_range())
                    }
                    let def = &self.source.text()[range];
                    make_item(name.sym_text(), &name.token.to_string(), def)
                });
                let builtins = BUILTIN_COLORS.iter().map(|(name, lg, dk)| {
                    let detail = style_detail(name, lg, dk);
                    make_item(*name, &format!(r#""{name}""#), &detail)
                });
                let snippets = [
                    make_item("parseColor", &format!("\"parseColor($1)\""), &DOC.parse_color())
                ];
                user_colors.chain(builtins).chain(snippets).collect()
            },
            Location::Value => {
                let Some(container) = elem.ancestors().find_map(Or::<ast::Table, ast::Array>::cast) else {
                    return vec![];
                };
                let is_in_subvalue = {
                    elem.parent()
                        .and_then(ast::Literal::cast)
                        .and_then(|lit| {
                            let value = ast::Pair::cast(lit.syntax().parent()?)?.value()?;
                            Some(value.into_literal()? == lit)
                        })
                        .unwrap_or(false)
                };
                if let Or::A(table) = &container
                && !is_in_subvalue
                && let Some((_, schema)) = table.pairs()
                    .filter_map(|pair| pair.key()?.into_ident())
                    .find_map(|name| {
                        MATCHER_SCHEMA.iter().find(|((title, _), _)| *title == name.text())
                    })
                {
                    schema.iter()
                        .filter(|(name, _)| retain_attrs(name, Some(&table)))
                        .map(|(label, snip)| {
                            make_item(*label, *snip, "")
                        }).collect()
                } else {
                    MATCHER_SCHEMA.iter().map(|((label, snip), schema)| {
                        let snip = match &container {
                            Or::A(_) => if is_in_subvalue {
                                format!("{{{snip}}}")
                            } else {
                                snip.to_string()
                            },
                            Or::B(_array) => if schema.is_empty() {
                                format!("{{{snip}}}")
                            } else {
                                format!("{{\n\t{snip}\n}}")
                            },
                        };
                        make_item(*label, &snip, "")
                    }).collect()
                }
            },
            Location::Styles => vec![],
            Location::CommentDef => {
                let table = elem.ancestors().find_map(ast::Table::cast);
                COMMENT_DEFS.iter()
                    .filter(|(name, _)| retain_attrs(name, table.as_ref()))
                    .map(|(name, snip)| {
                        make_item(*name, *snip, "")
                    }).collect()
            },
            Location::Defines => vec![],
            Location::IncludeRegex => {
                self.defines()
                    .filter(|(_, value)| def::is_regex(value))
                    .map(|(name, value)| {
                        let detail = def_detail(&name, &value);
                        make_item(name.sym_text(), name.token.text(), &detail)
                    })
                    .collect()
            },
            Location::IncludeMatcher => {
                self.defines()
                    .filter(|(_, value)| def::is_matcher(value))
                    .map(|(name, value)| {
                        let detail = def_detail(&name, &value);
                        make_item(name.sym_text(), name.token.text(), &detail)
                    })
                    .collect()
            },
            Location::IncludeLanguage => {
                self.defines()
                    .filter(|(_, value)| def::is_langs(value))
                    .map(|(name, value)| {
                        let detail = def_detail(&name, &value);
                        make_item(name.sym_text(), name.token.text(), &detail)
                    })
                    .collect()
            },
            Location::VarGroupRef => {
                let table = elem.ancestors().find_map(ast::Table::cast);
                table.and_then(exports_of_end).and_then(|exports| {
                    exports
                        .map(|name| make_item(name.sym_text(), name.token.text(), ""))
                        .collect::<Vec<_>>()
                        .into()
                }).unwrap_or_default()
            },
            Location::VarGroupDef => vec![],
            Location::Group => {
                ["link", "linkAll", "select"].iter().map(|name| make_item(*name, *name, "")).collect()
            },
            Location::Boolean => {
                ["true", "false"].iter().map(|name| make_item(*name, *name, "")).collect()
            },
            Location::Pattern => {
                PATTERNS.iter().map(|(label, snip)| {
                    make_item(*label, *snip, "")
                }).collect()
            },
            Location::Disabled => vec![],
        }
    }

    fn hover_doc(&self, at: TextRange) -> Option<(String, SymId)> {
        let elem = self.element(at);
        let NodeOrToken::Token(tok) = &elem else { return None };

        if tok.kind() != SyntaxKind::STRING {
            return None;
        }

        let id = SymId::new(tok.clone());
        let loc = self.location(&tok.parent()?);
        let doc = match loc {
            Location::Manifest | Location::Styles | Location::CommentDef
            | Location::Defines | Location::Value | Location::Group
            | Location::BuiltinMatcher | Location::BuiltinFormatter
            | Location::BuiltinShrinker | Location::Boolean | Location::Pattern
            | Location::Syntax
            | Location::VarGroupRef | Location::VarGroupDef
            | Location::Disabled => return None,
            Location::IncludeRegex => {
                let (name, value) = self.defines().find(|(name, value)| {
                    id == name && def::is_regex(value)
                })?;
                def_detail(&name, &value)
            },
            Location::IncludeMatcher => {
                let (name, value) = self.defines().find(|(name, value)| {
                    id == name && def::is_matcher(value)
                })?;
                def_detail(&name, &value)
            },
            Location::IncludeLanguage => {
                let (name, value) = self.defines().find(|(name, value)| {
                    id == name && def::is_langs(value)
                })?;
                def_detail(&name, &value)
            },
            Location::Color => {
                self.styles()
                    .find(|(name, _)| id == name)
                    .map(|(name, qualifiers)| {
                        let mut range = name.token.text_range();
                        if let Some(last) = qualifiers.last() {
                            range = range.cover(last.syntax().text_range())
                        }
                        let def = &self.source.text()[range];
                        def.to_string()
                    })
                    .or_else(|| {
                        BUILTIN_COLORS.iter()
                            .find(|(name, _, _)| *name == id.sym_text())
                            .map(|(name, lg, dk)| {
                                style_detail(name, lg, dk)
                            })
                    })?
            },
        };
        Some((doc, SymId::new(tok.clone())))
    }

    fn hover_doc_token(&self, at: TextRange) -> Option<(String, lsp_types::Range)> {
        let elem = self.element(at);
        let NodeOrToken::Token(tok) = &elem else { return None };
        let mut query = tok.text();

        if query == "include" && tok.parent().and_then(ast::Call::cast).is_some() {
            query = "include()"
        }

        let (_, doc) = HARD_DOCS.iter().find(|(name, _)| *name == query)?;

        Some((doc.to_string(), lsp_range(&self.source.slice(tok.text_range()))))
    }

    fn goto_define(&self, at: TextRange) -> Option<SymId> {
        let elem = self.element(at);
        let NodeOrToken::Token(tok) = &elem else { return None };

        if tok.kind() != SyntaxKind::STRING {
            return None;
        }

        let id = SymId::new(tok.clone());
        let loc = self.location(&tok.parent()?);

        let found = match loc {
            Location::Manifest | Location::CommentDef | Location::Value | Location::Group
            | Location::BuiltinMatcher | Location::BuiltinFormatter | Location::BuiltinShrinker
            | Location::Boolean | Location::Pattern | Location::Syntax
            | Location::Disabled => return None,
            Location::IncludeRegex => {
                self.defines().find(|(name, value)| {
                    id == name && def::is_regex(value)
                })?.0
            },
            Location::IncludeMatcher => {
                self.defines().find(|(name, value)| {
                    id == name && def::is_matcher(value)
                })?.0
            },
            Location::IncludeLanguage => {
                self.defines().find(|(name, value)| {
                    id == name && def::is_langs(value)
                })?.0
            },
            Location::VarGroupRef => {
                elem.ancestors().find_map(ast::Table::cast)
                    .and_then(exports_of_end)?
                    .find(|target| target == id)?
            },
            Location::VarGroupDef => id,
            Location::Defines => {
                let def = tok.parent_ancestors().find_map(ast::Item::cast).and_then(|it| it.assoc());
                let def_kind = def.as_ref().map_or(def::ValueKind::Matcher, def::kind);
                self.defines().find(|(name, value)| {
                    id == name && def::kind(value) == def_kind
                })?.0
            },
            Location::Color | Location::Styles => {
                self.styles()
                    .find(|(name, _)| id == name)?
                    .0
            },
        };
        Some(found)
    }

    fn references(&self, at: TextRange) -> Option<Vec<SymId>> {
        let def_id = self.goto_define(at)?;
        let elem = self.element(def_id.token.text_range());
        let NodeOrToken::Token(def) = &elem else { return None };

        if def.kind() != SyntaxKind::STRING {
            return None;
        }
        let loc = self.location(&elem.ancestors().next()?);
        let assoc = def.parent()
            .and_then(ast::Literal::cast)
            .and_then(|it| it.syntax().parent().and_then(ast::Item::cast))
            .and_then(|it| it.assoc());

        let mut syms = match loc {
            Location::Styles => {
                self.root.syntax()
                    .descendants()
                    .filter_map(ast::Table::cast)
                    .flat_map(|table| table.get(|k| {
                        matches!(k, "style" | "color")
                            || k.chars().all(|ch| ch.is_ascii_digit())
                    }))
                    .filter_map(|value| value.into_literal()?.lit())
                    .chain(self.styles().flat_map(|(_, qualifiers)| qualifiers))
                    .filter_map(ast::Lit::into_string)
                    .map(SymId::new)
                    .filter(|it| it == def_id)
                    .collect()
            },
            Location::Defines if assoc.as_ref().is_some_and(def::is_matcher) => {
                self.root.syntax()
                    .descendants()
                    .filter_map(ast::Table::cast)
                    .flat_map(|table| table.get(|k| k == "include"))
                    .filter(|value| self.location(value.syntax()) == Location::IncludeMatcher)
                    .filter_map(|value| value.into_literal()?.lit()?.into_string())
                    .map(SymId::new)
                    .filter(|it| it == def_id)
                    .collect()
            },
            Location::Defines if assoc.as_ref().is_some_and(def::is_regex) => {
                self.root.syntax()
                    .descendants()
                    .filter_map(ast::Call::cast)
                    .filter_map(|call| {
                        (call.name()?.into_ident()?.text() == "include").then_some(call.string()?.into_string()?)
                    })
                    .map(SymId::new)
                    .filter(|it| it == def_id)
                    .collect()
            },
            Location::Defines if assoc.as_ref().is_some_and(def::is_langs) => {
                self.root.syntax()
                    .descendants()
                    .filter_map(ast::Table::cast)
                    .flat_map(|table| table.get(|k| k == "include"))
                    .filter(|value| self.location(value.syntax()) == Location::IncludeLanguage)
                    .filter_map(|value| value.into_literal()?.lit()?.into_string())
                    .map(SymId::new)
                    .filter(|it| it == def_id)
                    .collect()
            },
            Location::VarGroupRef | Location::VarGroupDef => {
                def_id.token.parent_ancestors().find_map(ast::Export::cast)
                    .and_then(vars_of)
                    .into_iter()
                    .flatten()
                    .filter(|it| it == def_id)
                    .collect()
            },
            _ => return None,
        };
        Vec::push(&mut syms, def_id);
        Some(syms)
    }

    fn code_action(&self, at: TextRange) -> Option<Vec<ActionResult>> {
        let elem = self.element(at);
        let actions = [
            ("Extract pattern to defines", actions::extract_pattern(self, elem.clone())),
            ("Extract matcher to defines", actions::extract_matcher(self, elem.clone())),
            ("Inline matcher from defines", actions::inline_matcher(self, elem.clone())),
            ("Inline pattern from defines", actions::inline_pattern(self, elem.clone())),
            ("Convert matcher to matcher list", actions::convert_matcher_list(self, elem.clone())),
        ];
        Some(actions.into_iter().filter_map(|(name, edits)| {
            ActionResult {
                title: name.to_owned(),
                edits: edits?.into_iter().map(|(range, new_text)| {
                    lsp_types::TextEdit { range: lsp_range(&self.source.slice(range)), new_text }
                }).collect(),
            }.into()
        }).collect())
    }

    fn get_manifest(&self, name: &str) -> Option<ast::Value> {
        self.root.table()?.get(|k| k == name).next()
    }

    fn styles(&self) -> impl Iterator<Item = (SymId, impl Iterator<Item = ast::Lit> + use<>)> + use<> {
        self.get_manifest("styles")
            .or_else(|| self.get_manifest("colors"))
            .and_then(ast::Value::into_array)
            .into_iter()
            .flat_map(|arr| arr.items())
            .filter_map(|it| Some((it.value()?.into_literal()?.lit()?.into_string()?, it)))
            .map(|(name, it)| {
                let members_qualifiers = it.syntax()
                    .siblings(Direction::Next)
                    .skip(1)
                    .filter_map(ast::Item::cast)
                    .take_while(|it| it.assoc().is_none())
                    .map_while(|it| it.value()?.into_literal()?.lit())
                    .take_while(|it| !matches!(it, ast::Lit::STRING(_)));
                let values = it.sep()
                    .filter(|it| it.kind() == T![>])
                    .into_iter()
                    .flat_map(move |_| it.assoc().into_iter().filter_map(|it| it.into_literal()?.lit()))
                    .chain(members_qualifiers);
                (SymId::new(name), values)
            })
    }

    fn defines(&self) -> impl Iterator<Item = (SymId, ast::Value)> + use<> {
        (|| {
            let ast::Value::Array(defines) = self.get_manifest("defines")? else { return None };
            Some(defines.items()
                .filter_map(|item| {
                    let key = item.value()?.into_literal()?.lit()?.into_string()?;
                    Some((SymId::new(key), item.assoc()?))
                }))
        })().into_iter().flatten()
    }

    fn collect_diagnostics(&mut self) -> Option<()> {
        self.check_duplicate_defs();
        self.root.syntax().descendants().for_each(|node| {
            self.check_duplicate_keys(&node);
        });
        Some(())
    }

    fn check_duplicate_keys(&mut self, node: &SyntaxNode) -> Option<()> {
        let table = ast::Table::cast(node.clone())?;
        let mut defined = HashSet::new();
        table.pairs()
            .filter_map(|it| match it.key()? {
                ast::Key::IDENT(it) => Some(it),
                ast::Key::NUMBER(_) => None,
            })
            .for_each(|name| {
                if !defined.insert(name.to_string())
                    && !ALLOW_DUP_KEYS.contains(&name.text())
                {
                    self.error(name.text_range(), format_args!(
                            "duplicate key: `{name}`"));
                }
            });
        Some(())
    }

    fn check_duplicate_defs(&mut self) {
        let mut defined = HashSet::new();
        for (sym, _) in self.defines() {
            if !defined.insert(sym.sym_text().to_string()) {
                self.error(sym.range, format_args!("define duplicate name: `{}`", sym.sym_text()));
            }
        }
        defined.clear();
        for (sym, _) in self.styles() {
            if !defined.insert(sym.sym_text().to_string()) {
                self.error(sym.range, format_args!("define duplicate name: `{}`", sym.sym_text()));
            }
        }
    }
}

#[derive(Debug)]
struct SymId {
    token: SyntaxToken,
    range: TextRange,
}
impl PartialEq for SymId {
    fn eq(&self, other: &Self) -> bool {
        self.sym_text() == other.sym_text()
    }
}
impl PartialEq<&Self> for SymId {
    fn eq(&self, other: &&Self) -> bool {
        self == *other
    }
}
impl PartialEq<SymId> for &SymId {
    fn eq(&self, other: &SymId) -> bool {
        *self == other
    }
}

impl SymId {
    fn new(token: SyntaxToken) -> Self {
        let (_, range) = extract_style(&token);
        Self { token, range }
    }

    fn sym_text(&self) -> &str {
        let offset = self.token.text_range().start();
        &self.token.text()[self.range - offset]
    }
}

fn extract_style(tok: &SyntaxToken) -> (&str, TextRange) {
    let mut range = tok.text_range();
    let mut text = tok.text();

    if tok.kind() != SyntaxKind::STRING {
        return (text, range);
    }

    macro_rules! eat_start {
        ($prefix:expr) => {
            if text.starts_with($prefix) {
                range = TextRange::new(range.start() + TextSize::of($prefix), range.end());
                text = &text[$prefix.len()..];
                true
            } else {
                false
            }
        };
    }
    macro_rules! eat_end {
        ($prefix:expr) => {
            if text.ends_with($prefix) {
                range = TextRange::new(range.start(), range.end() - TextSize::of($prefix));
                text = &text[..text.len()-$prefix.len()];
                true
            } else {
                false
            }
        };
    }

    eat_start!("\"");
    eat_end!("\"");

    if eat_start!("parseColor(") {
        while eat_end!(")") || eat_end!(",") || eat_end!(" ") {}

        if let Some((pre, _)) = text.rsplit_once(',') {
            eat_start!(pre);
            eat_start!(",");
            while eat_start!(" ") {}
        }
    }

    (text, range)
}

fn exports_of_end(table: ast::Table) -> Option<impl Iterator<Item = SymId>> {
    let in_pair = table.syntax().parent().and_then(ast::Pair::cast)?;
    let is_end = in_pair.key()?.into_ident()?.text() == "end";

    if !is_end {
        return None;
    }

    let region = in_pair.syntax().parent().and_then(ast::Table::cast)?;
    let ast::Value::Table(start) = region.get(|k| k == "start").next()? else { return None };
    let exports = start.exports()
        .filter_map(|it| it.name()?.into_string())
        .map(SymId::new);
    Some(exports)
}

fn vars_of(export: ast::Export) -> Option<impl Iterator<Item = SymId>> {
    let table = export.syntax().ancestors().find_map(ast::Table::cast)?;
    let in_pair = table.syntax().parent().and_then(ast::Pair::cast)?;
    let is_start = in_pair.key()?.into_ident()?.text() == "start";

    if !is_start {
        return None;
    }

    let region = in_pair.syntax().parent().and_then(ast::Table::cast)?;
    let ast::Value::Table(end) = region.get(|k| k == "end").next()? else { return None };
    let vars = end.syntax()
        .children()
        .filter_map(ast::Call::cast)
        .filter(|call| call.name().is_some_and(|name| name.syntax().text() == "var"))
        .filter_map(|call| call.string()?.into_string())
        .map(SymId::new);
    Some(vars)
}

#[test]
fn test_extract_style() {
    let datas = [
        (r#""foo"#, "foo"),
        (r#""foo""#, "foo"),
        (r#""parseColor(2, _, HEX, default)""#, "default"),
        (r#""parseColor(2, _, HEX, default )""#, "default"),
        (r#""parseColor(2, _, HEX, default , )""#, "default"),
    ];
    for (src, expect) in datas {
        let source = Span::new_full(format!("it {src}"));
        let (root, _) = syntax::parse_file(source.clone());
        let tok = root.syntax()
            .descendants_with_tokens()
            .find(|it| it.kind() == SyntaxKind::STRING)
            .unwrap()
            .into_token()
            .unwrap();
        assert_eq!(tok.text(), src);
        let extracted = extract_style(&tok);
        let out = source.slice(extracted.1);
        assert_eq!(out.text(), extracted.0);
        assert_eq!(out.text(), expect);
    }
}

mod def {
    use syntax::ast;

    pub fn is_matcher(value: &ast::Value) -> bool {
        matches!(value, ast::Value::Table(_) | ast::Value::Array(_))
            && !is_langs(value)
    }

    pub fn is_langs(value: &ast::Value) -> bool {
        matches!(value, ast::Value::Table(it) if it.maps().next().is_some())
    }

    pub fn is_regex(value: &ast::Value) -> bool {
        !matches!(value, ast::Value::Table(_) | ast::Value::Array(_))
    }

    pub fn kind(value: &ast::Value) -> ValueKind {
        if is_matcher(value) {
            ValueKind::Matcher
        } else if is_regex(value) {
            ValueKind::Regex
        } else if is_langs(value) {
            ValueKind::Langs
        } else {
            unreachable!()
        }
    }

    #[derive(Debug, Copy, Clone, Eq, PartialEq)]
    pub enum ValueKind {
        Matcher,
        Langs,
        Regex,
    }
}

fn def_detail(name: &SymId, value: &ast::Value) -> String {
    format!(
        "{}{}: {}",
        docs(&name),
        name.token,
        dedent(&value.to_string(), indent_spaces(value.syntax().clone()))
    )
}

fn retain_attrs(name: &str, table: Option<&ast::Table>) -> bool {
    if ALLOW_DUP_KEYS.contains(&name) {
        return true;
    }
    table.is_none_or(|table| {
        table.get(|it| it == name).next().is_none()
            && table.maps().all(|it| it.mappat()
                .is_some_and(|it| it.syntax().text() != name))
    })
}

fn style_detail(name: &str, lg: &str, dk: &str) -> String {
    let dname = format!("{name:?}");
    format!("{dname:<15}{lg}     {dk}")
}

fn docs(name: &SymId) -> String {
    (|| {
        let def = name.token.parent_ancestors().find_map(Or::<ast::Pair, ast::Item>::cast)?;

        let suf_docs = def.syntax()
            .siblings_with_tokens(Direction::Next)
            .skip(1)
            .map_while(NodeOrToken::into_token)
            .take_while(|it| it.kind() == SyntaxKind::WHITESPACE)
            .take_while(|it| !it.text().contains('\n'))
            .last()
            .into_iter()
            .flat_map(|it| it.siblings_with_tokens(Direction::Next).skip(1))
            .map_while(NodeOrToken::into_token)
            .take_while(|it| it.kind().is_trivia())
            ;

        let docs = def.syntax()
            .siblings_with_tokens(Direction::Prev)
            .skip(1)
            .map_while(NodeOrToken::into_token)
            .take_while(|it| it.kind().is_trivia())
            .chain(suf_docs)
            .filter(|it| it.kind() == SyntaxKind::COMMENT)
            .map(|it| format!("{it}\n"))
            .collect::<Vec<_>>();
        Some(String::from_iter(docs.into_iter().rev()))
    })().unwrap_or(String::new()).to_owned()
}

fn indent_spaces(node: impl Into<NodeOrToken<SyntaxNode, SyntaxToken>>) -> isize {
    let first = match node.into() {
        NodeOrToken::Node(n) => n.first_token(),
        NodeOrToken::Token(t) => Some(t),
    };
    fn get_indent(text: &str) -> usize {
        let (_, indent) = text.rsplit_once('\n').unwrap();
        indent.len()
    }
    std::iter::successors(first, |it| it.prev_token())
        .filter(|it| it.kind() == SyntaxKind::WHITESPACE)
        .find(|it| it.text().contains('\n'))
        .map_or(0, |tok| get_indent(tok.text()) as isize)
}

fn dedent(s: &str, spaces: isize) -> String {
    let Ok(spaces) = usize::try_from(spaces) else {
        let indent_spaces = usize::try_from(-spaces).unwrap();
        let indent_char = s.char_indices()
            .filter(|it| it.1 == '\n')
            .find_map(|(i, _)| s[i+1..].chars().next().filter(|it| matches!(it, ' ' | '\t')))
            .unwrap_or(' ');
        let indent_str = indent_char.encode_utf8(&mut [0])
            .repeat(indent_spaces);
        return s.replace('\n', &format!("\n{}", indent_str));
    };
    s.split_inclusive('\n')
        .map(|line| {
            let pure = line.trim_ascii_start();
            let indent = line.len() - pure.len();
            if indent < spaces {
                pure
            } else {
                &line[spaces..]
            }
        })
        .collect()
}

#[test]
fn test_dedent_indent() {
    let datas = [
        ("a", 2, "a"),
        ("  a", 2, "a"),
        ("    a", 2, "  a"),
        ("    a\n ", 2, "  a\n"),
        ("    a\n x", 2, "  a\nx"),
        ("a\n  b", -2, "a\n    b"),
        ("a\n\tb", -2, "a\n\t\t\tb"),
    ];

    for (src, level, expected) in datas {
        assert_eq!(dedent(src, level), expected, "{level}");
    }
}

#[cfg(test)]
mod tests {
    use expect_test::{Expect, expect};
    use syntax::TextSize;

    use super::*;

    #[track_caller]
    fn check_loc(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let mut actual = String::new();

        for src in [
            src.replacen("$0", "", 1),
            src.replacen("$0", COMPLETE_MARKER, 1),
        ] {
            let src = Span::new_full(src);
            let analysis = Analysis::new(src);
            let extra = if analysis.diagnostics.is_empty() { "" } else { &format!(" !{}", analysis.diagnostics.len()) };
            let element = analysis.element(TextRange::empty(TextSize::new(index.try_into().unwrap())));
            let node = match element {
                NodeOrToken::Node(n) => n,
                NodeOrToken::Token(t) => t.parent().unwrap(),
            };
            let loc = analysis.location(&node);

            if !actual.is_empty() {
                actual += ", ";
            }
            actual += &format!("{loc:?}{extra}");
        }
        expect.assert_eq(&actual);
    }

    #[track_caller]
    fn check(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let src = src.replacen("$0", "", 1);
        let src = Span::new_full(src);
        let pos = lsp_pos(&src.create(TextRange::empty(TextSize::new(index.try_into().unwrap()))));
        let completions = completions(src.source(), pos, &Tracer::new("test"));
        let completions = completions.iter().map(|item| {
            if let Some(detail) = &item.detail && !detail.is_empty() {
                format!("{:20}{detail:?}\n", item.label)
            } else {
                format!("{}\n", item.label)
            }
        }).collect::<String>();
        expect.assert_eq(&completions);
    }

    #[track_caller]
    fn check_hover(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let src = src.replacen("$0", "", 1);
        let src = Span::new_full(src);
        let pos = lsp_pos(&src.create(TextRange::empty(TextSize::new(index.try_into().unwrap()))));
        let (hover, _) = hover_doc(src.source(), pos).expect("hover is none");
        expect.assert_eq(&format!("{hover}\n"));
    }

    #[track_caller]
    fn check_complete(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let src = src.replacen("$0", "", 1);
        let src = Span::new_full(src);
        let pos = lsp_pos(&src.create(TextRange::empty(TextSize::new(index.try_into().unwrap()))));
        let completions = completions(src.source(), pos, &Tracer::new("test"));
        let width = completions.iter().map(|it| it.label.len()).max()
            .unwrap_or(0).max(19)+1;
        let completions = completions.iter().map(|item| {
            let text = item.insert_text.as_deref().unwrap_or(&item.label);
            format!("{:width$}{text:?}\n", item.label)
        }).collect::<String>();
        expect.assert_eq(&completions);
    }

    fn pos_mark(start: lsp_types::Position, src: &Span) -> String {
        let line = start.line+1;
        let column = start.character+1;
        let preview = src.text().lines().nth(start.line as usize).unwrap().trim();
        let mark = format!("{line}:{column}");
        format!("{mark:<7} {preview}")
    }

    #[track_caller]
    fn check_goto_define(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let src = src.replacen("$0", "", 1);
        let src = Span::new_full(src);
        let pos = lsp_pos(&src.create(TextRange::empty(TextSize::new(index.try_into().unwrap()))));
        let lsp_types::Range { start, .. } = goto_define(src.source(), pos).expect("hover is none");
        expect.assert_eq(&pos_mark(start, &src));
    }

    #[track_caller]
    fn check_references(src: &str, expect: Expect) {
        let index = src.find("$0").expect("must a `$0`");
        let src = src.replacen("$0", "", 1);
        let src = Span::new_full(src);
        let pos = lsp_pos(&src.create(TextRange::empty(TextSize::new(index.try_into().unwrap()))));
        let refs = references(src.source(), pos).expect("references is none");
        let refs = refs.into_iter()
            .map(|lsp_types::Range { start, .. }| { pos_mark(start, &src) + "\n" })
            .collect::<String>();
        expect.assert_eq(&refs);
    }

    #[test]
    fn test_location() {
        check_loc(
            r#"{$0}"#,
            expect!["Manifest, Manifest !1"],
        );
        check_loc(
            r#"{name: [$0]}"#,
            expect!["Disabled, Disabled"],
        );
        check_loc(
            r#"{styles: [$0]}"#,
            expect!["Styles, Styles"],
        );
        check_loc(
            r#"{styles: ["red" > $0]}"#,
            expect!["Styles !1, Color"],
        );
        check_loc(
            r#"{comment: {$0}}"#,
            expect!["CommentDef, CommentDef !1"],
        );
        check_loc(
            r#"{contains: [{childrenSyntax: {$0}}]}"#,
            expect!["Syntax, Syntax !1"],
        );
        check_loc(
            r#"{contains: [$0]}"#,
            expect!["Value, Value"],
        );
        check_loc(
            r#"{contains: [{$0}]}"#,
            expect!["Value, Value !1"],
        );
        check_loc(
            r#"{contains: [{start: /foo/$0}]}"#,
            expect!["Value, Value !1"],
        );
        check_loc(
            r#"{contains: [{match: /foo/$0}]}"#,
            expect!["Pattern, Pattern !1"],
        );
        check_loc(
            r#"{contains: [{match: /foo/+$0}]}"#,
            expect!["Pattern !1, Pattern"],
        );
        check_loc(
            r#"{contains: [{match: $0+/foo/}]}"#,
            expect!["Pattern !1, Pattern"],
        );
        check_loc(
            r#"{contains: [{match: /foo/, 0:""$0}]}"#,
            expect!["Color, Color !1"],
        );
        check_loc(
            r#"{contains: [{match: /foo/, 0:$0}]}"#,
            expect!["Color !1, Color"],
        );
        check_loc(
            r#"{contains: [{start: {match: ""}, color:$0}]}"#,
            expect!["Color !1, Color"],
        );
        check_loc(
            r#"{contains: [{start: {match: ""}, childrenStyle:$0}]}"#,
            expect!["Color !1, Color"],
        );
        check_loc(
            r#"{contains: [{start: {match: ""}, missingStyle:$0}]}"#,
            expect!["Color !1, Color"],
        );
        check_loc(
            r#"{contains: [{builtin: $0}]}"#,
            expect!["Value !1, BuiltinMatcher"],
        );
        check_loc(
            r#"{contains: [{builtin: #$0}]}"#,
            expect!["BuiltinMatcher, BuiltinMatcher"],
        );
        check_loc(
            r#"{codeFormatter: $0}"#,
            expect!["Manifest !1, BuiltinFormatter"],
        );
        check_loc(
            r#"{contains: [{match: include($0)}]}"#,
            expect!["IncludeRegex, IncludeRegex !1"],
        );
        check_loc(
            r#"{contains: [{match: include("$0")}]}"#,
            expect!["IncludeRegex, IncludeRegex"],
        );
        check_loc(
            r#"{contains: [{include: $0}]}"#,
            expect!["Value !1, IncludeMatcher"],
        );
        check_loc(
            r#"{contains: [{childrenSyntax: {capture: 1, include: $0}}]}"#,
            expect!["Syntax !1, IncludeLanguage"],
        );
        check_loc(
            r#"{contains: [{match: keywordsToRegex("$0")}]}"#,
            expect!["Disabled, Disabled"],
        );
        check_loc(
            r#"{defines: [$0]}"#,
            expect!["Defines, Defines"],
        );
        check_loc(
            r#"{defines: ["x": {$0}]}"#,
            expect!["Value, Value !1"],
        );
        check_loc(
            r#"{defines: ["x": {x:$0}]}"#,
            expect!["Value !1, Value"],
        );
        check_loc(
            r#"{defines: ["x": [$0]]}"#,
            expect!["Value, Value"],
        );
        check_loc(
            r#"{defines: ["x": $0]}"#,
            expect!["Defines !1, Pattern"],
        );
    }

    #[test]
    fn test_completions() {
        check(r#"{$0}"#, expect![[r#"
            name
            hide
            ignoreCase
            styles
            comment
            bracketPairs
            lineBackground
            defines
            contains
            codeFormatter
            codeShrinker
        "#]]);
        check(r#"{comment: {$0}}"#, expect![[r#"
            startsWith
            endsWith
            insertSpace
            addToContains
        "#]]);
        check(r#"$0"#, expect![""]);
        check(r#"{name: $0}"#, expect![]);
        check(r#"{name: [$0]}"#, expect![""]);
    }

    #[test]
    fn test_completions_dedup() {
        check(r#"{
            name: ["rust", ".rs"]
            hide: false
            comment: {startsWith: "//"}
            $0
        }"#, expect![[r#"
            ignoreCase
            styles
            comment
            bracketPairs
            lineBackground
            defines
            contains
            codeFormatter
            codeShrinker
        "#]]);
        check(r#"{
            name: ["rust", ".rs"]
            hide: false
            comment: {startsWith: "//", endsWith: "||" $0}
        }"#, expect![[r#"
            insertSpace
            addToContains
        "#]]);
        check(r#"{
            contains: [
                {
                    start: {match: /x/}
                    end: {match: /y/}
                    matchEndFirst: true
                    $0
                }
            ]
        }"#, expect![[r#"
            style
            childrenStyle
            missingStyle
            childrenSyntax
            endPriority
            mustMatchEnd
            contains
        "#]]);
    }

    #[test]
    fn test_trim_complete_sides() {
        check_complete(
            r#"{
                contains: [
                    {0: $0}
                ]
            }"#,
            expect![[r#"
                default             "\"default\""
                string              "\"string\""
                strEscape           "\"strEscape\""
                comment             "\"comment\""
                meta                "\"meta\""
                number              "\"number\""
                keyword             "\"keyword\""
                keyword2            "\"keyword2\""
                constant            "\"constant\""
                type                "\"type\""
                label               "\"label\""
                variable            "\"variable\""
                operator            "\"operator\""
                propKey             "\"propKey\""
                propVal             "\"propVal\""
                tagName             "\"tagName\""
                attrName            "\"attrName\""
                namespace           "\"namespace\""
                error               "\"error\""
                parseColor          "\"parseColor($1)\""
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {0: "$0"}
                ]
            }"#,
            expect![[r#"
                default             "default"
                string              "string"
                strEscape           "strEscape"
                comment             "comment"
                meta                "meta"
                number              "number"
                keyword             "keyword"
                keyword2            "keyword2"
                constant            "constant"
                type                "type"
                label               "label"
                variable            "variable"
                operator            "operator"
                propKey             "propKey"
                propVal             "propVal"
                tagName             "tagName"
                attrName            "attrName"
                namespace           "namespace"
                error               "error"
                parseColor          "parseColor($1)"
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {0:"$0"}
                ]
            }"#,
            expect![[r#"
                default             "default"
                string              "string"
                strEscape           "strEscape"
                comment             "comment"
                meta                "meta"
                number              "number"
                keyword             "keyword"
                keyword2            "keyword2"
                constant            "constant"
                type                "type"
                label               "label"
                variable            "variable"
                operator            "operator"
                propKey             "propKey"
                propVal             "propVal"
                tagName             "tagName"
                attrName            "attrName"
                namespace           "namespace"
                error               "error"
                parseColor          "parseColor($1)"
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {0: "def$0"}
                ]
            }"#,
            expect![[r#"
                default             "default"
                string              "string"
                strEscape           "strEscape"
                comment             "comment"
                meta                "meta"
                number              "number"
                keyword             "keyword"
                keyword2            "keyword2"
                constant            "constant"
                type                "type"
                label               "label"
                variable            "variable"
                operator            "operator"
                propKey             "propKey"
                propVal             "propVal"
                tagName             "tagName"
                attrName            "attrName"
                namespace           "namespace"
                error               "error"
                parseColor          "parseColor($1)"
            "#]],
        );
        check_complete(
            r#"{
                defines: [
                    "x": /foo/
                ]
                contains: [
                    {0: include($0)}
                ]
            }"#,
            expect![[r#"
                x                   "\"x\""
            "#]],
        );
        check_complete(
            r#"{
                defines: [
                    "x": /foo/
                ]
                contains: [
                    {0: include("$0")}
                ]
            }"#,
            expect![[r#"
                x                   "x"
            "#]],
        );
        check_complete(
            r#"{
                defines: [
                    "x": {match: /foo/}
                ]
                contains: [
                    {include: "$0"}
                ]
            }"#,
            expect![[r#"
                x                   "x"
            "#]],
        );
        check_complete(
            r#"{
                codeShrinker: $0
            }"#,
            expect![[r##"
                BUILT_IN_CSS_SHRINKER  "#BUILT_IN_CSS_SHRINKER#"
                BUILT_IN_HTML_SHRINKER "#BUILT_IN_HTML_SHRINKER#"
                BUILT_IN_JSON_SHRINKER "#BUILT_IN_JSON_SHRINKER#"
                BUILT_IN_JS_SHRINKER   "#BUILT_IN_JS_SHRINKER#"
            "##]],
        );
        check_complete(
            r#"{
                codeShrinker: #$0
            }"#,
            expect![[r#"
                BUILT_IN_CSS_SHRINKER  "BUILT_IN_CSS_SHRINKER#"
                BUILT_IN_HTML_SHRINKER "BUILT_IN_HTML_SHRINKER#"
                BUILT_IN_JSON_SHRINKER "BUILT_IN_JSON_SHRINKER#"
                BUILT_IN_JS_SHRINKER   "BUILT_IN_JS_SHRINKER#"
            "#]],
        );
        check_complete(
            r#"{
                codeShrinker: #$0#
            }"#,
            expect![[r#"
                BUILT_IN_CSS_SHRINKER  "BUILT_IN_CSS_SHRINKER"
                BUILT_IN_HTML_SHRINKER "BUILT_IN_HTML_SHRINKER"
                BUILT_IN_JSON_SHRINKER "BUILT_IN_JSON_SHRINKER"
                BUILT_IN_JS_SHRINKER   "BUILT_IN_JS_SHRINKER"
            "#]],
        );
    }

    #[test]
    fn test_fix_complete_whitespaces() {
        check_complete(
            r#"{
                contains: [
                    {0:$0}
                ]
            }"#,
            expect![[r#"
                default             " \"default\""
                string              " \"string\""
                strEscape           " \"strEscape\""
                comment             " \"comment\""
                meta                " \"meta\""
                number              " \"number\""
                keyword             " \"keyword\""
                keyword2            " \"keyword2\""
                constant            " \"constant\""
                type                " \"type\""
                label               " \"label\""
                variable            " \"variable\""
                operator            " \"operator\""
                propKey             " \"propKey\""
                propVal             " \"propVal\""
                tagName             " \"tagName\""
                attrName            " \"attrName\""
                namespace           " \"namespace\""
                error               " \"error\""
                parseColor          " \"parseColor($1)\""
            "#]],
        );
        check_complete(
            r#"{
                styles: [
                    "x" >$0
                ]
            }"#,
            expect![[r#"
                x                   " \"x\""
                default             " \"default\""
                string              " \"string\""
                strEscape           " \"strEscape\""
                comment             " \"comment\""
                meta                " \"meta\""
                number              " \"number\""
                keyword             " \"keyword\""
                keyword2            " \"keyword2\""
                constant            " \"constant\""
                type                " \"type\""
                label               " \"label\""
                variable            " \"variable\""
                operator            " \"operator\""
                propKey             " \"propKey\""
                propVal             " \"propVal\""
                tagName             " \"tagName\""
                attrName            " \"attrName\""
                namespace           " \"namespace\""
                error               " \"error\""
                parseColor          " \"parseColor($1)\""
            "#]],
        );
        check_complete(
            r#"{
                contains: [{match:$0}]
            }"#,
            expect![[r#"
                include             " include(\"$1\")"
                keywordsToRegex     " keywordsToRegex(\"$1\")"
            "#]],
        );
        check_complete(
            r#"{
                defines: ["x":{}]
                contains: [{include:$0}]
            }"#,
            expect![[r#"
                x                   " \"x\""
            "#]],
        );
    }

    #[test]
    fn test_complete_values() {
        check_complete(
            r#"{
                contains: [
                    $0
                ]
            }"#,
            expect![[r#"
                match               "{\n\tmatch: $0\n}"
                start               "{\n\tstart: $0\n}"
                group               "{\n\tgroup: $0\n}"
                number              "{\n\tnumber: \"$1\"\n}"
                builtin             "{builtin: #$1#}"
                include             "{include: \"$1\"}"
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {$0}
                ]
            }"#,
            expect![[r#"
                match               "match: $0"
                start               "start: $0"
                group               "group: $0"
                number              "number: \"$1\""
                builtin             "builtin: #$1#"
                include             "include: \"$1\""
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {start: $0}
                ]
            }"#,
            expect![[r#"
                match               "{match: $0}"
                start               "{start: $0}"
                group               "{group: $0}"
                number              "{number: \"$1\"}"
                builtin             "{builtin: #$1#}"
                include             "{include: \"$1\"}"
            "#]],
        );
    }

    #[test]
    fn test_complete_builtins() {
        check_complete(
            r#"{codeFormatter: $0}"#,
            expect![[r##"
                BUILT_IN_CSS_FORMATTER    "#BUILT_IN_CSS_FORMATTER#"
                BUILT_IN_HTML_FORMATTER   "#BUILT_IN_HTML_FORMATTER#"
                BUILT_IN_JAVA_FORMATTER   "#BUILT_IN_JAVA_FORMATTER#"
                BUILT_IN_JS_FORMATTER     "#BUILT_IN_JS_FORMATTER#"
                BUILT_IN_JSON_FORMATTER   "#BUILT_IN_JSON_FORMATTER#"
                BUILT_IN_XML_FORMATTER    "#BUILT_IN_XML_FORMATTER#"
                BUILT_IN_SMALI_FORMATTER  "#BUILT_IN_SMALI_FORMATTER#"
                BUILT_IN_LUA_FORMATTER    "#BUILT_IN_LUA_FORMATTER#"
                BUILT_IN_PYTHON_FORMATTER "#BUILT_IN_PYTHON_FORMATTER#"
                BUILT_IN_TS_FORMATTER     "#BUILT_IN_TS_FORMATTER#"
                BUILT_IN_MTSX_FORMATTER   "#BUILT_IN_MTSX_FORMATTER#"
            "##]],
        );
        check_complete(
            r#"{codeFormatter: #$0}"#,
            expect![[r#"
                BUILT_IN_CSS_FORMATTER    "BUILT_IN_CSS_FORMATTER#"
                BUILT_IN_HTML_FORMATTER   "BUILT_IN_HTML_FORMATTER#"
                BUILT_IN_JAVA_FORMATTER   "BUILT_IN_JAVA_FORMATTER#"
                BUILT_IN_JS_FORMATTER     "BUILT_IN_JS_FORMATTER#"
                BUILT_IN_JSON_FORMATTER   "BUILT_IN_JSON_FORMATTER#"
                BUILT_IN_XML_FORMATTER    "BUILT_IN_XML_FORMATTER#"
                BUILT_IN_SMALI_FORMATTER  "BUILT_IN_SMALI_FORMATTER#"
                BUILT_IN_LUA_FORMATTER    "BUILT_IN_LUA_FORMATTER#"
                BUILT_IN_PYTHON_FORMATTER "BUILT_IN_PYTHON_FORMATTER#"
                BUILT_IN_TS_FORMATTER     "BUILT_IN_TS_FORMATTER#"
                BUILT_IN_MTSX_FORMATTER   "BUILT_IN_MTSX_FORMATTER#"
            "#]],
        );
        check_complete(
            r#"{codeFormatter: #B$0}"#,
            expect![[r#"
                BUILT_IN_CSS_FORMATTER    "BUILT_IN_CSS_FORMATTER#"
                BUILT_IN_HTML_FORMATTER   "BUILT_IN_HTML_FORMATTER#"
                BUILT_IN_JAVA_FORMATTER   "BUILT_IN_JAVA_FORMATTER#"
                BUILT_IN_JS_FORMATTER     "BUILT_IN_JS_FORMATTER#"
                BUILT_IN_JSON_FORMATTER   "BUILT_IN_JSON_FORMATTER#"
                BUILT_IN_XML_FORMATTER    "BUILT_IN_XML_FORMATTER#"
                BUILT_IN_SMALI_FORMATTER  "BUILT_IN_SMALI_FORMATTER#"
                BUILT_IN_LUA_FORMATTER    "BUILT_IN_LUA_FORMATTER#"
                BUILT_IN_PYTHON_FORMATTER "BUILT_IN_PYTHON_FORMATTER#"
                BUILT_IN_TS_FORMATTER     "BUILT_IN_TS_FORMATTER#"
                BUILT_IN_MTSX_FORMATTER   "BUILT_IN_MTSX_FORMATTER#"
            "#]],
        );
        check_complete(
            r#"{codeFormatter: #BU$0}"#,
            expect![[r#"
                BUILT_IN_CSS_FORMATTER    "BUILT_IN_CSS_FORMATTER#"
                BUILT_IN_HTML_FORMATTER   "BUILT_IN_HTML_FORMATTER#"
                BUILT_IN_JAVA_FORMATTER   "BUILT_IN_JAVA_FORMATTER#"
                BUILT_IN_JS_FORMATTER     "BUILT_IN_JS_FORMATTER#"
                BUILT_IN_JSON_FORMATTER   "BUILT_IN_JSON_FORMATTER#"
                BUILT_IN_XML_FORMATTER    "BUILT_IN_XML_FORMATTER#"
                BUILT_IN_SMALI_FORMATTER  "BUILT_IN_SMALI_FORMATTER#"
                BUILT_IN_LUA_FORMATTER    "BUILT_IN_LUA_FORMATTER#"
                BUILT_IN_PYTHON_FORMATTER "BUILT_IN_PYTHON_FORMATTER#"
                BUILT_IN_TS_FORMATTER     "BUILT_IN_TS_FORMATTER#"
                BUILT_IN_MTSX_FORMATTER   "BUILT_IN_MTSX_FORMATTER#"
            "#]],
        );
    }

    #[test]
    fn test_complete_children_syntaxes() {
        check_complete(
            r#"{
                contains: [
                    {
                        start: {match: ""}
                        childrenSyntax: {
                            $0
                        }
                    }
                ]
            }"#,
            expect![[r#"
                capture             "capture: ${0:1}"
                include             "include: \"$1\""
                ignoreCase          "ignoreCase: ${0:false}"
                default             "default => \"$1\""
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {
                        start: {match: ""}
                        childrenSyntax: {
                            capture: 1
                            include: "langs"
                            $0
                            default => "mmm"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                include             "include: \"$1\""
                ignoreCase          "ignoreCase: ${0:false}"
            "#]],
        );
        check_complete(
            r#"{
                contains: [
                    {
                        start: {match: ""}
                        childrenSyntax: { default => "$0" }
                    }
                ]
            }"#,
            expect![],
        );
        check_complete(
            r#"{
                contains: [
                    {
                        start: {match: ""}
                        childrenSyntax: { "$0" }
                    }
                ]
            }"#,
            expect![],
        );
    }

    #[test]
    fn test_define_completion() {
        check(
            r#"{
                defines: [
                    "x": /a/
                    // docs
                    //
                    // ...
                    "y": /b/
                    "matcher": {match: /x/}
                    // xxx
                    "matcher1": {match: /x/}
                    "matcher2": [{match: /x/}]
                    "langs": {"a" => b}
                ]
                contains: [
                    {match: include("$0")}
                ]
            }"#,
            expect![[r#"
                x                   "\"x\": /a/"
                y                   "// docs\n//\n// ...\n\"y\": /b/"
            "#]],
        );
        check(
            r#"{
                defines: [
                    "x": /a/
                    // docs
                    //
                    // ...
                    "y": /b/
                    "matcher": {match: /x/}
                    // xxx
                    "matcher1": {match: /x/}
                    "matcher2": [{match: /x/}]
                    "langs": {"a" => b}
                ]
                contains: [
                    {include: "$0"}
                ]
            }"#,
            expect![[r#"
                matcher             "\"matcher\": {match: /x/}"
                matcher1            "// xxx\n\"matcher1\": {match: /x/}"
                matcher2            "\"matcher2\": [{match: /x/}]"
            "#]],
        );
        check(
            r#"{
                defines: [
                    // xxx
                    "x": {match: /a/} // foo
                ]
                contains: [
                    {include: "$0"}
                ]
            }"#,
            expect![[r#"
                x                   "// foo\n// xxx\n\"x\": {match: /a/}"
            "#]],
        );
        check(
            r#"{
                defines: [
                    "x": /a/
                    "matcher": {match: /x/}
                    // xxx
                    "langs": {a => b} // foo
                ]
                contains: [
                    {
                        start: {match: ""}
                        childrenSyntax: {
                            include: "$0"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                langs               "// foo\n// xxx\n\"langs\": {a => b}"
            "#]],
        );
    }

    #[test]
    fn test_var_ref_completion() {
        check(
            r#"{
                contains: [
                    {
                        start: {match: /(.)/ export: 1 => "foo"}
                        end: {match: var("$0")}
                    }
                ]
            }"#,
            expect![[r#"
                foo
            "#]],
        );
    }

    #[test]
    fn test_style_completion() {
        check(
            r#"{
                styles: [
                    "red", #ff0000#303030, #dd0000
                    "custom" > "red", @BI
                ]
                contains: [
                    {match: /x/, 0: $0}
                ]
            }"#,
            expect![[r#"
                red                 "\"red\", #ff0000#303030, #dd0000"
                custom              "\"custom\" > \"red\", @BI"
                default             "\"default\"      #000000     #A9B7C6"
                string              "\"string\"       #067D17     #6A8759"
                strEscape           "\"strEscape\"    #0037A6     #CC7832"
                comment             "\"comment\"      #8C8C8C     #808080"
                meta                "\"meta\"         #9E880D     #BBB529"
                number              "\"number\"       #1750EB     #6897BB"
                keyword             "\"keyword\"      #0033B3     #CC7832"
                keyword2            "\"keyword2\"     #800000     #AE8ABE"
                constant            "\"constant\"     #871094     #9876AA"
                type                "\"type\"         #808000     #808000"
                label               "\"label\"        #7050E0     #6080B0"
                variable            "\"variable\"     #1750EB     #58908A"
                operator            "\"operator\"     #205060     #508090"
                propKey             "\"propKey\"      #083080     #CC7832"
                propVal             "\"propVal\"      #067D17     #6A8759"
                tagName             "\"tagName\"      #0030B3     #E8BF6A"
                attrName            "\"attrName\"     #174AD4     #BABABA"
                namespace           "\"namespace\"    #871094     #9876AA"
                error               "\"error\"        #F50000     #BC3F3C"
                parseColor          "该功能用于根据 match 正则捕获组匹配的内容动态设置文本前景色和背景色\nparseColor 共有 4 个参数，分别是：\n    1. 前景色和 2. 背景色\n        可以是：匹配组序号、_、auto\n    3. 颜色数值格式\n        可以是：HEX、HEXA、RGB、HSL、HSV、RGBA、HSLA、HSVA、RGBX、XRGB\n    4. 基础风格\n        填写风格名称"
            "#]],
        );
        check(
            r#"{
                defines: [
                    "x": /a/
                    // docs
                    //
                    // ...
                    "y": /b/
                    "matcher": {match: /x/}
                    // xxx
                    "matcher1": {match: /x/}
                    "matcher2": [{match: /x/}]
                ]
                contains: [
                    {include: "$0"}
                ]
            }"#,
            expect![[r#"
                matcher             "\"matcher\": {match: /x/}"
                matcher1            "// xxx\n\"matcher1\": {match: /x/}"
                matcher2            "\"matcher2\": [{match: /x/}]"
            "#]],
        );
        check(
            r#"{
                defines: [
                    // xxx
                    "x": {match: /a/} // foo
                ]
                contains: [
                    {include: "$0"}
                ]
            }"#,
            expect![[r#"
                x                   "// foo\n// xxx\n\"x\": {match: /a/}"
            "#]],
        );
    }

    #[test]
    fn test_docs_indent() {
        check(
            r#"{
                defines: [
                    // docs
                    //   * docs
                    "y": {
                        match: /x/
                        0: "red"
                    }
                ]
                contains: [
                    {include: $0}
                ]
            }"#,
            expect![[r#"
                y                   "// docs\n//   * docs\n\"y\": {\n    match: /x/\n    0: \"red\"\n}"
            "#]],
        );
    }

    #[test]
    fn test_hover_docs() {
        check_hover(
            r#"{
                defines: [
                    // docs
                    //   * docs
                    "y": {
                        match: /x/
                        0: "red"
                    }
                ]
                contains: [
                    {include: "y$0"}
                ]
            }"#,
            expect![[r#"
                // docs
                //   * docs
                "y": {
                    match: /x/
                    0: "red"
                }
            "#]],
        );
        check_hover(
            r#"{
                defines: [
                    // docs
                    //   * docs
                    "y": /foo/
                ]
                contains: [
                    {match: include("y$0")}
                ]
            }"#,
            expect![[r#"
                // docs
                //   * docs
                "y": /foo/
            "#]],
        );
        check_hover(
            r#"{
                styles: [
                    "red" > "blue" @BI
                ]
                contains: [
                    {match: /a/, 0: "red$0"}
                ]
            }"#,
            expect![[r#"
                "red" > "blue" @BI
            "#]],
        );
        check_hover(
            r#"{
                styles: [
                    "red" > "blue" @BI
                    "hint" > "red$0"
                ]
            }"#,
            expect![[r#"
                "red" > "blue" @BI
            "#]],
        );
        check_hover(
            r#"{
                contains: [
                    {match: /a/, 0: "string$0"}
                ]
            }"#,
            expect![[r#"
                "string"       #067D17     #6A8759
            "#]],
        );
    }

    #[test]
    fn test_hover_hard_docs() {
        check_hover(
            r#"{
                $0contains: []
            }"#,
            expect![[r#"
                用于指定子匹配器
            "#]],
        );
        check_hover(
            r#"{
                contains: [{$0start: {match: /x/}}]
            }"#,
            expect![[r#"
                start-end 匹配器
                匹配头匹配器, 然后让子匹配器和尾匹配器竟争匹配
            "#]],
        );
        check_hover(
            r#"{
                contains: [{include$0: "foo"}]
            }"#,
            expect![[r#"
                include 匹配器
                引用匹配器, 可以互递归
            "#]],
        );
        check_hover(
            r#"{
                contains: [{match: $0include("foo")}]
            }"#,
            expect![[r#"
                include 函数
                将 defines: [] 块中的 "name": /regex/ 内联
            "#]],
        );
        check_hover(
            r#"{
                contains: [
                    {match: include("foo")} => $0FAIL
                ]
            }"#,
            expect![[r#"
                Fail 标记
                用于指定 contains 中的某个子匹配器匹配成功会使得整个 start-end 匹配器匹配失败。
            "#]],
        );
    }

    #[test]
    fn test_goto_define() {
        check_goto_define(
            r#"{
                defines: [
                    "a": /x/
                    "a": {match: /x/}
                ]
                contains: [
                    {include: "a$0"}
                ]
            }"#,
            expect![[r#"4:22    "a": {match: /x/}"#]],
        );
        check_goto_define(
            r#"{
                defines: [
                    "a": /x/
                    "a": {match: /x/}
                ]
                contains: [
                    {match: include("a$0")}
                ]
            }"#,
            expect![[r#"3:22    "a": /x/"#]],
        );
        check_goto_define(
            r#"{
                styles: [
                    "a" > "red"
                ]
                contains: [
                    {match: /x/ 0: "a$0"}
                ]
            }"#,
            expect![[r#"3:22    "a" > "red""#]],
        );
        check_goto_define(
            r#"{
                styles: [
                    "red" > "string"
                    "a" > "red$0"
                ]
            }"#,
            expect![[r#"3:22    "red" > "string""#]],
        );
        check_goto_define(
            r#"{
                styles: [
                    "$0red" > "string"
                ]
            }"#,
            expect![[r#"3:22    "red" > "string""#]],
        );
        check_goto_define(
            r#"{
                defines: [
                    "red": {"css" => ".css"}
                    "red": {match: /x/}
                    "$0red": /x/
                ]
            }"#,
            expect![[r#"5:22    "red": /x/"#]],
        );
        check_goto_define(
            r#"{
                defines: [
                    "red": {"css" => ".css"}
                    "red": /x/
                    "$0red": {match: /x/}
                ]
            }"#,
            expect![[r#"5:22    "red": {match: /x/}"#]],
        );
        check_goto_define(
            r#"{
                defines: [
                    "red": {match: /x/}
                    "red": /x/
                    "$0red": {"css" => ".css"}
                ]
            }"#,
            expect![[r#"5:22    "red": {"css" => ".css"}"#]],
        );
        check_goto_define(
            r#"{
                contains: [
                    {
                        start: {
                            match: /(.)(.)/
                            export: 1 => "foo"
                            export: 2 => "bar"
                        }
                        end: {match: var("foo$0")}
                    }
                ]
            }"#,
            expect![[r#"6:43    export: 1 => "foo""#]],
        );
    }

    #[test]
    fn test_goto_references() {
        check_references(
            r#"{
                styles: [
                    "a" > "red"
                    "x" > "a"
                ]
                defines: [
                    "a": /x/
                    $0"a": {match: /x/, 0: "a"}
                    "a": {"css" => ".css"}
                    "foo": {start: {match: /x/}, style: "a"}
                ]
                contains: [
                    {include: "a"}
                    {
                        start: {match: include("a")}
                        childrenSyntax: {
                            include: "a"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                13:32   {include: "a"}
                8:22    "a": {match: /x/, 0: "a"}
            "#]],
        );
        check_references(
            r#"{
                styles: [
                    "a" > "red"
                    "x" > "a"
                ]
                defines: [
                    $0"a": /x/
                    "a": {match: /x/, 0: "a"}
                    "a": {"css" => ".css"}
                    "foo": {start: {match: /x/}, style: "a"}
                ]
                contains: [
                    {include: "a"}
                    {
                        start: {match: include("a")}
                        childrenSyntax: {
                            include: "a"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                15:49   start: {match: include("a")}
                7:22    "a": /x/
            "#]],
        );
        check_references(
            r#"{
                styles: [
                    "a" > "red"
                    "x" > "a"
                ]
                defines: [
                    "a": /x/
                    "a": {match: /x/, 0: "a"}
                    $0"a": {"css" => ".css"}
                    "foo": {start: {match: /x/}, style: "a"}
                ]
                contains: [
                    {include: "a"}
                    {
                        start: {match: include("a")}
                        childrenSyntax: {
                            include: "a"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                17:39   include: "a"
                9:22    "a": {"css" => ".css"}
            "#]],
        );
        check_references(
            r#"{
                styles: [
                    $0"a" > "red"
                    "x" > "a"
                ]
                defines: [
                    "a": /x/
                    "a": {match: /x/, 0: "a"}
                    "a": {"css" => ".css"}
                    "foo": {start: {match: /x/}, style: "a"}
                ]
                contains: [
                    {include: "a"}
                    {
                        start: {match: include("a")}
                        childrenSyntax: {
                            include: "a"
                        }
                    }
                ]
            }"#,
            expect![[r#"
                8:43    "a": {match: /x/, 0: "a"}
                10:58   "foo": {start: {match: /x/}, style: "a"}
                4:28    "x" > "a"
                3:22    "a" > "red"
            "#]],
        );
        check_references(
            r#"{
                styles: [
                    $0"a" > "red"
                    "x" > "a"
                ]
                defines: [
                    "a": /x/
                    "a": {match: /x/, 0: "a"}
                    "a": {"css" => ".css"}
                    "foo": {start: {match: /x/}, style: "a"}
                    "bar": {start: {match: /x/}, style: "parseColor(a, a, a, a)"}
                ]
                contains: [
                    {include: "a"}
                    {match: include("a")}
                ]
            }"#,
            expect![[r#"
                8:43    "a": {match: /x/, 0: "a"}
                10:58   "foo": {start: {match: /x/}, style: "a"}
                11:78   "bar": {start: {match: /x/}, style: "parseColor(a, a, a, a)"}
                4:28    "x" > "a"
                3:22    "a" > "red"
            "#]],
        );
        check_references(
            r#"{
                contains: [
                    {
                        start: {
                            match: /(.)(.)/
                            export: 1 => "$0foo"
                            export: 2 => "bar"
                        }
                        end: {match: var("foo")}
                    }
                ]
            }"#,
            expect![[r#"
                6:43    export: 1 => "foo"
            "#]],
        );
    }

    #[test]
    fn test_diagnostics() {
        let src = dedent(r#"{
            name: ["Rust", ".rs"]
            hide: false
            hide: false
            comment: {startsWith: "//"}
            comment: {startsWith: "/*", endsWith: "*/"}
            styles: [
                "a" > "string"
                "a" > "number" @I
                "b" > "strEscape"
            ]
            defines: [
                "b": /x/
                "c": {match: /x/}
                "c": /y/
                "c": {"css" => ".css"}
                "d": /y/
                "d": /z/
            ]
        }"#, 8);
        let mut analysis = Analysis::new(Span::new_full(&src));
        analysis.collect_diagnostics();
        let linted = test_utils::apply_inline_lints(&src, analysis.diagnostics.into_iter().map(|(span, lint)| {
            (span.range(), lint)
        }).collect());
        expect![[r#"
            {
                name: ["Rust", ".rs"]
                hide: false
                hide: false
             // ^^^^ duplicate key: `hide`
                comment: {startsWith: "//"}
                comment: {startsWith: "/*", endsWith: "*/"}
                styles: [
                    "a" > "string"
                    "a" > "number" @I
                  // ^ define duplicate name: `a`
                    "b" > "strEscape"
                ]
                defines: [
                    "b": /x/
                    "c": {match: /x/}
                    "c": /y/
                  // ^ define duplicate name: `c`
                    "c": {"css" => ".css"}
                  // ^ define duplicate name: `c`
                    "d": /y/
                    "d": /z/
                  // ^ define duplicate name: `d`
                ]
            }"#]].assert_eq(&linted);
    }
}
