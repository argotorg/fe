use async_lsp::lsp_types::{
    DiagnosticRelatedInformation, DiagnosticSeverity, NumberOrString, Position, SymbolKind,
};
use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity, Span},
};
use hir::{SpannedHirDb, hir_def::ItemKind, hir_def::scope_graph::ScopeId, span::LazySpan};
use rustc_hash::FxHashMap;
use tracing::error;

pub fn calculate_line_offsets(text: &str) -> Vec<usize> {
    let mut offsets = vec![0];
    for (i, b) in text.bytes().enumerate() {
        if b == b'\n' {
            offsets.push(i + 1);
        }
    }
    offsets
}

pub fn to_offset_from_position(position: Position, text: &str) -> parser::TextSize {
    let line_offsets: Vec<usize> = calculate_line_offsets(text);
    let line_index = position.line as usize;
    let line_start = line_offsets
        .get(line_index)
        .copied()
        .unwrap_or_else(|| line_offsets.last().copied().unwrap_or(0));
    let line_end = line_offsets
        .get(line_index.saturating_add(1))
        .map_or(text.len(), |offset| offset.saturating_sub(1));
    let line_text = &text[line_start..line_end];
    let character_offset = utf16_column_to_byte_offset(line_text, position.character as usize);

    parser::TextSize::from((line_start + character_offset).min(text.len()) as u32)
}

fn utf16_column_to_byte_offset(text: &str, utf16_column: usize) -> usize {
    let mut utf16_units = 0;

    for (byte_offset, ch) in text.char_indices() {
        if utf16_units >= utf16_column {
            return byte_offset;
        }

        let next_utf16_units = utf16_units + ch.len_utf16();
        if next_utf16_units > utf16_column {
            return byte_offset;
        }

        utf16_units = next_utf16_units;
    }

    text.len()
}

/// Convert a byte offset to an LSP position, whose column counts UTF-16 code units.
///
/// `line_offsets` is the result of [`calculate_line_offsets`] for `text`. An offset inside a
/// multi-byte character maps to the start of that character, and one past the end of `text`
/// maps to the end.
pub fn to_position_from_offset(offset: usize, text: &str, line_offsets: &[usize]) -> Position {
    let line = line_offsets.partition_point(|&start| start <= offset) - 1;
    let line_start = line_offsets[line];
    let character: usize = text[line_start..]
        .char_indices()
        .take_while(|(i, ch)| line_start + i + ch.len_utf8() <= offset)
        .map(|(_, ch)| ch.len_utf16())
        .sum();

    Position::new(line as u32, character as u32)
}

pub fn to_lsp_range_from_span(
    span: Span,
    db: &dyn InputDb,
) -> Result<async_lsp::lsp_types::Range, Box<dyn std::error::Error>> {
    let text = span.file.text(db);
    let line_offsets = calculate_line_offsets(text);

    Ok(async_lsp::lsp_types::Range {
        start: to_position_from_offset(span.range.start().into(), text, &line_offsets),
        end: to_position_from_offset(span.range.end().into(), text, &line_offsets),
    })
}

pub fn to_lsp_location_from_scope(
    db: &dyn SpannedHirDb,
    scope: ScopeId,
) -> Result<async_lsp::lsp_types::Location, Box<dyn std::error::Error>> {
    use hir::hir_def::ItemKind;
    use hir::span::DynLazySpan;

    // For file modules (TopLevelMod), navigate to the start of the file
    if let ScopeId::Item(ItemKind::TopMod(top_mod)) = scope
        && let Some(resolved_span) = top_mod.span().resolve(db)
    {
        let uri = resolved_span.file.url(db).ok_or("Failed to get file URL")?;
        return Ok(async_lsp::lsp_types::Location {
            uri,
            range: async_lsp::lsp_types::Range {
                start: async_lsp::lsp_types::Position {
                    line: 0,
                    character: 0,
                },
                end: async_lsp::lsp_types::Position {
                    line: 0,
                    character: 0,
                },
            },
        });
    }

    // For impl blocks (Impl, ImplTrait), navigate to the start of the impl block
    // since they don't have a single "name" to point to
    if let ScopeId::Item(ItemKind::Impl(impl_)) = scope {
        let lazy_span: DynLazySpan = impl_.span().into();
        let span = lazy_span.resolve(db).ok_or("Failed to resolve impl span")?;
        return to_lsp_location_from_span(db, span);
    }
    if let ScopeId::Item(ItemKind::ImplTrait(impl_trait)) = scope {
        let lazy_span: DynLazySpan = impl_trait.span().into();
        let span = lazy_span
            .resolve(db)
            .ok_or("Failed to resolve impl trait span")?;
        return to_lsp_location_from_span(db, span);
    }

    let lazy_span = scope.name_span(db).ok_or("Failed to get name span")?;
    let span = lazy_span.resolve(db).ok_or("Failed to resolve span")?;
    to_lsp_location_from_span(db, span)
}

pub fn severity_to_lsp(is_primary: bool, severity: Severity) -> DiagnosticSeverity {
    // We set the severity to `HINT` for a secondary diags.
    if !is_primary {
        return DiagnosticSeverity::HINT;
    };

    match severity {
        Severity::Error => DiagnosticSeverity::ERROR,
        Severity::Warning => DiagnosticSeverity::WARNING,
        Severity::Note => DiagnosticSeverity::INFORMATION,
    }
}

pub fn diag_to_lsp(
    db: &dyn InputDb,
    diag: CompleteDiagnostic,
) -> FxHashMap<async_lsp::lsp_types::Url, Vec<async_lsp::lsp_types::Diagnostic>> {
    let mut result = FxHashMap::default();
    let Some(primary_span) = diag.primary_span() else {
        tracing::warn!(
            "dropping diagnostic {:?} ({}): no primary span",
            diag.error_code,
            diag.message,
        );
        return result;
    };
    let primary_location = match to_lsp_location_from_span(db, primary_span) {
        Ok(loc) => loc,
        Err(e) => {
            tracing::warn!(
                "dropping diagnostic {:?} ({}): failed to resolve primary span: {e}",
                diag.error_code,
                diag.message,
            );
            return result;
        }
    };

    diag.sub_diagnostics.into_iter().for_each(|sub| {
        let is_primary = sub.is_primary();

        let (location, code, message, related_information) = if is_primary {
            (
                primary_location.clone(),
                Some(NumberOrString::String(diag.error_code.to_string())),
                if diag.message == sub.message {
                    sub.message
                } else {
                    format!("{}\n{}", diag.message, sub.message)
                },
                None,
            )
        } else {
            let Some(span) = sub.span else {
                return;
            };

            let location = match to_lsp_location_from_span(db, span) {
                Ok(location) => location,
                Err(e) => {
                    error!(e);
                    return;
                }
            };

            (
                location,
                None,
                sub.message,
                Some(vec![DiagnosticRelatedInformation {
                    location: primary_location.clone(),
                    message: "original diagnostic".to_string(),
                }]),
            )
        };

        let diags = result.entry(location.uri).or_insert_with(Vec::new);
        diags.push(async_lsp::lsp_types::Diagnostic {
            range: location.range,
            severity: Some(severity_to_lsp(is_primary, diag.severity)),
            code,
            source: None,
            message,
            related_information,
            tags: None,
            code_description: None,
            data: None,
        });
    });

    result
}

fn to_lsp_location_from_span(
    db: &dyn InputDb,
    span: Span,
) -> Result<async_lsp::lsp_types::Location, Box<dyn std::error::Error>> {
    let url = span.file.url(db).ok_or("file has no URL")?;
    let range = to_lsp_range_from_span(span, db)?;
    Ok(async_lsp::lsp_types::Location { uri: url, range })
}

/// Convert a lazy span to an LSP location.
///
/// Returns an error if the span cannot be resolved or if the location cannot be created.
pub fn to_lsp_location_from_lazy_span<'db>(
    db: &'db dyn hir::SpannedHirDb,
    lazy_span: hir::span::DynLazySpan<'db>,
) -> Result<async_lsp::lsp_types::Location, Box<dyn std::error::Error>> {
    let span = lazy_span.resolve(db).ok_or("Failed to resolve lazy span")?;
    to_lsp_location_from_span(db, span)
}

#[cfg(target_arch = "wasm32")]
use std::path::Path;

#[cfg(target_arch = "wasm32")]
pub trait DummyFilePathConversion {
    fn to_file_path(&self) -> Result<std::path::PathBuf, ()>;
    fn from_file_path<P: AsRef<Path>>(path: P) -> Result<Url, ()>;
}

/// The LSP symbol kind and display name for an item that carries a name.
///
/// Shared by the document-symbol and workspace-symbol handlers. Item kinds
/// without a name of their own (notably `impl` blocks) are not covered here;
/// callers that want them handle those kinds themselves.
pub fn named_item_symbol(db: &dyn SpannedHirDb, item: ItemKind) -> Option<(SymbolKind, String)> {
    let (kind, keyword, name) = match item {
        ItemKind::Func(func) => (SymbolKind::FUNCTION, "fn", func.name(db)),
        ItemKind::Struct(s) => (SymbolKind::STRUCT, "struct", s.name(db)),
        ItemKind::Enum(e) => (SymbolKind::ENUM, "enum", e.name(db)),
        ItemKind::Trait(t) => (SymbolKind::INTERFACE, "trait", t.name(db)),
        ItemKind::TypeAlias(ta) => (SymbolKind::CLASS, "type", ta.name(db)),
        ItemKind::Const(c) => (SymbolKind::CONSTANT, "const", c.name(db)),
        ItemKind::Mod(m) => (SymbolKind::MODULE, "mod", m.name(db)),
        ItemKind::Contract(c) => (SymbolKind::CLASS, "contract", c.name(db)),
        _ => return None,
    };
    Some((kind, format!("{keyword} {}", name.to_opt()?.data(db))))
}

#[cfg(target_arch = "wasm32")]
impl DummyFilePathConversion for async_lsp::lsp_types::Url {
    fn to_file_path(&self) -> Result<std::path::PathBuf, ()> {
        // for now we don't support file paths on wasm
        Err(())
    }
    fn from_file_path<P: AsRef<Path>>(_path: P) -> Result<Url, ()> {
        // for now we don't support file paths on wasm
        Err(())
    }
}

#[cfg(test)]
mod tests {
    use super::{calculate_line_offsets, to_offset_from_position, to_position_from_offset};
    use async_lsp::lsp_types::Position;

    #[test]
    fn provider_failure_displays_its_message_once() {
        use common::InputDb;
        use driver::DriverDataBase;

        let mut db = DriverDataBase::default();
        let url = url::Url::parse("file:///provider.fe").unwrap();
        let source = r#"
use core::meta::{fail, DiagSite}
use core::reflect::Reflect
const BAD: u256 uses (Reflect) = fail(DiagSite::Call, [98, 97, 100])
"#;
        let file = db.workspace().update(&mut db, url, source.to_owned());
        let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        let [diagnostic] = diagnostics.as_slice() else {
            panic!("expected one failure: {diagnostics:?}");
        };
        let lsp = super::diag_to_lsp(&db, diagnostic.clone());
        let messages: Vec<_> = lsp.values().flatten().map(|d| d.message.as_str()).collect();
        assert_eq!(messages, ["bad"]);
    }

    #[test]
    fn to_offset_from_position_respects_utf16_columns() {
        let text = "let x = ∫ + 1\n";
        let offset = to_offset_from_position(Position::new(0, 9), text);

        assert_eq!(usize::from(offset), "let x = ".len() + "∫".len());
        assert_eq!(&text[..usize::from(offset)], "let x = ∫");
    }

    #[test]
    fn to_offset_from_position_clamps_inside_multibyte_char_to_char_start() {
        let text = "let x = ∫ + 1\n";
        let offset = to_offset_from_position(Position::new(0, 8), text);

        assert_eq!(usize::from(offset), "let x = ".len());
        assert_eq!(&text[..usize::from(offset)], "let x = ");
    }

    #[test]
    fn to_offset_from_position_handles_max_line_without_overflow() {
        let text = "let x = 1\n";
        let offset = to_offset_from_position(Position::new(u32::MAX, 0), text);

        assert_eq!(usize::from(offset), text.len());
    }

    fn position(text: &str, offset: usize) -> Position {
        to_position_from_offset(offset, text, &calculate_line_offsets(text))
    }

    #[test]
    fn to_position_from_offset_counts_utf16_units() {
        let text = "é = 1\n\"é😀\" + x";

        assert_eq!(position(text, text.find('=').unwrap()), Position::new(0, 2));
        // The quotes and `é` are one unit each, the emoji is two.
        assert_eq!(position(text, text.find('+').unwrap()), Position::new(1, 6));

        for (offset, _) in text.char_indices() {
            let round_trip = to_offset_from_position(position(text, offset), text);
            assert_eq!(usize::from(round_trip), offset);
        }
    }

    #[test]
    fn to_position_from_offset_clamps_inside_multibyte_char_to_char_start() {
        let text = "a😀b";

        for offset in 1..5 {
            assert_eq!(position(text, offset), Position::new(0, 1));
        }
        assert_eq!(position(text, 5), Position::new(0, 3));
    }

    #[test]
    fn to_position_from_offset_handles_file_and_line_ends() {
        assert_eq!(position("", 0), Position::new(0, 0));
        assert_eq!(position("é", 2), Position::new(0, 1));
        assert_eq!(position("é", 10), Position::new(0, 1));
        assert_eq!(position("é\n", 3), Position::new(1, 0));

        let crlf = "é\r\né";
        assert_eq!(position(crlf, 2), Position::new(0, 1));
        assert_eq!(position(crlf, 4), Position::new(1, 0));
        assert_eq!(position(crlf, crlf.len()), Position::new(1, 1));
    }
}
