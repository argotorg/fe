#include "tree_sitter/parser.h"
#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

// Must match the order in grammar.js externals array
enum TokenType {
  AUTOMATIC_SEMICOLON,
  BLOCK_COMMENT_CONTENT,
  BLOCK_COMMENT_END,
  GENERIC_OPEN,
  COMPARISON_LT,
  QUOTE_KEYWORD,
  QUOTE_ENTER,
  QUOTE_LEAVE,
  QUOTE_SPLICE_START,
  QUOTE_SIGNATURE_END,
  RECORD_BRACE,
  RECORD_BRACE_MISPLACED,
  KIND_GENERIC_START,
  KIND_NAME,
  KIND_ARROW_NAME,
  KIND_OPEN,
  KIND_CLOSE,
  KIND_STAR,
  CARRY_KEYWORD,
  DEFAULT_BOUND_IDENTIFIER,
  INNER_ATTRIBUTE_END,
};

typedef struct {
  uint32_t quote_depth;
} Scanner;

void *tree_sitter_fe_external_scanner_create(void) {
  return calloc(1, sizeof(Scanner));
}
void tree_sitter_fe_external_scanner_destroy(void *payload) {
  free(payload);
}
unsigned tree_sitter_fe_external_scanner_serialize(void *payload, char *buffer) {
  const Scanner *scanner = payload;
  if (scanner->quote_depth == 0) return 0;
  memcpy(buffer, payload, sizeof(Scanner));
  return sizeof(Scanner);
}
void tree_sitter_fe_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
  if (length == sizeof(Scanner)) {
    memcpy(payload, buffer, sizeof(Scanner));
  } else {
    memset(payload, 0, sizeof(Scanner));
  }
}

static void advance(TSLexer *lexer) { lexer->advance(lexer, false); }
static void skip(TSLexer *lexer) { lexer->advance(lexer, true); }

static bool is_ident_char(int32_t c) {
  return c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
         (c >= '0' && c <= '9');
}

// Consumes `word` when it is the whole identifier at the lookahead.
static bool scan_word(TSLexer *lexer, const char *word) {
  for (const char *c = word; *c; c++) {
    if (lexer->lookahead != *c) return false;
    advance(lexer);
  }
  return !is_ident_char(lexer->lookahead);
}

static bool is_continuation_after_newline(int32_t c) {
  switch (c) {
    case '.':
    case '+':
    case '/':
    case '%':
    case '|':
    case '&':
    case '^':
    case '>':
    case '=':
      return true;
    default:
      return false;
  }
}

// Skip a block comment (after consuming /*). Returns true if successfully skipped.
static bool skip_block_comment(TSLexer *lexer, bool *saw_newline) {
  int depth = 1;
  while (depth > 0 && !lexer->eof(lexer)) {
    if (lexer->lookahead == '*') {
      skip(lexer);
      if (!lexer->eof(lexer) && lexer->lookahead == '/') {
        skip(lexer);
        depth--;
      }
      continue;
    }
    if (lexer->lookahead == '/') {
      skip(lexer);
      if (!lexer->eof(lexer) && lexer->lookahead == '*') {
        skip(lexer);
        depth++;
      }
      continue;
    }
    if (saw_newline && lexer->lookahead == '\n') *saw_newline = true;
    skip(lexer);
  }
  return depth == 0;
}

// What lies between the end of one token and the start of the next.
typedef struct {
  bool newline;       // a line break, also inside a block comment
  bool asi_newline;   // a line break outside any block comment
  bool comment;       // a line comment or a block comment
  bool slash;         // a lone `/` was consumed (division): nothing more is known
} Trivia;

// Skip blanks, line breaks and comments up to the next character that is none
// of those. A `/` that starts no comment is consumed and reported as `slash`:
// it is an operator, so what follows it is not this token's concern.
static Trivia skip_trivia(TSLexer *lexer) {
  Trivia trivia = {false, false, false, false};
  while (!lexer->eof(lexer)) {
    int32_t c = lexer->lookahead;
    if (c == '\n') {
      trivia.newline = trivia.asi_newline = true;
      skip(lexer);
      continue;
    }
    if (c == ' ' || c == '\t' || c == '\r') {
      skip(lexer);
      continue;
    }
    if (c == '/') {
      skip(lexer);
      if (lexer->lookahead == '/') {
        trivia.comment = true;
        while (!lexer->eof(lexer) && lexer->lookahead != '\n') skip(lexer);
        continue;
      }
      if (lexer->lookahead == '*') {
        trivia.comment = true;
        skip(lexer);
        skip_block_comment(lexer, &trivia.newline);
        continue;
      }
      trivia.slash = true;
    }
    break;
  }
  return trivia;
}

// Scan for automatic semicolon insertion.
// Returns true to emit a zero-width semicolon, false to let the parser
// continue without one.
//
// After finding a newline (or EOF/closing-brace), we peek at the first
// non-whitespace token on the *next* line. If it is a continuation token,
// we suppress the semicolon so
// that multi-line expressions work correctly:
//
//   x
//   + y      <- no semicolon after x
//   || z     <- no semicolon after + y
//   .y()     <- no semicolon after x
//   .z()     <- no semicolon after .y()
//
// The decision starts from a position where `saw_newline` says whether a line
// break was already skipped; the token end must have been marked by the caller.
static bool scan_automatic_semicolon_from(TSLexer *lexer, bool saw_newline, enum TokenType terminator) {
  lexer->result_symbol = terminator;

  for (;;) {
    if (lexer->eof(lexer)) return true;

    int32_t c = lexer->lookahead;

    if (c == '\n') {
      saw_newline = true;
      skip(lexer);
      continue;
    }

    // Closing brace -- statement ends before }
    if (c == '}') return true;

    // Skip non-newline whitespace
    if (c == ' ' || c == '\t' || c == '\r') {
      skip(lexer);
      continue;
    }

    // Handle comments
    if (c == '/') {
      skip(lexer);
      if (lexer->lookahead == '/') {
        // Line comment -- skip to newline
        while (!lexer->eof(lexer) && lexer->lookahead != '\n') {
          skip(lexer);
        }
        continue;
      }
      if (lexer->lookahead == '*') {
        // Block comment -- skip through it
        skip(lexer);
        skip_block_comment(lexer, NULL);
        continue;
      }
      // Just `/` -- division operator continuation
      return false;
    }

    // We've found a non-whitespace, non-comment character.
    if (!saw_newline) {
      // Still on the same line -- no semicolon (more expression follows)
      return false;
    }

    // A quoted signature can continue with its body, return type or uses
    // clause on the following line. The where clause is handled below.
    if (terminator == QUOTE_SIGNATURE_END) {
      if (c == '{') return false;
      if (c == 'u') return !scan_word(lexer, "uses");
    }

    // We're past a newline. Check for continuation tokens.
    if (is_continuation_after_newline(c)) return false;

    if (c == '!') {
      // `!=` is a continuation; unary `!` starts a new expression.
      advance(lexer);
      return lexer->lookahead != '=';
    }

    if (c == '-') {
      // `-=` is a continuation; unary/binary `-` starts a new expression.
      advance(lexer);
      return lexer->lookahead != '=' &&
             !(terminator == QUOTE_SIGNATURE_END && lexer->lookahead == '>');
    }

    if (c == '*') {
      // Bare `*` starts a dereference statement. `*=` and `**` are
      // unambiguously infix continuations.
      advance(lexer);
      return lexer->lookahead != '=' && lexer->lookahead != '*';
    }

    if (c == '<') {
      // Only `<=` and `<<=` are continuations.
      // Bare `<` and bare `<<` start a new expression boundary.
      advance(lexer);
      if (lexer->lookahead == '=') return false;

      if (lexer->lookahead == '<') {
        advance(lexer);
        return lexer->lookahead != '=';
      }

      return true;
    }

    if (c == 'w') {
      // `where` continues a header across a line break; no statement or item starts with `where`.
      return !scan_word(lexer, "where");
    }

    // Any other token after a newline -- insert semicolon
    return true;
  }
}


// Advance past a string or byte literal, starting at its opening quote, so that its
// contents are never read as code. An escape is `\` and the character after it,
// which keeps `"\\"` from swallowing the closing quote.
static void advance_over_quoted_literal(TSLexer *lexer) {
  int32_t quote = lexer->lookahead;
  advance(lexer);
  while (!lexer->eof(lexer)) {
    if (lexer->lookahead == '\\') {
      advance(lexer);
      if (lexer->eof(lexer)) return;
      advance(lexer);
      continue;
    }
    bool is_end = lexer->lookahead == quote;
    advance(lexer);
    if (is_end) return;
  }
}

// Advance past a comment if one starts at the `/` the caller is looking at, so
// that its text is never read as code. Consumes the `/` either way, since a lone
// `/` is division and needs no further handling.
static void advance_over_comment(TSLexer *lexer) {
  advance(lexer);  // consume the '/'
  if (lexer->lookahead == '/') {
    while (!lexer->eof(lexer) && lexer->lookahead != '\n') advance(lexer);
    return;
  }
  if (lexer->lookahead != '*') return;
  advance(lexer);
  int depth = 1;
  while (depth > 0 && !lexer->eof(lexer)) {
    if (lexer->lookahead == '*') {
      advance(lexer);
      if (!lexer->eof(lexer) && lexer->lookahead == '/') {
        advance(lexer);
        depth--;
      }
      continue;
    }
    if (lexer->lookahead == '/') {
      advance(lexer);
      if (!lexer->eof(lexer) && lexer->lookahead == '*') {
        advance(lexer);
        depth++;
      }
      continue;
    }
    advance(lexer);
  }
}

// Whether a `<<` opens generic arguments whose first argument is a qualified
// path, as in `Wrapped<<M as Model>::Point>`, rather than being a left shift.
//
// The caller has consumed the first `<` and marked the token end, so this only
// looks ahead. It scans the second `<` to its matching `>` and requires `::` to
// follow, the same prefix rule the compiler's parser uses: no shift operand
// continues with `>::`, so `value << <T as Model>::BITS > limit` stays a shift
// because the `>` that closes its angle nesting is followed by ` limit`.
//
// Nesting depths mirror the single-`<` scan below, so a `)`, `]`, `}` or `;`
// that closes something never opened settles it as a shift. String literals and
// comments are skipped whole: the scan runs on to the end of the enclosing block
// before giving up, and a `>::` in a message or a comment there is text, not the
// close of a qualified path.
static bool scan_qualified_path_after_lshift(TSLexer *lexer) {
  if (lexer->lookahead != '<') return false;
  advance(lexer);  // consume the second '<'
  // `<<=` is a shift-assign; no type starts with `=`.
  if (lexer->lookahead == '=') return false;

  int angle_depth = 1;
  int paren_depth = 0;
  int bracket_depth = 0;
  int brace_depth = 0;

  while (!lexer->eof(lexer)) {
    switch (lexer->lookahead) {
      case '(': paren_depth++; advance(lexer); continue;
      case ')':
        if (paren_depth == 0) return false;
        paren_depth--;
        advance(lexer);
        continue;
      case '[': bracket_depth++; advance(lexer); continue;
      case ']':
        if (bracket_depth == 0) return false;
        bracket_depth--;
        advance(lexer);
        continue;
      case '{': brace_depth++; advance(lexer); continue;
      case '}':
        if (brace_depth == 0) return false;
        brace_depth--;
        advance(lexer);
        continue;
      case ';':
        if (bracket_depth == 0 && brace_depth == 0) return false;
        advance(lexer);
        continue;
      case '<':
        if (paren_depth == 0 && bracket_depth == 0 && brace_depth == 0) {
          angle_depth++;
        }
        advance(lexer);
        continue;
      case '-':
        advance(lexer);
        if (lexer->lookahead == '>') advance(lexer);
        continue;
      case '>':
        if (paren_depth != 0 || bracket_depth != 0 || brace_depth != 0) {
          advance(lexer);
          continue;
        }
        advance(lexer);
        if (--angle_depth > 0) continue;
        // The qualified path is closed; `::` after it is what distinguishes it
        // from a shift.
        while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
          advance(lexer);
        }
        if (lexer->lookahead != ':') return false;
        advance(lexer);
        return lexer->lookahead == ':';
      case '"': advance_over_quoted_literal(lexer); continue;
      case '/': advance_over_comment(lexer); continue;
      default:
        advance(lexer);
        continue;
    }
  }
  return false;
}

// Whether what follows the `>` that would close an expression path's generic
// arguments lets that path end there. It does not when it starts an operand
// and can never continue an expression after one, as the `0` in
// `N < 8, M > 0`, or when it is the `=` of a `>=`, as in `N < 8, M >= 1`: the
// `<` and `>` are comparisons then. This mirrors `cannot_follow_path_expr` in
// the compiler's parser (`crates/parser/src/parser/path.rs`). The caller has
// consumed the `>`; this only looks ahead on the same line.
static bool can_follow_generic_path_expr(TSLexer *lexer) {
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
    advance(lexer);
  }
  int32_t c = lexer->lookahead;
  if (c == '=') {
    advance(lexer);
    // `=>` ends a match arm pattern; any other `=` makes a `>=`.
    return lexer->lookahead == '>';
  }
  if (c == '!') {
    advance(lexer);
    return lexer->lookahead == '=';
  }
  if (c == '~' || c == '"' || (c >= '0' && c <= '9')) return false;
  if (c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')) {
    // A word: only `as` continues an expression, as a cast.
    char word[3];
    int len = 0;
    while (lexer->lookahead == '_' || (lexer->lookahead >= 'a' && lexer->lookahead <= 'z') ||
           (lexer->lookahead >= 'A' && lexer->lookahead <= 'Z') ||
           (lexer->lookahead >= '0' && lexer->lookahead <= '9')) {
      if (len < 3) word[len] = (char)lexer->lookahead;
      len++;
      advance(lexer);
    }
    return len == 2 && word[0] == 'a' && word[1] == 's';
  }
  return true;
}

// Lookahead after mark_end must never skip: skipping would move the start of
// the already marked quote/generic token. The opening /* is consumed here.
static bool advance_quote_block_comment(TSLexer *lexer) {
  int depth = 1;
  while (depth > 0 && !lexer->eof(lexer)) {
    if (lexer->lookahead == '*') {
      advance(lexer);
      if (lexer->lookahead == '/') { advance(lexer); depth--; }
    } else if (lexer->lookahead == '/') {
      advance(lexer);
      if (lexer->lookahead == '*') { advance(lexer); depth++; }
    } else {
      advance(lexer);
    }
  }
  return depth == 0;
}

// Ignore trivia tokens, but not a standalone newline, just like the Rust
// parser's current_kind_same_line. A newline inside a block comment remains
// part of that single comment token.
static bool skip_quote_trivia(TSLexer *lexer, bool allow_newlines) {
  for (;;) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == '\r' || (allow_newlines && lexer->lookahead == '\n')) advance(lexer);
    if (lexer->lookahead != '/') return allow_newlines || lexer->lookahead != '\n';
    advance(lexer);
    if (lexer->lookahead == '/') {
      while (!lexer->eof(lexer) && lexer->lookahead != '\n') advance(lexer);
      if (!allow_newlines) return false;
      continue;
    }
    if (lexer->lookahead != '*') return false; // A division operator is not trivia.
    advance(lexer);
    if (!advance_quote_block_comment(lexer)) return false;
  }
}

static void advance_kind_space(TSLexer *lexer) {
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
}

static bool starts_kind_atom(TSLexer *lexer) {
  advance_kind_space(lexer);
  return lexer->lookahead == '*' || lexer->lookahead == '(' ||
         is_ident_char(lexer->lookahead);
}

static bool scan_kind_arrow(TSLexer *lexer) {
  if (lexer->lookahead != '-') return false;
  advance(lexer);
  if (lexer->lookahead != '>') return false;
  advance(lexer);
  return starts_kind_atom(lexer);
}

// GenericArgScope distinguishes a kind from a parenthesized type or pointer.
// Keep the original token for the ordinary kind grammar.
static bool scan_kind_generic_start(TSLexer *lexer) {
  lexer->mark_end(lexer);
  unsigned depth = 0;
  while (lexer->lookahead == '(') {
    advance(lexer);
    advance_kind_space(lexer);
    depth++;
  }
  if (lexer->lookahead == '*') {
    advance(lexer);
    advance_kind_space(lexer);
    return lexer->lookahead == ')' || lexer->lookahead == '>' ||
           lexer->lookahead == ',' || scan_kind_arrow(lexer);
  }
  if (!scan_word(lexer, lexer->lookahead == 's' ? "shape" : "Constraint")) return false;
  advance_kind_space(lexer);
  while (depth && lexer->lookahead == ')') {
    advance(lexer);
    advance_kind_space(lexer);
    depth--;
  }
  return scan_kind_arrow(lexer);
}

// The compiler requires an Ident token, including contextual names like Fn,
// but never a wildcard or a reserved word.
static bool scan_plain_identifier(TSLexer *lexer) {
  if (!is_ident_char(lexer->lookahead) ||
      (lexer->lookahead >= '0' && lexer->lookahead <= '9')) return false;
  static const char *const reserved[] = {
    "_", "as", "true", "false", "break", "uses", "continue", "contract", "msg",
    "fn", "mod", "const", "static_assert", "if", "else", "match", "for", "in",
    "where", "while", "loop", "pub", "return", "yield", "self", "Self", "struct",
    "enum", "trait", "impl", "type", "let", "var", "mut", "ref", "own", "use",
    "extern", "unsafe", "ingot", "super"
  };
  char name[sizeof("static_assert")];
  size_t len = 0;
  while (is_ident_char(lexer->lookahead)) {
    if (len < sizeof(name)) name[len++] = (char)lexer->lookahead;
    advance(lexer);
  }
  if (len == sizeof(name)) return true;
  name[len] = '\0';
  for (size_t i = 0; i < sizeof(reserved) / sizeof(*reserved); i++) {
    if (strcmp(name, reserved[i]) == 0) return false;
  }
  return true;
}

static bool scan_quote_keyword(TSLexer *lexer) {
  if (!scan_word(lexer, "quote")) return false;
  lexer->mark_end(lexer);
  if (!skip_quote_trivia(lexer, false)) return false;
  // Explicit list heads are contextual and require a following body.
  const char *list_head = NULL;
  switch (lexer->lookahead) {
    case 't': list_head = "type"; break;
    case 'p':
      advance(lexer);
      if (lexer->lookahead != 'a') return false;
      advance(lexer);
      list_head = lexer->lookahead == 't' ? "t_fields" : "rams";
      break;
    case 'f': list_head = "fields"; break;
    case 'v': list_head = "variants"; break;
    case 'm': list_head = "msg_variants"; break;
    case 'r': list_head = "recv_arms"; break;
    case 's': list_head = "stmts"; break;
    case 'u': list_head = "uses"; break;
  }
  if (list_head) {
    if (!scan_word(lexer, list_head)) return false;
    if (!skip_quote_trivia(lexer, false)) return false;
    return lexer->lookahead == '{';
  }
  return lexer->lookahead == '{';
}



bool tree_sitter_fe_external_scanner_scan(void *payload, TSLexer *lexer,
                                          const bool *valid_symbols) {
  Scanner *scanner = payload;

  // Skip if in error recovery mode (all symbols valid)
  if (valid_symbols[AUTOMATIC_SEMICOLON] &&
      valid_symbols[BLOCK_COMMENT_CONTENT] &&
      valid_symbols[BLOCK_COMMENT_END] &&
      valid_symbols[GENERIC_OPEN] &&
      valid_symbols[COMPARISON_LT]) {
    return false;
  }

  // Inner attributes need a line break or EOF, even before a closing brace.
  if (valid_symbols[INNER_ATTRIBUTE_END]) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') skip(lexer);
    if (lexer->lookahead != ']') return false;
    advance(lexer);
    lexer->mark_end(lexer);
    lexer->result_symbol = INNER_ATTRIBUTE_END;
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    if (lexer->lookahead == '/') {
      advance(lexer);
      if (lexer->lookahead != '/') return false;
      advance(lexer);
      // A documentation comment starts the next declaration.
      return lexer->lookahead != '/';
    }
    return lexer->eof(lexer) || lexer->lookahead == '\r' || lexer->lookahead == '\n';
  }

  // The grammar marks the boundaries of the parsed quotation body. Its
  // nested blocks and splices do not change which quotation is open.
  if (valid_symbols[QUOTE_ENTER]) {
    lexer->mark_end(lexer);
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') {
      advance(lexer);
    }
    // Let the parser consume an optional `!` or open-name list first.
    if (lexer->lookahead != '{') return false;
    scanner->quote_depth++;
    lexer->result_symbol = QUOTE_ENTER;
    return true;
  }
  if (valid_symbols[QUOTE_LEAVE] && scanner->quote_depth > 0) {
    scanner->quote_depth--;
    lexer->mark_end(lexer);
    lexer->result_symbol = QUOTE_LEAVE;
    return true;
  }

  // Try automatic semicolon first, but if it returns false and other tokens
  // are also valid, fall through to check them.
  if (valid_symbols[QUOTE_SIGNATURE_END]) {
    lexer->mark_end(lexer);
    if (scan_automatic_semicolon_from(lexer, false, QUOTE_SIGNATURE_END)) {
      return true;
    }
  // The `{` of a record expression has to follow its path on the same line,
  // as in the compiler's parser, which has no block comments and reads a
  // record initializer only when the brace is on the path's line.
  //
  // Where a statement can end, the automatic semicolon claims a brace on a
  // later line. Inside delimiters and operators it cannot, and the grammar
  // reads whitespace and comments as extras, so what lies between the path and
  // the brace has to be judged here, in one step, before any of it is consumed
  // as an extra (a later call would no longer see a line break that an extra
  // already took). The scanner then emits, zero-width:
  //   - RECORD_BRACE when `{` follows after blanks only;
  //   - RECORD_BRACE_MISPLACED when `{` follows after a line break or a
  //     comment, which can only continue a block, never a record expression.
  // The grammar accepts either token before the braces of a block that follows
  // a condition, a scrutinee, an iterable or a `where` predicate, so both
  // readings of a brace there stay open and the one that parses wins; before a
  // record body the second token leads only to an error. Nothing is emitted when
  // something other than `{` follows, in particular an operator: `a / { 2 }` is
  // a division, not a record initializer.
  } else if (valid_symbols[RECORD_BRACE]) {
    lexer->mark_end(lexer);
    Trivia trivia = skip_trivia(lexer);
    if (trivia.slash) return false;
    if (valid_symbols[AUTOMATIC_SEMICOLON] &&
        scan_automatic_semicolon_from(lexer, trivia.asi_newline, AUTOMATIC_SEMICOLON)) {
      return true;
    }
    if (lexer->lookahead == '{') {
      lexer->result_symbol = (trivia.newline || trivia.comment)
                                 ? RECORD_BRACE_MISPLACED
                                 : RECORD_BRACE;
      return true;
    }
    // Comments are left to the grammar's extras.
    if (trivia.comment) return false;
  } else if (valid_symbols[AUTOMATIC_SEMICOLON]) {
    // Try automatic semicolon first, but if it returns false and other tokens
    // are also valid, fall through to check them.
    lexer->mark_end(lexer);
    if (scan_automatic_semicolon_from(lexer, false, AUTOMATIC_SEMICOLON)) {
      return true;
    }
    // Automatic semicolon not needed -- fall through to check other tokens
  }

  if (valid_symbols[QUOTE_SPLICE_START] && scanner->quote_depth > 0) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') {
      skip(lexer);
    }
    if (lexer->lookahead == '$') {
      advance(lexer);
      lexer->mark_end(lexer);
      lexer->result_symbol = QUOTE_SPLICE_START;
      return true;
    }
  }

  if (valid_symbols[QUOTE_KEYWORD]) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') {
      skip(lexer);
    }
    if (lexer->lookahead == 'q') {
      lexer->result_symbol = QUOTE_KEYWORD;
      return scan_quote_keyword(lexer);
    }
  }

  if (valid_symbols[CARRY_KEYWORD]) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') {
      skip(lexer);
    }
    if (lexer->lookahead == 'c') {
      // Like at_carried_item in the compiler, require a whole struct or enum
      // keyword later on this line. In other contexts carry is an identifier.
      if (!scan_word(lexer, "carry")) return false;
      lexer->mark_end(lexer);
      advance_kind_space(lexer);
      // scan_word consumes a matching prefix even on failure.
      bool carried_item = lexer->lookahead == 's'
                              ? scan_word(lexer, "struct")
                              : lexer->lookahead == 'e' && scan_word(lexer, "enum");
      if (carried_item) {
        lexer->result_symbol = CARRY_KEYWORD;
        return true;
      }
      return false;
    }
  }

  // Disambiguate '<': generic open vs comparison less-than.
  // When both are valid, try generic first (lookahead for matching '>').
  // If no matching '>' found, fall back to comparison.
  if ((valid_symbols[GENERIC_OPEN] || valid_symbols[COMPARISON_LT]) &&
      !lexer->eof(lexer)) {
    // Skip whitespace before checking for '<'
    while (!lexer->eof(lexer) &&
           (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
            lexer->lookahead == '\r' || lexer->lookahead == '\n')) {
      skip(lexer);
    }
    if (lexer->lookahead == '<') {
      // Peek ahead: consume '<' and check next character to determine
      // if this is a multi-character operator (<=, <<, <<=).
      lexer->mark_end(lexer);
      advance(lexer);  // consume '<'
      int32_t next = lexer->lookahead;

      if (next == '=') {
        // This is <= -- let the internal lexer handle it.
        return false;
      }

      if (next == '<') {
        // Could be << (shift), <<= (shift-assign), or nested generics <<T as...
        if (valid_symbols[GENERIC_OPEN]) {
          lexer->mark_end(lexer);  // mark end after first '<'
          // In a type position COMPARISON_LT is not valid, so nothing else the
          // '<<' could be: this is the start of a qualified path such as
          // <<T as Trait>::Item as ...>.
          if (!valid_symbols[COMPARISON_LT]) {
            lexer->result_symbol = GENERIC_OPEN;
            return true;
          }
          // In an expression position both are valid, so apply the same rule
          // the compiler's parser uses and require a qualified path after the
          // '<<'. Without this, `Wrapped<<M as Model>::Point>::new(p)` lexes a
          // shift and fails to parse even though the compiler accepts it.
          if (scan_qualified_path_after_lshift(lexer)) {
            lexer->result_symbol = GENERIC_OPEN;
            return true;
          }
        }
        // Otherwise let the internal lexer handle << / <<=
        return false;
      }

      // Single '<' -- decide between generic and comparison.
      lexer->mark_end(lexer);  // mark end after '<'

      if (valid_symbols[GENERIC_OPEN]) {
        // Continue scanning ahead to find matching '>' for generic.
        // We already consumed '<'; now lookahead for balanced '>'.
        // Track angle depth, plus paren/bracket/brace depth so we don't
        // mistake a '>' inside nested delimiters for the closing angle.
        int angle_depth = 1;
        int paren_depth = 0;
        int bracket_depth = 0;
        int brace_depth = 0;
        bool is_generic = false;
        // Only keywords seen after this '<' can introduce a type body.
        // In 'if a < b {' the scanner starts at '<' and never sees 'if'.
        // A conditional in a generic argument can nest inside another header.
        int32_t pending_angles[64];
        int32_t shift_angles[64];
        int pending_len = 0;
        enum { TYPE_MODE = -1, ELSE_HEADER = -2, TYPE_GROUP = -3 };
        int type_parens = 0;
        int group_angles[64];
        // Only a qualified path can use `as` in a type operand.
        int qualified_angles[64];
        int qualified_len = 0;
        bool expects_condition = false;
        bool in_let_pattern = false;
        int32_t last_top_char = '<';  // Starts as '<' since we just consumed it.

        while (!lexer->eof(lexer)) {
          int32_t c = lexer->lookahead;

          // Parenthesized types can contain further types. A call's
          // argument list instead admits arbitrary expression operators.
          bool at_top = brace_depth == 0 && paren_depth == type_parens && bracket_depth == 0;
          bool ambiguous_operand = valid_symbols[COMPARISON_LT] && at_top && pending_len == 0;
          // A block can be the condition itself or an operand within it.
          // Whitespace and comments do not consume the operand slot.
          bool operand_start = expects_condition;
          if (c == ' ' || (c >= '\t' && c <= '\r')) {
            advance(lexer);
            continue;
          }
          if (c != '/') {
            expects_condition = at_top && pending_len && c > 0 && c < 128 &&
                                strchr("=!~+-*%&|^", (int)c) != NULL;
          }
          bool type_start = last_top_char == '<' || last_top_char == ',' ||
                            last_top_char == '-' || last_top_char == '=' ||
                            last_top_char == '*' || last_top_char == TYPE_MODE ||
                            last_top_char == TYPE_GROUP;
          bool keyword_start = type_start || operand_start || last_top_char == '}' ||
                               last_top_char == ELSE_HEADER;
          if (at_top && (ambiguous_operand || keyword_start) &&
              (c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))) {
            // Keep one character beyond the longest keyword to reject prefixes.
            char word[7] = {0};
            int len = 0;
            while (true) {
              int32_t next = lexer->lookahead;
              if (next != '_' && !(next >= '0' && next <= '9') &&
                  !(next >= 'a' && next <= 'z') && !(next >= 'A' && next <= 'Z')) break;
              if (len < 6) word[len++] = (char)next;
              advance(lexer);
            }
            // A word after the never type can only introduce a qualified path.
            if (ambiguous_operand && last_top_char == '!' && strcmp(word, "as")) goto not_generic;
            bool else_if = last_top_char == ELSE_HEADER && !strcmp(word, "if");
            last_top_char = c;
            if (ambiguous_operand && !strcmp(word, "as") &&
                (!qualified_len || qualified_angles[qualified_len - 1] != angle_depth)) {
              goto not_generic;
            }
            if (!keyword_start) continue;
            if (operand_start && !strcmp(word, "let")) {
              // A record pattern in if-let can have braces before the
              // assignment. They do not start the conditional body.
              in_let_pattern = true;
            } else if (!strcmp(word, "ref") || !strcmp(word, "own") || !strcmp(word, "mut")) {
              if (c == 'm' && lexer->lookahead == '?') advance(lexer);
              last_top_char = TYPE_MODE;
            } else if (!strcmp(word, "if") || !strcmp(word, "match") || !strcmp(word, "else")) {
              // An else-if continues the pending else at the same angle depth.
              if (!else_if) {
                if (pending_len == 64) goto not_generic;
                shift_angles[pending_len] = -1;
                pending_angles[pending_len++] = angle_depth;
              }
              expects_condition = c != 'e';
              if (!expects_condition) last_top_char = ELSE_HEADER;
            }
            continue;
          }

          // The never type ends an operand. Ignore trivia until the delimiter
          // so that a commented unary expression still rejects the generic.
          if (ambiguous_operand && last_top_char == '!' && c != ',' && c != '>' && c != ')' &&
              c != '/') goto not_generic;
          switch (c) {
            case '(':
              if (ambiguous_operand && type_start && type_parens < 64) {
                group_angles[type_parens++] = angle_depth;
                last_top_char = TYPE_GROUP;
              }
              paren_depth++;
              advance(lexer);
              continue;
            case ')':
              if (paren_depth == 0) goto not_generic;
              if (paren_depth == type_parens) {
                if (angle_depth != group_angles[--type_parens]) goto not_generic;
              }
              paren_depth--;
              if (paren_depth == type_parens && !brace_depth && !bracket_depth) last_top_char = ')';
              advance(lexer);
              continue;
            case '[':
              // An array type starts an operand. After a value this is indexing.
              if (ambiguous_operand && !type_start) goto not_generic;
              bracket_depth++;
              advance(lexer);
              continue;
            case ']':
              if (bracket_depth == 0) goto not_generic;
              bracket_depth--;
              if (paren_depth == type_parens && !brace_depth && !bracket_depth) last_top_char = ']';
              advance(lexer);
              continue;
            case '{':
              if (at_top) {
                if (in_let_pattern || operand_start || last_top_char == '<' || last_top_char == ',') {
                  // A const generic argument can occur inside a conditional
                  // header, as in `if Box<{1}>::FLAG && B { ... }`.
                } else if (pending_len > 0) {
                  // Discard unmatched '<' comparisons from the condition.
                  angle_depth = pending_angles[--pending_len];
                } else {
                  goto not_generic;
                }
              }
              brace_depth++;
              advance(lexer);
              continue;
            case '}':
              if (brace_depth == 0) goto not_generic;
              if (--brace_depth == 0 && paren_depth == type_parens && bracket_depth == 0) {
                last_top_char = '}';
              }
              advance(lexer);
              continue;
            case ';':
              // Semicolons are only valid inside brackets (array types)
              // or braces (const generic blocks)
              if (bracket_depth == 0 && brace_depth == 0) goto not_generic;
              advance(lexer);
              continue;
            case '$': {
              advance(lexer);
              if (!skip_quote_trivia(lexer, true) || lexer->lookahead != '{') goto not_generic;
              int splice_depth = 1;
              advance(lexer);
              while (splice_depth > 0 && !lexer->eof(lexer)) {
                if (lexer->lookahead == '"' || lexer->lookahead == '\'') {
                  advance_over_quoted_literal(lexer);
                  continue;
                }
                if (lexer->lookahead == '/') { advance_over_comment(lexer); continue; }
                if (lexer->lookahead == '{') splice_depth++;
                if (lexer->lookahead == '}') splice_depth--;
                advance(lexer);
              }
              if (splice_depth != 0) goto not_generic;
              if (at_top) last_top_char = '$';
              continue;
            }
            case '|': case '&': case '.':
              advance(lexer);
              if (at_top && pending_len && c != '.' && lexer->lookahead == c) {
                // A short-circuit boundary ends the previous comparison.
                // Its unmatched '<' cannot pair with '>' in the next operand.
                angle_depth = pending_angles[pending_len - 1];
                shift_angles[pending_len - 1] = -1;
                advance(lexer);
                continue;
              }
              if (ambiguous_operand ||
                  (pending_len == 0 && at_top && lexer->lookahead == c)) goto not_generic;
              continue;
            case '!':
              advance(lexer);
              if (ambiguous_operand && lexer->lookahead == '=') goto not_generic;
              if (at_top) last_top_char = c;
              continue;
            case '*':
              // A kind or pointer can start at a type boundary.
              if (ambiguous_operand && !type_start) goto not_generic;
              if (at_top) last_top_char = c;
              advance(lexer);
              continue;
            case '\'':
            case '"':
              advance_over_quoted_literal(lexer);
              if (at_top) last_top_char = c;
              continue;
            case '~': case '?': // mut? is consumed with its mode above.
            case '%': case '^': case '+':
              // In declarations, + can separate trait bounds.
              if (ambiguous_operand) goto not_generic;
              advance(lexer);
              continue;
            case '=':
              if (at_top) in_let_pattern = false;
              advance(lexer);
              if (at_top && lexer->lookahead == '=') {
                if (pending_len == 0) goto not_generic;
                advance(lexer);
                continue;
              }
              // Preserve '<' for a comparison with a block RHS, A <= { 1 }.
              if (at_top && last_top_char != '<' && last_top_char != '!') last_top_char = '=';
              // => at top level is a match arm separator -- can't be in generics
              // (= alone IS valid: assoc type args like Item = T)
              if (at_top &&
                  lexer->lookahead == '>') goto not_generic;
              continue;
            case '<':
              if (at_top) {
                last_top_char = '<';
                advance(lexer);
                if (pending_len && lexer->lookahead == '<') {
                  // Remember the depth independently of any earlier comparison.
                  shift_angles[pending_len - 1] = angle_depth;
                  advance(lexer);
                  expects_condition = true;
                  continue;
                }
                if (ambiguous_operand && type_start) {
                  if (qualified_len == 64) goto not_generic;
                  qualified_angles[qualified_len++] = angle_depth + 1;
                }
                angle_depth++;
                // A tuple element may contain a qualified argument: Wrap<<T as Tr>::Out>.
                if (type_parens == 0 && pending_len == 0 && lexer->lookahead == '<') goto not_generic;
              } else {
                advance(lexer);
              }
              continue;
            case '-':
              if (at_top) last_top_char = c;
              advance(lexer);
              // A callable return arrow does not close generic arguments.
              if (lexer->lookahead == '>') advance(lexer);
              else if (ambiguous_operand) goto not_generic;
              continue;
            case '>':
              if (at_top) {
                // A comparison cannot close the generic enclosing the header.
                if (pending_len > 0 && (angle_depth <= pending_angles[pending_len - 1] ||
                                        angle_depth == shift_angles[pending_len - 1])) {
                  shift_angles[pending_len - 1] = -1;
                  advance(lexer);
                  // As in scan_qualified_path_after_lshift, > followed by ::
                  // identifies the inner path in F<<T as Tr>::Out>. Its
                  // outer argument list still needs one closing angle.
                  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
                  if (lexer->lookahead == ':') {
                    advance(lexer);
                    if (lexer->lookahead == ':') angle_depth++;
                  } else {
                    expects_condition = true;
                  }
                  continue;
                }
                // A shift or comparison inside parentheses cannot close
                // generic arguments outside the group.
                if (type_parens && angle_depth <= group_angles[type_parens - 1]) goto not_generic;
                last_top_char = '>';
                if (qualified_len && qualified_angles[qualified_len - 1] == angle_depth) {
                  qualified_len--;
                }
                angle_depth--;
                if (angle_depth == 0) {
                  // In an expression both are valid, so apply the compiler's
                  // rule: what follows the '>' must be able to follow a path.
                  advance(lexer);
                  is_generic = !valid_symbols[COMPARISON_LT] ||
                               can_follow_generic_path_expr(lexer);
                  goto done_scanning;
                }
              }
              advance(lexer);
              continue;
            case '/':
              advance(lexer);
              if (lexer->lookahead == '/') {
                while (!lexer->eof(lexer) && lexer->lookahead != '\n') advance(lexer);
                continue;
              }
              if (lexer->lookahead == '*') {
                advance(lexer);
                int cd = 1;
                while (cd > 0 && !lexer->eof(lexer)) {
                  if (lexer->lookahead == '*') { advance(lexer); if (!lexer->eof(lexer) && lexer->lookahead == '/') { advance(lexer); cd--; } continue; }
                  if (lexer->lookahead == '/') { advance(lexer); if (!lexer->eof(lexer) && lexer->lookahead == '*') { advance(lexer); cd++; } continue; }
                  advance(lexer);
                }
                continue;
              }
              // Division is valid inside a block or conditional header.
              expects_condition = at_top && pending_len;
              if (ambiguous_operand) goto not_generic;
              if (at_top) last_top_char = '/';
              continue;
            default:
              if (at_top) last_top_char = c;
              advance(lexer);
              continue;
          }
        }

        not_generic:
        done_scanning:

        if (is_generic) {
          lexer->result_symbol = GENERIC_OPEN;
          return true;
        }
      }

      // Not a generic -- emit comparison '<' if valid
      if (valid_symbols[COMPARISON_LT]) {
        lexer->result_symbol = COMPARISON_LT;
        return true;
      }
    }
  }

  // Handle block comment content and end
  if (valid_symbols[BLOCK_COMMENT_CONTENT] || valid_symbols[BLOCK_COMMENT_END]) {
    int depth = 1;
    bool has_content = false;

    while (depth > 0 && !lexer->eof(lexer)) {
      if (lexer->lookahead == '/') {
        advance(lexer);
        if (lexer->lookahead == '*') {
          advance(lexer);
          depth++;
          has_content = true;
          continue;
        }
        has_content = true;
        continue;
      }

      if (lexer->lookahead == '*') {
        if (depth == 1) {
          if (has_content) {
            lexer->result_symbol = BLOCK_COMMENT_CONTENT;
            return true;
          }
          advance(lexer);
          if (lexer->lookahead == '/') {
            advance(lexer);
            lexer->result_symbol = BLOCK_COMMENT_END;
            return true;
          }
          has_content = true;
          continue;
        }

        advance(lexer);
        if (lexer->lookahead == '/') {
          advance(lexer);
          depth--;
          has_content = true;
          continue;
        }
        has_content = true;
        continue;
      }

      advance(lexer);
      has_content = true;
    }

    if (has_content) {
      lexer->result_symbol = BLOCK_COMMENT_CONTENT;
      return true;
    }
    if (depth == 0) {
      lexer->result_symbol = BLOCK_COMMENT_END;
      return true;
    }
  }

  if (valid_symbols[DEFAULT_BOUND_IDENTIFIER]) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') skip(lexer);
    if (!scan_plain_identifier(lexer)) return false;
    lexer->mark_end(lexer);
    lexer->result_symbol = DEFAULT_BOUND_IDENTIFIER;
    return true;
  }

  if (valid_symbols[KIND_GENERIC_START] || valid_symbols[KIND_ARROW_NAME] ||
      valid_symbols[KIND_NAME] || valid_symbols[KIND_OPEN] ||
      valid_symbols[KIND_CLOSE] || valid_symbols[KIND_STAR]) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' ||
           lexer->lookahead == '\r' || lexer->lookahead == '\n') skip(lexer);
    if (valid_symbols[KIND_GENERIC_START]) {
      lexer->result_symbol = KIND_GENERIC_START;
      return scan_kind_generic_start(lexer);
    }
    // Inspect the gap from the preceding token. Once a comment has been
    // consumed as an extra, the next token cannot tell it was there.
    enum TokenType symbol;
    switch (lexer->lookahead) {
      case '(': symbol = KIND_OPEN; advance(lexer); break;
      case ')': symbol = KIND_CLOSE; advance(lexer); break;
      case '*': symbol = KIND_STAR; advance(lexer); break;
      default:
        if (!scan_plain_identifier(lexer)) return false;
        symbol = KIND_NAME;
    }
    lexer->mark_end(lexer);
    if (symbol == KIND_OPEN) {
      lexer->result_symbol = KIND_OPEN;
      return valid_symbols[KIND_OPEN] && starts_kind_atom(lexer);
    }
    advance_kind_space(lexer);
    if (lexer->lookahead == '-') {
      if (!scan_kind_arrow(lexer)) return false;
      if (symbol == KIND_NAME) symbol = KIND_ARROW_NAME;
    } else if ((lexer->lookahead == '/' || lexer->lookahead == '\n' ||
                lexer->lookahead == '\r') && skip_quote_trivia(lexer, true) &&
               (lexer->lookahead == ')' || lexer->lookahead == '-')) {
      // A line break or comment may follow a complete kind, but cannot
      // separate the tokens of an arrow or a parenthesized kind.
      return false;
    }
    lexer->result_symbol = symbol;
    return valid_symbols[symbol];
  }

  return false;
}
