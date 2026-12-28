#include <stdbool.h>
#include <stdint.h>
#include <string.h>
#include <tree_sitter/alloc.h>
#include <tree_sitter/parser.h>

enum TokenType {
  NEWLINE,
  END_OF_FILE,
  INDENT,
  DEDENT,
  ENUM_DEDENT,
  TRAILING_DOT,
  COMMENT,
  SINGLE_CONTENT,
  DOUBLE_CONTENT,
};

// The root column (zero) is implicit. Every saved stack must fit in the
// incremental parser's serialization buffer, including at maximum depth.
typedef struct {
  uint16_t columns[TREE_SITTER_SERIALIZATION_BUFFER_SIZE / sizeof(uint16_t)];
  unsigned depth;
} Scanner;

void *tree_sitter_bosatsu_external_scanner_create(void) {
  return ts_calloc(1, sizeof(Scanner));
}

void tree_sitter_bosatsu_external_scanner_destroy(void *payload) {
  ts_free(payload);
}

unsigned tree_sitter_bosatsu_external_scanner_serialize(void *payload, char *buffer) {
  const Scanner *scanner = payload;
  unsigned size = scanner->depth * sizeof(uint16_t);
  memcpy(buffer, scanner->columns, size);
  return size;
}

void tree_sitter_bosatsu_external_scanner_deserialize(
    void *payload,
    const char *buffer,
    unsigned length
) {
  Scanner *scanner = payload;
  if (length > sizeof(scanner->columns) || length % sizeof(uint16_t) != 0) {
    length = 0;
  }
  scanner->depth = length / sizeof(uint16_t);
  if (length > 0) memcpy(scanner->columns, buffer, length);
}

static unsigned spaces(TSLexer *lexer) {
  unsigned column = 0;
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
    column += lexer->lookahead == '\t' ? 8 : 1;
    lexer->advance(lexer, false);
  }
  return column;
}

// The grammar supplies the delimiter, so nested strings need no scanner stack.
// If the user has not closed a string yet, leave lines after the first for
// error recovery instead of swallowing the rest of the buffer as string text.
static bool string_content(TSLexer *lexer, bool single) {
  int32_t quote = single ? '\'' : '"';
  bool multiline = false;
  bool has_content = false;
  while (!lexer->eof(lexer) && lexer->lookahead != quote &&
         lexer->lookahead != '\\' && lexer->lookahead != '$') {
    if (!multiline && lexer->lookahead == '\n') {
      lexer->mark_end(lexer);
      multiline = true;
    }
    lexer->advance(lexer, false);
    if (!multiline) has_content = true;
  }
  if (!multiline || !lexer->eof(lexer)) {
    lexer->mark_end(lexer);
    has_content = has_content || multiline;
  }
  lexer->result_symbol = single ? SINGLE_CONTENT : DOUBLE_CONTENT;
  return has_content;
}

bool tree_sitter_bosatsu_external_scanner_scan(
    void *payload,
    TSLexer *lexer,
    const bool *valid
) {
  Scanner *scanner = payload;
  // During error recovery all external tokens are enabled.
  bool recovering = valid[SINGLE_CONTENT] && valid[DOUBLE_CONTENT];
  if (!recovering && (valid[SINGLE_CONTENT] || valid[DOUBLE_CONTENT])) {
    return string_content(lexer, valid[SINGLE_CONTENT]);
  }

  // Lit.float64TrailingDotEnd: the dot of 5. belongs to the literal,
  // but 5.sub(1), 5.`f`() and 5.(f)() are method calls.
  if (!recovering && valid[TRAILING_DOT] && lexer->lookahead == '.') {
    lexer->advance(lexer, false);
    int32_t next = lexer->lookahead;
    lexer->result_symbol = TRAILING_DOT;
    return !(('a' <= next && next <= 'z') || next == '`' || next == '(');
  }

  // Leave the line break for the enclosing statement after each dedent.
  // One lookahead can close several blocks, including at EOF without a LF.
  lexer->mark_end(lexer);
  spaces(lexer);
  // Comments can contain arbitrary code points, even a literal NUL.
  // Only eof(), not a zero lookahead, marks the end of the input.
  if (valid[COMMENT] && lexer->lookahead == '#') {
    while (!lexer->eof(lexer) && lexer->lookahead != '\n') {
      lexer->advance(lexer, false);
    }
    lexer->mark_end(lexer);
    lexer->result_symbol = COMMENT;
    return true;
  }
  bool newline = false;
  unsigned column = 0;
  while (lexer->lookahead == '\n' || lexer->lookahead == '\r') {
    newline = true;
    lexer->advance(lexer, false);
    column = spaces(lexer);
  }

  // A block used as an argument can end directly before the closing
  // delimiter or comma. Commas inside enum bodies separate variants.
  bool closing = lexer->lookahead == ')' || lexer->lookahead == ']' ||
                 lexer->lookahead == '}' || lexer->lookahead == ',';
  if (!newline && !closing && !lexer->eof(lexer)) return false;
  unsigned current = scanner->depth ? scanner->columns[scanner->depth - 1] : 0;
  bool outdent = (newline && column < current) || lexer->eof(lexer);
  if (scanner->depth && ((valid[DEDENT] && (outdent || closing)) ||
                         (valid[ENUM_DEDENT] && outdent))) {
    scanner->depth--;
    lexer->result_symbol = valid[DEDENT] ? DEDENT : ENUM_DEDENT;
    return true;
  }
  if (!newline) {
    // Only a completed top-level statement can request this zero-width
    // terminator. NEWLINE can repeat inside delimiters and must consume input.
    lexer->result_symbol = END_OF_FILE;
    return !recovering && valid[END_OF_FILE] && lexer->eof(lexer);
  }
  if (!recovering && valid[INDENT] && column > current && column <= UINT16_MAX &&
      scanner->depth < sizeof(scanner->columns) / sizeof(uint16_t)) {
    scanner->columns[scanner->depth++] = column;
    lexer->result_symbol = INDENT;
  } else if (valid[NEWLINE]) {
    lexer->result_symbol = NEWLINE;
  } else {
    return false;
  }
  lexer->mark_end(lexer);
  return true;
}
