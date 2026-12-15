// Package headers reads Bosatsu package headers without the compiler.
//
// It accepts the same header grammar as the compiler's `tool headers` and
// reports the same facts: the package name, each import's package with its
// original and local names, and the packages named by `exposes`. The grammar
// is Package.headerParser followed by PackageResolver's body check, both in
// core/src/main/scala/dev/bosatsu. Those are cats-parse parsers, so this file
// keeps their structure and their commit rules: a failure that consumed no
// input lets an alternative or an optional item proceed, and a failure that
// consumed input rejects the file.
//
// The Bazel harness (scripts/test_bazel_rules.py) runs this reader and the
// jar over every tracked .bosatsu file and the fixtures in testdata, and
// requires the same JSON for every file the jar accepts and a rejection for
// every file it rejects.
package headers

import (
	"fmt"
	"strings"
	"unicode/utf8"
)

// Name is one imported name in its source spelling, as the compiler's
// Identifier.sourceCodeRepr writes it.
type Name struct {
	Original string
	Local    string
}

// Import is one `from Package import ...` clause.
type Import struct {
	Package string
	Names   []Name
}

// Header is a parsed package header. Imports and Exposes keep source order,
// one Import per clause.
type Header struct {
	Package string
	Imports []Import
	Exposes []string
}

// ParseError locates a rejected header. Line and Column count from 1, and
// Column counts Unicode code points.
type ParseError struct {
	Line    int
	Column  int
	Message string
}

func (e *ParseError) Error() string {
	return fmt.Sprintf("%d:%d: %s", e.Line, e.Column, e.Message)
}

// Parse reads the header of one source file. Malformed UTF-8 decodes to
// U+FFFD, as the JVM's lenient decoder does, so only a backticked import
// name holding malformed bytes can be spelled differently from the jar.
func Parse(src []byte) (*Header, error) {
	p := &parser{src: decode(src)}
	h, r := p.header()
	if r == ok {
		if at, found := p.unexpectedHeader(); found {
			// This is the reason, whatever the probes before it noted.
			p.errPos = at
			p.errMsg = "a header keyword starts the body: header clauses go in the order package, from, export, exposes"
			r = arrested
		}
	}
	if r != ok {
		return nil, p.parseError()
	}
	return h, nil
}

func decode(src []byte) []rune {
	runes := make([]rune, 0, len(src))
	for len(src) > 0 {
		r, size := utf8.DecodeRune(src)
		runes = append(runes, r)
		src = src[size:]
	}
	return runes
}

// result is the outcome of one parse step. epsilon is a failure that consumed
// no input and left pos where the step started; arrested is a failure after
// consuming input, which no enclosing alternative may recover from.
type result int

const (
	ok result = iota
	epsilon
	arrested
)

type parser struct {
	src []rune
	pos int
	// The farthest failure seen, for the error message. Lookahead probes,
	// such as trying `as` after a name, record nothing: only a step that must
	// succeed does, so the message names what the header needed there.
	errPos int
	errMsg string
}

// note records a failure; the first one at the farthest position is kept, so
// an inner step's reason wins over its callers' at the same position.
func (p *parser) note(pos int, msg string) {
	if p.errMsg == "" || pos > p.errPos {
		p.errPos = pos
		p.errMsg = msg
	}
}

func (p *parser) parseError() *ParseError {
	line, col := 1, 1
	for i := 0; i < p.errPos && i < len(p.src); i++ {
		if p.src[i] == '\n' {
			line++
			col = 1
		} else {
			col++
		}
	}
	msg := p.errMsg
	if msg == "" {
		msg = "invalid package header"
	}
	return &ParseError{Line: line, Column: col, Message: msg}
}

// fail reports a failure at the current position. It is epsilon when the
// step consumed nothing since start, which it then restores.
func (p *parser) fail(start int, msg string) result {
	p.note(p.pos, msg)
	if p.pos == start {
		return epsilon
	}
	return arrested
}

func (p *parser) at(offset int) rune {
	i := p.pos + offset
	if i < len(p.src) {
		return p.src[i]
	}
	return -1
}

func (p *parser) eof() bool { return p.pos >= len(p.src) }

func (p *parser) hasPrefix(s string) bool {
	i := p.pos
	for _, r := range s {
		if i >= len(p.src) || p.src[i] != r {
			return false
		}
		i++
	}
	return true
}

// lit is P.string: it matches all of s or consumes nothing.
func (p *parser) lit(s string) bool {
	if p.hasPrefix(s) {
		p.pos += utf8.RuneCountInString(s)
		return true
	}
	return false
}

func isSpace(r rune) bool { return r == ' ' || r == '\t' }

// spaces is Parser.spaces: one or more spaces or tabs.
func (p *parser) spaces() bool {
	start := p.pos
	p.maybeSpace()
	return p.pos > start
}

func (p *parser) maybeSpace() {
	for isSpace(p.at(0)) {
		p.pos++
	}
}

// javaWhitespace is java.lang.Character.isWhitespace, which
// Parser.spacesAndLines uses: the space, line and paragraph separators other
// than the no-break spaces U+00A0, U+2007 and U+202F, plus tab through
// carriage return and U+001C to U+001F.
func javaWhitespace(r rune) bool {
	switch {
	case r >= '\t' && r <= '\r', r >= '\u001c' && r <= '\u001f':
		return true
	case r == ' ', r == '\u1680', r >= '\u2000' && r <= '\u2006', r >= '\u2008' && r <= '\u200a':
		return true
	case r == '\u2028', r == '\u2029', r == '\u205f', r == '\u3000':
		return true
	}
	return false
}

// toLineEnd is P.until0(Parser.termination): everything before the next
// newline or the end of input.
func (p *parser) toLineEnd() {
	for !p.eof() && p.at(0) != '\n' {
		p.pos++
	}
}

// maybeSpacesAndCommentLines is Parser.maybeSpacesAndCommentLines:
// whitespace, including newlines, and full # comments.
func (p *parser) maybeSpacesAndCommentLines() {
	for {
		switch {
		case javaWhitespace(p.at(0)):
			for javaWhitespace(p.at(0)) {
				p.pos++
			}
		case p.at(0) == '#':
			p.toLineEnd()
			if !p.eof() {
				p.pos++
			}
		default:
			return
		}
	}
}

// headerSpaceComment is Package.headerSpaceCommentParser: optional spaces,
// then an optional # comment to the end of the line.
func (p *parser) headerSpaceComment() {
	p.maybeSpace()
	if p.at(0) == '#' {
		p.toLineEnd()
	}
}

// headerEol is Package.headerEolParser: optional spaces and comment, then a
// newline or the end of input.
func (p *parser) headerEol() result {
	start := p.pos
	p.headerSpaceComment()
	if p.eof() {
		return ok
	}
	if p.at(0) == '\n' {
		p.pos++
		return ok
	}
	return p.fail(start, "expected the end of the line")
}

// padded is Padding.parser(item, headerSpaceCommentParser): any blank or
// comment-only lines, then item. Like `spacing.soft ~ item`, an item that
// fails without consuming input also gives back the lines.
func (p *parser) padded(item func() result) result {
	start := p.pos
	for {
		line := p.pos
		p.headerSpaceComment()
		if p.at(0) == '\n' {
			p.pos++
			continue
		}
		p.pos = line
		break
	}
	r := item()
	if r == epsilon {
		p.pos = start
	}
	return r
}

func isIdentChar(r rune) bool {
	return r == '_' || (r >= 'a' && r <= 'z') || (r >= 'A' && r <= 'Z') || (r >= '0' && r <= '9')
}

// ident reads Parser.lowerIdent or Parser.upperIdent.
func (p *parser) ident(first func(rune) bool) (string, bool) {
	if !first(p.at(0)) {
		return "", false
	}
	start := p.pos
	p.pos++
	for isIdentChar(p.at(0)) {
		p.pos++
	}
	return string(p.src[start:p.pos]), true
}

func isLower(r rune) bool { return r >= 'a' && r <= 'z' }
func isUpper(r rune) bool { return r >= 'A' && r <= 'Z' }

func (p *parser) lowerIdent() (string, bool) { return p.ident(isLower) }
func (p *parser) upperIdent() (string, bool) { return p.ident(isUpper) }

// packageName is PackageName.parser: uppercase names joined by '/'.
func (p *parser) packageName() (string, result) {
	start := p.pos
	if _, good := p.upperIdent(); !good {
		return "", epsilon
	}
	for p.at(0) == '/' {
		p.pos++
		if _, good := p.upperIdent(); !good {
			p.note(p.pos, "expected a capitalized name after / in a package name")
			return "", arrested
		}
	}
	return string(p.src[start:p.pos]), ok
}

// Operators.singleToks and Operators.multiToks.
func isSingleTok(r rune) bool { return strings.ContainsRune("/%*-+<>!$&^|?~", r) }
func isMultiTok(r rune) bool  { return isSingleTok(r) || r == '.' || r == '=' }

// operatorToken is Operators.operatorToken. "<-", "=" and "->" need at least
// one more operator character, and once one of them matched no shorter
// reading is tried; a leading '.' needs a second character.
func (p *parser) operatorToken() (string, result) {
	start := p.pos
	rest := func() {
		for isMultiTok(p.at(0)) {
			p.pos++
		}
	}
	switch {
	case p.hasPrefix("<-") || p.hasPrefix("->") || p.at(0) == '=':
		if p.at(0) == '=' {
			p.pos++
		} else {
			p.pos += 2
		}
		if !isMultiTok(p.at(0)) {
			return "", p.fail(start, "expected another operator character")
		}
		rest()
	case isSingleTok(p.at(0)):
		p.pos++
		rest()
	case p.at(0) == '.':
		p.pos++
		if !isMultiTok(p.at(0)) {
			return "", p.fail(start, "expected another operator character")
		}
		rest()
	default:
		return "", p.fail(start, "expected an operator")
	}
	return string(p.src[start:p.pos]), ok
}

type identKind int

const (
	bindableKind identKind = iota
	constructorKind
)

var kindNames = map[identKind]string{
	bindableKind:    "a lowercase, backticked or operator name",
	constructorKind: "a capitalized name",
}

// bindable is Identifier.bindableParser: `operator` and an operator, a
// lowercase name, or a backticked name.
func (p *parser) bindable() (string, result) {
	start := p.pos
	if p.lit("operator") {
		if p.spaces() {
			op, r := p.operatorToken()
			if r != ok {
				return "", arrested
			}
			return "operator " + op, ok
		}
		p.pos = start
	}
	if name, good := p.lowerIdent(); good {
		return name, ok
	}
	if p.at(0) == '`' {
		return p.backticked()
	}
	return "", epsilon
}

func (p *parser) identifier(kind identKind) (string, result) {
	if kind == bindableKind {
		return p.bindable()
	}
	if name, good := p.upperIdent(); good {
		return name, ok
	}
	return "", epsilon
}

// importedName is ImportedName.parser: a name, then optionally `as` and a
// local name of the same kind.
func (p *parser) importedName() (Name, result) {
	for _, kind := range []identKind{bindableKind, constructorKind} {
		original, r := p.identifier(kind)
		if r == epsilon {
			continue
		}
		if r == arrested {
			return Name{}, arrested
		}
		local := original
		// (spaces.soft *> "as") *> spaces *> name, optionally.
		before := p.pos
		if p.spaces() && p.lit("as") {
			// Once `as` follows a space, a space and a name must follow.
			var name string
			r := arrested
			if p.spaces() {
				name, r = p.identifier(kind)
			}
			if r != ok {
				p.note(p.pos, "expected "+kindNames[kind]+" after as")
				return Name{}, arrested
			}
			local = name
		} else {
			p.pos = before
		}
		return Name{Original: original, Local: local}, ok
	}
	return Name{}, epsilon
}

// exportedName is ExportedName.parser. Exports are checked, not reported.
func (p *parser) exportedName() result {
	_, r := p.bindable()
	if r != epsilon {
		return r
	}
	if _, good := p.upperIdent(); !good {
		return epsilon
	}
	if p.hasPrefix("()") {
		p.pos += 2
	}
	return ok
}

// list is Combinators.nonEmptyListOfWs(ws): items separated by commas with
// ws around them and an optional trailing comma. A separator followed by
// something that is not an item is given back, as repSep's soft product does.
func (p *parser) list(item func() result, ws func()) result {
	if r := item(); r != ok {
		return r
	}
	for {
		sep := p.pos
		ws()
		if p.at(0) != ',' {
			p.pos = sep
			break
		}
		p.pos++
		ws()
		r := item()
		if r == epsilon {
			p.pos = sep
			break
		}
		if r == arrested {
			return arrested
		}
	}
	trail := p.pos
	ws()
	if p.at(0) == ',' {
		p.pos++
	} else {
		p.pos = trail
	}
	return ok
}

// parens is Parser.parens(pa, maybeSpacesAndCommentLines). Once '(' matches,
// any failure rejects. what names the items, for the error message.
func (p *parser) parens(inner func() result, what string) result {
	if p.at(0) != '(' {
		return epsilon
	}
	p.pos++
	p.maybeSpacesAndCommentLines()
	if r := inner(); r != ok {
		p.note(p.pos, "expected "+what)
		return arrested
	}
	p.maybeSpacesAndCommentLines()
	if p.at(0) != ')' {
		p.note(p.pos, "expected ',' or ')'")
		return arrested
	}
	p.pos++
	return ok
}

// itemsMaybeParens is Combinators.itemsMaybeParens: a parenthesized list
// that may span lines, or a list on one line.
func (p *parser) itemsMaybeParens(item func() result, what string) result {
	if p.at(0) == '(' {
		return p.parens(func() result { return p.list(item, p.maybeSpacesAndCommentLines) }, what)
	}
	if r := p.list(item, p.maybeSpace); r != ok {
		p.note(p.pos, "expected "+what)
		return arrested
	}
	return ok
}

// keywordThenSpaces is `P.string(kw).soft ~ spaces`: the keyword and the
// spaces after it, or nothing.
func (p *parser) keywordThenSpaces(kw string) bool {
	start := p.pos
	if p.lit(kw) && p.spaces() {
		return true
	}
	p.pos = start
	return false
}

func (p *parser) header() (*Header, result) {
	h := &Header{}
	r := p.padded(func() result {
		if !p.keywordThenSpaces("package") {
			return epsilon
		}
		name, r := p.packageName()
		if r != ok {
			p.note(p.pos, "expected a package name after package")
			return arrested
		}
		h.Package = name
		if p.headerEol() != ok {
			return arrested
		}
		return ok
	})
	if r != ok {
		p.note(p.pos, "expected a package line: package and the package name")
		return nil, r
	}

	// Import.parser: ("from" ~ spaces).backtrack, a package name, spaces,
	// "import", spaces and the names.
	for {
		r := p.padded(func() result {
			if !p.keywordThenSpaces("from") {
				return epsilon
			}
			pkg, r := p.packageName()
			if r != ok {
				p.note(p.pos, "expected a package name after from")
				return arrested
			}
			if !p.spaces() || !p.lit("import") {
				p.note(p.pos, "expected import after the package name")
				return arrested
			}
			if !p.spaces() {
				p.note(p.pos, "expected a space and an imported name after import")
				return arrested
			}
			imp := Import{Package: pkg}
			r = p.itemsMaybeParens(func() result {
				name, r := p.importedName()
				if r == ok {
					imp.Names = append(imp.Names, name)
				}
				return r
			}, "an imported name")
			if r != ok {
				return arrested
			}
			if p.headerEol() != ok {
				return arrested
			}
			h.Imports = append(h.Imports, imp)
			return ok
		})
		if r == epsilon {
			break
		}
		if r == arrested {
			return nil, arrested
		}
	}

	// At most one export clause.
	r = p.padded(func() result {
		if !p.keywordThenSpaces("export") {
			return epsilon
		}
		if p.itemsMaybeParens(p.exportedName, "an exported name") != ok {
			return arrested
		}
		if p.headerEol() != ok {
			return arrested
		}
		return ok
	})
	if r == arrested {
		return nil, arrested
	}

	// Package.headerExposeItemsParser: a parenthesized list, possibly empty,
	// or a list on one line.
	for {
		r := p.padded(func() result {
			if !p.keywordThenSpaces("exposes") {
				return epsilon
			}
			var names []string
			pkgItem := func() result {
				name, r := p.packageName()
				if r == ok {
					names = append(names, name)
				}
				return r
			}
			items := p.pos
			r := p.parens(func() result {
				if r := p.list(pkgItem, p.maybeSpacesAndCommentLines); r != epsilon {
					return r
				}
				return ok
			}, "an exposed package name")
			if r != ok {
				// parensLines0Cut.backtrack, then the one-line form.
				p.pos = items
				names = nil
				if p.list(pkgItem, p.maybeSpace) != ok {
					p.note(p.pos, "expected an exposed package name")
					return arrested
				}
			}
			if p.headerEol() != ok {
				return arrested
			}
			h.Exposes = append(h.Exposes, names...)
			return ok
		})
		if r == epsilon {
			break
		}
		if r == arrested {
			return nil, arrested
		}
	}
	return h, ok
}

var headerKeywords = map[string]bool{"package": true, "from": true, "export": true, "exposes": true}

// unexpectedHeader is PackageResolver's check at the first body position:
// after blank and comment lines, a line that starts with a header keyword
// must start a binding, such as `from = 1` or `export: Int = 1`.
func (p *parser) unexpectedHeader() (int, bool) {
	start := p.pos
	at := start
	found := p.padded(func() result {
		at = p.pos
		kw, good := p.lowerIdent()
		if !good || !headerKeywords[kw] {
			return epsilon
		}
		if p.bindingHead() {
			return epsilon
		}
		return ok
	}) == ok
	p.pos = start
	return at, found
}

// bindingHead approximates Statement.bindingHead for a pattern that is just
// the keyword p has read: it accepts `=` (but not `==`), a type annotation,
// `as`, or a union `|` after the name. The compiler parses the whole binding
// head, so it rejects some lines this accepts, such as `from: ! = 1`; those
// lines fail the compiler's full parse too, so no build depends on the
// difference.
func (p *parser) bindingHead() bool {
	start := p.pos
	defer func() { p.pos = start }()
	p.maybeSpace()
	switch {
	case p.at(0) == '=':
		return !isMultiTok(p.at(1))
	case p.at(0) == ':':
		return true
	case p.pos > start && p.hasPrefix("as") && isSpace(p.at(2)):
		return true
	}
	p.pos = start
	p.maybeSpacesAndCommentLines()
	return p.at(0) == '|'
}

// backticked is StringUtil.escapedString('`'), spelled back as
// Identifier.Backticked.sourceCodeRepr writes it: with StringUtil.escape.
func (p *parser) backticked() (string, result) {
	p.pos++
	var value []rune
	for {
		if p.eof() {
			p.note(p.pos, "unterminated backticked name")
			return "", arrested
		}
		c := p.at(0)
		if c == '`' {
			p.pos++
			break
		}
		if c != '\\' {
			value = append(value, c)
			p.pos++
			continue
		}
		if p.at(1) == '\n' {
			// A line continuation produces no character.
			p.pos += 2
			continue
		}
		cp, good := p.escapedToken()
		if !good {
			return "", arrested
		}
		value = append(value, cp)
	}
	return "`" + escapeBackticked(value) + "`", ok
}

// StringUtil.decodeTable.
var decodeTable = map[rune]rune{
	'\\': '\\', '\'': '\'', '"': '"', '$': '$', '`': '`',
	'a': 7, 'b': 8, 'f': 12, 'n': '\n', 'r': '\r', 't': '\t', 'v': 11,
}

var encodeTable = func() map[rune]string {
	table := make(map[rune]string, len(decodeTable))
	for key, value := range decodeTable {
		table[value] = `\` + string(key)
	}
	return table
}()

func hexValue(r rune) (int, bool) {
	switch {
	case r >= '0' && r <= '9':
		return int(r - '0'), true
	case r >= 'a' && r <= 'f':
		return int(r-'a') + 10, true
	case r >= 'A' && r <= 'F':
		return int(r-'A') + 10, true
	}
	return 0, false
}

// escapedToken is StringUtil.escapedToken, at a backslash.
func (p *parser) escapedToken() (rune, bool) {
	kind := p.at(1)
	if value, found := decodeTable[kind]; found {
		p.pos += 2
		return value, true
	}
	digits := func(count, base int) (int64, bool) {
		var value int64
		for i := 0; i < count; i++ {
			d, good := hexValue(p.at(2 + i))
			if !good || d >= base {
				p.note(p.pos+2+i, "invalid escape in backticked name")
				return 0, false
			}
			value = value*int64(base) + int64(d)
		}
		p.pos += 2 + count
		return value, true
	}
	var value int64
	var good bool
	switch kind {
	case 'u':
		value, good = digits(4, 16)
	case 'x':
		value, good = digits(2, 16)
	case 'U':
		value, good = digits(8, 16)
	case 'o':
		value, good = digits(2, 8)
	default:
		p.note(p.pos+1, "invalid escape in backticked name")
		return 0, false
	}
	if !good {
		return 0, false
	}
	if (kind == 'u' || kind == 'U') && (value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff)) {
		p.note(p.pos, "a \\u or \\U escape must be a Unicode scalar value")
		return 0, false
	}
	return rune(value), true
}

// escapeBackticked is StringUtil.escape('`', _).
func escapeBackticked(value []rune) string {
	var b strings.Builder
	for _, c := range value {
		if esc, found := encodeTable[c]; found {
			b.WriteString(esc)
		} else if c < ' ' {
			fmt.Fprintf(&b, `\u%04x`, c)
		} else {
			b.WriteRune(c)
		}
	}
	return b.String()
}
