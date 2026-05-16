package main

import "core:fmt"
import "core:os"
import "core:strings"
import "core:unicode"

Parser :: struct {
	text: string,
	pos:  int,
}

main :: proc() {
// Lese den gesamten Input von stdin über einen Buffer in einen String-Builder
	b := strings.builder_make()
	defer strings.builder_destroy(&b)

	buf: [4096]byte
	for {
		n, _ := os.read(os.stdin, buf[:])
		if n <= 0 {
			break // EOF oder Error
		}
		strings.write_bytes(&b, buf[:n])
	}

	p := Parser{text = strings.to_string(b), pos = 0}

	ast, err := parse_m_expr(&p)
	if err {
		fmt.eprintfln("Syntax Error an Position %d", p.pos)
		os.exit(1)
	}

	// Gebe den sauberen AST als String an Clojure zurück
	fmt.println(ast)
}

// Überspringt Whitespace
skip_whitespace :: proc(p: ^Parser) {
	for p.pos < len(p.text) {
		r := rune(p.text[p.pos])
		if unicode.is_space(r) {
			p.pos += 1
		} else {
			break
		}
	}
}

// Parst Sequenzen von Ausdrücken
parse_m_expr :: proc(p: ^Parser) -> (string, bool) {
	skip_whitespace(p)
	if p.pos >= len(p.text) { return "", false }

	b := strings.builder_make()
	defer strings.builder_destroy(&b)

	for p.pos < len(p.text) {
		skip_whitespace(p)
		if p.pos >= len(p.text) || p.text[p.pos] == ')' { break }

		expr, err := parse_expr(p)
		if err { return "", true }

		if len(b.buf) > 0 {
			strings.write_string(&b, " ")
		}
		strings.write_string(&b, expr)
	}

	return strings.clone(strings.to_string(b)), false
}

// Parst einen einzelnen Ausdruck (entspricht :expr)
parse_expr :: proc(p: ^Parser) -> (string, bool) {
	skip_whitespace(p)
	if p.pos >= len(p.text) { return "", true }

	r := p.text[p.pos]

	if r == '(' {
		p.pos += 1 // '(' konsumieren
		inner, err := parse_m_expr(p)
		if err { return "", true }

		skip_whitespace(p)
		if p.pos >= len(p.text) || p.text[p.pos] != ')' {
			return "", true // Fehlende schließende Klammer
		}
		p.pos += 1 // ')' konsumieren

		return fmt.aprintf("(%s)", inner), false
	} else if r == '"' {
		return parse_string(p)
	} else if unicode.is_digit(rune(r)) {
		return parse_integer(p)
	} else {
		return parse_identifier_or_leaf(p)
	}
}

parse_identifier_or_leaf :: proc(p: ^Parser) -> (string, bool) {
	start := p.pos
	for p.pos < len(p.text) {
		r := rune(p.text[p.pos])
		// Strikte Trennung nach deinen Ascii-Regeln (keine Klammern, Quotes, Spaces)
		if unicode.is_space(r) || r == '(' || r == ')' || r == '"' {
			break
		}
		p.pos += 1
	}

	if start == p.pos { return "", true }
	ident := p.text[start:p.pos]

	// Das Leaf 'n' wird wie ein Identifier behandelt, Clojure unterscheidet das später
	return strings.clone(ident), false
}

parse_integer :: proc(p: ^Parser) -> (string, bool) {
	start := p.pos
	for p.pos < len(p.text) && unicode.is_digit(rune(p.text[p.pos])) {
		p.pos += 1
	}
	return strings.clone(p.text[start:p.pos]), false
}

parse_string :: proc(p: ^Parser) -> (string, bool) {
	p.pos += 1 // Initiales '"'
	start := p.pos
	for p.pos < len(p.text) && p.text[p.pos] != '"' {
		p.pos += 1
	}
	if p.pos >= len(p.text) { return "", true } // Unclosed String

	str := p.text[start:p.pos]
	p.pos += 1 // Schließendes '"'

	return fmt.aprintf("\"%s\"", str), false
}