package main

import "core:fmt"
import "core:os"
import "core:strings"
import "core:unicode"
import "core:time"

// =============================================================================
// High-Performance Tree Calculus Graph Reduction Engine
// Call-by-Need spine machine with indirection nodes.
//
// Protocol: reads length-prefixed DAG binary messages from stdin,
// writes length-prefixed DAG binary results to stdout.
// Length prefix: 4 bytes big-endian u32.
// Loops forever until stdin closes (persistent subprocess mode).
// =============================================================================

HEAP_SIZE :: 16_000_000
SPINE_SIZE :: 500_000

Node :: struct { l, r: i32 }

heap:       [HEAP_SIZE]Node
alloc_ptr:  i32 = 1
sp:         [SPINE_SIZE]i32
sp_base:    i32 = 0

new_app :: #force_inline proc(left, right: i32) -> i32 {
	idx := alloc_ptr
	heap[idx] = {left, right}
	alloc_ptr += 1
	return idx
}

resolve :: #force_inline proc(idx: i32) -> i32 {
	curr := idx
	for curr > 0 && heap[curr].l == -1 {
		curr = heap[curr].r
	}
	return curr
}

set_indir :: #force_inline proc(src, target: i32) {
	heap[src] = {-1, target}
}

unwind :: proc(root: i32, base: i32) -> i32 {
	curr := resolve(root)
	d: i32 = 0
	sp[base] = curr
	for curr > 0 {
		d += 1
		curr = resolve(heap[curr].l)
		sp[base + d] = curr
	}
	return d
}

reduce_whnf :: proc(root_in: i32) -> i32 {
	curr := root_in
	my_base := sp_base

	for {
		curr = resolve(curr)
		d := unwind(curr, my_base)
		if d < 3 { return curr }

		arg1_raw := resolve(heap[sp[my_base + d - 1]].r)
		sp_base = my_base + d + 1
		arg1 := reduce_whnf(arg1_raw)
		sp_base = my_base

		d_a1 := unwind(arg1, my_base)
		A: i32 = 0
		B: i32 = 0
		if d_a1 >= 1 { A = resolve(heap[sp[my_base + d_a1 - 1]].r) }
		if d_a1 >= 2 { B = resolve(heap[sp[my_base + d_a1 - 2]].r) }

		d = unwind(curr, my_base)
		arg2     := resolve(heap[sp[my_base + d - 2]].r)
		arg3_raw := resolve(heap[sp[my_base + d - 3]].r)
		redex    := sp[my_base + d - 3]

		if d_a1 == 0 {
			set_indir(redex, arg2)
		} else if d_a1 == 1 {
			ln := new_app(A, arg3_raw)
			rn := new_app(arg2, arg3_raw)
			res := new_app(ln, rn)
			set_indir(redex, res)
		} else {
			sp_base = my_base + d + 1
			arg3 := reduce_whnf(arg3_raw)
			sp_base = my_base

			d3 := unwind(arg3, my_base)
			X: i32 = 0
			Y: i32 = 0
			if d3 >= 1 { X = resolve(heap[sp[my_base + d3 - 1]].r) }
			if d3 >= 2 { Y = resolve(heap[sp[my_base + d3 - 2]].r) }
			d = unwind(curr, my_base)

			if d3 == 0 {
				set_indir(redex, A)
			} else if d3 == 1 {
				res := new_app(B, X)
				set_indir(redex, res)
			} else {
				cx := new_app(arg2, X)
				res := new_app(cx, Y)
				set_indir(redex, res)
			}
		}
	}
}

reduce_nf :: proc(root: i32) -> i32 {
	w := reduce_whnf(root)
	if w <= 0 { return w }
	wl := resolve(heap[w].l)
	wr := resolve(heap[w].r)
	heap[w].l = reduce_nf(wl)
	heap[w].r = reduce_nf(wr)
	return w
}

// =============================================================================
// DAG Binary Protocol
// Tags: 0x00 = leaf, 0x01 = app(L,R), 0x02 XX XX = back-reference
// =============================================================================

DAG_TABLE_SIZE :: 1_000_000
dag_table: [DAG_TABLE_SIZE]i32

parse_dag :: proc(data: []u8, pos: ^int, dag_count: ^i32) -> i32 {
	if pos^ >= len(data) { return 0 }
	tag := data[pos^]
	pos^ += 1

	if tag == 0x00 {
		id := dag_count^; dag_count^ += 1
		dag_table[id] = 0
		return 0
	} else if tag == 0x01 {
		l := parse_dag(data, pos, dag_count)
		r := parse_dag(data, pos, dag_count)
		node := new_app(l, r)
		id := dag_count^; dag_count^ += 1
		dag_table[id] = node
		return node
	} else if tag == 0x02 {
		hi := i32(data[pos^]); pos^ += 1
		lo := i32(data[pos^]); pos^ += 1
		return dag_table[(hi << 8) | lo]
	}
	return 0
}

emit_dag_visited: [HEAP_SIZE]i32
emit_dag_count: i32 = 0

emit_dag :: proc(idx: i32, out: ^[dynamic]u8) {
	node := resolve(idx)
	if node <= 0 {
		append(out, 0x00)
		emit_dag_count += 1
		return
	}
	if emit_dag_visited[node] >= 0 {
		append(out, 0x02)
		append(out, u8(emit_dag_visited[node] >> 8))
		append(out, u8(emit_dag_visited[node] & 0xFF))
		return
	}
	append(out, 0x01)
	emit_dag(resolve(heap[node].l), out)
	emit_dag(resolve(heap[node].r), out)
	emit_dag_visited[node] = emit_dag_count
	emit_dag_count += 1
}

// =============================================================================
// Length-Prefixed I/O
// =============================================================================

read_exact :: proc(n: int) -> ([]u8, bool) {
	buf := make([]u8, n)
	read := 0
	for read < n {
		nr, err := os.read(os.stdin, buf[read:])
		if nr <= 0 { delete(buf); return nil, true }
		read += nr
	}
	return buf, false
}

read_u32 :: proc() -> (u32, bool) {
	buf, err := read_exact(4)
	if err { return 0, true }
	defer delete(buf)
	return u32(buf[0]) << 24 | u32(buf[1]) << 16 | u32(buf[2]) << 8 | u32(buf[3]), false
}

write_u32 :: proc(val: u32) {
	buf: [4]u8
	buf[0] = u8(val >> 24)
	buf[1] = u8(val >> 16)
	buf[2] = u8(val >> 8)
	buf[3] = u8(val)
	os.write(os.stdout, buf[:])
}

// =============================================================================
// Text fallback (for direct CLI usage)
// =============================================================================

Parser :: struct { text: string, pos: int }

skip_ws :: proc(p: ^Parser) {
	for p.pos < len(p.text) && unicode.is_space(rune(p.text[p.pos])) { p.pos += 1 }
}

parse_node :: proc(p: ^Parser) -> (i32, bool) {
	skip_ws(p)
	if p.pos >= len(p.text) { return 0, true }
	if p.text[p.pos] == '(' {
		p.pos += 1
		first, err := parse_node(p)
		if err { return 0, true }
		acc := first
		for {
			skip_ws(p); if p.pos >= len(p.text) { return 0, true }
			if p.text[p.pos] == ')' { p.pos += 1; return acc, false }
			next, err2 := parse_node(p)
			if err2 { return 0, true }
			acc = new_app(acc, next)
		}
	} else {
		start := p.pos
		for p.pos < len(p.text) {
			r := rune(p.text[p.pos])
			if unicode.is_space(r) || r == '(' || r == ')' { break }
			p.pos += 1
		}
		if p.text[start:p.pos] == "n" { return 0, false }
		fmt.eprintfln("Unknown token: '%s'", p.text[start:p.pos])
		return 0, true
	}
}

print_tree :: proc(idx: i32) {
	node := resolve(idx)
	if node <= 0 { fmt.print("n"); return }
	l := resolve(heap[node].l)
	depth: i32 = 0
	curr := node
	for resolve(heap[curr].l) > 0 { depth += 1; curr = resolve(heap[curr].l) }
	if depth == 0 {
		fmt.print("("); print_tree(l); fmt.print(" "); print_tree(resolve(heap[node].r)); fmt.print(")")
	} else {
		args := make([]i32, depth + 1); defer delete(args)
		curr = node
		for i := i32(0); i <= depth; i += 1 { args[i] = resolve(heap[curr].r); curr = resolve(heap[curr].l) }
		fmt.print("("); print_tree(curr)
		for i := depth; i >= 0; i -= 1 { fmt.print(" "); print_tree(args[i]) }
		fmt.print(")")
	}
}

// =============================================================================
// Main: persistent subprocess mode (length-prefixed) or one-shot text mode
// =============================================================================

main :: proc() {
	// Peek first byte to determine mode
	peek: [1]u8
	n, _ := os.read(os.stdin, peek[:])
	if n <= 0 { fmt.eprintln("Empty input"); os.exit(1) }

	// If first byte is ASCII '(' or 'n', use text mode (one-shot)
	if peek[0] == '(' || peek[0] == 'n' {
		b := strings.builder_make(); defer strings.builder_destroy(&b)
		strings.write_byte(&b, peek[0])
		tmp: [65536]u8
		for { nr, _ := os.read(os.stdin, tmp[:]); if nr <= 0 { break }; strings.write_bytes(&b, tmp[:nr]) }
		p := Parser{text = strings.to_string(b), pos = 0}
		root, err := parse_node(&p)
		if err { fmt.eprintfln("Parse error"); os.exit(1) }

		start := time.now()
		nf := reduce_nf(root)
		elapsed := time.since(start)
		fmt.eprintfln("Reduce: %d nodes. Time: %d us", alloc_ptr, i64(time.duration_microseconds(elapsed)))
		print_tree(nf); fmt.println()
		return
	}

	// Binary mode: first 4 bytes are length prefix
	// We already read peek[0], need 3 more for the u32
	rest_buf, err := read_exact(3)
	if err { fmt.eprintln("Failed to read length prefix"); os.exit(1) }
	msg_len := u32(peek[0]) << 24 | u32(rest_buf[0]) << 16 | u32(rest_buf[1]) << 8 | u32(rest_buf[2])
	delete(rest_buf)

	// Process first message
	for {
		data, derr := read_exact(int(msg_len))
		if derr { break }

		// Reset heap for each reduction
		alloc_ptr = 1
		sp_base = 0

		pos := 0
		dag_count: i32 = 0
		root := parse_dag(data, &pos, &dag_count)
		delete(data)

		start := time.now()
		nf := reduce_nf(root)
		elapsed := time.since(start)

		fmt.eprintfln("Reduce: %d nodes, %d us", alloc_ptr, i64(time.duration_microseconds(elapsed)))

		// Reset emit state
		for i := i32(0); i < alloc_ptr; i += 1 { emit_dag_visited[i] = -1 }
		emit_dag_count = 0
		out: [dynamic]u8; defer delete(out)
		emit_dag(nf, &out)

		// Write length-prefixed result
		write_u32(u32(len(out)))
		os.write(os.stdout, out[:])

		// Try to read next message length
		next_len, lerr := read_u32()
		if lerr { break }
		msg_len = next_len
	}
}
