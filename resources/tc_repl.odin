package main

import "core:fmt"
import "core:os"
import "core:strings"
import "core:unicode"
import "core:time"
import "core:bufio"

// =============================================================================
// Tree Calculus REPL — Complete native implementation
// Triage calculus: △△bc→b, △(△a)bc→(ac)(bc), △(△ab)c target→triage
// =============================================================================

// --- Graph Heap (reduction engine) ---
HEAP_SIZE  :: 16_000_000
SPINE_SIZE :: 500_000

GNode :: struct { l, r: i32 }
heap:      [HEAP_SIZE]GNode
alloc_ptr: i32 = 1   // 0 = leaf
sp:        [SPINE_SIZE]i32
sp_base:   i32 = 0

gnew :: #force_inline proc(l, r: i32) -> i32 {
	i := alloc_ptr; heap[i] = {l, r}; alloc_ptr += 1; return i
}

// Hash-consing for compilation: deduplicates structurally identical nodes
HC_SIZE :: 1_000_003  // prime for better distribution
hc_keys_l: [HC_SIZE]i32
hc_keys_r: [HC_SIZE]i32
hc_vals:   [HC_SIZE]i32
hc_used:   [HC_SIZE]bool

gnew_shared :: proc(l, r: i32) -> i32 {
	h := (u32(l) * 1000003 ~ u32(r) * 2654435761) % HC_SIZE
	for i := u32(0); i < 16; i += 1 {
		idx := (h + i) % HC_SIZE
		if !hc_used[idx] {
			node := gnew(l, r)
			hc_keys_l[idx] = l; hc_keys_r[idx] = r
			hc_vals[idx] = node; hc_used[idx] = true
			return node
		}
		if hc_keys_l[idx] == l && hc_keys_r[idx] == r {
			return hc_vals[idx]
		}
	}
	return gnew(l, r)  // fallback: no slot available
}

hc_clear :: proc() {
	for i := 0; i < HC_SIZE; i += 1 { hc_used[i] = false }
}

gres :: #force_inline proc(i: i32) -> i32 {
	c := i; for c > 0 && heap[c].l == -1 { c = heap[c].r }; return c
}
gindir :: #force_inline proc(s, t: i32) { heap[s] = {-1, t} }

unwind :: proc(root, base: i32) -> i32 {
	c := gres(root); d: i32 = 0; sp[base] = c
	for c > 0 { d += 1; c = gres(heap[c].l); sp[base+d] = c }; return d
}

reduce_whnf :: proc(ri: i32) -> i32 {
	cur := ri; mb := sp_base
	for {
		cur = gres(cur); d := unwind(cur, mb)
		if d < 3 { return cur }
		a1r := gres(heap[sp[mb+d-1]].r)
		sp_base = mb+d+1; a1 := reduce_whnf(a1r); sp_base = mb
		da := unwind(a1, mb)
		A: i32; B: i32
		if da >= 1 { A = gres(heap[sp[mb+da-1]].r) }
		if da >= 2 { B = gres(heap[sp[mb+da-2]].r) }
		d = unwind(cur, mb)
		a2 := gres(heap[sp[mb+d-2]].r)
		a3r := gres(heap[sp[mb+d-3]].r)
		rx := sp[mb+d-3]
		if da == 0 { gindir(rx, a2)
		} else if da == 1 {
			gindir(rx, gnew(gnew(A,a3r), gnew(a2,a3r)))
		} else {
			sp_base = mb+d+1; a3 := reduce_whnf(a3r); sp_base = mb
			d3 := unwind(a3, mb)
			X: i32; Y: i32
			if d3 >= 1 { X = gres(heap[sp[mb+d3-1]].r) }
			if d3 >= 2 { Y = gres(heap[sp[mb+d3-2]].r) }
			d = unwind(cur, mb)
			if d3 == 0 { gindir(rx, A)
			} else if d3 == 1 { gindir(rx, gnew(B, X))
			} else { gindir(rx, gnew(gnew(a2, X), Y)) }
		}
	}
}

reduce_nf :: proc(r: i32) -> i32 {
	w := reduce_whnf(r); if w <= 0 { return w }
	heap[w].l = reduce_nf(gres(heap[w].l))
	heap[w].r = reduce_nf(gres(heap[w].r))
	return w
}

// --- AST (fully hash-consed) ---
AST_POOL :: 2_000_000
Tag :: enum u8 { LEAF, SYM, APP, LAM }
Ast :: struct { tag: Tag, sym: string, l, r: i32 }
apool: [AST_POOL]Ast
acnt:  i32 = 0

anew_raw :: proc(tag: Tag, sym: string = "", l: i32 = 0, r: i32 = 0) -> i32 {
	i := acnt; apool[i] = {tag, sym, l, r}; acnt += 1; return i
}

// LEAF singleton
ast_leaf_id: i32 = -1
aleaf :: proc() -> i32 {
	if ast_leaf_id >= 0 { return ast_leaf_id }
	ast_leaf_id = anew_raw(.LEAF)
	return ast_leaf_id
}

// SYM interning by name
SYM_HC :: 4099
sym_hc_name: [SYM_HC]string
sym_hc_val:  [SYM_HC]i32
sym_hc_used: [SYM_HC]bool

str_hash :: proc(s: string) -> u32 {
	h: u32 = 5381
	for c in s { h = h * 33 + u32(c) }
	return h
}

asym :: proc(s: string) -> i32 {
	h := str_hash(s) % SYM_HC
	for i := u32(0); i < 16; i += 1 {
		idx := (h + i) % SYM_HC
		if !sym_hc_used[idx] {
			id := anew_raw(.SYM, s)
			sym_hc_name[idx] = s; sym_hc_val[idx] = id; sym_hc_used[idx] = true
			return id
		}
		if sym_hc_name[idx] == s { return sym_hc_val[idx] }
	}
	return anew_raw(.SYM, s)
}

// APP hash-consing by (l, r)
APP_HC :: 500009
app_hc_kl:   [APP_HC]i32
app_hc_kr:   [APP_HC]i32
app_hc_val:  [APP_HC]i32
app_hc_used: [APP_HC]bool

aapp :: proc(l, r: i32) -> i32 {
	h := (u32(l) * 1000003 ~ u32(r) * 2654435761) % APP_HC
	for i := u32(0); i < 16; i += 1 {
		idx := (h + i) % APP_HC
		if !app_hc_used[idx] {
			id := anew_raw(.APP, "", l, r)
			app_hc_kl[idx] = l; app_hc_kr[idx] = r
			app_hc_val[idx] = id; app_hc_used[idx] = true
			return id
		}
		if app_hc_kl[idx] == l && app_hc_kr[idx] == r { return app_hc_val[idx] }
	}
	return anew_raw(.APP, "", l, r)
}

// LAM is NOT hash-consed (only created by parser, never duplicated)
alam :: proc(p: string, b: i32) -> i32 { return anew_raw(.LAM, p, b) }

// Pre-built AST constants (initialized in init_env)
AST_I: i32  // (n (n (n n)) (n n))
AST_K: i32  // (n n) = △△

// --- Environment ---
MAX_ENV :: 200
EnvEntry :: struct { name: string, ast: i32, compiled: i32, is_compiled: bool }
env: [MAX_ENV]EnvEntry
ecnt: i32 = 0

env_add :: proc(name, def_str: string) {
	pos := 0
	a, ok := parse_expr(def_str, &pos)
	if !ok { fmt.eprintfln("Failed to parse def for '%s'", name); return }
	env[ecnt] = {name, a, 0, false}; ecnt += 1
}

env_add_ast :: proc(name: string, ast: i32) {
	env[ecnt] = {name, ast, 0, false}; ecnt += 1
}

env_lookup :: proc(name: string) -> (i32, bool) {
	for i := ecnt-1; i >= 0; i -= 1 {
		if env[i].name == name { return i, true }
	}
	return 0, false
}

// --- Parser ---
parse_expr :: proc(text: string, pos: ^int) -> (i32, bool) {
	skip_ws(text, pos)
	if pos^ >= len(text) { return 0, false }
	if text[pos^] == '(' {
		pos^ += 1
		// Parse first element
		first, ok := parse_expr(text, pos)
		if !ok { return 0, false }
		// Check for (fn param body)
		if apool[first].tag == .SYM && apool[first].sym == "fn" {
			// Lambda
			skip_ws(text, pos)
			param, ok2 := parse_expr(text, pos)
			if !ok2 || apool[param].tag != .SYM { return 0, false }
			pname := apool[param].sym
			// Body: parse remaining expressions, fold left-assoc
			skip_ws(text, pos)
			body, ok3 := parse_expr(text, pos)
			if !ok3 { return 0, false }
			// Handle multi-expr body: (fn x a b c) = (fn x (a b c))
			acc := body
			for {
				skip_ws(text, pos)
				if pos^ >= len(text) || text[pos^] == ')' { break }
				next, ok4 := parse_expr(text, pos)
				if !ok4 { return 0, false }
				acc = aapp(acc, next)
			}
			skip_ws(text, pos)
			if pos^ < len(text) && text[pos^] == ')' { pos^ += 1 }
			return alam(pname, acc), true
		}
		// Normal application: fold left-associatively
		acc := first
		for {
			skip_ws(text, pos)
			if pos^ >= len(text) || text[pos^] == ')' { break }
			next, ok2 := parse_expr(text, pos)
			if !ok2 { return 0, false }
			acc = aapp(acc, next)
		}
		skip_ws(text, pos)
		if pos^ < len(text) && text[pos^] == ')' { pos^ += 1 }
		return acc, true
	} else {
		// Atom
		start := pos^
		for pos^ < len(text) {
			c := rune(text[pos^])
			if unicode.is_space(c) || c == '(' || c == ')' { break }
			pos^ += 1
		}
		if pos^ == start { return 0, false }
		tok := strings.clone(text[start:pos^])
		if tok == "n" { return aleaf(), true }
		return asym(tok), true
	}
}

skip_ws :: proc(text: string, pos: ^int) {
	for pos^ < len(text) && unicode.is_space(rune(text[pos^])) { pos^ += 1 }
}

// --- Bracket Abstraction (Triage-style) ---
// [x]x = I
// [x]c = (K c)  for c != x
// [x](u v) = (n (n [x]u) [x]v)   -- triage S-rule order
// eta: [x](f x) where x∉f = f

occurs :: proc(param: string, a: i32) -> bool {
	n := apool[a]
	switch n.tag {
	case .LEAF: return false
	case .SYM:  return n.sym == param
	case .APP:  return occurs(param, n.l) || occurs(param, n.r)
	case .LAM:  if n.sym == param { return false }; return occurs(param, n.l)
	}
	return false
}

// Bracket abstraction cache: (param_hash, body_idx) → result AST idx
BR_CACHE :: 500_000
br_cache_pk: [BR_CACHE]u32   // param hash
br_cache_bk: [BR_CACHE]i32   // body AST idx
br_cache_val: [BR_CACHE]i32  // result AST idx
br_cache_used: [BR_CACHE]bool

br_clear :: proc() {
	for i := 0; i < BR_CACHE; i += 1 { br_cache_used[i] = false }
}


bracket :: proc(param: string, body_idx: i32) -> i32 {
	b := apool[body_idx]

	// Handle nested lambda: [x](fn y body) = [x]([y]body)
	if b.tag == .LAM {
		inner := bracket(b.sym, b.l)
		return bracket(param, inner)
	}

	// Check cache
	ph := str_hash(param)
	ch := (ph ~ u32(body_idx) * 2654435761) % BR_CACHE
	for ci := u32(0); ci < 8; ci += 1 {
		idx := (ch + ci) % BR_CACHE
		if !br_cache_used[idx] { break }
		if br_cache_pk[idx] == ph && br_cache_bk[idx] == body_idx {
			return br_cache_val[idx]
		}
	}

	result: i32

	switch b.tag {
	case .LEAF:
		result = aapp(AST_K, body_idx)
	case .SYM:
		if b.sym == param { result = AST_I }
		else { result = aapp(AST_K, body_idx) }
	case .APP:
		// Eta: [x](f x) where x∉f → f
		r := apool[b.r]
		if r.tag == .SYM && r.sym == param && !occurs(param, b.l) {
			result = b.l
		} else {
			au := bracket(param, b.l)
			av := bracket(param, b.r)
			result = aapp(aapp(aleaf(), aapp(aleaf(), au)), av)
		}
	case .LAM:
		result = 0
	}

	// Store in cache
	for ci := u32(0); ci < 8; ci += 1 {
		idx := (ch + ci) % BR_CACHE
		if !br_cache_used[idx] {
			br_cache_pk[idx] = ph; br_cache_bk[idx] = body_idx
			br_cache_val[idx] = result; br_cache_used[idx] = true
			break
		}
	}
	return result
}
// Compile cache: flat array indexed by AST node id
compile_cache: [AST_POOL]i32
compile_cached: [AST_POOL]bool

compile :: proc(a: i32) -> i32 {
	if compile_cached[a] { return compile_cache[a] }

	n := apool[a]
	result: i32

	switch n.tag {
	case .LEAF:
		result = 0
	case .SYM:
		idx, ok := env_lookup(n.sym)
		if ok {
			if env[idx].is_compiled { result = env[idx].compiled }
			else {
				env[idx].is_compiled = true
				env[idx].compiled = 0
				result = compile(env[idx].ast)
				env[idx].compiled = result
			}
		} else {
			result = 0  // free variable placeholder
		}
	case .APP:
		l := compile(n.l)
		r := compile(n.r)
		result = gnew_shared(l, r)
	case .LAM:
		ab := bracket(n.sym, n.l)
		result = compile(ab)
	}

	compile_cache[a] = result
	compile_cached[a] = true
	return result
}

// --- Pretty Printer ---
print_tree :: proc(idx: i32, buf: ^strings.Builder) {
	n := gres(idx)
	if n <= 0 { strings.write_string(buf, "n"); return }
	// Collect left spine for flat printing
	depth: i32 = 0
	c := n
	for gres(heap[c].l) > 0 { depth += 1; c = gres(heap[c].l) }
	if depth == 0 {
		strings.write_string(buf, "(")
		print_tree(gres(heap[n].l), buf)
		strings.write_string(buf, " ")
		print_tree(gres(heap[n].r), buf)
		strings.write_string(buf, ")")
	} else {
		args := make([]i32, depth+1); defer delete(args)
		c = n
		for i: i32 = 0; i <= depth; i += 1 {
			args[i] = gres(heap[c].r); c = gres(heap[c].l)
		}
		strings.write_string(buf, "(")
		print_tree(c, buf)
		for i := depth; i >= 0; i -= 1 {
			strings.write_string(buf, " ")
			print_tree(args[i], buf)
		}
		strings.write_string(buf, ")")
	}
}

tree_to_string :: proc(idx: i32) -> string {
	buf := strings.builder_make()
	print_tree(idx, &buf)
	return strings.to_string(buf)
}

// --- Environment Setup ---
init_env :: proc() {
	// Build AST for I = (n (n (n n)) (n n))
	nn := aapp(aleaf(), aleaf())         // (n n)
	nnn := aapp(aleaf(), nn)             // (n (n n))
	AST_I = aapp(aapp(aleaf(), nnn), nn) // (n (n (n n)) (n n))

	// K = (n n)
	AST_K = aapp(aleaf(), aleaf())

	// Add I and K as their AST forms
	env_add_ast("I", AST_I)
	env_add_ast("K", AST_K)

	// All other definitions parsed from strings
	env_add("triage", "(fn lf (fn sf (fn ff (n (n lf sf) ff))))")
	env_add("Y",      "(fn f ((fn x (x x)) (fn x (f (x x)))))")
	env_add("d",      "(fn m (fn x (fn y (x y (m y)))))")
	env_add("nnil",   "n")
	env_add("cons",   "(fn h (fn t (n h t)))")
	env_add("head",   "(triage I I (fn a (fn b a)))")
	env_add("tail",   "(triage I I (fn a (fn b b)))")
	env_add("bit-0",  "(n n)")
	env_add("bit-1",  "(n (n n))")
	env_add("if-bit", "(fn bit (fn b-zero (fn b-one (triage I (fn inner (triage b-zero (fn _ b-one) I inner)) I bit))))")
	env_add("inc",    "(Y (fn f (fn bits (triage (cons bit-1 nnil) I (fn h (fn t (if-bit h (cons bit-1 t) (cons bit-0 (f t))))) bits))))")
	env_add("add",    "(Y (fn f (fn a (fn b (triage b I (fn ha (fn ta (triage a I (fn hb (fn tb (if-bit ha (if-bit hb (cons bit-0 (f ta tb)) (cons bit-1 (f ta tb))) (if-bit hb (cons bit-1 (f ta tb)) (cons bit-0 (inc (f ta tb))))))) b))) a)))))")
	env_add("mul",    "(Y (fn f (fn a (fn b (triage nnil I (fn ha (fn ta (if-bit ha (cons bit-0 (f ta b)) (add b (cons bit-0 (f ta b)))))) a)))))")
	env_add("is-leaf", "(triage K (fn _ (K I)) (fn _ (fn _ (K I))))")
	env_add("is-stem", "(triage (K I) (fn _ K) (fn _ (fn _ (K I))))")
	env_add("is-fork", "(triage (K I) (fn _ (K I)) (fn _ (fn _ K)))")
	env_add("and",    "(d (K (K I)))")
	env_add("or",     "((d (K K)) I)")
	env_add("true",   "K")
	env_add("false",  "(K I)")
}

// --- Reset state for each evaluation ---
reset_for_eval :: proc() {
	alloc_ptr = 1
	sp_base = 0
	hc_clear()
	br_clear()
	// Clear compile cache (only up to acnt)
	for i: i32 = 0; i < acnt; i += 1 { compile_cached[i] = false }
	// Clear env compiled cache
	for i: i32 = 0; i < ecnt; i += 1 { env[i].is_compiled = false }
}

// --- Evaluate expression string ---
eval_expr :: proc(input: string) -> (i32, time.Duration) {
	reset_for_eval()
	pos := 0
	ast, ok := parse_expr(input, &pos)
	if !ok {
		fmt.eprintln("Parse error")
		return 0, {}
	}
	start := time.now()
	root := compile(ast)
	nf := reduce_nf(root)
	elapsed := time.since(start)
	return nf, elapsed
}

// --- Main ---
main :: proc() {
	init_env()

	// Check if stdin is a terminal (interactive) or pipe (batch)
	// Try to read from args first
	args := os.args
	if len(args) > 1 && args[1] == "-e" && len(args) > 2 {
		// One-shot mode: tc_repl -e "(add (inc nnil) (inc nnil))"
		nf, elapsed := eval_expr(args[2])
		result := tree_to_string(nf)
		fmt.println(result)
		fmt.eprintfln("Time: %d us, Nodes: %d", i64(time.duration_microseconds(elapsed)), alloc_ptr)
		return
	}

	// REPL mode
	fmt.println("Tree Calculus REPL (triage)")
	fmt.println("Commands: :quit :env :time <expr> :def <name> <expr>")
	fmt.println()

	reader: bufio.Scanner
	bufio.scanner_init(&reader, os.to_stream(os.stdin))

	for {
		fmt.print("tc> ")
		if !bufio.scanner_scan(&reader) { break }
		line := strings.trim_space(bufio.scanner_text(&reader))
		if len(line) == 0 { continue }

		if line == ":quit" || line == ":q" { break }

		if line == ":env" {
			for i: i32 = 0; i < ecnt; i += 1 {
				fmt.printfln("  %s", env[i].name)
			}
			continue
		}

		if strings.has_prefix(line, ":def ") {
			rest := strings.trim_space(line[5:])
			// Find space between name and definition
			sp_pos := strings.index_byte(rest, ' ')
			if sp_pos < 0 {
				fmt.eprintln("Usage: :def <name> <expr>")
				continue
			}
			name := strings.clone(rest[:sp_pos])
			def_str := strings.trim_space(rest[sp_pos+1:])
			env_add(name, def_str)
			fmt.printfln("Defined: %s", name)
			continue
		}

		show_time := false
		expr := line
		if strings.has_prefix(line, ":time ") {
			show_time = true
			expr = strings.trim_space(line[6:])
		}

		nf, elapsed := eval_expr(expr)
		result := tree_to_string(nf)
		fmt.println(result)
		if show_time {
			fmt.printfln("  %d us, %d nodes", i64(time.duration_microseconds(elapsed)), alloc_ptr)
		}
	}
}
