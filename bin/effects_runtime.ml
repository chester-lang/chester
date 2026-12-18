(* Shared effect runtimes for TS and Go backends (used by main + tests). *)

let ts_primitives =
  "const Unit = {};\n\
   const Int = \"Int\";\n\
   const Integer = \"Integer\";\n\
   const String = \"String\";\n\
   const Bool = \"Bool\";\n\
   const Type = \"Type\";\n\
   const prim__string_eq = (a, b) => a === b;\n\
   const prim__list_length = (l) => l.length;\n\
   const prim__int_eq = (a, b) => a === b;\n\
   const prim__cst_tag = (cst) => cst._tag || \"unknown_tag\";\n\
   const prim__list_advance = (l) => l.slice(1);\n\
   const prim__list_filter = (l, pred) => l.filter(pred);\n\
   const prim__join_strings = (sep, ls) => ls.join(sep);\n\
   const prim__list_make = (len, f) => Array.from({length: len}, (_, i) => \
   f(i));\n\
   const prim__list_append = (l, x) => [...l, x];\n\
   const prim__list_drop_last = (l) => l.slice(0, -1);\n\
   const prim__list_insert_first = (l, x) => [x, ...l];\n\
   const prim__int_sub = (a, b) => a - b;\n\
   const prim__list_get = (l, i) => l[i];\n\
   const prim__int_add = (a, b) => a + b;\n\
   const prim__int_lt = (a, b) => a < b;\n\
   const prim__string_length = (s) => s.length;\n\
   const prim__string_substring = (s, start, end) => s.substring(start, end);\n\
   const prim__string_concat = (s1, s2) => s1 + s2;\n\
   const prim__list_empty = () => [];\n\
   const prim__int_mul = (a, b) => a * b;\n\
   const prim__int_div = (a, b) => Math.floor(a / b);\n\
   const prim__int_mod = (a, b) => ((a % b) + b) % b;\n\
   const prim__int_gt = (a, b) => a > b;\n\
   const prim__int_ge = (a, b) => a >= b;\n\
   const prim__int_le = (a, b) => a <= b;\n\
   const prim__int_ne = (a, b) => a !== b;\n\
   const prim__int_neg = (a) => -a;\n\
   const prim__int_to_string = (n) => String(n);\n\
   const prim__bool_or = (a, b) => a || b;\n\
   const prim__bool_and = (a, b) => a && b;\n\
   const prim__bool_not = (a) => !a;\n"

let ts_effects_runtime =
  "let __chester_caps = [];\n\
   const __chester_handle = (label, bodyFn, handlers) => {\n\
   const shallow = !!handlers[\"__chester_shallow__\"];\n\
   const multishot = !!handlers[\"__chester_multishot__\"];\n\
   const run = (answers, install, hs) => {\n\
   let ai = 0;\n\
   let shots = 0;\n\
   const useHandlers = hs !== undefined ? hs : handlers;\n\
   const frame = {\n\
   label,\n\
   handlers: useHandlers,\n\
   shallow,\n\
   multishot,\n\
   take: () => {\n\
   if (ai < answers.length) return { ok: true, v: answers[ai++] };\n\
   return { ok: false };\n\
   },\n\
   fork: (v) => {\n\
   shots++;\n\
   if (!multishot && shots > 1)\n\
   throw new Error(\"one-shot resume: continuation already resumed\");\n\
   const next = answers.slice(0, ai).concat([v]);\n\
   /* Always reinstall for answer-stream take. Shallow uses empty handlers so\n\
      new performs forward outward (Handlers-in-Action shallow). */\n\
   return run(next, true, shallow ? {} : undefined);\n\
   }\n\
   };\n\
   if (install !== false) __chester_caps.push(frame);\n\
   try {\n\
   const v = bodyFn();\n\
   if (__chester_caps.length && __chester_caps[__chester_caps.length-1] === frame)\n\
   __chester_caps.pop();\n\
   if (typeof handlers[\"return\"] === \"function\") return handlers[\"return\"](v);\n\
   return v;\n\
   }\n\
   catch (e) {\n\
   if (e && e.__chester_handled === frame) return e.result;\n\
   throw e;\n\
   }\n\
   finally {\n\
   if (__chester_caps.length && __chester_caps[__chester_caps.length-1] === frame)\n\
   __chester_caps.pop();\n\
   }\n\
   };\n\
   return run([], true);\n\
   };\n\
   /* Ambient FFI io capability — not user-handleable; present for stdlib print. */\n\
   __chester_caps.push({ label: \"io\", handlers: {}, take: () => ({ ok: false }), fork: (v) => v, shallow: false, multishot: false, ambient: true });\n\
   const __chester_perform = (op, args) => {\n\
   const slash = op.indexOf(\"/\");\n\
   const wantLabel = slash >= 0 ? op.slice(0, slash) : null;\n\
   const opName = slash >= 0 ? op.slice(slash + 1) : op;\n\
   for (let i = __chester_caps.length - 1; i >= 0; i--) {\n\
   const frame = __chester_caps[i];\n\
   if (wantLabel !== null && frame.label !== wantLabel) continue;\n\
   /* Prefer pending answer-stream values before requiring a handler clause\n\
      (shallow resume installs an answer-only frame with empty handlers). */\n\
   const got = frame.take();\n\
   if (got.ok) return got.v;\n\
   const h = frame.handlers[opName];\n\
   if (!h) continue;\n\
   const resume = (v) => frame.fork(v);\n\
   __chester_caps.length = i;\n\
   let fn = h;\n\
   for (let j = 0; j < args.length; j++) fn = fn(args[j]);\n\
   const result = fn(resume);\n\
   throw { __chester_handled: frame, result };\n\
   }\n\
   throw new Error(\"Unhandled effect operation: \" + op);\n\
   };\n\
   const __chester_evidence = (labels) => {\n\
   const ev = [];\n\
   for (let li = 0; li < labels.length; li++) {\n\
   const lab = labels[li];\n\
   let found = false;\n\
   for (let i = __chester_caps.length - 1; i >= 0; i--) {\n\
   if (__chester_caps[i].label === lab) {\n\
   ev.push({ label: lab, handlers: __chester_caps[i].handlers });\n\
   found = true;\n\
   break;\n\
   }\n\
   }\n\
   if (!found) throw new Error(\"Missing capability for box: \" + lab);\n\
   }\n\
   return ev;\n\
   };\n\
   const __chester_with_evidence = (ev, bodyFn) => {\n\
   let i = 0;\n\
   const go = () => {\n\
   if (i >= ev.length) return bodyFn();\n\
   const { label, handlers } = ev[i++];\n\
   return __chester_handle(label, go, handlers);\n\
   };\n\
   return go();\n\
   };\n\
   const __chester_box = (labels, bodyFn) => {\n\
   const ev = __chester_evidence(labels);\n\
   return () => __chester_with_evidence(ev, bodyFn);\n\
   };\n"

(* Surface aliases matching the Go preamble (and [ts_preamble_surface] in
   theories/Backend.v, which suppresses re-emitting these defs). *)
let ts_surface_aliases =
  "const int_add = prim__int_add;\n\
   const int_sub = prim__int_sub;\n\
   const int_mul = prim__int_mul;\n\
   const int_div = prim__int_div;\n\
   const int_mod = prim__int_mod;\n\
   const int_neg = prim__int_neg;\n\
   const int_eq = prim__int_eq;\n\
   const int_ne = prim__int_ne;\n\
   const refl = undefined;\n\
   const sym = (_p) => undefined;\n\
   const trans = (_p, _q) => undefined;\n\
   const cong = (_f, _p) => undefined;\n\
   const int_lt = prim__int_lt;\n\
   const int_gt = prim__int_gt;\n\
   const int_le = prim__int_le;\n\
   const int_ge = prim__int_ge;\n\
   const bool_or = prim__bool_or;\n\
   const bool_and = prim__bool_and;\n\
   const bool_not = prim__bool_not;\n\
   const string_eq = prim__string_eq;\n\
   const string_concat = prim__string_concat;\n\
   const string_length = prim__string_length;\n\
   const string_substring = prim__string_substring;\n\
   const int_to_string = prim__int_to_string;\n\
   const list_length = prim__list_length;\n"

let ts_runtime_file = ts_primitives ^ ts_surface_aliases ^ ts_effects_runtime

let ts_test_preamble = ts_runtime_file

let go_preamble_body =
  {|
package main

import (
    "fmt"
    "reflect"
    "strings"
    "strconv"
    "io"
    "os"
)

func prim__string_eq(a, b string) bool { return a == b }
func prim__string_concat(a, b string) string { return a + b }
func prim__string_length(a string) int { return len(a) }
func prim__string_substring(s string, start, end int) string { return s[start:end] }

func prim__int_eq(a, b int) bool { return a == b }
func prim__int_add(a, b int) int { return a + b }
func prim__int_sub(a, b int) int { return a - b }
func prim__int_mul(a, b int) int { return a * b }
func prim__int_div(a, b int) int { return a / b }
func prim__int_mod(a, b int) int { return a % b }
func prim__int_lt(a, b int) bool { return a < b }
func prim__int_gt(a, b int) bool { return a > b }
func prim__int_le(a, b int) bool { return a <= b }
func prim__int_ne(a, b int) bool { return a != b }
func prim__int_ge(a, b int) bool { return a >= b }
func prim__int_neg(a int) int { return -a }

func prim__bool_or(a, b bool) bool { return a || b }
func prim__bool_and(a, b bool) bool { return a && b }
func prim__bool_not(a bool) bool { return !a }

func prim__int_to_string(a int) string { return fmt.Sprintf("%d", a) }

func __chester_as_int(v any) int { return v.(int) }
func __chester_as_string(v any) string { return v.(string) }
func __chester_as_bool(v any) bool { return v.(bool) }

// Indirect calls: emitted callees are `any`-typed, so adapt the arguments to
// the callee's concrete Go signature (e.g. func(int, int) int) instead of
// asserting func(any, ...) any, which only matches fully erased functions.
func __chester_call(fn any, args ...any) any {
	switch f := fn.(type) {
	case func() any:
		if len(args) == 0 {
			return f()
		}
	case func(any) any:
		if len(args) == 1 {
			return f(args[0])
		}
	case func(any, any) any:
		if len(args) == 2 {
			return f(args[0], args[1])
		}
	case func(any, any, any) any:
		if len(args) == 3 {
			return f(args[0], args[1], args[2])
		}
	}
	return __chester_call_reflect(fn, args)
}

func __chester_call_reflect(fn any, args []any) any {
	if fn == nil {
		panic("chester: call on nil function")
	}
	fv := reflect.ValueOf(fn)
	if fv.Kind() != reflect.Func {
		panic(fmt.Sprintf("chester: call on non-function %T", fn))
	}
	ft := fv.Type()
	if len(args) != ft.NumIn() {
		panic(fmt.Sprintf("chester: call to %s with %d arguments", ft, len(args)))
	}
	in := make([]reflect.Value, len(args))
	for i, a := range args {
		t := ft.In(i)
		if a == nil {
			in[i] = reflect.Zero(t)
			continue
		}
		v := reflect.ValueOf(a)
		if v.Type() != t {
			if !v.Type().ConvertibleTo(t) {
				panic(fmt.Sprintf("chester: cannot pass %T as %s", a, t))
			}
			v = v.Convert(t)
		}
		in[i] = v
	}
	out := fv.Call(in)
	if len(out) == 0 {
		return nil
	}
	if len(out) == 1 {
		return out[0].Interface()
	}
	res := make([]any, len(out))
	for i, o := range out {
		res[i] = o.Interface()
	}
	return res
}

// Surface names used by desugaring (`+` → int_add) and stdlib wrappers.
// Emitter skips AstDef for these names so emitting stdlib does not redeclare.
var int_add = prim__int_add
var int_sub = prim__int_sub
var int_mul = prim__int_mul
var int_div = prim__int_div
var int_mod = prim__int_mod
var int_neg = prim__int_neg
var int_eq = prim__int_eq
var int_lt = prim__int_lt
var int_gt = prim__int_gt
var int_le = prim__int_le
var int_ne = prim__int_ne
var refl any = nil
func sym(_p any) any { return nil }
func trans(_p any, _q any) any { return nil }
func cong(_f any, _p any) any { return nil }
var int_ge = prim__int_ge
var bool_or = prim__bool_or
var bool_and = prim__bool_and
var bool_not = prim__bool_not
var string_eq = prim__string_eq
var string_concat = prim__string_concat
var string_length = prim__string_length
var string_substring = prim__string_substring
var int_to_string = prim__int_to_string
var list_length = prim__list_length

func prim__list_empty() any { return []any{} }
func prim__list_length(l any) int { return len(l.([]any)) }
func prim__list_get(l, i any) any { return l.([]any)[i.(int)] }
func prim__list_advance(l any) any {
	switch v := l.(type) {
	case []any:
		if len(v) == 0 {
			return v
		}
		return v[1:]
	default:
		panic("list_advance on non-list")
	}
}

func prim__list_filter(l any, pred any) any {
	switch v := l.(type) {
	case []any:
		var res []any
		for _, x := range v {
			if __chester_call(pred, x).(bool) {
				res = append(res, x)
			}
		}
		if res == nil {
			return []any{}
		}
		return res
	default:
		panic("list_filter on non-list")
	}
}

func prim__join_strings(sep any, ls any) any {
	switch v := ls.(type) {
	case []any:
		if len(v) == 0 {
			return ""
		}
		var sb strings.Builder
		for i, x := range v {
			if i > 0 {
				sb.WriteString(sep.(string))
			}
			sb.WriteString(x.(string))
		}
		return sb.String()
	default:
		panic("join_strings on non-list")
	}
}

func prim__list_make(l, f any) any {
	res := make([]any, l.(int))
	for i := 0; i < l.(int); i++ {
		res[i] = __chester_call(f, i)
	}
	return res
}
func prim__list_insert_first(l, e any) any {
	return append([]any{e}, l.([]any)...)
}
func prim__list_append(l1, l2 any) any {
	return append(l1.([]any), l2)
}
func prim__list_drop_last(l any) any {
	ls := l.([]any)
	return ls[:len(ls)-1]
}


func __chester_get_args() []any {
    args := os.Args[1:]
    res := make([]any, len(args))
    for i, a := range args {
        res[i] = a
    }
    return res
}


func __chester_write_file(path string, data string) any {
    err := os.WriteFile(path, []byte(data), 0644)
    if err != nil {
        panic(fmt.Sprintf("Failed to write file: %v", err))
    }
    return nil
}

func __chester_read_file(path string) string {
    bytes, err := os.ReadFile(path)
    if err != nil {
        panic(fmt.Sprintf("Failed to read file: %v", err))
    }
    return string(bytes)
}

func __chester_read_stdin() string {
    bytes, _ := io.ReadAll(os.Stdin)
    return string(bytes)
}

func __chester_write_stdout(s string) any {
    fmt.Print(s)
    return nil
}

func __chester_write_stderr(s string) any {
    fmt.Fprint(os.Stderr, s)
    return nil
}

func __chester_exit(code int) any {
    os.Exit(code)
    return nil
}

func __chester_field(obj any, field string) any {
    if obj == nil { panic(fmt.Sprintf("cannot access field %s on nil", field)) }
    if m, ok := obj.(map[string]any); ok {
        if val, ok := m[field]; ok {
            return val
        }
    }
    panic(fmt.Sprintf("unknown field %s on %T", field, obj))
}

var __chester_caps []map[string]any
var __chester_frame_id int

type __chesterHandled struct {
	id     int
	result any
}

func __chester_handle(label string, bodyFn func() any, handlers map[string]any) any {
	shallow, _ := handlers["__chester_shallow__"].(bool)
	multishot, _ := handlers["__chester_multishot__"].(bool)
	var run func(answers []any, install bool, hs map[string]any) any
	run = func(answers []any, install bool, hs map[string]any) (res any) {
		ai := 0
		shots := 0
		__chester_frame_id++
		fid := __chester_frame_id
		useHandlers := handlers
		if hs != nil {
			useHandlers = hs
		}
		frame := map[string]any{"label": label, "handlers": useHandlers, "id": fid, "shallow": shallow, "multishot": multishot}
		frame["take"] = func() (bool, any) {
			if ai < len(answers) {
				v := answers[ai]
				ai++
				return true, v
			}
			return false, nil
		}
		frame["fork"] = func(v any) any {
			shots++
			if !multishot && shots > 1 {
				panic("one-shot resume: continuation already resumed")
			}
			next := append(append([]any{}, answers[:ai]...), v)
			// Always reinstall for answer-stream take; shallow uses empty handlers to forward.
			if shallow {
				return run(next, true, map[string]any{})
			}
			return run(next, true, nil)
		}
		if install {
			__chester_caps = append(__chester_caps, frame)
		}
		defer func() {
			n := len(__chester_caps)
			if n > 0 {
				top := __chester_caps[n-1]
				if top["id"] == fid {
					__chester_caps = __chester_caps[:n-1]
				}
			}
		}()
		defer func() {
			if r := recover(); r != nil {
				if h, ok := r.(__chesterHandled); ok && h.id == fid {
					res = h.result
					return
				}
				panic(r)
			}
		}()
		v := bodyFn()
		n := len(__chester_caps)
		if n > 0 {
			top := __chester_caps[n-1]
			if top["id"] == fid {
				__chester_caps = __chester_caps[:n-1]
			}
		}
		if retFn, ok := handlers["return"].(func(any) any); ok {
			return retFn(v)
		}
		return v
	}
	return run(nil, true, nil)
}

func init() {
	// Ambient FFI io capability for stdlib print (not user-handleable).
	__chester_caps = append(__chester_caps, map[string]any{
		"label": "io", "handlers": map[string]any{}, "ambient": true,
		"take": func() (bool, any) { return false, nil },
		"fork": func(v any) any { return v },
	})
}

func __chester_perform(op string, args []any) any {
	wantLabel := ""
	opName := op
	if i := strings.IndexByte(op, '/'); i >= 0 {
		wantLabel = op[:i]
		opName = op[i+1:]
	}
	for i := len(__chester_caps) - 1; i >= 0; i-- {
		frame := __chester_caps[i]
		if wantLabel != "" && frame["label"] != wantLabel {
			continue
		}
		take := frame["take"].(func() (bool, any))
		if ok2, v := take(); ok2 {
			return v
		}
		handlers := frame["handlers"].(map[string]any)
		h, ok := handlers[opName]
		if !ok {
			continue
		}
		resume := func(v any) any {
			return frame["fork"].(func(any) any)(v)
		}
		// Deep handlers (Plotkin/Pretnar): drop this frame and anything above
		// so clause effects escape outward; multi-shot still forks the answer stream.
		__chester_caps = __chester_caps[:i]
		fn := h
		for _, a := range args {
			fn = fn.(func(any) any)(a)
		}
		result := fn.(func(any) any)(resume)
		panic(__chesterHandled{id: frame["id"].(int), result: result})
	}
	panic("Unhandled effect operation: " + op)
}

func __chester_evidence(labels []any) []map[string]any {
	var ev []map[string]any
	for _, lab := range labels {
		ls := lab.(string)
		found := false
		for i := len(__chester_caps) - 1; i >= 0; i-- {
			if __chester_caps[i]["label"] == ls {
				ev = append(ev, map[string]any{
					"label":    ls,
					"handlers": __chester_caps[i]["handlers"],
				})
				found = true
				break
			}
		}
		if !found {
			panic("Missing capability for box: " + ls)
		}
	}
	return ev
}

func __chester_with_evidence(ev []map[string]any, bodyFn func() any) any {
	var nest func(i int) any
	nest = func(i int) any {
		if i >= len(ev) {
			return bodyFn()
		}
		lab := ev[i]["label"].(string)
		handlers := ev[i]["handlers"].(map[string]any)
		return __chester_handle(lab, func() any { return nest(i + 1) }, handlers)
	}
	return nest(0)
}

func __chester_box(labels []any, bodyFn func() any) any {
	ev := __chester_evidence(labels)
	return func() any { return __chester_with_evidence(ev, bodyFn) }
}

var Unit = struct{}{}
var Int any = "Int"
var Integer any = "Integer"
var String any = "String"
var Bool any = "Bool"
var Type any = "Type"


var _global_elab_state any
func prim__get_elab_state() any { return _global_elab_state }
func prim__put_elab_state(s any) any { _global_elab_state = s; return Unit }

|}

(* Emit a Go double-quoted string literal (preamble contains backticks, so raw strings cannot wrap it). *)
let go_string_lit (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  Buffer.add_char buf '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\r' -> Buffer.add_string buf "\\r"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* Fixed source of __chester_assemble_go for re-emission into stage2+. Uses strconv.Quote(pre) at runtime. *)
let go_assemble_core_src =
  "\nfunc __chester_assemble_go(body any) any {\n"
  ^ "\tb := strings.Replace(body.(string), \"func main(\", \"func \
     chester_main(\", 1)\n"
  ^ "\tif !strings.Contains(b, \"func chester_main(\") {\n"
  ^ "\t\tb = b + \"\\nfunc chester_main() any { return nil }\\n\"\n" ^ "\t}\n"
  ^ "\tpre := __chester_go_preamble().(string)\n"
  ^ "\tgetter := \"\\nfunc __chester_go_preamble() any { return \" + \
     strconv.Quote(pre) + \" }\\n\"\n"
  ^ "\tsrc := __chester_assemble_go_src()\n"
  ^ "\tsrcFn := \"\\nfunc __chester_assemble_go_src() string { return \" + \
     strconv.Quote(src) + \" }\\n\"\n"
  ^ "\treturn pre + getter + src + srcFn + b + \"\\nfunc main() \
     {\\n\\tfmt.Println(chester_main())\\n}\\n\"\n" ^ "}\n"

let go_assemble_helpers =
  "\nfunc __chester_go_preamble() any { return "
  ^ go_string_lit go_preamble_body
  ^ " }\n" ^ go_assemble_core_src
  ^ "\nfunc __chester_assemble_go_src() string { return "
  ^ go_string_lit go_assemble_core_src
  ^ " }\n"

let go_effects_preamble = go_preamble_body ^ go_assemble_helpers

let rocq_effects_preamble =
  "From Stdlib Require Import Strings.String.\n\
   From Stdlib Require Import List.\n\
   Import ListNotations.\n\
   Open Scope string_scope.\n\n\
   Axiom chester_dyn : Type.\n\
   Axiom chester_unit : chester_dyn.\n\
   Axiom chester_nat : nat -> chester_dyn.\n\
   Axiom chester_bool : bool -> chester_dyn.\n\
   Axiom chester_str : string -> chester_dyn.\n\
   Axiom chester_fun : (chester_dyn -> chester_dyn) -> chester_dyn.\n\
   Axiom chester_app : chester_dyn -> chester_dyn -> chester_dyn.\n\
   Coercion chester_app : chester_dyn >-> Funclass.\n\
   Coercion chester_nat : nat >-> chester_dyn.\n\
   Coercion chester_bool : bool >-> chester_dyn.\n\
   Coercion chester_str : string >-> chester_dyn.\n\n\
   Definition chester_var (v : chester_dyn) : chester_dyn := v.\n\
   Definition chester_set (_ : string) (_ : chester_dyn) : chester_dyn := \
   chester_unit.\n\
   Definition chester_expr_stmt (v : chester_dyn) : chester_dyn := v.\n\
   Definition prim__int_add (a b : nat) : chester_dyn := chester_nat (a + \
   b)%nat.\n\
   Definition int_add (a b : chester_dyn) : chester_dyn := a.\n\
   Definition int_lt (a b : nat) : bool := Nat.ltb a b.\n\
   Definition int_le (a b : nat) : bool := Nat.leb a b.\n\
   Definition int_gt (a b : nat) : bool := Nat.ltb b a.\n\
   Definition int_ge (a b : nat) : bool := Nat.leb b a.\n\
   Definition int_eq (a b : nat) : bool := Nat.eqb a b.\n\
   Definition int_ne (a b : nat) : bool := negb (Nat.eqb a b).\n\
   Definition Unit : chester_dyn := chester_unit.\n\
   Definition refl : chester_dyn := chester_unit.\n\
   Definition sym (_p : chester_dyn) : chester_dyn := chester_unit.\n\
   Definition trans (_p _q : chester_dyn) : chester_dyn := chester_unit.\n\
   Definition cong (_f _p : chester_dyn) : chester_dyn := chester_unit.\n\n\
   Parameter __chester_perform : string -> list chester_dyn -> chester_dyn.\n\
   Parameter __chester_handle : string -> (unit -> chester_dyn) -> list \
   (string * chester_dyn) -> chester_dyn.\n\
   Parameter __chester_box : list string -> (unit -> chester_dyn) -> \
   chester_dyn.\n\n"
