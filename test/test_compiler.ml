open Compiler_lib.Compiler
open Chester_frontend
open Effects_runtime

let string_of_char_list chars =
  let buf = Buffer.create (List.length chars) in
  List.iter (Buffer.add_char buf) chars;
  Buffer.contents buf

let rec repo_root dir =
  let fixture = Filename.concat dir "tests/macro_hygiene.chester" in
  if Sys.file_exists fixture then dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then failwith "could not locate repository root"
    else repo_root parent

let fixture_path filename = Filename.concat (repo_root (Sys.getcwd ())) filename

let read_file filename =
  let ch = open_in filename in
  let len = in_channel_length ch in
  let buf = Bytes.create len in
  really_input ch buf 0 len;
  close_in ch;
  Bytes.to_string buf

let check_fixture filename =
  let source = read_file (fixture_path filename) in
  let tokens = Lexer.tokenize filename source in
  let cst = parse tokens in
  let expanded_cst = expand_cst_top cst in
  match elaborate_top [] expanded_cst None init_elab_state with
  | Inr (msg, _) -> failwith ("Type Error: " ^ string_of_char_list msg)
  | Inl ((ast, _), _) ->
      let ts_ast = emit_ts ast in
      let ts_code = string_of_char_list (stringify_ts_stmt ts_ast) in
      if ts_code = "" then failwith "empty TypeScript output";
      let go_ast = emit_go ast in
      let go_code = string_of_char_list (stringify_go_stmt go_ast) in
      if go_code = "" then failwith "empty Go output";
      let rocq_ast = emit_rocq_top ast in
      let rocq_code = string_of_char_list (stringify_rocq_stmt rocq_ast) in
      if rocq_code = "" then failwith "empty Rocq output";
      print_endline (filename ^ " ok")

let expect_type_error filename =
  let source = read_file (fixture_path filename) in
  let tokens = Lexer.tokenize filename source in
  let cst = parse tokens in
  let expanded_cst = expand_cst_top cst in
  match elaborate_top [] expanded_cst None init_elab_state with
  | Inr (msg, _) -> print_endline (string_of_char_list msg)
  | Inl _ -> failwith ("expected type error for " ^ filename)

let compile_fixture_ast filename =
  let source = read_file (fixture_path filename) in
  let tokens = Lexer.tokenize filename source in
  let cst = parse tokens in
  let expanded_cst = expand_cst_top cst in
  match elaborate_top [] expanded_cst None init_elab_state with
  | Inr (msg, _) -> failwith ("Type Error: " ^ string_of_char_list msg)
  | Inl ((ast, _), _) -> ast

let rec collect_elab_env (ast : aST) : typeEnv0 =
  match ast with
  | AstBlock (stmts, tail) ->
      List.concat_map collect_elab_stmt stmts @ collect_elab_env tail
  | AstSpan (_, inner) -> collect_elab_env inner
  | AstDef _ as d -> collect_elab_stmt d
  | AstExtension _ as e -> collect_elab_stmt e
  | _ -> []

and collect_elab_stmt = function
  | AstDef (name, tps, ps, rt, _, _) ->
      [ ((name, []), AstFunTy (tps, ps, rt, [])) ]
  | AstExtension (_, _, _, meths) -> List.concat_map collect_elab_stmt meths
  | AstEnum (name, tps, variants) ->
      List.map
        (fun ((vname, fields), _) ->
          match fields with
          | [] -> ((vname, []), AstRef name)
          | _ ->
              let ps = List.map (fun ty -> ([ '_' ], ty)) fields in
              ((vname, []), AstFunTy (tps, ps, AstRef name, [])))
        variants
  | AstSpan (_, inner) -> collect_elab_env inner
  | AstBlock _ as b -> collect_elab_env b
  | _ -> []

let list_selfhosted_sources () =
  (* Dependency order for cross-file binder resolution. *)
  [
    "ast.chester";
    "cst.chester";
    "lexer.chester";
    "parser.chester";
    "expander.chester";
    "elaborator.chester";
    "formatter.chester";
    "codegen_go.chester";
    "cli.chester";
  ]

let check_selfhosted_sources () =
  let state = ref init_elab_state in
  let tenv = ref [] in
  let files =
    "stdlib/std.chester"
    :: List.map
         (fun f -> Filename.concat "self-hosted" f)
         (list_selfhosted_sources ())
  in
  List.iter
    (fun path ->
      let source = read_file (fixture_path path) in
      let tokens = Lexer.tokenize path source in
      let cst = parse tokens in
      let expanded_cst = expand_cst_top cst in
      match elaborate_top !tenv expanded_cst None !state with
      | Inr (msg, _) -> failwith ("Type Error: " ^ string_of_char_list msg)
      | Inl ((ast, _), state') ->
          state := state';
          tenv := collect_elab_env ast @ !tenv;
          if String.starts_with ~prefix:"self-hosted/" path then
            print_endline (path ^ " ok"))
    files

let run_fixture_main filename =
  let ast = compile_fixture_ast filename in
  let ts_code = string_of_char_list (stringify_ts_stmt (emit_ts ast)) in
  let js = ts_test_preamble ^ ts_code ^ "\n;console.log(main());" in
  let tmp = Filename.temp_file "chester_fx" ".mjs" in
  let out = Filename.temp_file "chester_fx_out" ".txt" in
  let oc = open_out tmp in
  output_string oc js;
  close_out oc;
  let st =
    Sys.command
      (Printf.sprintf "node %s > %s 2>&1" (Filename.quote tmp)
         (Filename.quote out))
  in
  let line =
    let ic = open_in out in
    let l = try input_line ic with End_of_file -> "" in
    close_in ic;
    l
  in
  Sys.remove tmp;
  Sys.remove out;
  if st <> 0 then failwith ("node failed: " ^ line);
  print_endline line

let has_substr hay needle =
  let n = String.length needle in
  let rec loop i =
    if i + n > String.length hay then false
    else if String.sub hay i n = needle then true
    else loop (i + 1)
  in
  loop 0

let rename_chester_main go_code =
  let needle = "func main(" in
  let repl = "func chester_main(" in
  let n = String.length needle in
  let rec find i =
    if i + n > String.length go_code then None
    else if String.sub go_code i n = needle then Some i
    else find (i + 1)
  in
  let b =
    match find 0 with
    | None -> go_code
    | Some i ->
        String.sub go_code 0 i ^ repl
        ^ String.sub go_code (i + n) (String.length go_code - i - n)
  in
  let mn = String.length repl in
  let rec find_m i =
    if i + mn > String.length b then false
    else if String.sub b i mn = repl then true
    else find_m (i + 1)
  in
  if not (find_m 0) then b ^ "\nfunc chester_main() any { return nil }\n" else b

let assemble_go_program ast =
  let body =
    rename_chester_main
      (string_of_char_list (stringify_go_stmt (emit_go_top ast)))
  in
  go_effects_preamble ^ "\n" ^ body
  ^ "\nfunc main() {\n\tfmt.Println(chester_main())\n}\n"

let first_line output =
  try
    let idx = String.index output '\n' in
    String.sub output 0 idx
  with Not_found -> output

let go_run_program_in dir =
  let out = Filename.temp_file "chester_go_out" ".txt" in
  let st =
    Sys.command
      (Printf.sprintf "cd %s && go run main.go > %s 2>&1" (Filename.quote dir)
         (Filename.quote out))
  in
  let output = read_file out in
  Sys.remove out;
  if st <> 0 then failwith ("go failed:\n" ^ output);
  first_line output

let run_fixture_go filename =
  let ast = compile_fixture_ast filename in
  let dir = Filename.temp_file "chester_go" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let path = Filename.concat dir "main.go" in
  let oc = open_out path in
  output_string oc (assemble_go_program ast);
  close_out oc;
  let line = go_run_program_in dir in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  print_endline line

(** Rocq-extracted Go emit + run (returns first stdout line). *)
let rocq_go_run_output filename =
  let ast = compile_fixture_ast filename in
  let dir = Filename.temp_file "chester_rocq_go" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let path = Filename.concat dir "main.go" in
  let oc = open_out path in
  output_string oc (assemble_go_program ast);
  close_out oc;
  let line = go_run_program_in dir in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  line

(** Build stage1 = self-hosted compiler emitted by Rocq [main.exe --go]. *)
let build_stage1_compiler () =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  if not (Sys.file_exists main_bin) then
    failwith ("missing " ^ main_bin ^ "; run dune build first");
  let dir = Filename.temp_file "chester_stage1" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let go_out = Filename.concat dir "stage1.go" in
  let bin = Filename.concat dir "stage1" in
  let log = Filename.concat dir "build.log" in
  let inputs =
    Filename.concat root "stdlib/std.chester"
    :: List.map
         (fun f -> Filename.concat root (Filename.concat "self-hosted" f))
         (list_selfhosted_sources ())
  in
  let st =
    Sys.command
      (Printf.sprintf "%s --go -o %s %s > %s 2>&1" (Filename.quote main_bin)
         (Filename.quote go_out)
         (String.concat " " (List.map Filename.quote inputs))
         (Filename.quote log))
  in
  if st <> 0 then failwith ("stage1 emit failed:\n" ^ read_file log);
  let gocache = Filename.concat dir "gocache" in
  Sys.mkdir gocache 0o755;
  let st =
    Sys.command
      (Printf.sprintf "cd %s && GOCACHE=%s go build -o %s %s > %s 2>&1"
         (Filename.quote dir) (Filename.quote gocache) (Filename.quote bin)
         (Filename.quote go_out) (Filename.quote log))
  in
  if st <> 0 then failwith ("stage1 go build failed:\n" ^ read_file log);
  (dir, bin)

(** Self-hosted stage1 compiles [filename] from stdin and runs the Go. *)
let selfhosted_go_run_output stage1_bin filename =
  let src = fixture_path filename in
  let dir = Filename.temp_file "chester_sh_go" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let go_path = Filename.concat dir "main.go" in
  let err = Filename.concat dir "err.txt" in
  let st =
    Sys.command
      (Printf.sprintf "%s %s > %s 2> %s"
         (Filename.quote stage1_bin)
         (Filename.quote src) (Filename.quote go_path) (Filename.quote err))
  in
  if st <> 0 then
    failwith
      ("self-hosted compile failed for " ^ filename ^ ":\n" ^ read_file err
     ^ read_file go_path);
  let line = go_run_program_in dir in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  line

(** Exit status of the self-hosted compiler on [filename]. *)
let selfhosted_compile_status stage1_bin filename =
  let src = fixture_path filename in
  let out = Filename.temp_file "chester_sh_bad" ".go" in
  let err = Filename.temp_file "chester_sh_bad" ".err" in
  let st =
    Sys.command
      (Printf.sprintf "%s %s > %s 2> %s"
         (Filename.quote stage1_bin)
         (Filename.quote src) (Filename.quote out) (Filename.quote err))
  in
  Sys.remove out;
  Sys.remove err;
  st

(** Fixtures where Rocq and self-hosted Go backends must agree at runtime. *)
let parity_fixtures =
  [
    ("tests/macro_hygiene.chester", "42");
    ("tests/effects.chester", "42");
    ("tests/effects_box.chester", "5");
    ("tests/effects_state.chester", "2");
    ("tests/go_typed_emit.chester", "2");
    ("examples/go/simple.chester", "42");
    ("tests/binders_shadow.chester", "3");
    ("tests/binders_shadow_restore.chester", "1");
    ("tests/binders_capture.chester", "11");
    ("tests/termination.chester", "0");
    ("tests/effects_evidence.chester", "7");
    ("tests/effects_multishot.chester", "11");
    ("tests/effects_rows.chester", "15");
    ("tests/effects_nested.chester", "10");
    ("tests/effects_return.chester", "11");
    ("tests/effects_shallow.chester", "2");
    ("tests/modules_pack_value.chester", "42");
    ("tests/modules_nested.chester", "42");
    ("tests/modules_nested_sig.chester", "42");
    ("tests/binders_param_shadow.chester", "7");
    ("tests/binders_pattern_shadow.chester", "9");
    ("tests/binders_rec_def.chester", "6");
    ("tests/option_result.chester", "158");
    ("tests/higher_order.chester", "42");
    ("tests/infix_ne.chester", "7");
    ("tests/if_infix_cond.chester", "6");
  ]

let check_rocq_selfhosted_parity () =
  let stage_dir, stage1 = build_stage1_compiler () in
  List.iter
    (fun (fixture, expect) ->
      let rocq = rocq_go_run_output fixture in
      let selfh = selfhosted_go_run_output stage1 fixture in
      if rocq <> expect then
        failwith
          (Printf.sprintf "rocq %s: got %S expected %S" fixture rocq expect);
      if selfh <> expect then
        failwith
          (Printf.sprintf "self-hosted %s: got %S expected %S" fixture selfh
             expect);
      if rocq <> selfh then
        failwith
          (Printf.sprintf "parity mismatch %s: rocq=%S self-hosted=%S" fixture
             rocq selfh);
      print_endline (fixture ^ " parity ok (" ^ rocq ^ ")"))
    parity_fixtures;
  (* Module surface syntax is self-hosted-only coverage: both backends emit
     these, but Unit mains print differently ([] vs <nil>), so compare existence
     rather than output. *)
  List.iter
    (fun fixture ->
      ignore (selfhosted_go_run_output stage1 fixture);
      print_endline (fixture ^ " self-hosted ok"))
    [ "tests/modules.chester"; "tests/modules_with_type.chester";
      "tests/modules_effects.chester"; "tests/modules_ext.chester" ];
  List.iter
    (fun fixture ->
      let st = selfhosted_compile_status stage1 fixture in
      print_endline
        (fixture ^ " self-hosted rejected=" ^ string_of_bool (st <> 0)))
    [ "tests/modules_opaque_bad.chester";
      "tests/modules_nested_opaque_bad.chester";
      "tests/if_cond_bad.chester"; "tests/literal_mismatch_bad.chester";
      "tests/higher_order_bad.chester" ];
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote stage_dir)) in
  ()

let format_source source =
  let tokens = Lexer.tokenize "test.chester" source in
  let cst = parse tokens in
  string_of_char_list (format_program cst)

let check_format source =
  let formatted = format_source source in
  if format_source formatted <> formatted then
    failwith "formatter output is not idempotent";
  print_endline formatted

let%expect_test "lexer string boundaries" =
  let check source expected =
    match Lexer.tokenize "test.chester" source with
    | [ TokStr (body, span); TokEOF eof_span ] ->
        assert (string_of_char_list body = expected);
        assert (span.range.end_pos.index.unicode = String.length source);
        assert (eof_span.range.start_pos.index.unicode = String.length source)
    | _ -> failwith "expected one string followed by EOF"
  in
  check {|"|} "";
  check {|""|} "";
  check {|"abc|} "abc";
  check {|"abc"|} "abc";
  check {|"abc\|} {|abc\|};
  check {|"abc\"|} {|abc\"|};
  check {|"abc\""|} {|abc\"|};
  check {|"abc\\"|} {|abc\\|};
  (match Lexer.tokenize "test.chester" {|"abc\"" next|} with
  | [ TokStr (body, _); TokId (name, _); TokEOF _ ] ->
      assert (string_of_char_list body = {|abc\"|});
      assert (string_of_char_list name = "next")
  | _ -> failwith "string consumed the following identifier");
  print_endline "string boundaries ok";
  [%expect {| string boundaries ok |}]

let%expect_test "parse block" =
  let source = "let x = 5;" in
  let tokens = Lexer.tokenize "test.chester" source in
  let cst = parse tokens in
  print_endline (string_of_char_list (format_cst 0 cst));
  [%expect {|
    {
      let x = 5;
    }
    |}]

let%expect_test "parse shape recovery" =
  let source = "def foo(a, b) = { a + b; @@; Unit }; [1, 2, 3];" in
  let tokens = Lexer.tokenize "test.chester" source in
  let cst = parse tokens in
  print_endline (string_of_char_list (format_cst 0 cst));
  [%expect
    {|
    {
      def foo(a, b) = {
        a + b;
        @ @;
        Unit
      };
      [1, 2, 3];
    }
    |}]

let%expect_test "format program from parser cst" =
  check_format
    "extension ListExt[T] on List T { def get(self: List T, idx: Integer): T = \
     list_get(self, idx); };\n\
     let xs=[1,2,3];\n\
     xs.get(0);\n";
  [%expect
    {|
    extension ListExt[T] on List T {
      def get(self: List T, idx: Integer): T = list_get(self, idx);
    };
    let xs = [1, 2, 3];
    xs.get(0);
    |}]

let%expect_test "format comments from parser cst" =
  check_format
    "// file comment\n\
     let tmp=1;// inline\n\
     def f(x: Integer): Integer = if x then { 1 } else { 0 };\n";
  [%expect
    {|
    // file comment
    let tmp = 1;
    // inline
    def f(x: Integer): Integer = if x then {
      1
    } else {
      0
    };
    |}]

let%expect_test "format nested match blocks without arm semicolons" =
  check_format
    "def f(x: Integer) = {\n\
     match x {\n\
     case A => {\n\
     let y = 1;\n\
     }\n\
     case B => Unit\n\
     }\n\
     };\n";
  [%expect
    {|
    def f(x: Integer) = {
      match x {
        case A => {
          let y = 1;
        }
        case B => Unit
      }
    };
    |}]

let%expect_test "fixture macro hygiene" =
  check_fixture "tests/macro_hygiene.chester";
  [%expect {| tests/macro_hygiene.chester ok |}]

let%expect_test "fixture operators" =
  check_fixture "tests/operators.chester";
  [%expect {| tests/operators.chester ok |}]

let%expect_test "fixture modules" =
  check_fixture "tests/modules.chester";
  [%expect {| tests/modules.chester ok |}]

let%expect_test "fixture modules ext" =
  check_fixture "tests/modules_ext.chester";
  [%expect {| tests/modules_ext.chester ok |}]

let%expect_test "fixture modules types" =
  check_fixture "tests/modules_types.chester";
  [%expect {| tests/modules_types.chester ok |}]

let%expect_test "fixture modules with type" =
  check_fixture "tests/modules_with_type.chester";
  [%expect {| tests/modules_with_type.chester ok |}]

let%expect_test "modules_effects fixture elaborates" =
  check_fixture "tests/modules_effects.chester";
  [%expect {| tests/modules_effects.chester ok |}]

let%expect_test "modules_effects_bad rejects oversized row" =
  expect_type_error "tests/modules_effects_bad.chester";
  [%expect {| effect row too large for signature member: go |}]

let%expect_test "modules_opaque_bad rejects Int as abstract t" =
  expect_type_error "tests/modules_opaque_bad.chester";
  [%expect {| Type mismatch |}]

let%expect_test "typeparam_rigid_bad rejects T as Int / A as B" =
  expect_type_error "tests/typeparam_rigid_bad.chester";
  [%expect {| Type mismatch |}]

let%expect_test "if_cond_bad rejects non-Bool guard" =
  expect_type_error "tests/if_cond_bad.chester";
  [%expect {| Core check: If condition is not Bool |}]

let%expect_test "call_non_function_bad rejects applying a literal" =
  expect_type_error "tests/call_non_function_bad.chester";
  [%expect {| Core check: call on non-function |}]

let%expect_test "literal_mismatch_bad rejects String as Integer" =
  expect_type_error "tests/literal_mismatch_bad.chester";
  [%expect {| Type mismatch |}]

let%expect_test "higher_order_bad rejects wrong argument to arrow param" =
  expect_type_error "tests/higher_order_bad.chester";
  [%expect {| Type mismatch |}]

let%expect_test "immediately applied lambda body is checked" =
  expect_type_error "tests/immediate_lambda_resume_bad.chester";
  [%expect {| Core check: resume outside handler |}]

let%expect_test "unknown_type_bad rejects undeclared type" =
  expect_type_error "tests/unknown_type_bad.chester";
  [%expect {| Unknown type: Missing |}]

let%expect_test "duplicate_def_bad rejects duplicate top-level def" =
  expect_type_error "tests/duplicate_def_bad.chester";
  [%expect {| Duplicate definition: f |}]

let%expect_test "resume_bad rejects resume outside handler" =
  expect_type_error "tests/resume_bad.chester";
  [%expect {| Core check: resume outside handler |}]

let%expect_test "unknown_effect_bad rejects undeclared effect label" =
  expect_type_error "tests/unknown_effect_bad.chester";
  [%expect {| Unknown effect: nope |}]

let%expect_test "typeargs_mismatch_bad rejects wrong explicit type arg" =
  expect_type_error "tests/typeargs_mismatch_bad.chester";
  [%expect {| Type mismatch |}]

let%expect_test "match_non_exhaustive_bad rejects missing variant" =
  expect_type_error "tests/match_non_exhaustive_bad.chester";
  [%expect {| Core check: Non-exhaustive match: missing None |}]

let%expect_test "builtin type ctor arity is checked" =
  expect_type_error "tests/typeargs_arity_bad.chester";
  [%expect {| Core check: Wrong number of type arguments |}]

let%expect_test "modules_manifest_bad rejects wrong manifest" =
  expect_type_error "tests/modules_manifest_bad.chester";
  [%expect {| manifest type mismatch for: t |}]

let%expect_test "fixture termination infer div" =
  check_fixture "tests/termination_infer.chester";
  [%expect {| tests/termination_infer.chester ok |}]

let%expect_test "termination_bad rejects closed row without div" =
  expect_type_error "tests/termination_bad.chester";
  [%expect
    {| Termination check failed: recursive function 'loop' must declare the 'div' effect |}]

let%expect_test "dafny termination checker accepts bounded, lexicographic, decreases, mutual, ADT, and guarded list recursion" =
  check_fixture "tests/termination_dafny.chester";
  [%expect {| tests/termination_dafny.chester ok |}]

let%expect_test "dafny termination rejects unguarded signed integer subtraction" =
  expect_type_error "tests/termination_neg_int_bad.chester";
  [%expect
    {| Termination check failed: recursive function 'loop' must declare the 'div' effect |}]

let%expect_test "dafny termination rejects argument position swap" =
  expect_type_error "tests/termination_swap_bad.chester";
  [%expect
    {| Termination check failed: recursive function 'loop' must declare the 'div' effect |}]

let%expect_test "dafny termination rejects non-decreasing mutual recursion" =
  expect_type_error "tests/termination_mutual_bad.chester";
  [%expect
    {| Core check: Termination check failed: recursive function 'ping' must declare the 'div' effect |}]

let%expect_test "dafny termination rejects module-qualified self-call" =
  expect_type_error "tests/termination_mod_self_bad.chester";
  [%expect {| module has no export: loop |}]

let%expect_test "dafny termination rejects unguarded advance on empty list" =
  expect_type_error "tests/termination_empty_list_bad.chester";
  [%expect
    {| Termination check failed: recursive function 'loop' must declare the 'div' effect |}]

let%expect_test "agda ordinal sorts elaborate and core-check" =
  check_fixture "tests/sort_ordinals.chester";
  [%expect {| tests/sort_ordinals.chester ok |}]

let%expect_test "qtt linear and erased multiplicities elaborate and core-check" =
  check_fixture "tests/qtt_linear.chester";
  [%expect {| tests/qtt_linear.chester ok |}]

let%expect_test "qtt rejects unused linear variable" =
  expect_type_error "tests/qtt_linear_unused_bad.chester";
  [%expect {| There are 0 uses of linear name 'x' |}]

let%expect_test "qtt rejects duplicated linear variable" =
  expect_type_error "tests/qtt_linear_dup_bad.chester";
  [%expect {| There are 2 or more uses of linear name 'x' |}]

let%expect_test "qtt rejects runtime use of erased variable" =
  expect_type_error "tests/qtt_erased_use_bad.chester";
  [%expect {| Erased variable 'n' is not accessible at run time |}]

let%expect_test "qtt rejects pattern match on erased variable" =
  expect_type_error "tests/qtt_erased_match_bad.chester";
  [%expect {| Attempt to match on erased argument 'b' |}]

let%expect_test "qtt rejects passing linear variable to unrestricted parameter" =
  expect_type_error "tests/qtt_linear_to_unr_bad.chester";
  [%expect {| There are 2 or more uses of linear name 'x' |}]

let%expect_test "strict positivity rejects negative enum occurrence" =
  expect_type_error "tests/positivity_bad.chester";
  [%expect {| Non-strictly-positive occurrence of 'Bad' in constructor 'MkBad' |}]

let%expect_test "user enum match exhaustiveness rejects missing variant" =
  expect_type_error "tests/enum_exhaustiveness_bad.chester";
  [%expect {| Core check: Non-exhaustive match: missing Blue |}]

let%expect_test "constructor pattern arity rejects extra fields" =
  expect_type_error "tests/enum_arity_bad.chester";
  [%expect {| Core check: Wrong number of fields for constructor: MkBox2 |}]

let%expect_test "unit value () is rejected in type position" =
  expect_type_error "tests/unit_type_syntax_bad.chester";
  [%expect {| Unit type must be written 'Unit', not '()' |}]

let%expect_test "theorems with refl, sym, trans, cong check" =
  check_fixture "tests/theorems.chester";
  [%expect {| tests/theorems.chester ok |}]

let%expect_test "false theorem is rejected by refl definitional equality" =
  expect_type_error "tests/theorems_bad.chester";
  [%expect
    {| Core check: Proof failed: 'refl' cannot prove Eq — sides are not definitionally equal |}]

let%expect_test "non-terminating theorem is rejected as non-total" =
  expect_type_error "tests/theorems_div_bad.chester";
  [%expect
    {| Termination check failed: recursive function 'loop' must declare the 'div' effect |}]

let%expect_test "fixture modules import" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let src = Filename.concat root "tests/modules_import.chester" in
  let out = Filename.temp_file "chester_mod_imp" ".ts" in
  let st =
    Sys.command
      (Printf.sprintf "%s --module-path %s %s -o %s >/dev/null 2>&1"
         (Filename.quote main_bin)
         (Filename.quote (Filename.concat root "tests"))
         (Filename.quote src) (Filename.quote out))
  in
  if st <> 0 then failwith "modules_import compile failed";
  let code = read_file out in
  Sys.remove out;
  if not (has_substr code "namespace Math") then
    failwith "expected Math namespace from file import";
  if not (has_substr code "Math.add") then failwith "expected Math.add call";
  if not (has_substr code "function mul(") then
    failwith "expected trailing Math.mul declaration from file import";
  if not (has_substr code "Math.mul") then failwith "expected Math.mul call";
  print_endline "tests/modules_import.chester ok";
  [%expect {| tests/modules_import.chester ok |}]

let%expect_test "fixture modules ext unpack emit" =
  let ast = compile_fixture_ast "tests/modules_ext.chester" in
  let ts = string_of_char_list (stringify_ts_stmt (emit_ts ast)) in
  if not (has_substr ts "namespace Counter") then
    failwith "expected Counter namespace";
  if has_substr ts "const X =" then
    failwith "unpack should inline the packed module reference";
  if not (has_substr ts "Counter.show") then
    failwith "expected inlined Counter.show";
  print_endline "tests/modules_ext.chester unpack emit ok";
  [%expect {| tests/modules_ext.chester unpack emit ok |}]

let%expect_test "fixture extension method" =
  check_fixture "tests/test_ext.chester";
  [%expect {| tests/test_ext.chester ok |}]

let%expect_test "fixture effects" =
  check_fixture "tests/effects.chester";
  [%expect {| tests/effects.chester ok |}]

let%expect_test "fixture effects state" =
  check_fixture "tests/effects_state.chester";
  [%expect {| tests/effects_state.chester ok |}]

let%expect_test "fixture effects nested" =
  check_fixture "tests/effects_nested.chester";
  [%expect {| tests/effects_nested.chester ok |}]

let%expect_test "fixture effects multishot" =
  check_fixture "tests/effects_multishot.chester";
  [%expect {| tests/effects_multishot.chester ok |}]

let%expect_test "fixture effects shallow" =
  check_fixture "tests/effects_shallow.chester";
  [%expect {| tests/effects_shallow.chester ok |}]

let%expect_test "fixture first-class packed module" =
  check_fixture "tests/modules_pack_value.chester";
  [%expect {| tests/modules_pack_value.chester ok |}]

let%expect_test "runtime go first-class packed module" =
  run_fixture_go "tests/modules_pack_value.chester";
  [%expect {| 42 |}]

let%expect_test "runtime go nested module path" =
  run_fixture_go "tests/modules_nested.chester";
  [%expect {| 42 |}]

let%expect_test "runtime go nested sealed module path" =
  run_fixture_go "tests/modules_nested_sig.chester";
  [%expect {| 42 |}]

let%expect_test "nested module opaque sealing hides extra values" =
  expect_type_error "tests/modules_nested_opaque_bad.chester";
  [%expect {| module has no export: secret |}]

let%expect_test "runtime effects shallow" =
  run_fixture_main "tests/effects_shallow.chester";
  [%expect {| 2 |}]

let%expect_test "fixture effects return clause" =
  check_fixture "tests/effects_return.chester";
  [%expect {| tests/effects_return.chester ok |}]

let%expect_test "effects return clause runs" =
  run_fixture_main "tests/effects_return.chester";
  [%expect {| 11 |}]

let%expect_test "runtime effects multishot fork" =
  run_fixture_main "tests/effects_multishot.chester";
  [%expect {| 11 |}]

let%expect_test "fixture effects box" =
  check_fixture "tests/effects_box.chester";
  [%expect {| tests/effects_box.chester ok |}]

let%expect_test "fixture effects evidence" =
  check_fixture "tests/effects_evidence.chester";
  [%expect {| tests/effects_evidence.chester ok |}]

let%expect_test "runtime effects evidence" =
  run_fixture_main "tests/effects_evidence.chester";
  [%expect {| 7 |}]

let%expect_test "fixture effects rows" =
  check_fixture "tests/effects_rows.chester";
  [%expect {| tests/effects_rows.chester ok |}]

let%expect_test "fixture react mini" =
  check_fixture "tests/react_mini.chester";
  [%expect {| tests/react_mini.chester ok |}]

let%expect_test "runtime effects rows" =
  run_fixture_main "tests/effects_rows.chester";
  [%expect {| 15 |}]

let%expect_test "unbox without handler is rejected" =
  expect_type_error "tests/effects_unbox_unhandled.chester";
  [%expect {| Missing capability for box |}]

let%expect_test "handle io is rejected" =
  expect_type_error "tests/effects_io_handle_bad.chester";
  [%expect {| io is not a user-handleable effect |}]

let%expect_test "go emit effects handle" =
  let prog =
    assemble_go_program (compile_fixture_ast "tests/effects.chester")
  in
  print_endline
    (if
       has_substr prog "__chester_handle"
       && has_substr prog "__chester_perform"
       && has_substr prog "chester_main"
       && has_substr prog "package main"
       && has_substr prog "func main()"
     then "go effects ok"
     else "go effects missing");
  [%expect {| go effects ok |}]

let assemble_rocq_program ast =
  rocq_effects_preamble ^ "\n"
  ^ string_of_char_list (stringify_rocq_stmt (emit_rocq_top ast))

let%expect_test "rocq emit effects handle" =
  let prog =
    assemble_rocq_program (compile_fixture_ast "tests/effects.chester")
  in
  let dir = Filename.temp_file "chester_rocq_test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let filename = Filename.concat dir "EffectsTest.v" in
  let oc = open_out filename in
  output_string oc prog;
  close_out oc;
  (* coqc must run where the file is and name the module after it, else the
     emitted top-level definition is not compiled at all. *)
  let rc =
    Sys.command
      (Printf.sprintf "cd %s && coqc -q EffectsTest.v > /dev/null 2>&1"
         (Filename.quote dir))
  in
  if rc = 0 then print_endline "rocq effects ok"
  else print_endline "rocq effects compilation failed";
  [%expect {| rocq effects ok |}]

let%expect_test "rocq emit comparisons" =
  let prog =
    assemble_rocq_program (compile_fixture_ast "tests/rocq_compare.chester")
  in
  let dir = Filename.temp_file "chester_rocq_cmp" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let filename = Filename.concat dir "CompareTest.v" in
  let oc = open_out filename in
  output_string oc prog;
  close_out oc;
  let rc =
    Sys.command
      (Printf.sprintf "cd %s && coqc -q CompareTest.v > /dev/null 2>&1"
         (Filename.quote dir))
  in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  if rc = 0 then print_endline "rocq comparisons ok"
  else print_endline "rocq comparisons failed";
  [%expect {| rocq comparisons ok |}]

let%expect_test "runtime go effects" =
  run_fixture_go "tests/effects.chester";
  [%expect {| 42 |}]

let%expect_test "runtime go effects multishot fork" =
  run_fixture_go "tests/effects_multishot.chester";
  [%expect {| 11 |}]

let%expect_test "runtime go effects evidence" =
  run_fixture_go "tests/effects_evidence.chester";
  [%expect {| 7 |}]

let%expect_test "runtime go effects rows" =
  run_fixture_go "tests/effects_rows.chester";
  [%expect {| 15 |}]

let%expect_test "runtime go effects box" =
  run_fixture_go "tests/effects_box.chester";
  [%expect {| 5 |}]

let%expect_test "runtime go effects nested" =
  run_fixture_go "tests/effects_nested.chester";
  [%expect {| 10 |}]

let%expect_test "runtime go effects state" =
  run_fixture_go "tests/effects_state.chester";
  [%expect {| 2 |}]

let%expect_test "example go simple" =
  run_fixture_go "examples/go/simple.chester";
  [%expect {| 42 |}]

let%expect_test "example go hello" =
  run_fixture_go "examples/go/hello.chester";
  [%expect {| Hello from Chester with Go FFI |}]

let%expect_test "example go greet" =
  run_fixture_go "examples/go/greet.chester";
  [%expect {| Chester from Go FFI |}]

let%expect_test "example ts simple" =
  run_fixture_main "examples/ts/simple.chester";
  [%expect {| 42 |}]

let%expect_test "example ts hello" =
  run_fixture_main "examples/ts/hello.chester";
  [%expect {| Hello from Chester on Node! |}]

let%expect_test "example ts greet" =
  run_fixture_main "examples/ts/greet.chester";
  [%expect {| Chester |}]

let%expect_test "example ts wordcount" =
  check_fixture "examples/ts/wordcount.chester";
  [%expect {| examples/ts/wordcount.chester ok |}]

let%expect_test "example ts path" =
  run_fixture_main "examples/ts/path.chester";
  [%expect {| /tmp/demo.txt |}]

let%expect_test "infix precedence" =
  run_fixture_main "tests/infix_precedence.chester";
  [%expect {| 10 |}]

let%expect_test "go signatures json loads" =
  let sigs = Go_signatures.load (fixture_path "data/go-signatures.json") in
  if not (Go_signatures.has_function sigs "fmt" "Println") then
    failwith "missing fmt.Println in go-signatures.json";
  print_endline
    (Printf.sprintf "go-sigs ok (%d functions)"
       (Go_signatures.function_count sigs));
  [%expect {| go-sigs ok (153 functions) |}]

let%expect_test "example go wordcount" =
  check_fixture "examples/go/wordcount.chester";
  [%expect {| examples/go/wordcount.chester ok |}]

let%expect_test "stdlib elaborates" =
  check_fixture "stdlib/std.chester";
  [%expect {| stdlib/std.chester ok |}]

let%expect_test "go typed emit params returns lets" =
  let prog =
    assemble_go_program (compile_fixture_ast "tests/go_typed_emit.chester")
  in
  print_endline
    (if
       has_substr prog "func id(x int) int"
       && has_substr prog "var a int ="
       && has_substr prog "var n int ="
       && has_substr prog "var b bool ="
       && has_substr prog "prim__string_length("
       && (has_substr prog "if b {" || has_substr prog "if __chester_as_bool(b)")
       && has_substr prog "id(a)"
     then "go typed emit ok"
     else "go typed emit missing");
  [%expect {| go typed emit ok |}]

let%expect_test "go typed emit runs" =
  run_fixture_go "tests/go_typed_emit.chester";
  [%expect {| 2 |}]

let%expect_test "binders nested let shadow" =
  check_fixture "tests/binders_shadow.chester";
  [%expect {| tests/binders_shadow.chester ok |}]

let%expect_test "binders nested let shadow runs" =
  run_fixture_go "tests/binders_shadow.chester";
  [%expect {| 3 |}]

let%expect_test "binders shadow restore runs" =
  run_fixture_go "tests/binders_shadow_restore.chester";
  [%expect {| 1 |}]

let%expect_test "binders closure capture runs" =
  run_fixture_go "tests/binders_capture.chester";
  [%expect {| 11 |}]

let%expect_test "binders param shadow runs" =
  run_fixture_go "tests/binders_param_shadow.chester";
  [%expect {| 7 |}]

let%expect_test "binders pattern shadow runs" =
  run_fixture_go "tests/binders_pattern_shadow.chester";
  [%expect {| 9 |}]

let%expect_test "binders recursive def runs" =
  run_fixture_go "tests/binders_rec_def.chester";
  [%expect {| 6 |}]

let%expect_test "binders unbound is error" =
  expect_type_error "tests/binders_unbound.chester";
  [%expect {| Unbound variable: nope |}]

let%expect_test "macro hygiene runs tmp stays 42" =
  run_fixture_go "tests/macro_hygiene.chester";
  [%expect {| 42 |}]

let%expect_test "fixture option result" =
  check_fixture "tests/option_result.chester";
  [%expect {| tests/option_result.chester ok |}]

let%expect_test "option result runs go" =
  run_fixture_go "tests/option_result.chester";
  [%expect {| 158 |}]

let%expect_test "option result runs ts" =
  run_fixture_main "tests/option_result.chester";
  [%expect {| 158 |}]

let%expect_test "ts backend runtime prims" =
  run_fixture_main "tests/ts_backend_runtime.chester";
  [%expect {| 15 |}]

let%expect_test "cli prelude chains definitions" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let prelude = Filename.concat root "tests/prelude_mini.chester" in
  let src = Filename.concat root "tests/use_prelude_mini.chester" in
  let out = Filename.temp_file "chester_prelude_go" ".go" in
  let st =
    Sys.command
      (Printf.sprintf "%s --go --prelude %s -o %s %s > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote prelude) (Filename.quote out)
         (Filename.quote src))
  in
  let code = read_file out in
  Sys.remove out;
  if st <> 0 then failwith "prelude compile failed";
  print_endline
    (if has_substr code "int_add(" && has_substr code "forty()" then
       "prelude ok"
     else "prelude missing");
  [%expect {| prelude ok |}]

let%expect_test "cli stdlib prelude provides int_add" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let prelude = Filename.concat root "stdlib/std.chester" in
  let src = Filename.concat root "tests/use_stdlib_prelude.chester" in
  let out = Filename.temp_file "chester_stdlib_prelude_go" ".go" in
  let st =
    Sys.command
      (Printf.sprintf "%s --go --prelude %s -o %s %s > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote prelude) (Filename.quote out)
         (Filename.quote src))
  in
  let code = read_file out in
  Sys.remove out;
  if st <> 0 then failwith "stdlib prelude compile failed";
  print_endline
    (if has_substr code "int_add(40, 2)" then "stdlib prelude ok"
     else "stdlib prelude missing");
  [%expect {| stdlib prelude ok |}]

(** Compile [fixture] with the stdlib prelude to Go, run it, return first line. *)
let run_stdlib_fixture_go fixture =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let prelude = Filename.concat root "stdlib/std.chester" in
  let src = Filename.concat root fixture in
  let dir = Filename.temp_file "chester_stdlib_fn_go" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let out_go = Filename.concat dir "main.go" in
  let st =
    Sys.command
      (Printf.sprintf "%s --go --prelude %s -o %s %s > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote prelude)
         (Filename.quote out_go) (Filename.quote src))
  in
  if st <> 0 then failwith ("stdlib compile failed: " ^ fixture);
  let line = go_run_program_in dir in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  line

let%expect_test "stdlib functional runs go" =
  print_endline (run_stdlib_fixture_go "tests/stdlib_functional.chester");
  [%expect {| 421 |}]

let node_run_file path =
  let out = Filename.temp_file "chester_node_out" ".txt" in
  let st =
    Sys.command
      (Printf.sprintf "node %s > %s 2>&1" (Filename.quote path)
         (Filename.quote out))
  in
  let line =
    let ic = open_in out in
    let l = try input_line ic with End_of_file -> "" in
    close_in ic;
    l
  in
  let full = if st <> 0 then read_file out else "" in
  Sys.remove out;
  if st <> 0 then failwith ("node failed:\n" ^ full);
  line

(** Compile [fixture] with the stdlib prelude to TS, run it, return first line. *)
let run_stdlib_fixture_ts fixture =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let prelude = Filename.concat root "stdlib/std.chester" in
  let src = Filename.concat root fixture in
  let out = Filename.temp_file "chester_stdlib_fn_ts" ".ts" in
  let st =
    Sys.command
      (Printf.sprintf "%s --ts -o %s %s %s > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote out) (Filename.quote prelude)
         (Filename.quote src))
  in
  if st <> 0 then failwith ("stdlib TS compile failed: " ^ fixture);
  let oc = open_out_gen [ Open_append ] 0o644 out in
  output_string oc "\nconsole.log(main());\n";
  close_out oc;
  let line = node_run_file out in
  Sys.remove out;
  line

let%expect_test "stdlib functional runs ts" =
  print_endline (run_stdlib_fixture_ts "tests/stdlib_functional.chester");
  [%expect {| 421 |}]

let%expect_test "stdlib extras runs go" =
  print_endline (run_stdlib_fixture_go "tests/stdlib_extras.chester");
  [%expect {| 229 |}]

let%expect_test "stdlib extras runs ts" =
  print_endline (run_stdlib_fixture_ts "tests/stdlib_extras.chester");
  [%expect {| 229 |}]

let%expect_test "typed function values run go" =
  print_endline (run_stdlib_fixture_go "tests/func_values.chester");
  [%expect {| 26 |}]

let%expect_test "cli help flag prints usage" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let out = Filename.temp_file "chester_cli_help" ".txt" in
  let st =
    Sys.command
      (Printf.sprintf "%s --help > %s 2>&1" (Filename.quote main_bin)
         (Filename.quote out))
  in
  let text = read_file out in
  Sys.remove out;
  if st <> 0 then failwith "--help failed";
  print_endline
    (if has_substr text "Usage: main.exe" then "help ok" else "help missing");
  [%expect {| help ok |}]

let%expect_test "cli stdin compilation" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let dir = Filename.temp_file "chester_cli_stdin_go" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let out_go = Filename.concat dir "main.go" in
  let st =
    Sys.command
      (Printf.sprintf
         "echo 'def main(): Integer = 42;' | %s --go -o %s - > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote out_go))
  in
  if st <> 0 then failwith "cli stdin compile failed";
  let line = go_run_program_in dir in
  let _ = Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir)) in
  print_endline line;
  [%expect {| 42 |}]

let%expect_test "infix same_as left assoc" =
  run_fixture_main "tests/infix_same_as.chester";
  [%expect {| 5 |}]

let%expect_test "minimal prelude elaborates" =
  check_fixture "stdlib/minimal.chester";
  [%expect {| stdlib/minimal.chester ok |}]

let%expect_test "example go field access" =
  run_fixture_go "examples/go/field_access.chester";
  [%expect {| field access smoke |}]

let%expect_test "cli minimal prelude provides int_add" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let prelude = Filename.concat root "stdlib/minimal.chester" in
  let src = Filename.concat root "tests/use_stdlib_prelude.chester" in
  let out = Filename.temp_file "chester_minimal_prelude_go" ".go" in
  let st =
    Sys.command
      (Printf.sprintf "%s --go --prelude %s -o %s %s > /dev/null 2>&1"
         (Filename.quote main_bin) (Filename.quote prelude) (Filename.quote out)
         (Filename.quote src))
  in
  let code = read_file out in
  Sys.remove out;
  if st <> 0 then failwith "minimal prelude compile failed";
  print_endline
    (if has_substr code "int_add(40, 2)" then "minimal prelude ok"
     else "minimal prelude missing");
  [%expect {| minimal prelude ok |}]

let%expect_test "self-hosted sources elaborate" =
  check_selfhosted_sources ();
  [%expect
    {|
    self-hosted/ast.chester ok
    self-hosted/cst.chester ok
    self-hosted/lexer.chester ok
    self-hosted/parser.chester ok
    self-hosted/expander.chester ok
    self-hosted/elaborator.chester ok
    self-hosted/formatter.chester ok
    self-hosted/codegen_go.chester ok
    self-hosted/cli.chester ok
    |}]

let%expect_test "react mini ts emit" =
  let ast = compile_fixture_ast "tests/react_mini.chester" in
  let ts_code = string_of_char_list (stringify_ts_stmt (emit_ts_top ast)) in
  print_endline
    (if
       has_substr ts_code "import { createElement } from \"react\""
       && has_substr ts_code "export function Counter"
       && has_substr ts_code "export function main"
     then "react mini ts ok"
     else "react mini ts missing");
  [%expect {| react mini ts ok |}]

let check_ts_typecheck emitted_ts =
  let ts_dir = fixture_path "test/ts" in
  let out = Filename.temp_file "chester_tsc_out" ".txt" in
  let gen = Filename.concat ts_dir "generated.ts" in
  let oc = open_out gen in
  output_string oc emitted_ts;
  close_out oc;
  let st =
    Sys.command
      (Printf.sprintf
         "cd %s && (test -d node_modules || npm install --silent) && npx tsc \
          --noEmit > %s 2>&1"
         (Filename.quote ts_dir) (Filename.quote out))
  in
  let msg = read_file out in
  Sys.remove out;
  if st <> 0 then failwith ("tsc failed:\n" ^ msg);
  print_endline "tsc ok"

let%expect_test "react mini tsc smoke" =
  let ast = compile_fixture_ast "tests/react_mini.chester" in
  let ts_code = string_of_char_list (stringify_ts_stmt (emit_ts_top ast)) in
  check_ts_typecheck ts_code;
  [%expect {| tsc ok |}]

let%expect_test "bindgen react mini d.ts" =
  let root = repo_root (Sys.getcwd ()) in
  let scripts_dir = Filename.concat root "scripts" in
  let fixture = Filename.concat root "test/bindgen/fixtures/react_mini.d.ts" in
  let expected_path =
    Filename.concat root "test/bindgen/expected/react_mini.chester"
  in
  let out = Filename.temp_file "chester_bg" ".chester" in
  let script = Filename.concat root "scripts/dts2chester.mjs" in
  let st =
    Sys.command
      (Printf.sprintf
         "cd %s && (test -d node_modules || npm install --silent) && node %s \
          --package react --input %s --output %s --filter \
          'createElement|cloneElement'"
         (Filename.quote scripts_dir)
         (Filename.quote script) (Filename.quote fixture) (Filename.quote out))
  in
  if st <> 0 then failwith "bindgen failed";
  let got = read_file out in
  let expected = read_file expected_path in
  Sys.remove out;
  if got <> expected then
    failwith ("bindgen mismatch:\n" ^ got ^ "\nexpected:\n" ^ expected);
  print_endline "bindgen ok";
  [%expect {| bindgen ok |}]

let%expect_test "counter example vite build" =
  let root = repo_root (Sys.getcwd ()) in
  let main_bin = Filename.concat root "_build/default/bin/main.exe" in
  let out = Filename.temp_file "chester_counter_build" ".txt" in
  let st =
    Sys.command
      (Printf.sprintf
         "cd %s && CHESTER_MAIN=%s bash examples/counter/build-chester.sh > %s \
          2>&1 && cd examples/counter && (test -d node_modules || npm install \
          --silent) && npm run build:app >> %s 2>&1"
         (Filename.quote root) (Filename.quote main_bin) (Filename.quote out)
         (Filename.quote out))
  in
  let msg = read_file out in
  Sys.remove out;
  if st <> 0 then failwith ("counter example build failed:\n" ^ msg);
  print_endline "counter build ok";
  [%expect {| counter build ok |}]

let%expect_test "rocq vs self-hosted go runtime parity" =
  check_rocq_selfhosted_parity ();
  [%expect
    {|
    tests/macro_hygiene.chester parity ok (42)
    tests/effects.chester parity ok (42)
    tests/effects_box.chester parity ok (5)
    tests/effects_state.chester parity ok (2)
    tests/go_typed_emit.chester parity ok (2)
    examples/go/simple.chester parity ok (42)
    tests/binders_shadow.chester parity ok (3)
    tests/binders_shadow_restore.chester parity ok (1)
    tests/binders_capture.chester parity ok (11)
    tests/termination.chester parity ok (0)
    tests/effects_evidence.chester parity ok (7)
    tests/effects_multishot.chester parity ok (11)
    tests/effects_rows.chester parity ok (15)
    tests/effects_nested.chester parity ok (10)
    tests/effects_return.chester parity ok (11)
    tests/effects_shallow.chester parity ok (2)
    tests/modules_pack_value.chester parity ok (42)
    tests/modules_nested.chester parity ok (42)
    tests/modules_nested_sig.chester parity ok (42)
    tests/binders_param_shadow.chester parity ok (7)
    tests/binders_pattern_shadow.chester parity ok (9)
    tests/binders_rec_def.chester parity ok (6)
    tests/option_result.chester parity ok (158)
    tests/higher_order.chester parity ok (42)
    tests/infix_ne.chester parity ok (7)
    tests/if_infix_cond.chester parity ok (6)
    tests/modules.chester self-hosted ok
    tests/modules_with_type.chester self-hosted ok
    tests/modules_effects.chester self-hosted ok
    tests/modules_ext.chester self-hosted ok
    tests/modules_opaque_bad.chester self-hosted rejected=true
    tests/modules_nested_opaque_bad.chester self-hosted rejected=true
    tests/if_cond_bad.chester self-hosted rejected=true
    tests/literal_mismatch_bad.chester self-hosted rejected=true
    tests/higher_order_bad.chester self-hosted rejected=true
    |}]

let%expect_test "fixture dependent types" =
  check_fixture "tests/dependent_types.chester";
  [%expect {| tests/dependent_types.chester ok |}]

let%expect_test "fixture math lib" =
  check_fixture "tests/math_lib.chester";
  [%expect {| tests/math_lib.chester ok |}]

let%expect_test "fixture unification" =
  check_fixture "tests/unification.chester";
  [%expect {| tests/unification.chester ok |}]

let%expect_test "fixture vector" =
  check_fixture "tests/vector.chester";
  [%expect {| tests/vector.chester ok |}]

let%expect_test "fixture infix eq ne" =
  check_fixture "tests/infix_eq_ne.chester";
  [%expect {| tests/infix_eq_ne.chester ok |}]

let%expect_test "fixture if infix cond" =
  check_fixture "tests/if_infix_cond.chester";
  [%expect {| tests/if_infix_cond.chester ok |}]

let%expect_test "if infix cond runs ts" =
  print_endline (run_stdlib_fixture_ts "tests/if_infix_cond.chester");
  [%expect {| 6 |}]
