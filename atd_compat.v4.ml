open Atd

type module_ = Ast.module_
type type_def = Ast.type_def
type field_view =
  [ `Field of Ast.loc * (string * Ast.field_kind * Ast.annot) * Ast.type_expr
  | `Inherit of Ast.loc * Ast.type_expr ]

let make_module type_defs : module_ = { module_head = Ast.dummy_loc, []; imports = []; type_defs }
let get_module_annot (m : module_) = snd m.module_head
let get_module_types (m : module_) = m.type_defs
let make_type_def ~name ~param ~annot value : type_def =
  { loc = Ast.dummy_loc; name = TN [name]; param; annot; value; orig = None }
let get_type_name (td : type_def) = Print.tn td.name
let get_type_param (td : type_def) = td.param
let get_type_value (td : type_def) = td.value
let set_type_value value (td : type_def) : type_def = { td with value }
let make_type_inst name args : Ast.type_inst = Ast.dummy_loc, TN [name], args
let get_type_inst_name ((_, name, _) : Ast.type_inst) = Print.tn name
let make_field field : Ast.field = match field with `Field x -> Field x | `Inherit x -> Inherit x
let view_field (field : Ast.field) = match field with Field x -> `Field x | Inherit x -> `Inherit x
let show_module (m : module_) = Print.to_string (Module m)
let parse_module lexbuf : module_ =
  match Parser.module_ Lexer.token lexbuf with
  | exception Parser.Error -> Ast.error_at (lexbuf.lex_start_p, lexbuf.lex_curr_p) "Syntax error"
  | { imports = []; _ } as m -> m
  | { imports = import :: _; _ } ->
    Prelude.fail "\"from %s import\" is not supported in a shared atd file" (String.concat "." import.path)
