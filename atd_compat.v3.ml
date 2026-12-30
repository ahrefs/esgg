open Atd

type module_ = Ast.full_module
type type_def = Ast.module_item
type field_view =
  [ `Field of Ast.loc * (string * Ast.field_kind * Ast.annot) * Ast.type_expr
  | `Inherit of Ast.loc * Ast.type_expr ]

let make_module types : module_ = (Ast.dummy_loc, []), types
let get_module_annot (((_, annot), _) : module_) = annot
let get_module_types ((_, types) : module_) = types
let make_type_def ~name ~param ~annot value : type_def = Type (Ast.dummy_loc, (name, param, annot), value)
let get_type_name (Type (_, (name, _, _), _) : type_def) = name
let get_type_param (Type (_, (_, param, _), _) : type_def) = param
let get_type_value (Type (_, _, value) : type_def) = value
let set_type_value value (Type (loc, head, _) : type_def) : type_def = Type (loc, head, value)
let make_type_inst name args : Ast.type_inst = Ast.dummy_loc, name, args
let get_type_inst_name ((_, name, _) : Ast.type_inst) = name
let make_field field : Ast.field = field
let view_field (field : Ast.field) = field
let show_module (m : module_) = Easy_format.Pretty.to_string (Print.format m)
let parse_module lexbuf : module_ = Parser.full_module Lexer.token lexbuf
