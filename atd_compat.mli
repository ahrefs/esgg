(** The parts of the atd AST that changed in atd 4, same functions for every version *)

open Atd

type module_
type type_def

val make_module : type_def list -> module_
val get_module_annot : module_ -> Ast.annot
val get_module_types : module_ -> type_def list

val make_type_def : name:string -> param:string list -> annot:Ast.annot -> Ast.type_expr -> type_def
val get_type_name : type_def -> string
val get_type_param : type_def -> string list
val get_type_value : type_def -> Ast.type_expr
val set_type_value : Ast.type_expr -> type_def -> type_def

val make_type_inst : string -> Ast.type_expr list -> Ast.type_inst
val get_type_inst_name : Ast.type_inst -> string

type field_view =
  [ `Field of Ast.loc * (string * Ast.field_kind * Ast.annot) * Ast.type_expr
  | `Inherit of Ast.loc * Ast.type_expr ]

val make_field : field_view -> Ast.field
val view_field : Ast.field -> field_view

val show_module : module_ -> string
val parse_module : Lexing.lexbuf -> module_
