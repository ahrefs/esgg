(** Generating atd *)

open Common

val of_vars : init:Atd_compat.module_ -> input_vars -> Atd_compat.module_

val of_shape : init:Atd_compat.module_ -> string -> result_type -> Atd_compat.module_

val make : init:Atd_compat.module_ -> input_vars -> string -> result_type -> Atd_compat.module_

val parse_file : string -> Atd_compat.module_
