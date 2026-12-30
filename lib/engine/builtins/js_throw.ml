(** JS throw exception — shared between builtins and VM. This is declared here
    so builtins can throw without depending on engine_vm. *)

open Engine_value

exception Js_throw of Value.t

let js_throw v = Js_throw v
