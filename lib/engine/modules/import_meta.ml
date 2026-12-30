(** import.meta object — provides module-specific metadata.

    Creates an object with:
    - url: file:// URL of the module
    - dirname: directory name of the module
    - filename: full file path of the module *)

open Engine_value

let create module_path =
  let obj = Js_object.create () in
  Js_object.set_property obj "url"
    (Value.String (Js_string.of_string ("file://" ^ module_path)));
  Js_object.set_property obj "dirname"
    (Value.String (Js_string.of_string (Stdlib.Filename.dirname module_path)));
  Js_object.set_property obj "filename"
    (Value.String (Js_string.of_string module_path));
  obj
