(** test262 configuration: feature flags and skip lists.

    Features that our engine implements are listed in [implemented_features].
    Tests requiring features NOT in this list are skipped. *)

(** Features that our engine currently supports. *)
let implemented_features =
  [
    (* Core language features — most of these work *)
    "Array";
    "ArrayBuffer";
    "arrow-function";
    "async-functions";
    "async-iteration";
    "Atomics.pause";
    "Boolean";
    "class";
    "class-fields-private";
    "class-fields-public";
    "class-methods-private";
    "class-static-fields-private";
    "class-static-fields-public";
    "class-static-methods-private";
    "computed-property-names";
    "const";
    "cross-realm";
    "DataView";
    "default-parameters";
    "destructuring-assignment";
    "destructuring-binding";
    "dynamic-import";
    "Error";
    "error-cause";
    "exponentiation";
    "export-star-as-namespace-from-module";
    "Float32Array";
    "Float64Array";
    "for-in-order";
    "for-of";
    "Function";
    "generators";
    "globalThis";
    "hashbang";
    "import-assertions";
    "import-attributes";
    "import.meta";
    "Int8Array";
    "Int16Array";
    "Int32Array";
    "json-modules";
    "JSON";
    "json-superset";
    "let";
    "logical-assignment-operators";
    "Map";
    "Math";
    "new.target";
    "Number";
    "numeric-separator-literal";
    "Object";
    "object-rest";
    "object-spread";
    "optional-catch-binding";
    "optional-chaining";
    "Promise";
    "promise-with-resolvers";
    "Proxy";
    "Reflect";
    "Reflect.construct";
    "Reflect.set";
    "Reflect.setPrototypeOf";
    "RegExp";
    "regexp-dotall";
    "regexp-lookbehind";
    "regexp-match-indices";
    "regexp-named-groups";
    "regexp-unicode-property-escapes";
    "regexp-v-flag";
    "rest-parameters";
    "Set";
    "SharedArrayBuffer";
    "spread";
    "String";
    "string-trimming";
    "super";
    "Symbol";
    "Symbol.asyncIterator";
    "Symbol.hasInstance";
    "Symbol.isConcatSpreadable";
    "Symbol.iterator";
    "Symbol.match";
    "Symbol.matchAll";
    "Symbol.replace";
    "Symbol.search";
    "Symbol.species";
    "Symbol.split";
    "Symbol.toPrimitive";
    "Symbol.toStringTag";
    "Symbol.unscopables";
    "tail-call-optimization";
    "template";
    "top-level-await";
    "TypedArray";
    "Uint8Array";
    "Uint16Array";
    "Uint32Array";
    "Uint8ClampedArray";
    "u180e";
    "WeakMap";
    "WeakRef";
    "WeakSet";
    "well-formed-json-stringify";
    "__getter__";
    "__setter__";
    "__proto__";
    "String.prototype.matchAll";
    "String.prototype.endsWith";
    "String.prototype.includes";
    "String.prototype.at";
    "String.prototype.isWellFormed";
    "String.prototype.toWellFormed";
    "String.prototype.trimEnd";
    "String.prototype.trimStart";
    "String.fromCodePoint";
    "Array.prototype.at";
    "Array.prototype.flat";
    "Array.prototype.flatMap";
    "Array.prototype.includes";
    "Array.prototype.keys";
    "Array.prototype.values";
    "Array.from";
    "Array.of";
    "ArrayBuffer.prototype.transfer";
    "Object.entries";
    "Object.fromEntries";
    "Object.hasOwn";
    "Object.is";
    "Object.keys";
    "Object.values";
    "Object.assign";
    "Object.getOwnPropertyDescriptors";
    "Promise.allSettled";
    "Promise.any";
    "Promise.prototype.finally";
    "AggregateError";
    "coalesce-expression";
    "align-detached-buffer-semantics-with-web-reality";
    "Intl-enumeration";
  ]

(** Features that we know we do NOT support yet — tests requiring these are
    skipped silently. *)
let skip_features =
  [
    (* Not implemented at all *)
    "FinalizationRegistry";
    "FinalizationRegistry.prototype.cleanupSome";
    "Atomics";
    "Atomics.waitAsync";
    "decorators";
    "explicit-resource-management";
    "iterator-helpers";
    "set-methods";
    "ShadowRealm";
    "Temporal";
    "Array.fromAsync";
    "arraybuffer-transfer";
    "resizable-arraybuffer";
    "Float16Array";
    "Math.sumPrecise";
    "uint8array-base64";
    "RegExp.escape";
    "duplicate-named-capturing-groups";
    "Intl.DateTimeFormat-datetimestyle";
    "Intl.DateTimeFormat-dayPeriod";
    "Intl.DateTimeFormat-extend-timezonename";
    "Intl.DateTimeFormat-formatRange";
    "Intl.DisplayNames";
    "Intl.DisplayNames-v2";
    "Intl.DurationFormat";
    "Intl.ListFormat";
    "Intl.Locale";
    "Intl.Locale-info";
    "Intl.NumberFormat-unified";
    "Intl.NumberFormat-v3";
    "Intl.RelativeTimeFormat";
    "Intl.Segmenter";
    "source-phase-imports";
    "source-phase-imports-module-source";
    "IsHTMLDDA";
    "change-array-by-copy";
    "symbols-as-weakmap-keys";
  ]

(** Set of implemented features for fast lookup. *)
let implemented_set =
  let tbl = Hashtbl.create 256 in
  List.iter (fun f -> Hashtbl.replace tbl f true) implemented_features;
  tbl

(** Set of features to skip. *)
let skip_set =
  let tbl = Hashtbl.create 64 in
  List.iter (fun f -> Hashtbl.replace tbl f true) skip_features;
  tbl

(** Check if a test should be skipped based on its required features. Returns
    [Some reason] if it should be skipped, [None] if it can run. *)
let should_skip_features features =
  let rec check = function
    | [] -> None
    | f :: rest ->
        if Hashtbl.mem skip_set f then
          Some (Printf.sprintf "unimplemented feature: %s" f)
        else if not (Hashtbl.mem implemented_set f) then
          Some (Printf.sprintf "unknown feature: %s" f)
        else check rest
  in
  check features

(** Path patterns to always skip (broken tests, annex B, intl402, etc.). *)
let skip_path_prefixes =
  [
    "intl402/";
    (* Full Intl tests — we only have stubs *)
    "staging/";
    (* Staging proposals — not stable *)
  ]

(** Check if a test path should be skipped based on path patterns. *)
let should_skip_path path =
  List.exists
    (fun prefix ->
      let len = String.length prefix in
      String.length path >= len && String.sub path 0 len = prefix)
    skip_path_prefixes
