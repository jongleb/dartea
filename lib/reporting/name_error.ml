type prefix = No_prefix | Unknown_prefix of string | Known_prefix of string
[@@deriving show]

type exported = Value [@rename "value"] | Type [@rename "type"]
[@@deriving show, to_string]

type opening = In_import | In_export [@@deriving show]

type t =
  | Unknown_module of { qualifier : string; near : string list }
  | Not_exposed of { module_name : string; name : string; near : string list }
  | Unknown_export of { kind : exported; name : string; near : string list }
  | Alias_opened of { place : opening; type_name : string }
  | Ambiguous of { name : string; modules : string list }
  | Unknown_kernel of { module_name : string; exported_name : string }
  | Kernel_needs_annotation of { name : string }
  | Kernel_arity_mismatch of { declared : int; kernel : int }
  | Duplicate_declaration of { name : string }
  | Duplicate_binder of { name : string }
  | Duplicate_export of { name : string }
  | Duplicate_field of { name : string }
  | Duplicate_type_parameter of { type_name : string; name : string }
  | Unbound_type_variable of { type_name : string; name : string }
  | Unused_type_variable of { type_name : string; name : string }
  | Annotation_mismatch of { annotated : string; defined : string }
  | Shadow of { name : string }
  | Recursive_alias of { names : string list }
  | Unexpected_port of { name : string }
  | Missing_ports
  | Unbound_value of {
      name : Data.Name.t;
      prefix : prefix;
      near : string list;
    }
  | Unknown_constructor of {
      name : Data.Name.t;
      prefix : prefix;
      near : string list;
    }
  | Unknown_type of { name : Data.Name.t; prefix : prefix; near : string list }
  | Import_cycle of { modules : string list }
  | Recursive_value of { names : string list }
[@@deriving show]
