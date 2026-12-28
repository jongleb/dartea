type thing = A_type | A_variant [@@deriving show]

type port_fault = Neither_effect | Several_values | Silent_message | Crooked_subscription
[@@deriving show]

type t =
  | Bad_expression of {
      category : Category.t;
      found : Typed.Type.t;
      expected : Expectation.t;
    }
  | Bad_pattern of {
      category : Category.pattern;
      found : Typed.Type.t;
      expected : Expectation.pattern;
    }
  | Infinite_type of { category : Category.t; found : Typed.Type.t }
  | Bad_arity of {
      thing : thing;
      name : Data.Name.t;
      expects : int;
      given : int;
    }
  | Bad_port of { name : string; fault : port_fault }
  | Uncarried of { name : string; part : Primitives.Carried.refusal }
  | Bad_main of { found : Typed.Type.t }
  | Bad_flags of { part : Primitives.Carried.refusal }
  | Case_without_branches
[@@deriving show]
