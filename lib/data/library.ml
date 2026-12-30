(** The names that the compiler knows, each written once, at its constructor. *)
module Catalogue (Written : Spelling.WRITTEN) = struct
  let name known = Name.of_lexeme (Written.to_string known)
  let by_name = Name.Map.of_list (List.map (fun known -> (name known, known)) Written.all)
  let of_name name = Name.Map.find_opt name by_name
end

module Type = struct
  module Written = struct
    type t =
      | Int [@rename "Basics.Int"]
      | Float [@rename "Basics.Float"]
      | Bool [@rename "Basics.Bool"]
      | Char [@rename "Char.Char"]
      | String [@rename "String.String"]
      | Unit [@rename "()"]
      | List [@rename "List.List"]
      | Maybe [@rename "Maybe.Maybe"]
      | Array [@rename "Array.Array"]
      | Dict [@rename "Dict.Dict"]
      | Set [@rename "Set.Set"]
      | Value [@rename "Json.Encode.Value"]
      | Decoder [@rename "Json.Decode.Decoder"]
      | Program [@rename "Platform.Program"]
      | Task [@rename "Platform.Task"]
      | Cmd [@rename "Platform.Cmd.Cmd"]
      | Sub [@rename "Platform.Sub.Sub"]
      | Node [@rename "VirtualDom.Node"]
      | Attribute [@rename "VirtualDom.Attribute"]
      | Shader [@rename "WebGL.Shader"]
      | Texture [@rename "WebGL.Texture.Texture"]
      | Vec2 [@rename "Math.Vector2.Vec2"]
      | Vec3 [@rename "Math.Vector3.Vec3"]
      | Vec4 [@rename "Math.Vector4.Vec4"]
      | Mat4 [@rename "Math.Matrix4.Mat4"]
    [@@deriving enumerate, equal, to_string]
  end

  include Written
  include Catalogue (Written)
end

module Constructor = struct
  module Written = struct
    type t =
      | True [@rename "Basics.True"]
      | False [@rename "Basics.False"]
      | Less [@rename "Basics.LT"]
      | Equal [@rename "Basics.EQ"]
      | Greater [@rename "Basics.GT"]
      | Just [@rename "Maybe.Just"]
    [@@deriving enumerate, equal, to_string]
  end

  include Written
  include Catalogue (Written)
end

module Function = struct
  module Written = struct
    type t =
      | Apply_right [@rename "Basics.apR"]
      | Apply_left [@rename "Basics.apL"]
      | Compose_right [@rename "Basics.composeR"]
      | Compose_left [@rename "Basics.composeL"]
      | Cons [@rename "List.cons"]
      | Negate [@rename "negate"]
      | Identity [@rename "Basics.identity"]
      | Compare [@rename "Basics.compare"]
      | Minimum [@rename "Basics.min"]
      | Maximum [@rename "Basics.max"]
      | To_string [@rename "Debug.toString"]
      | Log [@rename "Debug.log"]
      | Split [@rename "VirtualDom.split"]
      | View [@rename "Html.Split.view"]
    [@@deriving enumerate, equal, to_string]
  end

  include Written
  include Catalogue (Written)
end
