{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/bytes -- https://github.com/elm/bytes
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Bytes.Encode exposing
  ( encode
  , Encoder
  , signedInt8, signedInt16, signedInt32
  , unsignedInt8, unsignedInt16, unsignedInt32
  , float32, float64
  , bytes
  , string, getStringWidth
  , sequence
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Bytes exposing (Bytes, Endianness(..))


-- ENCODER


type Encoder
  = I8 Int
  | I16 Endianness Int
  | I32 Endianness Int
  | U8 Int
  | U16 Endianness Int
  | U32 Endianness Int
  | F32 Endianness Float
  | F64 Endianness Float
  | Seq Int (List Encoder)
  | Utf8 Int String
  | Bytes Bytes


-- ENCODE


encode : Encoder -> Bytes
encode encoder =
  Elm.Kernel.Bytes.encode (getWidth encoder) (write encoder)


-- INTEGERS


signedInt8 : Int -> Encoder
signedInt8 =
  I8


signedInt16 : Endianness -> Int -> Encoder
signedInt16 =
  I16


signedInt32 : Endianness -> Int -> Encoder
signedInt32 =
  I32


unsignedInt8 : Int -> Encoder
unsignedInt8 =
  U8


unsignedInt16 : Endianness -> Int -> Encoder
unsignedInt16 =
  U16


unsignedInt32 : Endianness -> Int -> Encoder
unsignedInt32 =
  U32


-- FLOATS


float32 : Endianness -> Float -> Encoder
float32 =
  F32


float64 : Endianness -> Float -> Encoder
float64 =
  F64


-- BYTES


bytes : Bytes -> Encoder
bytes =
  Bytes


-- STRINGS


string : String -> Encoder
string str =
  Utf8 (Elm.Kernel.Bytes.getStringWidth str) str


getStringWidth : String -> Int
getStringWidth =
  Elm.Kernel.Bytes.getStringWidth


-- SEQUENCE


sequence : List Encoder -> Encoder
sequence builders =
  Seq (getWidths 0 builders) builders


-- WRITE


write : Encoder -> Bytes -> Int -> Int
write builder mb offset =
  case builder of
    I8    n -> Elm.Kernel.Bytes.write_i8  mb offset n
    I16 e n -> Elm.Kernel.Bytes.write_i16 mb offset n (e == LE)
    I32 e n -> Elm.Kernel.Bytes.write_i32 mb offset n (e == LE)
    U8    n -> Elm.Kernel.Bytes.write_u8  mb offset n
    U16 e n -> Elm.Kernel.Bytes.write_u16 mb offset n (e == LE)
    U32 e n -> Elm.Kernel.Bytes.write_u32 mb offset n (e == LE)
    F32 e n -> Elm.Kernel.Bytes.write_f32 mb offset n (e == LE)
    F64 e n -> Elm.Kernel.Bytes.write_f64 mb offset n (e == LE)
    Seq _ bs -> writeSequence bs mb offset
    Utf8 _ s -> Elm.Kernel.Bytes.write_string mb offset s
    Bytes bs -> Elm.Kernel.Bytes.write_bytes mb offset bs


writeSequence : List Encoder -> Bytes -> Int -> Int
writeSequence builders mb offset =
  case builders of
    [] ->
      offset

    b :: bs ->
      writeSequence bs mb (write b mb offset)


-- WIDTHS


getWidth : Encoder -> Int
getWidth builder =
  case builder of
    I8    _ -> 1
    I16 _ _ -> 2
    I32 _ _ -> 4
    U8    _ -> 1
    U16 _ _ -> 2
    U32 _ _ -> 4
    F32 _ _ -> 4
    F64 _ _ -> 8
    Seq w _ -> w
    Utf8 w _ -> w
    Bytes bs -> Elm.Kernel.Bytes.width bs


getWidths : Int -> List Encoder -> Int
getWidths width builders =
  case builders of
    [] ->
      width

    b :: bs ->
      getWidths (width + getWidth b) bs
