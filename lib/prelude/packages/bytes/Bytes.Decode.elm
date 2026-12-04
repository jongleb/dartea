{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/bytes -- https://github.com/elm/bytes
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Bytes.Decode exposing
  ( Decoder, decode
  , signedInt8, signedInt16, signedInt32
  , unsignedInt8, unsignedInt16, unsignedInt32
  , float32, float64
  , string
  , bytes
  , map, map2, map3, map4, map5
  , andThen, succeed, fail
  , Step(..), loop
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Bytes exposing (Bytes, Endianness(..))


-- PARSER


type Decoder a =
  Decoder (Bytes -> Int -> (Int, a))


decode : Decoder a -> Bytes -> Maybe a
decode (Decoder decoder) bs =
  Elm.Kernel.Bytes.decode decoder bs


-- SIGNED INTEGERS


signedInt8 : Decoder Int
signedInt8 =
  Decoder Elm.Kernel.Bytes.read_i8


signedInt16 : Endianness -> Decoder Int
signedInt16 endianness =
  Decoder (Elm.Kernel.Bytes.read_i16 (endianness == LE))


signedInt32 : Endianness -> Decoder Int
signedInt32 endianness =
  Decoder (Elm.Kernel.Bytes.read_i32 (endianness == LE))


-- UNSIGNED INTEGERS


unsignedInt8 : Decoder Int
unsignedInt8 =
  Decoder Elm.Kernel.Bytes.read_u8


unsignedInt16 : Endianness -> Decoder Int
unsignedInt16 endianness =
  Decoder (Elm.Kernel.Bytes.read_u16 (endianness == LE))


unsignedInt32 : Endianness -> Decoder Int
unsignedInt32 endianness =
  Decoder (Elm.Kernel.Bytes.read_u32 (endianness == LE))


-- FLOATS


float32 : Endianness -> Decoder Float
float32 endianness =
  Decoder (Elm.Kernel.Bytes.read_f32 (endianness == LE))


float64 : Endianness -> Decoder Float
float64 endianness =
  Decoder (Elm.Kernel.Bytes.read_f64 (endianness == LE))


-- BYTES


bytes : Int -> Decoder Bytes
bytes n =
  Decoder (Elm.Kernel.Bytes.read_bytes n)


-- STRINGS


string : Int -> Decoder String
string n =
  Decoder (Elm.Kernel.Bytes.read_string n)


-- MAP


map : (a -> b) -> Decoder a -> Decoder b
map func (Decoder decodeA) =
  Decoder <|
    \bites offset ->
      let
        (aOffset, a) = decodeA bites offset
      in
      (aOffset, func a)


map2 : (a -> b -> result) -> Decoder a -> Decoder b -> Decoder result
map2 func (Decoder decodeA) (Decoder decodeB) =
  Decoder <|
    \bites offset ->
      let
        (aOffset, a) = decodeA bites offset
        (bOffset, b) = decodeB bites aOffset
      in
      (bOffset, func a b)


map3 : (a -> b -> c -> result) -> Decoder a -> Decoder b -> Decoder c -> Decoder result
map3 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) =
  Decoder <|
    \bites offset ->
      let
        (aOffset, a) = decodeA bites offset
        (bOffset, b) = decodeB bites aOffset
        (cOffset, c) = decodeC bites bOffset
      in
      (cOffset, func a b c)


map4 : (a -> b -> c -> d -> result) -> Decoder a -> Decoder b -> Decoder c -> Decoder d -> Decoder result
map4 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) (Decoder decodeD) =
  Decoder <|
    \bites offset ->
      let
        (aOffset, a) = decodeA bites offset
        (bOffset, b) = decodeB bites aOffset
        (cOffset, c) = decodeC bites bOffset
        (dOffset, d) = decodeD bites cOffset
      in
      (dOffset, func a b c d)


map5 : (a -> b -> c -> d -> e -> result) -> Decoder a -> Decoder b -> Decoder c -> Decoder d -> Decoder e -> Decoder result
map5 func (Decoder decodeA) (Decoder decodeB) (Decoder decodeC) (Decoder decodeD) (Decoder decodeE) =
  Decoder <|
    \bites offset ->
      let
        (aOffset, a) = decodeA bites offset
        (bOffset, b) = decodeB bites aOffset
        (cOffset, c) = decodeC bites bOffset
        (dOffset, d) = decodeD bites cOffset
        (eOffset, e) = decodeE bites dOffset
      in
      (eOffset, func a b c d e)


-- AND THEN


andThen : (a -> Decoder b) -> Decoder a -> Decoder b
andThen callback (Decoder decodeA) =
  Decoder <|
    \bites offset ->
      let
        (newOffset, a) = decodeA bites offset
        (Decoder decodeB) = callback a
      in
      decodeB bites newOffset


succeed : a -> Decoder a
succeed a =
  Decoder (\_ offset -> (offset,a))


fail : Decoder a
fail =
  Decoder Elm.Kernel.Bytes.decodeFailure


-- LOOP


type Step state a
  = Loop state
  | Done a


loop : state -> (state -> Decoder (Step state a)) -> Decoder a
loop state callback =
  Decoder (loopHelp state callback)


loopHelp : state -> (state -> Decoder (Step state a)) -> Bytes -> Int -> (Int, a)
loopHelp state callback bites offset =
  let
    (Decoder decoder) = callback state
    (newOffset, step) = decoder bites offset
  in
  case step of
    Loop newState ->
      loopHelp newState callback bites newOffset

    Done result ->
      ( newOffset, result )
