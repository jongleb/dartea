{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/time -- https://github.com/elm/time
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Time exposing
  ( Posix, now, every, posixToMillis, millisToPosix
  , Zone, utc, here
  , toYear, toMonth, toDay, toWeekday, toHour, toMinute, toSecond, toMillis
  , Month(..), Weekday(..)
  , customZone, getZoneName, ZoneName(..)
  )


import Basics exposing (..)
import List exposing ((::))
import Maybe exposing (Maybe(..))
import Platform.Sub exposing (Sub)
import String exposing (String)
import Task exposing (Task)


type Posix = Posix Int


now : Task x Posix
now =
  Task.map millisToPosix Elm.Kernel.Time.now


posixToMillis : Posix -> Int
posixToMillis (Posix millis) =
  millis


millisToPosix : Int -> Posix
millisToPosix =
  Posix


type Zone =
  Zone Int (List Era)


type alias Era =
  { start : Int
  , offset : Int
  }


utc : Zone
utc =
  Zone 0 []


here : Task x Zone
here =
  Task.map (\offset -> customZone offset []) Elm.Kernel.Time.offset


toYear : Zone -> Posix -> Int
toYear zone time =
  (toCivil (toAdjustedMinutes zone time)).year


toMonth : Zone -> Posix -> Month
toMonth zone time =
  case (toCivil (toAdjustedMinutes zone time)).month of
    1  -> Jan
    2  -> Feb
    3  -> Mar
    4  -> Apr
    5  -> May
    6  -> Jun
    7  -> Jul
    8  -> Aug
    9  -> Sep
    10 -> Oct
    11 -> Nov
    _  -> Dec


toDay : Zone -> Posix -> Int
toDay zone time =
  (toCivil (toAdjustedMinutes zone time)).day


toWeekday : Zone -> Posix -> Weekday
toWeekday zone time =
  case modBy 7 (flooredDiv (toAdjustedMinutes zone time) (60 * 24)) of
    0 -> Thu
    1 -> Fri
    2 -> Sat
    3 -> Sun
    4 -> Mon
    5 -> Tue
    _ -> Wed


toHour : Zone -> Posix -> Int
toHour zone time =
  modBy 24 (flooredDiv (toAdjustedMinutes zone time) 60)


toMinute : Zone -> Posix -> Int
toMinute zone time =
  modBy 60 (toAdjustedMinutes zone time)


toSecond : Zone -> Posix -> Int
toSecond _ time =
  modBy 60 (flooredDiv (posixToMillis time) 1000)


toMillis : Zone -> Posix -> Int
toMillis _ time =
  modBy 1000 (posixToMillis time)


toAdjustedMinutes : Zone -> Posix -> Int
toAdjustedMinutes (Zone defaultOffset eras) time =
  toAdjustedMinutesHelp defaultOffset (flooredDiv (posixToMillis time) 60000) eras


toAdjustedMinutesHelp : Int -> Int -> List Era -> Int
toAdjustedMinutesHelp defaultOffset posixMinutes eras =
  case eras of
    [] ->
      posixMinutes + defaultOffset

    era :: olderEras ->
      if era.start < posixMinutes then
        posixMinutes + era.offset
      else
        toAdjustedMinutesHelp defaultOffset posixMinutes olderEras


toCivil : Int -> { year : Int, month : Int, day : Int }
toCivil minutes =
  let
    rawDay    = flooredDiv minutes (60 * 24) + 719468
    era       = (if rawDay >= 0 then rawDay else rawDay - 146096) // 146097
    dayOfEra  = rawDay - era * 146097 -- [0, 146096]
    yearOfEra = (dayOfEra - dayOfEra // 1460 + dayOfEra // 36524 - dayOfEra // 146096) // 365 -- [0, 399]
    year      = yearOfEra + era * 400
    dayOfYear = dayOfEra - (365 * yearOfEra + yearOfEra // 4 - yearOfEra // 100) -- [0, 365]
    mp        = (5 * dayOfYear + 2) // 153 -- [0, 11]
    month     = mp + (if mp < 10 then 3 else -9) -- [1, 12]
  in
  { year = year + (if month <= 2 then 1 else 0)
  , month = month
  , day = dayOfYear - (153 * mp + 2) // 5 + 1 -- [1, 31]
  }


flooredDiv : Int -> Float -> Int
flooredDiv numerator denominator =
  floor (toFloat numerator / denominator)


type Weekday = Mon | Tue | Wed | Thu | Fri | Sat | Sun


type Month = Jan | Feb | Mar | Apr | May | Jun | Jul | Aug | Sep | Oct | Nov | Dec


every : Float -> (Posix -> msg) -> Sub msg
every interval tagger =
  Elm.Kernel.Time.every interval (\millis -> tagger (millisToPosix millis))


customZone : Int -> List { start : Int, offset : Int } -> Zone
customZone =
  Zone


getZoneName : Task x ZoneName
getZoneName =
  Elm.Kernel.Time.getZoneName Name Offset


type ZoneName
  = Name String
  | Offset Int
