import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_json from "./Dartea_json.mjs";
import * as $$Array from "./Array.mjs";
import * as Basics from "./Basics.mjs";
import * as Char from "./Char.mjs";
import * as Dict from "./Dict.mjs";
import * as Json$Encode from "./Json.Encode.mjs";
import * as List from "./List.mjs";
import * as Maybe from "./Maybe.mjs";
import * as Result from "./Result.mjs";
import * as $$String from "./String.mjs";
const Field = (_0, _1) => ({ TAG: "Field", _0: _0, _1: _1 });
const Index = (_0, _1) => ({ TAG: "Index", _0: _0, _1: _1 });
const OneOf = _0 => ({ TAG: "OneOf", _0: _0 });
const Failure = (_0, _1) => ({ TAG: "Failure", _0: _0, _1: _1 });
const decodeValue = (eta1, eta2) => eta1(eta2);
const decodeString = (decoder, text) => {
  if (Dartea_json.$$Json$isValid(text)) {
    return decoder(Dartea_json.$$Json$unsafeParse(text));
  } else {
    return Result.Err(Failure("This is not valid JSON! " + Dartea_json.$$Json$problem(text), Json$Encode.string(text)));
  }
};
const succeed = given => $p0 => Result.Ok(given);
const fail = message => input => Result.Err(Failure(message, input));
const value = input$1 => Result.Ok(input$1);
const primitive = (fits, take, expected) => input$2 => {
  if (fits(input$2)) {
    return Result.Ok(Dartea_runtime.$$apply1(take, input$2));
  } else {
    return Result.Err(Failure("Expecting " + expected, input$2));
  }
};
const string = primitive(Dartea_json.$$Json$isString, Dartea_json.$$Json$identity, "a STRING");
const bool = primitive(Dartea_json.$$Json$isBool, Dartea_json.$$Json$identity, "a BOOL");
const $$int = primitive(Dartea_json.$$Json$isInt, Dartea_json.$$Json$identity, "an INT");
const $$float = primitive(Dartea_json.$$Json$isNumber, Dartea_json.$$Json$identity, "a FLOAT");
const $$null = given$1 => input$3 => {
  if (Dartea_json.$$Json$isNull(input$3)) {
    return Result.Ok(given$1);
  } else {
    return Result.Err(Failure("Expecting null", input$3));
  }
};
const map = (change, decoder$1) => input$4 => Result.map(change, decoder$1(input$4));
const map2 = (combine, first, second) => input$5 => {
  const $s1 = first(input$5);
  switch ($s1.TAG) {
    case "Ok":
      const one = $s1._0;
      return Result.map(Dartea_runtime.$$apply1(combine, one), second(input$5));
    case "Err":
      const error = $s1._0;
      return Result.Err(error);
  }
};
const map3 = (combine$1, first$1, second$1, third) => map2((apply, given$2) => Dartea_runtime.$$apply1(apply, given$2), map2(combine$1, first$1, second$1), third);
const andThen = (next, decoder$2) => input$6 => {
  const $s2 = decoder$2(input$6);
  switch ($s2.TAG) {
    case "Ok":
      const given$3 = $s2._0;
      const $s3 = next(given$3);
      const decode = $s3;
      return decode(input$6);
    case "Err":
      const error$1 = $s2._0;
      return Result.Err(error$1);
  }
};
const field = (name, decoder$3) => input$7 => {
  if (Dartea_json.$$Json$isObject(input$7) && Dartea_json.$$Json$hasField(name, input$7)) {
    const $s4 = decoder$3(Dartea_json.$$Json$unsafeField(name, input$7));
    switch ($s4.TAG) {
      case "Ok":
        const given$4 = $s4._0;
        return Result.Ok(given$4);
      case "Err":
        const error$2 = $s4._0;
        return Result.Err(Field(name, error$2));
    }
  } else {
    return Result.Err(Failure("Expecting an OBJECT with a field named `" + (name + "`"), input$7));
  }
};
const at = (names, decoder$4) => List.foldr(field, decoder$4, names);
const index = (wanted, decoder$5) => input$8 => {
  if (Basics.not(Dartea_json.$$Json$isArray(input$8))) {
    return Result.Err(Failure("Expecting an ARRAY", input$8));
  } else {
    if (wanted >= Dartea_json.$$Json$length(input$8)) {
      return Result.Err(Failure("Expecting a LONGER array. Need index " + ($$String.fromInt(wanted) + (" but only see " + ($$String.fromInt(Dartea_json.$$Json$length(input$8)) + " entries"))), input$8));
    } else {
      const $s5 = decoder$5(Dartea_json.$$Json$unsafeIndex(wanted, input$8));
      switch ($s5.TAG) {
        case "Ok":
          const given$5 = $s5._0;
          return Result.Ok(given$5);
        case "Err":
          const error$3 = $s5._0;
          return Result.Err(Index(wanted, error$3));
      }
    }
  }
};
const firstFailure = (decoder$6, input$9, at_, last, lastError) => {
  while (true) {
    if (at_ >= last) {
      return Result.Err(Index(last, lastError));
    } else {
      const $s6 = decoder$6(Dartea_json.$$Json$unsafeIndex(at_, input$9));
      switch ($s6.TAG) {
        case "Ok":
          const $s7 = decoder$6;
          const $s8 = input$9;
          const $s9 = at_ + 1;
          const $s10 = last;
          const $s11 = lastError;
          decoder$6 = $s7;
          input$9 = $s8;
          at_ = $s9;
          last = $s10;
          lastError = $s11;
          continue;
        case "Err":
          const error$4 = $s6._0;
          return Result.Err(Index(at_, error$4));
      }
    }
  }
};
const items = (decoder$7, input$10, at_$1, collected) => {
  while (true) {
    if (at_$1 < 0) {
      return Result.Ok(collected);
    } else {
      const $s12 = decoder$7(Dartea_json.$$Json$unsafeIndex(at_$1, input$10));
      switch ($s12.TAG) {
        case "Ok":
          const given$6 = $s12._0;
          const $s13 = decoder$7;
          const $s14 = input$10;
          const $s15 = at_$1 - 1;
          const $s16 = { hd: given$6, tl: collected };
          decoder$7 = $s13;
          input$10 = $s14;
          at_$1 = $s15;
          collected = $s16;
          continue;
        case "Err":
          const error$5 = $s12._0;
          return firstFailure(decoder$7, input$10, 0, at_$1, error$5);
      }
    }
  }
};
const array = decoder$8 => input$11 => {
  if (Dartea_json.$$Json$isArray(input$11)) {
    return Result.map($$Array.fromList, items(decoder$8, input$11, Dartea_json.$$Json$length(input$11) - 1, 0));
  } else {
    return Result.Err(Failure("Expecting an ARRAY", input$11));
  }
};
const pairs = (decoder$9, input$12, keys, collected$1) => {
  while (true) {
    if (keys === 0) {
      return Result.Ok(List.reverse(collected$1));
    } else {
      const key = keys.hd;
      const rest = keys.tl;
      const $s17 = decoder$9(Dartea_json.$$Json$unsafeField(key, input$12));
      switch ($s17.TAG) {
        case "Ok":
          const given$7 = $s17._0;
          const $s18 = decoder$9;
          const $s19 = input$12;
          const $s20 = rest;
          const $s21 = { hd: [key, given$7], tl: collected$1 };
          decoder$9 = $s18;
          input$12 = $s19;
          keys = $s20;
          collected$1 = $s21;
          continue;
        case "Err":
          const error$6 = $s17._0;
          return Result.Err(Field(key, error$6));
      }
    }
  }
};
const keyValuePairs = decoder$10 => input$13 => {
  if (Dartea_json.$$Json$isObject(input$13) && Basics.not(Dartea_json.$$Json$isArray(input$13))) {
    return pairs(decoder$10, input$13, Dartea_json.$$Json$keys(input$13), 0);
  } else {
    return Result.Err(Failure("Expecting an OBJECT", input$13));
  }
};
const dict = decoder$11 => {
  const eta2$1 = keyValuePairs(decoder$11);
  return input$14 => Result.map(Dict.fromList, eta2$1(input$14));
};
const list = decoder$12 => input$15 => {
  if (Dartea_json.$$Json$isArray(input$15)) {
    return items(decoder$12, input$15, Dartea_json.$$Json$length(input$15) - 1, 0);
  } else {
    return Result.Err(Failure("Expecting a LIST", input$15));
  }
};
const tried = (decoders, input$16, failures) => {
  while (true) {
    if (decoders === 0) {
      return Result.Err(OneOf(List.reverse(failures)));
    } else {
      const decoder$13 = decoders.hd;
      const rest$1 = decoders.tl;
      const $s22 = decoder$13(input$16);
      switch ($s22.TAG) {
        case "Ok":
          const given$8 = $s22._0;
          return Result.Ok(given$8);
        case "Err":
          const error$7 = $s22._0;
          const $s23 = rest$1;
          const $s24 = input$16;
          const $s25 = { hd: error$7, tl: failures };
          decoders = $s23;
          input$16 = $s24;
          failures = $s25;
          continue;
      }
    }
  }
};
const oneOf = decoders$1 => input$17 => tried(decoders$1, input$17, 0);
const maybe = decoder$14 => input$18 => {
  const $s26 = decoder$14(input$18);
  switch ($s26.TAG) {
    case "Ok":
      const given$9 = $s26._0;
      return Result.Ok(Maybe.Just(given$9));
    case "Err":
      return Result.Ok(Maybe.Nothing);
  }
};
const nullable = decoder$15 => {
  const decoders$2 = { hd: $$null(Maybe.Nothing), tl: { hd: input$19 => Result.map(Maybe.Just, decoder$15(input$19)), tl: 0 } };
  return input$20 => tried(decoders$2, input$20, 0);
};
const errorToStringHelp = (error$8, context) => {
  while (true) {
    switch (error$8.TAG) {
      case "Field":
        const f = error$8._0;
        const err = error$8._1;
        const $s27 = $$String.uncons(f);
        let $s28;
        if ($s27 === "Nothing") {
          $s28 = false;
        } else {
          const $$char = $s27._0[0];
          const rest$2 = $s27._0[1];
          $s28 = Char.isAlpha($$char) && $$String.all(Char.isAlphaNum, rest$2);
        }
        const isSimple = $s28;
        const fieldName = isSimple ? "." + f : "['" + (f + "']");
        const $s29 = err;
        const $s30 = { hd: fieldName, tl: context };
        error$8 = $s29;
        context = $s30;
        continue;
      case "Index":
        const i = error$8._0;
        const err$1 = error$8._1;
        const indexName = "[" + ($$String.fromInt(i) + "]");
        const $s31 = err$1;
        const $s32 = { hd: indexName, tl: context };
        error$8 = $s31;
        context = $s32;
        continue;
      case "OneOf":
        const errors = error$8._0;
        if (errors === 0) {
          let $s36;
          if (context === 0) {
            $s36 = "!";
          } else {
            $s36 = " at json" + $$String.join("", List.reverse(context));
          }
          return "Ran into a Json.Decode.oneOf with no possibilities" + $s36;
        } else {
          if (errors.tl === 0) {
            const err$2 = errors.hd;
            const $s34 = err$2;
            const $s35 = context;
            error$8 = $s34;
            context = $s35;
            continue;
          } else {
            let $s33;
            if (context === 0) {
              $s33 = "Json.Decode.oneOf";
            } else {
              $s33 = "The Json.Decode.oneOf at json" + $$String.join("", List.reverse(context));
            }
            const starter = $s33;
            const introduction = starter + (" failed in the following " + ($$String.fromInt(List.length(errors)) + " ways:"));
            return $$String.join("\n\n", { hd: introduction, tl: List.indexedMap(errorOneOf, errors) });
          }
        }
      case "Failure":
        const msg = error$8._0;
        const json = error$8._1;
        let $s37;
        if (context === 0) {
          $s37 = "Problem with the given value:\n\n";
        } else {
          $s37 = "Problem with the value at json" + ($$String.join("", List.reverse(context)) + ":\n\n    ");
        }
        const introduction$1 = $s37;
        return introduction$1 + ($$String.join("\n    ", $$String.split("\n", Json$Encode.encode(4, json))) + ("\n\n" + msg));
    }
  }
};
const errorOneOf = (i$1, error$9) => "\n\n(" + ($$String.fromInt(i$1 + 1) + (") " + $$String.join("\n    ", $$String.split("\n", errorToStringHelp(error$9, 0)))));
const errorToString = error$10 => errorToStringHelp(error$10, 0);
const map4 = (func, one$1, other, third$1, fourth) => andThen(a => map3(Dartea_runtime.$$apply1(func, a), other, third$1, fourth), one$1);
const map5 = (func$1, one$2, other$1, third$2, fourth$1, fifth) => andThen(a$1 => map4(Dartea_runtime.$$apply1(func$1, a$1), other$1, third$2, fourth$1, fifth), one$2);
const map6 = (func$2, one$3, other$2, third$3, fourth$2, fifth$1, sixth) => andThen(a$2 => map5(Dartea_runtime.$$apply1(func$2, a$2), other$2, third$3, fourth$2, fifth$1, sixth), one$3);
const map7 = (func$3, one$4, other$3, third$4, fourth$3, fifth$2, sixth$1, seventh) => andThen(a$3 => map6(Dartea_runtime.$$apply1(func$3, a$3), other$3, third$4, fourth$3, fifth$2, sixth$1, seventh), one$4);
const map8 = (func$4, one$5, other$4, third$5, fourth$4, fifth$3, sixth$2, seventh$1, eighth) => andThen(a$4 => map7(Dartea_runtime.$$apply1(func$4, a$4), other$4, third$5, fourth$4, fifth$3, sixth$2, seventh$1, eighth), one$5);
const lazy = thunk => {
  const given$10 = null;
  return andThen(thunk, $p0$1 => Result.Ok(given$10));
};
const oneOrMoreHelp = (func$5, values) => {
  if (values === 0) {
    return input$21 => Result.Err(Failure("a ARRAY with at least ONE element", input$21));
  } else {
    const first$2 = values.hd;
    const rest$3 = values.tl;
    const given$11 = Dartea_runtime.$$apply2(func$5, first$2, rest$3);
    return $p0$2 => Result.Ok(given$11);
  }
};
const oneOrMore = (func$6, decoder$16) => andThen($s38 => oneOrMoreHelp(func$6, $s38), list(decoder$16));
export { Failure, Field, Index, OneOf, andThen, array, at, bool, decodeString, decodeValue, dict, errorToString, fail, field, $$float, index, $$int, keyValuePairs, lazy, list, map, map2, map3, map4, map5, map6, map7, map8, maybe, $$null, nullable, oneOf, oneOrMore, string, succeed, value };
