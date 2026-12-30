import * as Basics from "./Basics.mjs";
import * as Maybe from "./Maybe.mjs";
import * as $$String from "./String.mjs";
const add = (a, b) => a + b;
const mul = (a$1, b$1) => a$1 * b$1;
const inc = $s1 => add(1, $s1);
const partial = inc(5) + inc(6);
const f = $s2 => add(1, $s2);
const concreteHigherOrder = f(f(5));
const sharesWorkThenReturns = (n, eta1) => {
  const doubled = n + n;
  return doubled + eta1;
};
const etaExpanded = -1 + sharesWorkThenReturns(3, 4);
const notAnIdentifier = (true ? 6 : 10) + ({ go: $s3 => add(7, $s3) }).go(5);
const overApplied = Basics.identity(add)(3, 4);
const $s4 = Maybe.Just(add);
let $s5;
if (typeof $s4 === "object") {
  const f$1 = $s4._0;
  $s5 = f$1(1, 2) + mul(1, 2);
} else {
  $s5 = 0;
}
const throughAGenericSlot = $s5;
const line = (name, value) => name + ("=" + $$String.fromInt(value));
const report = line("saturated", 3) + ("; " + (line("partial", partial) + ("; " + (line("concreteHigherOrder", concreteHigherOrder) + ("; " + (line("etaExpanded", etaExpanded) + ("; " + (line("notAnIdentifier", notAnIdentifier) + ("; " + (line("overApplied", overApplied) + ("; " + (line("nestedLambda", 7) + ("; " + (line("polymorphicParameter", 14) + ("; " + line("throughAGenericSlot", throughAGenericSlot))))))))))))))));
export { report };
