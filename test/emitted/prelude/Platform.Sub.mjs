import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as List from "./List.mjs";
const None = "None";
const Batch = _0 => ({ TAG: "Batch", _0: _0 });
const Listen = (_0, _1, _2, _3) => ({ TAG: "Listen", _0: _0, _1: _1, _2: _2, _3: _3 });
const none = None;
const batch = eta1 => Batch(eta1);
const map = (tagger, subscription) => {
  if (subscription === "None") {
    return None;
  } else {
    if (subscription.TAG === "Batch") {
      const subscriptions = subscription._0;
      return Batch(List.map($s1 => map(tagger, $s1), subscriptions));
    } else {
      const key = subscription._0;
      const start = subscription._1;
      const deliver = subscription._2;
      const order = subscription._3;
      return Listen(key, start, (dispatch, raw) => deliver(value => dispatch(Dartea_runtime.$$apply1(tagger, value)), raw), order);
    }
  }
};
export { batch, map, none };
