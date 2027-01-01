const $$flagBad = (wanted, path) => {
  throw new Error("Bad flags: I was expecting " + wanted + " at " + path + ".");
};

const $$portList = (inside, list) => {
  const out = [];
  for (let rest = list; rest !== 0; rest = rest.tl) out.push(inside(rest.hd));
  return out;
};

const $$portArray = (inside, array) => {
  const out = [];
  const take = (node) => {
    if (node.TAG === "SubTree") node._0.forEach(take);
    else for (const item of node._0) out.push(inside(item));
  };
  array._2.forEach(take);
  for (const item of array._3) out.push(inside(item));
  return out;
};

const $$flagPrim = (value, path, fits, wanted) =>
  fits(value) ? value : $$flagBad(wanted, path);

const $$flagMaybe = (value, path, inside) =>
  value === null || value === undefined
    ? "Nothing"
    : { _0: inside(value, path) };

const $$flagList = (value, path, inside) => {
  if (!Array.isArray(value)) return $$flagBad("a LIST", path);
  let made = 0;
  for (let at = value.length - 1; at >= 0; at -= 1) {
    made = { hd: inside(value[at], path + "[" + at + "]"), tl: made };
  }
  return made;
};

const $$flagArray = (value, path, inside) => {
  if (!Array.isArray(value)) return $$flagBad("an ARRAY", path);
  const items = value.map((item, at) => inside(item, path + "[" + at + "]"));
  const chunks = (held) =>
    Array.from({ length: Math.ceil(held.length / 32) }, (_, at) => held.slice(at * 32, at * 32 + 32));
  const inTree = items.length - (items.length % 32);
  let tree = chunks(items.slice(0, inTree)).map((leaf) => ({ TAG: "Leaf", _0: leaf }));
  let shift = 5;
  while (tree.length > 32) {
    tree = chunks(tree).map((branch) => ({ TAG: "SubTree", _0: branch }));
    shift += 5;
  }
  return { _0: items.length, _1: shift, _2: tree, _3: items.slice(inTree) };
};

const $$flagTuple = (value, path, parts) => {
  if (!Array.isArray(value) || value.length !== parts.length) {
    return $$flagBad("a TUPLE of " + parts.length, path);
  }
  return parts.map((part, at) => part(value[at], path + "[" + at + "]"));
};

const $$flagRecord = (value, path, fields) => {
  if (typeof value !== "object" || value === null || Array.isArray(value)) {
    return $$flagBad("an OBJECT", path);
  }
  const made = {};
  for (const name of Object.keys(fields)) {
    if (!Object.hasOwn(value, name)) {
      $$flagBad("an OBJECT with a field named `" + name + "`", path);
    }
    made[name] = fields[name](value[name], path + "." + name);
  }
  return made;
};

const $$decide = (handler, event) => {
  const decoded = handler._0(event);
  if (decoded.TAG !== "Ok") return undefined;
  const given = decoded._0;
  if (handler.TAG === "Normal") {
    return { message: given, stop: false, prevent: false };
  }
  if (handler.TAG === "MayStopPropagation") {
    return { message: given[0], stop: given[1], prevent: false };
  }
  if (handler.TAG === "MayPreventDefault") {
    return { message: given[0], stop: false, prevent: given[1] };
  }
  return {
    message: given.message,
    stop: given.stopPropagation,
    prevent: given.preventDefault,
  };
};

const $$wrap = (message, taggers) => {
  let carried = message;
  for (let chain = taggers; chain !== undefined; chain = chain.parent) {
    carried = chain.tagger(carried);
  }
  return carried;
};

const $$isPassive = (handler) => handler.TAG === "Normal" || handler.TAG === "MayStopPropagation";

const $$deliver = (app, node, held, happened) => {
  $$follow(app, happened, node);
  let value;
  let plain = false;
  let taggers;
  let tagger;
  if (held.b !== undefined) {
    value = held.b.state[held.index];
    plain = held.plain;
    taggers = held.b.taggers;
  } else {
    if (held.attribute === undefined) return true;
    value = held.attribute.handler;
    tagger = held.attribute.tagger;
    taggers = node.$$taggers;
  }
  if (value === undefined) return true;
  let message = value;
  let stop = false;
  if (!plain) {
    const decided = $$decide(value, happened);
    if (decided === undefined) return true;
    if (decided.stop) {
      happened.stopPropagation();
      stop = true;
    }
    if (decided.prevent) happened.preventDefault();
    message = decided.message;
  }
  if (tagger !== undefined) message = tagger(message);
  app.dispatch($$wrap(message, taggers), stop);
  return !stop;
};

const $$aims = (b, root, type, happened) => {
  const holes = b.form.holes;
  let found;
  for (let index = 0; index < holes.length; index += 1) {
    const hole = holes[index];
    if (hole.kind !== "event" || hole.event !== type) continue;
    const node = (b.state[b.width + index] ??= hole.find(root));
    const fits = happened.bubbles
      ? node === happened.target || node.contains(happened.target)
      : node === happened.target;
    if (fits) (found ??= []).push({ b, index, plain: hole.plain, node });
  }
  if (found !== undefined && found.length > 1) {
    found.sort((one, other) => holes[other.index].path.length - holes[one.index].path.length);
  }
  return found;
};

const $$follow = (app, happened, reached) => {
  while (app.links.length > 0 && reached.contains(app.links[0])) {
    const msg = app.program.follow(app.links.shift(), happened);
    if (msg !== undefined) app.dispatch(msg);
  }
};

const $$linked = (app, happened) => {
  const links = [];
  for (let node = happened.target; node !== null && node !== app.host; node = node.parentNode) {
    if (node.$$own) links.push(node);
  }
  return links;
};

const $$fire = (app, found, happened) => {
  for (const aim of found) {
    if (!$$deliver(app, aim.node, aim, happened)) return false;
  }
  return true;
};

const $$enclosing = (app, from) => {
  for (let node = from; node !== null && node !== app.host; node = node.parentNode) {
    if (node.$$block !== undefined) return node;
  }
  return undefined;
};

const $$climb = (app, happened, from, remember) => {
  const type = happened.type;
  let caching = remember;
  let passed;
  for (let node = from; node !== null && node !== app.host; node = node.parentNode) {
    const held = node.$$on?.[type];
    if (held !== undefined) {
      caching = false;
      const root = $$enclosing(app, node);
      const inner = root === undefined ? undefined : $$aims(root.$$block, root, type, happened);
      const due = inner?.filter((aim) => node.contains(aim.node) && !passed?.contains(aim.node)) ?? [];
      if (!$$fire(app, due, happened)) return;
      passed = node;
      if ((happened.bubbles || node === happened.target) && !$$deliver(app, node, held, happened)) {
        return;
      }
    }
    const b = node.$$block;
    if (b !== undefined) {
      const found = $$aims(b, node, type, happened);
      if (found !== undefined) {
        if (caching) {
          const target = happened.target;
          target.$$aim = target.$$aim ?? {};
          target.$$aim[type] = { b, root: node, found };
        }
        caching = false;
        const due = passed === undefined ? found : found.filter((aim) => !passed.contains(aim.node));
        if (!$$fire(app, due, happened)) return;
      }
      if (!happened.bubbles) return;
    }
  }
};

const $$clear = (target, root, type) => {
  for (let node = target; node !== root; node = node.parentNode) {
    if (node.$$on?.[type] !== undefined || node.$$block !== undefined) return false;
  }
  return true;
};

const $$sent = (app, happened) => {
  const target = happened.target;
  const cached = target.$$aim?.[happened.type];
  const fresh =
    cached !== undefined &&
    cached.root.isConnected &&
    cached.root.$$block === cached.b &&
    cached.root.contains(target) &&
    cached.root.$$on?.[happened.type] === undefined &&
    $$clear(target, cached.root, happened.type);
  if (!fresh) {
    $$climb(app, happened, target, true);
    return;
  }
  if (!$$fire(app, cached.found, happened) || !happened.bubbles) return;
  $$climb(app, happened, cached.root.parentNode, false);
};

const $$route = (app, happened) => {
  if (app.program.follow === undefined || happened.type !== "click") {
    $$sent(app, happened);
    return;
  }
  app.links = $$linked(app, happened);
  $$sent(app, happened);
  if (!happened.cancelBubble) $$follow(app, happened, app.host);
  app.links = [];
};

const $$delegate = (app, type, passive) => {
  const held = app.listened.get(type);
  if (held !== undefined && (passive || !held.passive)) return;
  const targeted =
    held?.targeted ??
    ((happened) => {
      if (!happened.bubbles) $$route(app, happened);
    });
  if (held === undefined) {
    app.host.addEventListener(
      type,
      (happened) => {
        if (!happened.bubbles && happened.target !== app.host) {
          happened.target.addEventListener(type, targeted, { once: true });
        }
      },
      { capture: true, passive: true },
    );
  } else {
    app.host.removeEventListener(type, held.bubbling);
  }
  const bubbling = (happened) => {
    if (happened.bubbles) $$route(app, happened);
  };
  app.host.addEventListener(type, bubbling, { passive });
  app.listened.set(type, { targeted, bubbling, passive });
};

const $$listens = (attributes, event) =>
  attributes.some(
    (attribute) => attribute.TAG === "on" && attribute.event === event,
  );

const $$alike = (one, other) =>
  one.TAG === other.TAG && one.key === other.key && one.namespace === other.namespace && one.event === other.event;

const $$match = (attributes, attribute) => attributes.find((kept) => $$alike(kept, attribute));

const $$assign = (element, key, value) => {
  element[key] = value;
  if (key === "value" || key === "checked") (element.$$held ??= new Map()).set(key, value);
};

const $$touch = (app, target) => {
  const touched = target.type === "radio" ? app.host.querySelectorAll("input[type=radio]") : (target.elements ?? [target]);
  for (const node of touched) if (node.$$held !== undefined) app.touched.add(node);
};

const $$restore = (app) => {
  for (const node of app.touched) {
    for (const [key, value] of node.$$held) if (node[key] !== value) node[key] = value;
  }
  app.touched.clear();
};

const $$wrote = (element, attribute) => {
  if (attribute.TAG === "attribute") {
    if (attribute.namespace === undefined) {
      element.setAttribute(attribute.key, attribute.value);
    } else {
      element.setAttributeNS(
        attribute.namespace,
        attribute.key,
        attribute.value,
      );
    }
  } else if (attribute.TAG === "property") {
    $$assign(element, attribute.key, attribute.value);
  } else {
    element.style.setProperty(attribute.key, attribute.value);
  }
};

const $$erase = (element, attribute) => {
  if (attribute.TAG === "attribute") {
    if (attribute.namespace === undefined) {
      element.removeAttribute(attribute.key);
    } else {
      element.removeAttributeNS(attribute.namespace, attribute.key);
    }
  } else if (attribute.TAG === "property") {
    element[attribute.key] = typeof attribute.value === "string" ? "" : null;
    element.$$held?.delete(attribute.key);
  } else {
    element.style.removeProperty(attribute.key);
  }
};

const $$classes = (attribute) =>
  attribute.TAG === "property"
    ? attribute.key === "className"
    : attribute.TAG === "attribute" && attribute.key === "class" && attribute.namespace === undefined;

const $$facts = (attributes) => {
  if (!attributes.some((attribute, at) => attributes.findIndex((held) => $$alike(held, attribute)) < at)) return attributes;
  const facts = [];
  for (const attribute of attributes) {
    const held = facts.findIndex((kept) => $$alike(kept, attribute));
    if (held < 0) {
      facts.push(attribute);
    } else {
      const classes = $$classes(attribute) ? facts[held].value : "";
      facts[held] = classes ? { ...attribute, value: classes + " " + attribute.value } : attribute;
    }
  }
  return facts;
};

const $$listed = (list) => {
  const items = [];
  for (let rest = list; rest !== 0; rest = rest.tl) items.push(rest.hd);
  return items;
};

const $$steady = (before, after) =>
  before.length === after.length &&
  before.every((held, at) => $$alike(held, after[at]) && (held.TAG === "on" || held.value === after[at].value));

const $$listen = (element, attribute, app) => {
  $$delegate(app, attribute.event, $$isPassive(attribute.handler));
  element.$$on[attribute.event] = { attribute };
};

const $$attributes = (element, given, wanted, app, taggers) => {
  element.$$on ??= {};
  element.$$taggers = taggers;
  if ($$steady(given, wanted)) {
    for (const attribute of wanted) if (attribute.TAG === "on") $$listen(element, attribute, app);
    return;
  }
  const before = $$facts(given);
  const after = $$facts(wanted);
  for (const attribute of before) {
    if (attribute.TAG === "on") {
      if (!$$listens(after, attribute.event)) element.$$on[attribute.event] = undefined;
    } else if ($$match(after, attribute) === undefined) {
      $$erase(element, attribute);
    }
  }
  for (const attribute of after) {
    if (attribute.TAG === "on") {
      $$listen(element, attribute, app);
    } else {
      const held = $$match(before, attribute);
      if (held === undefined || held.value !== attribute.value) {
        $$wrote(element, attribute);
      }
    }
  }
};

const $$flatten = (vnode) => {
  let tagger = vnode.tagger;
  let inside = vnode.node;
  while (inside.TAG === "map") {
    const outer = tagger;
    const inner = inside.tagger;
    tagger = (message) => outer(inner(message));
    inside = inside.node;
  }
  return { tagger, inside };
};

const $$force = (vnode) => {
  if (vnode.node === undefined) vnode.node = vnode.thunk();
  return vnode.node;
};

const $$stale = {};
let $$renew = false;
let $$epoch = 0;
const $$apps = new Set();
const $$chunks = new Map();

const $$chunk = (name) => {
  const held = $$chunks.get(name);
  if (held !== undefined) return held;
  const made = { ready: false };
  $$chunks.set(name, made);
  $$fetchChunk(name).then(
    () => {
      made.ready = true;
      $$epoch += 1;
      for (const app of $$apps) app.redraw();
    },
    (problem) => console.error(problem),
  );
  return made;
};

const $$realize = (vnode) => ($$chunk(vnode.chunk).ready ? vnode.thunk() : vnode.placeholder);

const $$shown = (vnode) => {
  if (vnode.node === undefined) vnode.node = $$realize(vnode);
  return vnode.node;
};

const $$same = (before, after) =>
  before.length === after.length &&
  before.every((ref, index) => ref === after[index]);

const $$kids = (vnode) =>
  vnode.TAG === "keyed" ? vnode.children.map((pair) => pair[1]) : vnode.children;

const $$blueprints = new WeakMap();

const $$fills = (hole) =>
  hole.kind === "text" || (hole.kind === "slot" && hole.way !== "property");

const $$create = (namespace, tag) =>
  namespace ? document.createElementNS(namespace, tag) : document.createElement(tag);

const $$built = (form) => {
  const element = $$create(form.namespace, form.tag);
  for (const { key, value, way } of form.attributes) {
    $$wrote(element, { TAG: way, key, value, namespace: undefined });
  }
  element.append(
    ...form.children.map((child) =>
      child.tag === undefined ? document.createTextNode(child.text ?? "") : $$built(child),
    ),
  );
  return element;
};

const $$anchors = (form, path) => [
  ...(form.tag === "a" ? [path] : []),
  ...(form.children ?? []).flatMap((child, at) => $$anchors(child, [...path, at])),
];

const $$holdsList = (hole) => hole.kind === "rows" || hole.kind === "children";

const $$blueprint = (form) => {
  const held = $$blueprints.get(form);
  if (held !== undefined) return held;
  const template = document.createElement("template");
  template.content.append($$built(form));
  const root = template.content.firstChild;
  const blank = (count, start) => {
    const slots = [];
    for (let index = 0; index < count; index += 1) slots.push(start);
    return slots;
  };
  const count = form.holes.length;
  const made = {
    root,
    factory: form.holes.map((hole) => ($$fills(hole) ? hole.find(root) : undefined)),
    written: blank(count, undefined),
    state: blank(count + count, undefined),
    deps: blank(form.guards, undefined),
    lists: form.holes.some($$holdsList) ? blank(count, null) : $$noEntries,
    anchors: $$anchors(form, []),
  };
  $$blueprints.set(form, made);
  return made;
};

const $$place = (node, fresh) => {
  node.replaceWith(fresh);
  return fresh;
};


const $$written = (b, node, before, after) => {
  if (after.TAG === "on" || before?.TAG === "on") {
    $$attributes(node, before === undefined ? [] : [before], [after], b.app, b.taggers);
  } else if (before !== undefined && $$alike(before, after)) {
    if (before.value !== after.value) $$wrote(node, after);
  } else {
    if (before !== undefined) $$erase(node, before);
    $$wrote(node, after);
  }
};

const $$row = (fn, args, item) =>
  args.length === 0
    ? fn(item)
    : args.length === 1
      ? fn(args[0], item)
      : args.length === 2
        ? fn(args[0], args[1], item)
        : fn(...args, item);

const $$rowAt = (fn, args, at, item) =>
  args.length === 0
    ? fn(at, item)
    : args.length === 1
      ? fn(args[0], at, item)
      : args.length === 2
        ? fn(args[0], args[1], at, item)
        : fn(...args, at, item);

const $$made = (hole, fn, args, at, item) =>
  hole.indexed ? $$rowAt(fn, args, at, item) : $$row(fn, args, item);

const $$noEntries = [];

const $$entry = (keyed, at, item, made) => ({
  key: keyed ? made[0] : at,
  item,
  vnode: keyed ? made[1] : made,
  node: undefined,
  from: -1,
});

const $$rerow = (b, hole, node, fn, args, entry) => {
  const made = $$made(hole, fn, args, entry.key, entry.item);
  const vnode = hole.keyed ? made[1] : made;
  entry.node = $$patch(node, entry.node, entry.vnode, vnode, b.app, b.taggers);
  entry.vnode = vnode;
};

const $$aimed = (aims, before, after) => {
  if (aims === undefined || before.length !== after.length) return false;
  for (let at = 0; at < after.length; at += 1) {
    if (after[at] === before[at]) continue;
    if (!aims.some((aim) => aim.at === at)) return false;
  }
  return true;
};

const $$noHeld = { fn: undefined, args: $$noEntries, list: undefined, entries: $$noEntries, found: undefined };

const $$picked = (aim, arg) => (aim.pick === undefined ? arg : aim.pick(arg));

const $$sparing = (aims, before, after) => {
  if (!$$aimed(aims, before, after)) return undefined;
  const moved = [];
  for (const aim of aims) {
    const was = $$picked(aim, before[aim.at]);
    const now = $$picked(aim, after[aim.at]);
    if (was !== now) moved.push(aim, was, now);
  }
  return (entry) => {
    for (let at = 0; at < moved.length; at += 3) {
      const key = moved[at].get(entry.item, entry.key);
      if (key === moved[at + 1] || key === moved[at + 2]) return false;
    }
    return true;
  };
};

const $$indexed = (aim, entries) => {
  const index = new Map();
  for (const entry of entries) {
    const key = aim.get(entry.item, entry.key);
    const held = index.get(key);
    if (held === undefined) index.set(key, [entry]);
    else held.push(entry);
  }
  return index;
};

const $$rerowAll = (b, hole, node, fn, args, entries) => {
  if (entries === undefined) return;
  for (const entry of entries) $$rerow(b, hole, node, fn, args, entry);
};

const $$kept = (b, hole, node, fn, args, aims, held) => {
  if (!$$aimed(aims, held.args, args)) {
    for (const entry of held.entries) $$rerow(b, hole, node, fn, args, entry);
    return;
  }
  const found = (held.found ??= []);
  for (let at = 0; at < aims.length; at += 1) {
    const aim = aims[at];
    const before = $$picked(aim, held.args[aim.at]);
    const after = $$picked(aim, args[aim.at]);
    if (before === after) continue;
    const index = (found[at] ??= $$indexed(aim, held.entries));
    $$rerowAll(b, hole, node, fn, args, index.get(before));
    $$rerowAll(b, hole, node, fn, args, index.get(after));
  }
};

const $$childEntries = (hole, held, value) => {
  const after = [];
  let at = 0;
  for (let rest = value; rest !== 0; rest = rest.tl) {
    const child = rest.hd;
    const positional = held.entries[at];
    after.push(
      positional !== undefined && positional.item === child
        ? positional
        : $$entry(hole.keyed, at, child, child),
    );
    at += 1;
  }
  return after;
};

const $$always = () => true;

const $$inPlace = (b, hole, node, fn, args, list, held, spared) => {
  let at = 0;
  let rest = list;
  for (; rest !== 0 && at < held.length; rest = rest.tl) {
    const entry = held[at];
    const item = rest.hd;
    if (spared === undefined || entry.item !== item || !spared(entry)) {
      const made = $$made(hole, fn, args, at, item);
      entry.item = item;
      entry.node = $$patch(node, entry.node, entry.vnode, made, b.app, b.taggers);
      entry.vnode = made;
    }
    at += 1;
  }
  if (rest === 0 && at === held.length) return held;
  const tail = [];
  for (; rest !== 0; rest = rest.tl) {
    const index = at + tail.length;
    tail.push($$entry(false, index, rest.hd, $$made(hole, fn, args, index, rest.hd)));
  }
  $$rows(node, held.slice(at), tail, null, b.app, b.taggers);
  return held.slice(0, at).concat(tail);
};

const $$byKey = (b, node, fn, args, list, held) => {
  const after = $$listed(list).map((item, at) => $$entry(true, at, item, $$row(fn, args, item)));
  return $$rows(node, held, after, null, b.app, b.taggers);
};

const $$claim = (b, node, fn, args, entry, item, ready) => {
  const made = ready ?? $$row(fn, args, item);
  if (made[0] !== entry.key) return made;
  entry.item = item;
  entry.node = $$patch(node, entry.node, entry.vnode, made[1], b.app, b.taggers);
  entry.vnode = made[1];
  return entry;
};

const $$keyedEntries = (b, node, fn, args, list, old) => {
  const after = $$listed(list);
  const made = [];
  let start = 0;
  let oldEnd = old.length - 1;
  let newEnd = after.length - 1;
  for (;;) {
    while (start <= oldEnd && start <= newEnd) {
      const entry = old[start];
      const item = after[start];
      if (entry.item !== item) {
        const got = $$claim(b, node, fn, args, entry, item, made[start]);
        if (got !== entry) {
          made[start] = got;
          break;
        }
      }
      after[start] = entry;
      start += 1;
    }
    while (start <= oldEnd && start <= newEnd) {
      const entry = old[oldEnd];
      const item = after[newEnd];
      if (entry.item !== item) {
        const got = $$claim(b, node, fn, args, entry, item, made[newEnd]);
        if (got !== entry) {
          made[newEnd] = got;
          break;
        }
      }
      after[newEnd] = entry;
      oldEnd -= 1;
      newEnd -= 1;
    }
    if (start >= oldEnd || start >= newEnd) break;
    const first = old[start];
    const last = old[oldEnd];
    if (first.item !== after[newEnd] || last.item !== after[start]) break;
    const next = last.node.nextSibling;
    $$move(node, last.node, first.node);
    $$move(node, first.node, next);
    after[start] = last;
    after[newEnd] = first;
    start += 1;
    oldEnd -= 1;
    newEnd -= 1;
  }
  if (start > oldEnd && start > newEnd) return after;
  const end = newEnd + 1 < after.length ? after[newEnd + 1].node : null;
  const held = start === 0 && oldEnd === old.length - 1 ? old : old.slice(start, oldEnd + 1);
  const whole = start === 0 && newEnd === after.length - 1;
  const middle = whole ? after : [];
  for (let at = start; at <= newEnd; at += 1) {
    const item = after[at];
    const positional = old[at];
    const entry =
      positional !== undefined && at <= oldEnd && positional.item === item
        ? positional
        : $$entry(true, at, item, made[at] ?? $$row(fn, args, item));
    if (whole) after[at] = entry;
    else middle.push(entry);
  }
  const known =
    held === old && newEnd === after.length - 1 && made[0] !== undefined && made[newEnd] !== undefined
      ? new Set(old.map((entry) => entry.key))
      : undefined;
  if (known !== undefined && middle.every((entry) => !known.has(entry.key)))
    $$refill(node, held, middle, b.app, b.taggers);
  else $$rows(node, held, middle, end, b.app, b.taggers);
  if (!whole) for (let at = start; at <= newEnd; at += 1) after[at] = middle[at - start];
  return after;
};

const $$relist = (b, index, hole, node, value) => {
  const held = b.lists[index] ?? $$noHeld;
  if (hole.kind === "children") {
    const after = $$childEntries(hole, held, value);
    const entries = $$rows(node, held.entries, after, null, b.app, b.taggers);
    b.lists[index] = { fn: undefined, args: $$noEntries, list: undefined, entries, found: undefined };
    return;
  }
  const [fn, args, list, aims] = value;
  const same = fn === held.fn && !$$renew;
  const stable = same && $$same(args, held.args);
  if (stable && list === held.list) return;
  if (same && list === held.list) {
    $$kept(b, hole, node, fn, args, aims, held);
    b.lists[index] = { fn, args, list, entries: held.entries, found: held.found };
    return;
  }
  const entries = !hole.keyed
    ? $$inPlace(b, hole, node, fn, args, list, held.entries, stable ? $$always : same ? $$sparing(aims, held.args, args) : undefined)
    : stable
      ? $$keyedEntries(b, node, fn, args, list, held.entries)
      : $$byKey(b, node, fn, args, list, held.entries);
  b.lists[index] = { fn, args, list, entries, found: undefined };
};

const $$slot = (node, hole, value) => {
  if (hole.way === "style") node.style.setProperty(hole.key, value);
  else if (hole.way === "attribute") node.setAttribute(hole.key, value);
  else $$assign(node, hole.key, value);
};

const $$apply = (b, index, value, before) => {
  const hole = b.form.holes[index];
  const node = (b.state[b.width + index] ??= hole.find(b.root));
  if (hole.kind === "text") {
    node.data = value;
  } else if (hole.kind === "slot") {
    $$slot(node, hole, value);
  } else if (hole.kind === "attribute") {
    $$written(b, node, before, value);
  } else if (hole.kind === "attributes") {
    $$attributes(node, before === undefined ? [] : $$listed(before), $$listed(value), b.app, b.taggers);
  } else if (hole.kind === "event") {
    $$delegate(b.app, hole.event, hole.plain || $$isPassive(value));
  } else if (hole.kind === "subtree") {
    b.state[b.width + index] =
      before === undefined
        ? $$place(node, $$element(value, b.app, b.taggers))
        : $$patch(node.parentNode, node, before, value, b.app, b.taggers);
  } else {
    $$relist(b, index, hole, node, value);
  }
};

const $$put = (b, index, value) => {
  const before = b.state[index];
  if (before === value && !$$renew) return;
  b.state[index] = value;
  if (b.root === undefined) {
    const hole = b.form.holes[index];
    if (hole.kind === "text") {
      if (b.written[index] !== value) {
        b.factory[index].data = value;
        b.written[index] = value;
      }
    } else if ($$fills(hole)) {
      if (b.written[index] !== value) {
        $$slot(b.factory[index], hole, value);
        b.written[index] = value;
      }
    } else if (hole.kind === "event") {
      if (!hole.plain) {
        $$delegate(b.app, hole.event, $$isPassive(value));
      } else if (b.written[index] !== b.app) {
        $$delegate(b.app, hole.event, true);
        b.written[index] = b.app;
      }
    } else {
      (b.pending ??= []).push(index);
    }
    return;
  }
  $$apply(b, index, value, before);
};

const $$refresh = (element, vnode, app, taggers) => {
  const b = element.$$block;
  b.app = app;
  b.taggers = taggers;
  if ($$renew || b.refresh !== vnode.refresh) b.deps.fill($$stale);
  b.refresh = vnode.refresh;
  vnode.refresh(b, $$put, vnode);
};

const $$block = (vnode, app, taggers) => {
  const form = vnode.form;
  const blueprint = $$blueprint(form);
  const count = form.holes.length;
  const b = {
    form,
    root: undefined,
    factory: blueprint.factory,
    written: blueprint.written,
    width: count,
    state: blueprint.state.slice(),
    deps: blueprint.deps.slice(),
    lists: blueprint.lists === $$noEntries ? $$noEntries : blueprint.lists.slice(),
    pending: undefined,
    app,
    taggers,
    refresh: vnode.refresh,
  };
  vnode.refresh(b, $$put, vnode);
  const root = blueprint.root.cloneNode(true);
  b.root = root;
  root.$$block = b;
  if (app.program.follow !== undefined) {
    for (const path of blueprint.anchors) path.reduce((node, at) => node.childNodes[at], root).$$own = true;
  }
  const pending = b.pending;
  b.pending = undefined;
  if (pending !== undefined) {
    for (const index of pending) $$apply(b, index, b.state[index], undefined);
  }
  return root;
};

const $$element = (vnode, app, taggers) => {
  if (vnode.TAG === "block") return $$block(vnode, app, taggers);
  if (vnode.TAG === "map") {
    const { tagger, inside } = $$flatten(vnode);
    const chain = { parent: taggers, tagger };
    const element = $$element(inside, app, chain);
    element.$$chain ??= chain;
    return element;
  }
  if (vnode.TAG === "lazy") return $$element($$force(vnode), app, taggers);
  if (vnode.TAG === "split") return $$element($$shown(vnode), app, taggers);
  if (vnode.TAG === "text") return document.createTextNode(vnode.text);
  if (vnode.TAG === "custom") {
    const drawn = vnode.render(vnode.model);
    $$attributes(drawn, [], vnode.attributes, app, taggers);
    return drawn;
  }
  const element = $$create(vnode.namespace, vnode.tag);
  if (vnode.tag === "a") element.$$own = true;
  $$attributes(element, [], vnode.attributes, app, taggers);
  element.append(...$$kids(vnode).map((child) => $$element(child, app, taggers)));
  return element;
};

const $$differs = (before, after) =>
  before.TAG !== after.TAG ||
  (after.TAG === "block" && before.form !== after.form) ||
  (after.TAG === "custom" && before.render !== after.render) ||
  ((after.TAG === "node" || after.TAG === "keyed") &&
    (before.tag !== after.tag || before.namespace !== after.namespace));

const $$stable = (entries) => {
  const tails = [];
  const previous = new Array(entries.length);
  for (let index = 0; index < entries.length; index += 1) {
    const position = entries[index].from;
    if (position < 0) continue;
    let low = 0;
    let high = tails.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (entries[tails[middle]].from < position) low = middle + 1;
      else high = middle;
    }
    previous[index] = low > 0 ? tails[low - 1] : -1;
    tails[low] = index;
  }
  const kept = new Set();
  for (let at = tails.at(-1); at !== undefined && at >= 0; at = previous[at]) kept.add(at);
  return kept;
};

const $$move = (parent, node, anchor) => {
  if (node.parentNode === parent && parent.moveBefore) parent.moveBefore(node, anchor);
  else parent.insertBefore(node, anchor);
};

const $$refill = (element, held, after, app, taggers) => {
  const parent = element.parentNode;
  const next = parent === null ? null : element.nextSibling;
  if (held.length !== 0) element.textContent = "";
  if (parent !== null) parent.removeChild(element);
  for (const entry of after) {
    entry.node ??= $$element(entry.vnode, app, taggers);
    entry.from = -1;
    element.appendChild(entry.node);
  }
  if (parent !== null) parent.insertBefore(element, next);
  return after;
};

const $$rows = (element, held, after, end, app, taggers) => {
  const whole = end === null && (held.length === 0 ? element.firstChild === null : held[0].node === element.firstChild);
  if (after.length === 0) {
    if (whole) element.textContent = "";
    else for (const entry of held) element.removeChild(entry.node);
    return after;
  }
  if (held.length === 0 && whole) return $$refill(element, held, after, app, taggers);
  const existing = new Map();
  for (let index = 0; index < held.length; index += 1) {
    existing.set(held[index].key, index);
  }
  let ordered = true;
  let kept = 0;
  let last = -1;
  for (let index = 0; index < after.length; index += 1) {
    const entry = after[index];
    const from = existing.get(entry.key);
    if (from === undefined) {
      entry.node = $$element(entry.vnode, app, taggers);
      entry.from = -1;
    } else {
      existing.delete(entry.key);
      const before = held[from];
      if (before !== entry) {
        entry.node = $$patch(element, before.node, before.vnode, entry.vnode, app, taggers);
      }
      entry.from = from;
      kept += 1;
      if (from < last) ordered = false;
      last = from;
    }
  }
  if (kept === 0 && whole) return $$refill(element, held, after, app, taggers);
  for (const from of existing.values()) element.removeChild(held[from].node);
  if (ordered) {
    let anchor = end;
    let batch = null;
    let batchAnchor = null;
    for (let index = after.length - 1; index >= 0; index -= 1) {
      const entry = after[index];
      if (entry.from < 0) {
        if (batch === null) {
          batch = document.createDocumentFragment();
          batchAnchor = anchor;
        }
        batch.prepend(entry.node);
      } else if (batch !== null) {
        element.insertBefore(batch, batchAnchor);
        batch = null;
      }
      anchor = entry.node;
    }
    if (batch !== null) element.insertBefore(batch, batchAnchor);
    return after;
  }
  const stable = $$stable(after);
  let anchor = end;
  for (let index = after.length - 1; index >= 0; index -= 1) {
    const node = after[index].node;
    if (!stable.has(index)) $$move(element, node, anchor);
    anchor = node;
  }
  return after;
};

const $$children = (element, before, after, app, taggers) => {
  const shared = Math.min(before.length, after.length);
  let node = element.firstChild;
  for (let index = 0; index < shared; index += 1) {
    const next = node.nextSibling;
    $$patch(element, node, before[index], after[index], app, taggers);
    node = next;
  }
  if (after.length > shared) {
    element.append(...after.slice(shared).map((child) => $$element(child, app, taggers)));
  }
  for (let index = before.length - 1; index >= shared; index -= 1) {
    element.removeChild(element.childNodes[index]);
  }
};

const $$morphs = new WeakMap();

const $$morph = (before, after) => {
  const known = $$morphs.get(before) ?? new WeakMap();
  $$morphs.set(before, known);
  if (known.has(after)) return known.get(after);
  const attributes = [];
  const texts = [];
  const statics = (list) =>
    list.map(({ key, value, way }) => ({ TAG: way, key, value, namespace: undefined }));
  const alike = (one, other) =>
    one.length === other.length &&
    one.every((held, at) => held.key === other[at].key && held.value === other[at].value && held.way === other[at].way);
  const fits = (one, other, path) => {
    if (one.tag !== other.tag || one.namespace !== other.namespace) return false;
    if (one.children.length !== other.children.length) return false;
    if (!alike(one.attributes, other.attributes)) {
      attributes.push({ path, before: statics(one.attributes), after: statics(other.attributes) });
    }
    return other.children.every((child, at) => {
      const held = one.children[at];
      if (child.tag !== undefined) return held.tag !== undefined && fits(held, child, [...path, at]);
      if (held.tag !== undefined) return false;
      if (child.hole === undefined && (held.hole !== undefined || held.text !== child.text)) {
        texts.push({ path: [...path, at], text: child.text ?? "" });
      }
      return true;
    });
  };
  const twin = (one, other) =>
    one.kind === other.kind &&
    one.keyed === other.keyed &&
    one.indexed === other.indexed &&
    one.event === other.event &&
    one.plain === other.plain &&
    one.key === other.key &&
    one.way === other.way &&
    one.path.length === other.path.length &&
    one.path.every((step, at) => step === other.path[at]);
  const twins = after.holes.map((hole) => before.holes.findIndex((held) => twin(held, hole)));
  const dropped = before.holes.flatMap((_, at) => (twins.includes(at) ? [] : [at]));
  const morph = fits(before, after, []) ? { attributes, texts, twins, dropped } : undefined;
  known.set(after, morph);
  return morph;
};

const $$reshape = (element, form, morph) => {
  const old = element.$$block;
  const walk = (path) => path.reduce((node, index) => node.childNodes[index], element);
  for (const at of morph.dropped) {
    const hole = old.form.holes[at];
    const value = old.state[at];
    const node = old.state[old.width + at] ?? hole.find(element);
    if (hole.kind === "attribute" && value !== undefined) {
      $$attributes(node, [value], [], old.app, old.taggers);
    } else if (hole.kind === "attributes" && value !== undefined) {
      $$attributes(node, $$listed(value), [], old.app, old.taggers);
    } else if (hole.kind === "slot" && value !== undefined) {
      const way = hole.way === "attribute" || hole.way === "style" ? hole.way : "property";
      $$erase(node, { TAG: way, key: hole.key, value, namespace: undefined });
    } else if (hole.kind === "subtree") {
      node.replaceWith(document.createTextNode(""));
    } else if ($$holdsList(hole)) {
      node.textContent = "";
    }
  }
  for (const { path, before, after } of morph.attributes) {
    const node = walk(path);
    for (const attribute of after) {
      if ($$match(before, attribute)?.value !== attribute.value) $$wrote(node, attribute);
    }
    for (const attribute of before) {
      if ($$match(after, attribute) === undefined) $$erase(node, attribute);
    }
  }
  for (const { path, text } of morph.texts) walk(path).data = text;
  const blueprint = $$blueprint(form);
  const count = form.holes.length;
  const state = blueprint.state.slice();
  const lists = blueprint.lists === $$noEntries ? $$noEntries : blueprint.lists.slice();
  morph.twins.forEach((from, at) => {
    if (from < 0) return;
    state[at] = old.state[from];
    state[count + at] = old.state[old.width + from];
    if (lists !== $$noEntries) lists[at] = old.lists[from] ?? null;
  });
  element.$$block = {
    form,
    root: element,
    factory: blueprint.factory,
    written: blueprint.written,
    width: count,
    state,
    deps: blueprint.deps.slice(),
    lists,
    pending: undefined,
    app: old.app,
    taggers: old.taggers,
    refresh: undefined,
  };
};

const $$patch = (parent, element, before, after, app, taggers) => {
  if ($$differs(before, after)) {
    const morph =
      before.TAG === "block" && after.TAG === "block" ? $$morph(before.form, after.form) : undefined;
    if (morph !== undefined) {
      $$reshape(element, after.form, morph);
      $$refresh(element, after, app, taggers);
      return element;
    }
    const fresh = $$element(after, app, taggers);
    parent.replaceChild(fresh, element);
    return fresh;
  }
  if (after.TAG === "map") {
    let chain = element.$$chain;
    while (chain.parent !== taggers) chain = chain.parent;
    const flat = $$flatten(after);
    chain.tagger = flat.tagger;
    const fresh = $$patch(parent, element, $$flatten(before).inside, flat.inside, app, chain);
    fresh.$$chain ??= chain;
    return fresh;
  }
  if (after.TAG === "split") {
    const shown = before.node;
    const next = before === after ? $$realize(after) : $$shown(after);
    after.node = next;
    return $$patch(parent, element, shown, next, app, taggers);
  }
  if (after.TAG === "lazy") {
    if (!$$renew && $$same(before.refs, after.refs)) {
      after.node = before.node;
      return element;
    }
    const fresh = $$patch(
      parent,
      element,
      $$force(before),
      $$force(after),
      app,
      taggers,
    );
    return fresh;
  }
  if (after.TAG === "text") {
    if (before.text !== after.text) element.nodeValue = after.text;
    return element;
  }
  if (after.TAG === "block") {
    $$refresh(element, after, app, taggers);
    return element;
  }
  $$attributes(element, before.attributes, after.attributes, app, taggers);
  if (after.TAG === "custom") {
    after.diff(before.model, after.model, element);
    return element;
  }
  if (after.TAG === "keyed") {
    const standing = element.childNodes;
    const held = before.children.map((pair, at) => {
      const entry = $$entry(true, at, undefined, pair);
      entry.node = standing[at];
      return entry;
    });
    const placed = after.children.map((pair, at) => $$entry(true, at, undefined, pair));
    $$rows(element, held, placed, null, app, taggers);
    return element;
  }
  $$children(element, before.children, after.children, app, taggers);
  return element;
};

const $$entitle = (title) => {
  if (title !== undefined) document.title = title;
};

const $$together = async (commands, dispatch, wires) => {
  let timer;
  const tick = new Promise((resolve) => {
    timer = setTimeout(resolve);
  });
  const lanes = commands.map((command) => {
    const lane = { held: [], open: false };
    lane.done = $$ran(command, (message) => {
      if (lane.open) dispatch(message);
      else lane.held.push(message);
    }, wires);
    return lane;
  });
  for (const lane of lanes) {
    await Promise.race([lane.done, tick]);
    lane.open = true;
    for (const message of lane.held) dispatch(message);
  }
  await Promise.all(lanes.map((lane) => lane.done));
  clearTimeout(timer);
};

const $$ran = async (command, dispatch, wires) => {
  if (command.TAG === "Batch") {
    const commands = [];
    for (let rest = command._0; rest !== 0; rest = rest.tl) if (!$$idle(rest.hd)) commands.push(rest.hd);
    if (commands.length === 1) await $$ran(commands[0], dispatch, wires);
    else if (commands.length > 1) await $$together(commands, dispatch, wires);
  } else if (command.TAG === "Perform") {
    await command._0(dispatch, wires);
  }
};

const $$idle = (command) => command.TAG !== "Batch" && command.TAG !== "Perform";

const $$gather = (subscription, found) => {
  if (subscription.TAG === "Batch") {
    for (let rest = subscription._0; rest !== 0; rest = rest.tl) $$gather(rest.hd, found);
  } else if (subscription.TAG === "Listen") {
    const held = found.get(subscription._0);
    if (held === undefined) found.set(subscription._0, [subscription]);
    else if (subscription._3 === "Given") held.push(subscription);
    else held.unshift(subscription);
  }
  return found;
};

const $$reconcile = (active, subscription, dispatch, wires) => {
  const wanted = $$gather(subscription, new Map());
  for (const [key, running] of active) {
    if (!wanted.has(key)) {
      running.stop();
      active.delete(key);
    }
  }
  for (const [key, listens] of wanted) {
    const running = active.get(key);
    if (running !== undefined) {
      running.listens = listens;
    } else {
      const started = { listens, stop: undefined };
      started.stop = listens[0]._1((raw) => {
        for (const listen of started.listens) listen._2(dispatch, raw);
      }, wires);
      active.set(key, started);
    }
  }
};

const $$frame = globalThis.requestAnimationFrame ?? ((draw) => setTimeout(draw, 16));

const $$still = (view) => ({
  TAG: "program",
  start: () => [undefined, "None"],
  step: (_msg, model) => [model, "None"],
  page: () => ({ title: undefined, body: [view] }),
  watch: () => "None",
  host: (node) => node,
});

const $$stage = (program, node, current, dispatch) => {
  const host = program.host(node);
  let page = program.page(current());
  let pending = false;
  let drawnAt = -Infinity;
  let epoch = $$epoch;
  const render = () => {
    pending = false;
    drawnAt = performance.now();
    $$renew = epoch !== $$epoch;
    epoch = $$epoch;
    try {
      const next = program.page(current());
      $$children(host, page.body, next.body, app, undefined);
      if (next.title !== page.title) $$entitle(next.title);
      page = next;
      $$restore(app);
    } finally {
      $$renew = false;
    }
  };
  const schedule = () => {
    if (pending) return;
    pending = true;
    const draw = () => {
      if (pending) render();
    };
    if (performance.now() - drawnAt < 16) $$frame(draw);
    else queueMicrotask(draw);
  };
  const app = { program, links: [], dispatch, host, listened: new Map(), touched: new Set(), redraw: schedule };
  for (const type of ["input", "change", "click", "reset"]) {
    host.addEventListener(type, (happened) => $$touch(app, happened.target), { capture: true, passive: true });
  }
  if (program.follow !== undefined) $$delegate(app, "click", false);
  $$apps.add(app);
  host.replaceChildren(...page.body.map((shown) => $$element(shown, app, undefined)));
  $$entitle(page.title);
  return { render, schedule };
};

const $$wiring = () => {
  const outgoing = new Map();
  const incoming = new Map();
  let queue = [];
  const listeners = (name) => outgoing.get(name) ?? [];
  const transmit = (name, value) => {
    for (const hear of listeners(name)) hear(value);
  };
  const port = (name) => ({
    subscribe: (hear) => {
      if (outgoing.has(name)) outgoing.get(name).push(hear);
      else outgoing.set(name, [hear]);
    },
    unsubscribe: (hear) => {
      const at = listeners(name).indexOf(hear);
      if (at !== -1) outgoing.set(name, listeners(name).toSpliced(at, 1));
    },
    send: (value) => incoming.get(name)?.(value),
  });
  setTimeout(() => {
    try {
      for (const [name, value] of queue) transmit(name, value);
    } finally {
      queue = undefined;
    }
  });
  return {
    requests: new Map(),
    watchers: new Map(),
    seed: undefined,
    send: (name, value) => {
      if (queue === undefined) transmit(name, value);
      else queue.push([name, value]);
    },
    listen: (name, emit) => {
      incoming.set(name, emit);
      return () => incoming.delete(name);
    },
    ports: new Proxy({}, { get: (_holder, name) => port(name) }),
  };
};

const $$headless = (config) => ({
  start: config.init,
  step: config.update,
  watch: config.subscriptions,
});

const $$unseen = { render: () => {}, schedule: () => {} };

const $$mount = (given, node, flags) => {
  const program = given.TAG === "program" ? given : $$headless(given._0);
  const wires = $$wiring();
  let model;
  const active = new Map();
  let watched;
  const listen = () => {
    const wanted = program.watch(model);
    if (wanted === watched) return;
    watched = wanted;
    $$reconcile(active, wanted, dispatch, wires);
  };
  const dispatch = (msg, now) => {
    const [stepped, command] = program.step(msg, model);
    model = stepped;
    if (now === true) stage.render();
    else stage.schedule();
    listen();
    if (!$$idle(command)) $$ran(command, dispatch, wires);
  };
  const [initial, opening] = program.start(flags, dispatch);
  model = initial;
  const stage = program === given ? $$stage(program, node, () => model, dispatch) : $$unseen;
  listen();
  if (!$$idle(opening)) $$ran(opening, dispatch, wires);
  return { ports: wires.ports };
};
