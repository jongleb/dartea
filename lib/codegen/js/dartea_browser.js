const $$items = function* (list) {
  for (let rest = list; rest !== 0; rest = rest.tl) yield rest.hd;
};

const $$toArray = (list) => {
  const items = [];
  for (let rest = list; rest !== 0; rest = rest.tl) items.push(rest.hd);
  return items;
};

const $$VirtualDom$text = (text) => ({ TAG: "text", text });

const $$made = (TAG, namespace, tag, attributes, children) => ({
  TAG,
  tag,
  namespace,
  attributes: $$toArray(attributes),
  children: $$toArray(children),
});

const $$VirtualDom$node = (tag, attributes, children) =>
  $$made("node", undefined, tag, attributes, children);

const $$VirtualDom$nodeNS = (namespace, tag, attributes, children) =>
  $$made("node", namespace, tag, attributes, children);

const $$VirtualDom$keyedNode = (tag, attributes, children) =>
  $$made("keyed", undefined, tag, attributes, children);

const $$VirtualDom$keyedNodeNS = (namespace, tag, attributes, children) =>
  $$made("keyed", namespace, tag, attributes, children);

const $$VirtualDom$attribute = (key, value) => ({
  TAG: "attribute",
  key,
  value,
  namespace: undefined,
});

const $$VirtualDom$attributeNS = (namespace, key, value) => ({
  TAG: "attribute",
  key,
  value,
  namespace,
});
const $$VirtualDom$property = (key, value) => ({ TAG: "property", key, value });
const $$VirtualDom$style = (key, value) => ({ TAG: "style", key, value });
const $$VirtualDom$on = (event, handler) => ({ TAG: "on", event, handler });

const $$VirtualDom$map = (tagger, node) => ({ TAG: "map", tagger, node });

const $$VirtualDom$mapAttribute = (tagger, attribute) => {
  if (attribute.TAG !== "on") return attribute;
  const inside = attribute.tagger;
  return {
    TAG: "on",
    event: attribute.event,
    handler: attribute.handler,
    tagger:
      inside === undefined
        ? tagger
        : (message) => tagger(inside(message)),
  };
};

const $$lazily = (refs, thunk) => ({ TAG: "lazy", refs, thunk, node: undefined });

const $$VirtualDom$split = (chunk, placeholder, thunk) => ({ TAG: "split", chunk, placeholder, thunk, node: undefined });

const $$VirtualDom$lazy = (view, x1) =>
  $$lazily([view, x1], () => view(x1));

const $$VirtualDom$lazy2 = (view, x1, x2) =>
  $$lazily([view, x1, x2], () => view(x1, x2));

const $$VirtualDom$lazy3 = (view, x1, x2, x3) =>
  $$lazily([view, x1, x2, x3], () => view(x1, x2, x3));

const $$VirtualDom$lazy4 = (view, x1, x2, x3, x4) =>
  $$lazily([view, x1, x2, x3, x4], () => view(x1, x2, x3, x4));

const $$VirtualDom$lazy5 = (view, x1, x2, x3, x4, x5) =>
  $$lazily([view, x1, x2, x3, x4, x5], () => view(x1, x2, x3, x4, x5));

const $$VirtualDom$lazy6 = (view, x1, x2, x3, x4, x5, x6) =>
  $$lazily([view, x1, x2, x3, x4, x5, x6], () => view(x1, x2, x3, x4, x5, x6));

const $$VirtualDom$lazy7 = (view, x1, x2, x3, x4, x5, x6, x7) =>
  $$lazily([view, x1, x2, x3, x4, x5, x6, x7], () => view(x1, x2, x3, x4, x5, x6, x7));

const $$VirtualDom$lazy8 = (view, x1, x2, x3, x4, x5, x6, x7, x8) =>
  $$lazily([view, x1, x2, x3, x4, x5, x6, x7, x8], () => view(x1, x2, x3, x4, x5, x6, x7, x8));

const $$Task$succeed = (value) => async () => value;

const $$Random$generate = (initial, generator, tagger) => ({
  TAG: "Perform",
  _0: async (dispatch, wires) => {
    const [value, next] = generator(wires.seed ?? initial(Date.now()));
    wires.seed = next;
    dispatch(tagger(await value));
  },
});

const $$Task$fail = (error) => async () => {
  throw error;
};

const $$halt = () => new Promise(() => {});

const $$Task$andThen = (callback, task) => async (signal) => {
  const value = await task(signal);
  return signal.aborted ? $$halt() : callback(value)(signal);
};

const $$Task$onError = (callback, task) => async (signal) => {
  try {
    return await task(signal);
  } catch (error) {
    return signal.aborted ? $$halt() : callback(error)(signal);
  }
};

const $$Task$attempt = (toMsg, task) => ({
  TAG: "Perform",
  _0: async (dispatch) => {
    const outcome = await task(new AbortController().signal).then(
      (value) => ({ TAG: "Ok", _0: value }),
      (error) => ({ TAG: "Err", _0: error }),
    );
    dispatch(toMsg(outcome));
  },
});

const $$Task$perform = (toMsg, task) => ({
  TAG: "Perform",
  _0: async (dispatch) => dispatch(toMsg(await task(new AbortController().signal))),
});

const $$Process$spawn = (task) => async () => {
  const process = new AbortController();
  task(process.signal).catch((problem) => {
    if (problem instanceof Error) throw problem;
  });
  return process;
};

const $$Process$sleep = (time) => (signal) =>
  new Promise((resolve) => {
    const stop = () => clearTimeout(timer);
    const timer = setTimeout(() => {
      signal.removeEventListener("abort", stop);
      resolve(null);
    }, time);
    signal.addEventListener("abort", stop);
  });

const $$Process$kill = (process) => async () => {
  process.abort();
  return null;
};

const $$Port$outgoing = (name, value) => ({
  TAG: "Perform",
  _0: (_dispatch, wires) => wires.send(name, value),
});

const $$Port$incoming = (name, tagger) => ({
  TAG: "Listen",
  _0: "port:" + name,
  _1: (emit, wires) => wires.listen(name, emit),
  _2: (dispatch, value) => dispatch(tagger(value)),
  _3: "Reversed",
});

const $$Time$every = (interval, tagger) => ({
  TAG: "Listen",
  _0: "Time.every:" + interval,
  _1: (emit) => {
    const id = setInterval(() => emit(Date.now()), interval);
    return () => clearInterval(id);
  },
  _2: (dispatch, now) => dispatch(tagger(now)),
  _3: "Given",
});

const $$Time$now = async () => Date.now();

const $$Time$offset = async () => -new Date().getTimezoneOffset();

const $$Time$getZoneName = (named, offset) => async () => {
  const { timeZone } = new Intl.DateTimeFormat().resolvedOptions();
  return timeZone === undefined ? offset(await $$Time$offset()) : named(timeZone);
};

const $$nextFrame = () => new Promise((resolve) => requestAnimationFrame(resolve));

const $$withNode = (id, doStuff) => async () => {
  await $$nextFrame();
  const node = document.getElementById(id);
  if (!node) throw id;
  return doStuff(node);
};

const $$Browser$withWindow = (doStuff) => async () => {
  await $$nextFrame();
  return doStuff();
};

const $$Browser$call = (functionName, id) =>
  $$withNode(id, (node) => {
    node[functionName]();
    return null;
  });

const $$scene = () => {
  const body = document.body;
  const elem = document.documentElement;
  return {
    width: Math.max(body.scrollWidth, body.offsetWidth, elem.scrollWidth, elem.offsetWidth, elem.clientWidth),
    height: Math.max(body.scrollHeight, body.offsetHeight, elem.scrollHeight, elem.offsetHeight, elem.clientHeight),
  };
};

const $$Browser$getViewport = () => ({
  scene: $$scene(),
  viewport: {
    x: window.pageXOffset,
    y: window.pageYOffset,
    width: document.documentElement.clientWidth,
    height: document.documentElement.clientHeight,
  },
});

const $$Browser$setViewport = (x, y) =>
  $$Browser$withWindow(() => {
    window.scroll(x, y);
    return null;
  });

const $$Browser$getViewportOf = (id) =>
  $$withNode(id, (node) => ({
    scene: { width: node.scrollWidth, height: node.scrollHeight },
    viewport: { x: node.scrollLeft, y: node.scrollTop, width: node.clientWidth, height: node.clientHeight },
  }));

const $$Browser$setViewportOf = (id, x, y) =>
  $$withNode(id, (node) => {
    node.scrollLeft = x;
    node.scrollTop = y;
    return null;
  });

const $$Browser$getElement = (id) =>
  $$withNode(id, (node) => {
    const rect = node.getBoundingClientRect();
    const x = window.pageXOffset;
    const y = window.pageYOffset;
    return {
      scene: $$scene(),
      viewport: { x, y, width: document.documentElement.clientWidth, height: document.documentElement.clientHeight },
      element: { x: x + rect.left, y: y + rect.top, width: rect.width, height: rect.height },
    };
  });

const $$Http$headerList = (headers) => {
  let made = 0;
  for (const [name, value] of [...headers].toReversed()) made = { hd: [name, value], tl: made };
  return made;
};

const $$Http$receive = async (response, { type }, notify) => {
  const content = type === "arraybuffer" ? "arrayBuffer" : "text";
  if (notify === undefined) return response[content]();
  const total = Number(response.headers.get("content-length"));
  const size = total === 0 ? "Nothing" : { _0: total };
  const chunks = [];
  let received = 0;
  for await (const chunk of response.body ?? []) {
    chunks.push(chunk);
    received += chunk.length;
    notify({ TAG: "Receiving", _0: { received, size } });
  }
  if (received === 0) notify({ TAG: "Receiving", _0: { received, size } });
  return new Blob(chunks)[content]();
};

const $$Http$raw = (kind, url, response, body = "") => ({
  kind,
  url: response?.url || url,
  statusCode: response?.status ?? 0,
  statusText: response?.statusText ?? "",
  headers: response === undefined ? 0 : $$Http$headerList(response.headers),
  body,
});

const $$Http$signal = (request, controller, outer) =>
  AbortSignal.any([
    controller.signal,
    ...(outer === undefined ? [] : [outer]),
    ...(request.timeout === "Nothing" ? [] : [AbortSignal.timeout(request.timeout._0)]),
  ]);

const $$Http$options = (request, controller, outer) => {
  const headers = new Headers();
  for (const held of $$items(request.headers)) headers.append(held._0, held._1);
  if (request.body !== null && request.body.mime !== "") headers.set("Content-Type", request.body.mime);
  return {
    method: request.method,
    headers,
    body: /^(get|head)$/i.test(request.method) ? undefined : request.body?.content,
    credentials: request.allowCookiesFromOtherDomains ? "include" : "same-origin",
    signal: $$Http$signal(request, controller, outer),
  };
};

const $$Http$kind = (problem, controller) => {
  if (problem?.name === "TimeoutError") return "timeout";
  if (controller.signal.aborted || problem?.name === "AbortError") return "cancelled";
  if (problem instanceof TypeError && String(problem.message).includes("URL")) return "badUrl";
  return "network";
};

const $$Http$send = async (request, controller, outer, notify) => {
  try {
    const options = $$Http$options(request, controller, outer);
    const response = await fetch(request.url, options);
    if (notify !== undefined && options.body !== undefined) {
      const { size } = await new Response(options.body).blob();
      notify({ TAG: "Sending", _0: { sent: size, size } });
    }
    const body = request.expect.toBody(await $$Http$receive(response, request.expect, notify));
    return $$Http$raw(response.ok ? "good" : "bad", request.url, response, body);
  } catch (problem) {
    return $$Http$raw($$Http$kind(problem, controller), request.url);
  }
};

const $$Http$watch = (request, controller, notify) =>
  new Promise((settle) => {
    const xhr = new XMLHttpRequest();
    const fail = (kind) => settle($$Http$raw(kind, request.url));
    try {
      xhr.open(request.method, request.url);
    } catch {
      fail("badUrl");
      return;
    }
    xhr.addEventListener("error", () => fail("network"));
    xhr.addEventListener("timeout", () => fail("timeout"));
    xhr.addEventListener("abort", () => fail("cancelled"));
    xhr.addEventListener("load", () => {
      const { status, statusText, responseURL: url } = xhr;
      const kind = status >= 200 && status < 300 ? "good" : "bad";
      const lines = xhr.getAllResponseHeaders().matchAll(/^(.+?): (.*)$/gm);
      const headers = Array.from(lines, ([, name, value]) => [name, value]);
      settle($$Http$raw(kind, request.url, { url, status, statusText, headers }, request.expect.toBody(xhr.response)));
    });
    xhr.upload.addEventListener("progress", ({ loaded, total }) =>
      notify({ TAG: "Sending", _0: { sent: loaded, size: total } }),
    );
    xhr.addEventListener("progress", ({ loaded, total, lengthComputable }) =>
      notify({ TAG: "Receiving", _0: { received: loaded, size: lengthComputable ? { _0: total } : "Nothing" } }),
    );
    controller.signal.addEventListener("abort", () => xhr.abort());
    for (const held of $$items(request.headers)) xhr.setRequestHeader(held._0, held._1);
    if (request.body !== null && request.body.mime !== "") xhr.setRequestHeader("Content-Type", request.body.mime);
    xhr.timeout = request.timeout === "Nothing" ? 0 : request.timeout._0;
    xhr.responseType = request.expect.type;
    xhr.withCredentials = request.allowCookiesFromOtherDomains;
    xhr.send(request.body?.content);
  });

const $$Http$emptyBody = null;
const $$Http$pair = (mime, content) => ({ mime, content });

const $$Http$toFormData = (parts) => {
  const data = new FormData();
  for (const part of $$items(parts)) data.append(part.mime, part.content);
  return data;
};

const $$Http$bytesToBlob = (mime, bytes) => new Blob([bytes], { type: mime });

const $$Http$toDataView = (buffer) => new DataView(buffer);

const $$Http$expect = (type, toBody, toValue) => ({ type, toBody, toValue });

const $$Http$request = (request) => ({
  TAG: "Perform",
  _0: async (dispatch, { requests, watchers }) => {
    const controller = new AbortController();
    const tracker = request.tracker === "Nothing" ? undefined : request.tracker._0;
    if (tracker !== undefined) requests.set(tracker, controller);
    const notify = tracker === undefined ? undefined : (progress) => watchers.get(tracker)?.(progress);
    const watched = notify !== undefined && globalThis.XMLHttpRequest !== undefined;
    const raw = await (watched
      ? $$Http$watch(request, controller, notify)
      : $$Http$send(request, controller, undefined, notify));
    if (requests.get(tracker) === controller) requests.delete(tracker);
    if (raw.kind !== "cancelled") dispatch(request.expect.toValue(raw));
  },
});

const $$Http$cancel = (tracker) => ({
  TAG: "Perform",
  _0: (_dispatch, { requests }) => {
    requests.get(tracker)?.abort();
    requests.delete(tracker);
  },
});

const $$Http$track = (tracker, toMsg) => ({
  TAG: "Listen",
  _0: "Http.track:" + tracker,
  _1: (emit, { watchers }) => {
    watchers.set(tracker, emit);
    return () => watchers.delete(tracker);
  },
  _2: (dispatch, progress) => dispatch(toMsg(progress)),
  _3: "Reversed",
});

const $$Http$toTask = (request) => async (signal) => {
  const raw = await $$Http$send(request, new AbortController(), signal);
  if (raw.kind === "cancelled") return $$halt();
  const outcome = request.expect.toValue(raw);
  if (outcome.TAG === "Ok") return outcome._0;
  throw outcome._0;
};

const $$Browser$sandbox = (config) => ({
  TAG: "program",
  start: () => [config.init, "None"],
  step: (msg, model) => [config.update(msg, model), "None"],
  page: (model) => ({ title: undefined, body: [config.view(model)] }),
  watch: () => "None",
  host: (node) => node,
});

const $$Browser$document = (config) => ({
  TAG: "program",
  start: (flags) => config.init(flags),
  step: (msg, model) => config.update(msg, model),
  page: (model) => {
    const shown = config.view(model);
    return { title: shown.title, body: $$toArray(shown.body) };
  },
  watch: (model) => config.subscriptions(model),
  host: () => document.body,
});

const $$Browser$element = (config) => ({
  TAG: "program",
  start: (flags) => config.init(flags),
  step: (msg, model) => config.update(msg, model),
  page: (model) => ({ title: undefined, body: [config.view(model)] }),
  watch: (model) => config.subscriptions(model),
  host: (node) => node,
});

const $$currentUrl = (parse) => {
  const found = parse(location.href);
  if (found === "Nothing") throw new Error("Trying to parse an invalid URL: " + location.href);
  return found._0;
};

const $$sameOrigin = (one, other) =>
  one.protocol === other.protocol &&
  one.host === other.host &&
  JSON.stringify(one.port_) === JSON.stringify(other.port_);

const $$followed = (parse, onUrlRequest) => (anchor, event) => {
  if (event.ctrlKey || event.metaKey || event.shiftKey || event.button >= 1) return undefined;
  if (anchor.target || anchor.hasAttribute("download")) return undefined;
  const href = anchor.href;
  if (typeof href !== "string" || href === "") return undefined;
  event.preventDefault();
  const next = parse(href);
  return onUrlRequest(
    next !== "Nothing" && $$sameOrigin($$currentUrl(parse), next._0)
      ? { TAG: "Internal", _0: next._0 }
      : { TAG: "External", _0: href },
  );
};

const $$Browser$application = (parse, config) => ({
  TAG: "program",
  start: (flags, dispatch) => {
    const key = { TAG: "Key", notify: () => dispatch(config.onUrlChange($$currentUrl(parse))) };
    window.addEventListener("popstate", key.notify);
    return config.init(flags, $$currentUrl(parse), key);
  },
  follow: $$followed(parse, config.onUrlRequest),
  step: (msg, model) => config.update(msg, model),
  page: (model) => {
    const shown = config.view(model);
    return { title: shown.title, body: $$toArray(shown.body) };
  },
  watch: (model) => config.subscriptions(model),
  host: () => document.body,
});

const $$Browser$pushUrl = (key, url) => ({
  TAG: "Perform",
  _0: () => {
    history.pushState({}, "", url);
    key.notify();
  },
});

const $$Browser$replaceUrl = (key, url) => ({
  TAG: "Perform",
  _0: () => {
    history.replaceState({}, "", url);
    key.notify();
  },
});

const $$Browser$go = (key, steps) => ({
  TAG: "Perform",
  _0: () => {
    if (steps !== 0) history.go(steps);
    key.notify();
  },
});

const $$Browser$load = (url) => ({
  TAG: "Perform",
  _0: () => {
    try {
      window.location = url;
    } catch {
      document.location.reload();
    }
  },
});

const $$Browser$reload = (skipCache) => ({
  TAG: "Perform",
  _0: () => {
    document.location.reload(skipCache);
  },
});

const $$eventTarget = (name) => (name === "window" ? window : document);

const $$Browser$on = (node, event, decoder) => ({
  TAG: "Listen",
  _0: "Browser.on:" + node + ":" + event,
  _1: (emit) => {
    const target = $$eventTarget(node);
    target.addEventListener(event, emit);
    return () => target.removeEventListener(event, emit);
  },
  _2: (dispatch, happened) => {
    const decoded = decoder(happened);
    if (decoded.TAG === "Ok") dispatch(decoded._0);
  },
  _3: "Reversed",
});

const $$frames = (step) => ({
  TAG: "Listen",
  _0: "Browser.frames",
  _1: (emit) => {
    let previous = Date.now();
    const tick = () => {
      handle = requestAnimationFrame(tick);
      const now = Date.now();
      const span = now - previous;
      previous = now;
      emit({ now, span });
    };
    let handle = requestAnimationFrame(tick);
    return () => cancelAnimationFrame(handle);
  },
  _2: (dispatch, frame) => dispatch(step(frame)),
  _3: "Reversed",
});

const $$Browser$onAnimationFrame = (toMsg) => $$frames(({ now }) => toMsg(now));

const $$Browser$onAnimationFrameDelta = (toMsg) => $$frames(({ span }) => toMsg(span));

const $$scriptUri = /^\s*j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:/i;
const $$scriptOrHtmlUri =
  /^\s*(j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:|d\s*a\s*t\s*a\s*:\s*t\s*e\s*x\s*t\s*\/\s*h\s*t\s*m\s*l\s*(,|;))/i;

const $$VirtualDom$noScript = (tag) => (/^script$/i.test(tag) ? "p" : tag);
const $$VirtualDom$noOnOrFormAction = (key) => (/^(on|formAction$)/i.test(key) ? `data-${key}` : key);
const $$VirtualDom$noInnerHtmlOrFormAction = (key) =>
  key === "innerHTML" || key === "formAction" ? `data-${key}` : key;
const $$VirtualDom$noJavaScriptUri = (value) => ($$scriptUri.test(value) ? "" : value);
const $$VirtualDom$noJavaScriptOrHtmlUri = (value) => ($$scriptOrHtmlUri.test(value) ? "" : value);
const $$VirtualDom$noJavaScriptOrHtmlJson = (value) =>
  typeof value === "string" ? $$VirtualDom$noJavaScriptOrHtmlUri(value) : value;

const $$fileList = (items) => {
  let list = 0;
  for (let index = items.length - 1; index >= 0; index--) list = { hd: items[index], tl: list };
  return list;
};

const $$File$fromValue = (value) =>
  typeof File !== "undefined" && value instanceof File ? { _0: value } : "Nothing";

const $$File$name = (file) => file.name;

const $$File$mime = (file) => file.type;

const $$File$size = (file) => file.size;

const $$File$lastModified = (file) => file.lastModified;

const $$fileLink = {};

const $$fileClick = (node) => node.dispatchEvent(new MouseEvent("click"));

const $$File$download = (name, mime, content) => () =>
  new Promise(() => {
    const url = URL.createObjectURL(new Blob([content], { type: mime }));
    $$fileLink.node ??= document.createElement("a");
    $$fileLink.node.href = url;
    $$fileLink.node.download = name;
    $$fileClick($$fileLink.node);
    URL.revokeObjectURL(url);
  });

const $$File$downloadUrl = (href) => () =>
  new Promise(() => {
    $$fileLink.node ??= document.createElement("a");
    const node = $$fileLink.node;
    node.href = href;
    node.download = "";
    if (node.origin !== location.origin) node.target = "_blank";
    $$fileClick(node);
  });

const $$File$makeBytesSafeForInternetExplorer = (bytes) =>
  new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength);

const $$filePicker = (mimes, multiple, chosen) => () =>
  new Promise((resolve) => {
    const node = document.createElement("input");
    node.type = "file";
    node.multiple = multiple;
    node.accept = $$toArray(mimes).join(",");
    node.addEventListener("change", (event) => resolve(chosen([...event.target.files])));
    $$fileClick(node);
  });

const $$File$uploadOne = (mimes) => $$filePicker(mimes, false, (files) => files[0]);

const $$File$uploadOneOrMore = (mimes) =>
  $$filePicker(mimes, true, ([first, ...rest]) => [first, $$fileList(rest)]);

const $$fileRead = (blob, read, result) => (signal) =>
  new Promise((resolve) => {
    const reader = new FileReader();
    reader.addEventListener("loadend", () => resolve(result(reader.result)));
    signal?.addEventListener("abort", () => reader.abort());
    reader[read](blob);
  });

const $$File$toString = (blob) => $$fileRead(blob, "readAsText", (text) => text);

const $$File$toBytes = (blob) => $$fileRead(blob, "readAsArrayBuffer", (buffer) => new DataView(buffer));

const $$File$toUrl = (blob) => $$fileRead(blob, "readAsDataURL", (url) => url);

const $$Url$percentEncode = (text) => encodeURIComponent(text);

const $$Url$percentDecode = (text) => {
  try {
    return { _0: decodeURIComponent(text) };
  } catch {
    return "Nothing";
  }
};

export {
  $$Browser$sandbox,
  $$Browser$document,
  $$Browser$element,
  $$Browser$application,
  $$Browser$pushUrl,
  $$Browser$replaceUrl,
  $$Browser$go,
  $$Browser$load,
  $$Browser$reload,
  $$Browser$on,
  $$Browser$onAnimationFrame,
  $$Browser$onAnimationFrameDelta,
  $$VirtualDom$noScript,
  $$VirtualDom$noOnOrFormAction,
  $$VirtualDom$noInnerHtmlOrFormAction,
  $$VirtualDom$noJavaScriptUri,
  $$VirtualDom$noJavaScriptOrHtmlUri,
  $$VirtualDom$noJavaScriptOrHtmlJson,
  $$File$fromValue,
  $$File$name,
  $$File$mime,
  $$File$size,
  $$File$lastModified,
  $$File$download,
  $$File$downloadUrl,
  $$File$makeBytesSafeForInternetExplorer,
  $$File$uploadOne,
  $$File$uploadOneOrMore,
  $$File$toString,
  $$File$toBytes,
  $$File$toUrl,
  $$Url$percentEncode,
  $$Url$percentDecode,
  $$Http$emptyBody,
  $$Http$pair,
  $$Http$toFormData,
  $$Http$bytesToBlob,
  $$Http$toDataView,
  $$Http$expect,
  $$Http$request,
  $$Http$cancel,
  $$Http$track,
  $$Http$toTask,
  $$Random$generate,
  $$Process$spawn,
  $$Process$sleep,
  $$Process$kill,
  $$Task$succeed,
  $$Task$fail,
  $$Task$andThen,
  $$Task$onError,
  $$Task$attempt,
  $$Task$perform,
  $$Browser$withWindow,
  $$Browser$call,
  $$Browser$getViewport,
  $$Browser$setViewport,
  $$Browser$getViewportOf,
  $$Browser$setViewportOf,
  $$Browser$getElement,
  $$Time$every,
  $$Time$now,
  $$Time$offset,
  $$Time$getZoneName,
  $$Port$outgoing,
  $$Port$incoming,
  $$VirtualDom$on,
  $$VirtualDom$map,
  $$VirtualDom$mapAttribute,
  $$VirtualDom$split,
  $$VirtualDom$lazy,
  $$VirtualDom$lazy2,
  $$VirtualDom$lazy3,
  $$VirtualDom$lazy4,
  $$VirtualDom$lazy5,
  $$VirtualDom$lazy6,
  $$VirtualDom$lazy7,
  $$VirtualDom$lazy8,
  $$VirtualDom$text,
  $$VirtualDom$property,
  $$VirtualDom$node,
  $$VirtualDom$keyedNode,
  $$VirtualDom$nodeNS,
  $$VirtualDom$keyedNodeNS,
  $$VirtualDom$attributeNS,
  $$VirtualDom$attribute,
  $$VirtualDom$style,
};
