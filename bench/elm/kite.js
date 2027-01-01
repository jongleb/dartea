export const fakeClock = () => {
  let frames = [];
  let now = 1e12;
  let last = 0;
  const RealDate = Date;
  window.realNow = performance.now.bind(performance);
  window.requestAnimationFrame = (draw) => {
    last += 1;
    frames.push([last, draw]);
    return last;
  };
  window.cancelAnimationFrame = (id) => {
    frames = frames.filter(([held]) => held !== id);
  };
  window.Date = class extends RealDate {
    constructor(...given) {
      super(...(given.length > 0 ? given : [now]));
    }
    static now() {
      return now;
    }
  };
  performance.now = () => now - 1e12;
  window.drawFrame = () => {
    now += 16;
    const due = frames;
    frames = [];
    for (const [, draw] of due) draw(now - 1e12);
  };
};

export const act = async () => {
  const flush = () =>
    new Promise((done) => {
      const channel = new MessageChannel();
      channel.port1.onmessage = () => done();
      channel.port2.postMessage(0);
    });
  const step = async (run) => {
    run();
    await flush();
    drawFrame();
    await flush();
  };
  const mouse = (type, x, y) =>
    step(() =>
      (document.elementFromPoint(x, y) ?? document.body).dispatchEvent(
        new MouseEvent(type, { bubbles: true, cancelable: true, clientX: x, clientY: y, button: 0 }),
      ),
    );
  const key = (pressed) =>
    step(() => {
      for (const type of ["keydown", "keyup"])
        document.dispatchEvent(new KeyboardEvent(type, { key: pressed, bubbles: true }));
    });
  const times = (count) => Array.from({ length: count }, (_, index) => index);

  const actions = {
    "Draw 30 vertices": async () => {
      await key("d");
      for (const at of times(30)) {
        const [x, y] = [420 + ((at * 97) % 560), 150 + ((at * 61) % 600)];
        await mouse("mousemove", x, y);
        await mouse("mousedown", x, y);
        await mouse("mouseup", x, y);
      }
    },
    "Move the mouse, 200 steps": async () => {
      for (const at of times(200)) await mouse("mousemove", 400 + at * 3, 200 + at * 2);
    },
    "Select with a rectangle, 150 steps": async () => {
      await key("s");
      await mouse("mousemove", 400, 120);
      await mouse("mousedown", 400, 120);
      for (const at of times(150)) await mouse("mousemove", 400 + at * 4, 120 + at * 4);
      await mouse("mouseup", 1000, 720);
    },
    "Drag a vertex, 150 steps": async () => {
      await mouse("mousemove", 420, 150);
      await mouse("mousedown", 420, 150);
      for (const at of times(150)) await mouse("mousemove", 420 + at, 150 + at);
      await mouse("mouseup", 570, 300);
    },
    "Click 57 buttons": async () => {
      for (const at of times(57))
        await step(() =>
          document.querySelectorAll(".cptr")[at]?.dispatchEvent(new MouseEvent("click", { bubbles: true })),
        );
    },
  };

  for (const _ of times(3)) await step(() => {});
  const spent = {};
  for (const [name, run] of Object.entries(actions)) {
    const start = realNow();
    await run();
    spent[name] = realNow() - start;
    for (const _ of times(3)) await step(() => {});
  }
  return { spent, vertices: document.querySelectorAll("circle").length };
};
