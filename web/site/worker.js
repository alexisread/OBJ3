// Runs the Lean interpreter off the main thread, one OBJ command at a time.
importScripts("engine/obj3.js");
let M = null, job = null;
const call = (fn, ret, ...args) => M.ccall(fn, ret, args.map(() => "string"), args);

onmessage = async ({ data }) => {
  try {
    if (data.type === "init") {
      M = await createObj3({ wasmBinary: data.wasm, print() {}, printErr() {} });
      if (!call("w_start", "number") || !call("w_init", "number", data.prelude)) throw new Error("the interpreter did not start");
      for (const f of data.files) call("w_add", "number", f.name, f.text);
      postMessage({ type: "ready" });
    } else if (data.type === "file") {
      call("w_add", "number", data.name, data.text);
    } else if (data.type === "run") {
      const idle = !job;
      job = { id: data.id, name: data.name, src: data.src, fresh: true };
      if (idle) pump();
    }
  } catch (e) { crash(e); }
};

function crash(e) {
  job = null;
  const deep = e instanceof RangeError || /stack|recursion|unreachable|memory access/i.test(String(e && e.message));
  postMessage({ type: "crash", text: deep ? "Ran out of stack: this reduction nests too deeply (or never ends)." : String((e && e.message) || e) });
}

// Work in slices of about 25 ms so that a newer document can take over.
function pump() {
  if (!job) return;
  const j = job;
  try {
    if (j.fresh) { call("w_source", "number", j.name, j.src); j.fresh = false; }
    const out = [], t0 = performance.now();
    let end = false;
    do {
      const s = call("w_step", "string");
      if (!s) { end = true; break; }
      out.push(JSON.parse(s));
    } while (performance.now() - t0 < 25);
    postMessage({ type: "results", id: j.id, out, end });
    if (end && job === j) { job = null; return; }
  } catch (e) { crash(e); return; }
  setTimeout(pump, 0);
}
