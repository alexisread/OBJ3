{
const rocq = document.body.dataset.engine === "rocq";
const $ = (s) => document.querySelector(s);
const esc = (s) => String(s).replace(/[&<>"']/g, (c) => "&#" + c.charCodeAt(0) + ";");
const store = {
  get(k) { try { return localStorage.getItem("obj3:" + k); } catch { return null; } },
  set(k, v) { try { v == null ? localStorage.removeItem("obj3:" + k) : localStorage.setItem("obj3:" + k, v); } catch {} },
};
// Examples that use features the Lean port does not have yet.
const PARTIAL = ["lib/iter-exs", "lib/lexl-exs", "lib/sorting-exs", "proofs/groupl", "proofs/groupla", "proofs/inj", "large/cat", "large/fun", "large/unify"];
const TIME_LIMIT = 10000;

/* ---------- documents ---------- */
let prelude = "", library = new Map(), file = "welcome";
const saved = (n) => store.get("doc:" + n);
const textOf = (n) => saved(n) ?? library.get(n) ?? "";
const scratch = () => (store.get("scratch") || "").split("\n").filter(Boolean);

function fillPicker() {
  const opt = (n) => `<option value="${esc(n)}">${esc(n.split("/").pop())}${library.has(n) && saved(n) != null ? " (edited)" : ""}</option>`;
  const group = (label, ns) => (ns.length ? `<optgroup label="${label}">${ns.map(opt).join("")}</optgroup>` : "");
  const names = [...library.keys()], full = names.filter((n) => !PARTIAL.includes(n));
  $("#file").innerHTML = group("Start here", ["welcome"]) + group("Design examples", full.filter((n) => n.startsWith("design/"))) + group("Tree calculus", full.filter((n) => n.startsWith("tree/"))) + group("Yours", scratch()) +
    group("Library", full.filter((n) => n.startsWith("lib/"))) + group("Proofs", full.filter((n) => n.startsWith("proofs/"))) +
    group("Larger programs", full.filter((n) => n.startsWith("large/"))) + group("Partly supported", PARTIAL.filter((n) => library.has(n)));
  $("#file").value = file;
  $("#reset").hidden = !(library.has(file) && saved(file) != null);
}

/* ---------- interpreter ---------- */
let worker = null, wasm = null, ready = false, runId = 0, stopped = null, beat = 0;
let results = [], live = [], running = false, reached = 0, startedAt = 0, sentSrc = "";

function boot() {
  ready = false;
  worker?.terminate();
  worker = new Worker("worker.js");
  worker.onmessage = onWorker;
  worker.onerror = (e) => { status("The interpreter failed to load"); console.error(e.message); };
  const files = [...library.keys(), ...scratch()].map((name) => ({ name, text: textOf(name) }));
  worker.postMessage({ type: "init", wasm: rocq ? null : wasm.slice(0), prelude, files });
}

function run() {
  if (!wasm) return;
  const src = view.state.doc.toString();
  if (stopped && stopped.src === src) return;
  stopped = null;
  // A command that is still busy with an older text cannot be interrupted: restart.
  if (running && ready && performance.now() - beat > 400) boot();
  sentSrc = src; live = []; reached = 0; running = true; startedAt = beat = performance.now();
  runId++;
  if (ready) worker.postMessage({ type: "run", id: runId, name: file, src });
}

function onWorker({ data }) {
  if (data.type === "fatal") { running = false; status(data.text); return; }
  if (data.type === "ready") {
    ready = true;
    beat = performance.now();
    if (running) worker.postMessage({ type: "run", id: runId, name: file, src: sentSrc });
    else run();
  } else if (data.type === "results") {
    if (data.id !== runId) return;
    beat = performance.now();
    const at = offsets(sentSrc);
    for (const c of data.out) {
      c.start = at(c.start); c.stop = at(c.stop);
      for (const e of c.events) { e.start = at(e.start); e.stop = at(e.stop); }
      live.push(c);
      reached = c.stop;
    }
    if (data.end) finish();
    else if (performance.now() - startedAt > 250) show(false);
  } else if (data.type === "crash") halt(data.text);
}

function finish() { running = false; show(true); }

// Stop the current run and pin the reason to the command that was running.
function halt(text) {
  const src = sentSrc;
  let start = reached;
  while (start < src.length && /\s/.test(src[start])) start++;
  let stop = src.indexOf("\n", start); if (stop < 0) stop = src.length;
  live.push({ start, stop, cmd: "", events: [{ kind: "error", start, stop, text }] });
  running = false; stopped = { src };
  boot();
  show(true);
}

setInterval(() => {
  if (!running || !ready) return;
  const t = performance.now();
  if (t - beat > TIME_LIMIT) halt("Stopped after 10 seconds. This reduction may never end.");
  else if (t - startedAt > 250) { status("Running…"); $("#stop").hidden = false; pending(true); }
}, 200);

// The interpreter reports UTF-8 byte offsets; the editor counts UTF-16 units.
function offsets(s) {
  if (/^[\x00-\x7f]*$/.test(s)) return (b) => Math.min(b, s.length);
  const map = []; let i = 0;
  for (const ch of s) { const c = ch.codePointAt(0), n = c < 128 ? 1 : c < 2048 ? 2 : c < 65536 ? 3 : 4; for (let k = 0; k < n; k++) map.push(i); i += ch.length; }
  return (b) => (b < map.length ? map[b] : s.length);
}

/* ---------- editor ---------- */
const { EditorView, EditorState, StateField, StateEffect, Decoration, WidgetType } = CM;
const WORDS = "obj endo jbo th endth ht view endv make endm is sort sorts subsort subsorts op ops op-as var vars vars-of let eq cq ceq bq as dfn define protecting pr extending ex including inc using us reduce red in open openr close start apply select show set if from to with within psort".split(" ");
const KEY = new Set(WORDS), ATTR = new Set("assoc comm idem id: idr: prec gather strat memo".split(" "));

const obj = CM.StreamLanguage.define({
  name: "obj",
  startState: () => ({ paren: 0, vars: {}, decl: 0 }),
  copyState: (s) => ({ ...s, vars: { ...s.vars } }),
  token(st, s) {
    if (s.paren) { while (!st.eol() && s.paren) { const c = st.next(); if (c === "(") s.paren++; else if (c === ")") s.paren--; } return "comment"; }
    if (st.eatSpace()) return null;
    if (st.match(/^(\*\*\*>|--->)/)) { st.skipToEnd(); return "docComment"; }
    if (st.match(/^(\*\*\*|---)(?=\s|$)/)) { if (st.match(/^[ \t]*\(/)) s.paren = 1; else st.skipToEnd(); return "comment"; }
    if (st.match(/^[()[\],{}]/)) return "bracket";
    if (st.eat("_")) return "operator";
    const m = st.match(/^[^\s()[\],{}_]+/);
    if (!m) { st.next(); return null; }
    const w = m[0];
    if (w === "var" || w === "vars") { s.decl = 1; return "keyword"; }
    if (s.decl === 1) { if (w === ":") { s.decl = 0; return "operator"; } s.vars[w] = 1; return "variableName"; }
    if (s.vars[w]) return "variableName";
    if (KEY.has(w)) return "keyword";
    if (ATTR.has(w)) return "attributeName";
    if (/^-?\d+(\/\d+|\.\d+)?$/.test(w)) return "number";
    if (w[0] === "'") return "string";
    if (/^(=|->|<|::|:|==|=\/=)$/.test(w)) return "operator";
    return null;
  },
  languageData: { commentTokens: { line: "***" } },
});
const T = CM.tags;
const colours = CM.HighlightStyle.define([
  { tag: T.keyword, color: "var(--kw)", fontWeight: "500" }, { tag: T.attributeName, color: "var(--kw)" },
  { tag: T.comment, color: "var(--mute)" }, { tag: T.docComment, color: "var(--mute)", fontWeight: "500" },
  { tag: T.variableName, color: "var(--ok)" }, { tag: [T.number, T.string], color: "var(--warn)" }, { tag: [T.operator, T.bracket], color: "var(--mute)" },
]);

class Ghost extends WidgetType {
  constructor(text, cls) { super(); this.text = text; this.cls = cls; }
  eq(o) { return o.text === this.text && o.cls === this.cls; }
  toDOM() { const s = document.createElement("span"); s.className = "cm-ghost " + this.cls; s.textContent = this.text; return s; }
}
const setMarks = StateEffect.define(), marks = StateField.define({
  create: () => Decoration.none,
  update(v, tr) { v = v.map(tr.changes); for (const e of tr.effects) if (e.is(setMarks)) v = e.value; return v; },
  provide: (f) => EditorView.decorations.from(f),
});
const clip = (s, n = 70) => { s = s.replace(/\s+/g, " "); return s.length > n ? s.slice(0, n - 1) + "…" : s; };

const complete = (cx) => {
  const w = cx.matchBefore(/[^\s()[\],{}_]+/);
  if (!w || (w.to - w.from < 2 && !cx.explicit)) return null;
  const names = new Map();
  for (const e of flat()) if (e.kind === "module") {
    names.set(e.name, "class");
    for (const s of e.sorts) names.set(s, "type");
    for (const o of e.ops) for (const t of o.n.split(/[\s_[\](),{}]+/)) if (t.length > 1) names.set(t, "function");
  }
  const glyphs = /[△λ]/.test(cx.state.doc.toString()) ? [["node", "△"], ["lambda", "λ"]].map(([label, apply]) => ({ label, apply, detail: apply, type: "constant", boost: 9 })) : [];
  return { from: w.from, options: [...glyphs, ...SNIPS, ...WORDS.map((label) => ({ label, type: "keyword" })), ...[...names].map(([label, type]) => ({ label, type }))], validFor: /^[^\s()[\],{}_]*$/ };
};
const SNIPS = [
  ["obj", "obj ${NAME} is\n  sort ${Sort} .\n  op ${c} : -> ${Sort} .\nendo", "module"],
  ["th", "th ${NAME} is\n  sort ${Elt} .\nendth", "theory"],
  ["view", "view ${NAME} from ${TH} to ${MOD} is\n  sort ${Elt} to ${Sort} .\nendv", "view"],
  ["open", "open ${NAME} .\n${}\nclose", "proof score"],
].map(([label, t, detail]) => CM.snippetCompletion(t, { label, detail, type: "text", boost: 1 }));

let timer = 0;
const makeState = (doc) => EditorState.create({
  doc,
  extensions: [
    CM.lineNumbers(), CM.lintGutter(), CM.history(), CM.drawSelection(), CM.highlightActiveLine(), CM.highlightActiveLineGutter(),
    CM.bracketMatching(), CM.highlightSelectionMatches(), CM.autocompletion({ override: [complete] }),
    obj, CM.syntaxHighlighting(colours), CM.indentUnit.of("  "), EditorView.lineWrapping, marks,
    CM.keymap.of([...CM.completionKeymap, ...CM.searchKeymap, ...CM.historyKeymap, ...CM.lintKeymap, CM.indentWithTab, ...CM.defaultKeymap]),
    EditorView.contentAttributes.of({ "aria-label": "OBJ source", autocapitalize: "off", autocorrect: "off", spellcheck: "false" }),
    EditorView.updateListener.of((u) => {
      if (u.docChanged) {
        const now = u.state.doc.toString(), was = saved(file) != null;
        store.set("doc:" + file, library.has(file) && now === library.get(file) ? null : now);
        if ((saved(file) != null) !== was) fillPicker();
        results = results.map((c) => shift(c, u.changes)); // keep positions honest until the new run lands
        clearTimeout(timer); timer = setTimeout(run, 60);
      }
      if (u.selectionSet || u.docChanged) renderHere();
    }),
  ],
});
const shift = (c, ch) => ({ ...c, start: ch.mapPos(Math.min(c.start, ch.length), 1), stop: ch.mapPos(Math.min(c.stop, ch.length), -1), events: c.events.map((e) => ({ ...e, start: ch.mapPos(Math.min(e.start, ch.length), 1), stop: ch.mapPos(Math.min(e.stop, ch.length), -1) })) });
const view = new EditorView({ parent: $("#ed"), state: makeState("") });

/* ---------- output ---------- */
const flat = () => results.flatMap((c) => c.events);
const status = (s) => { $("#status").textContent = s; };

function pending(on) {
  if (!on) return [];
  const doc = view.state.doc, from = Math.min(reached, doc.length), out = [];
  for (let n = doc.lineAt(from).number + (from ? 1 : 0); n <= doc.lines; n++) out.push(Decoration.line({ class: "cm-pending" }).range(doc.line(n).from));
  view.dispatch({ effects: setMarks.of(Decoration.set([...ghosts(), ...out], true)) });
}

function ghosts() {
  const doc = view.state.doc, out = [], used = new Set();
  for (const e of flat()) {
    if (!["reduce", "error", "warning"].includes(e.kind)) continue;
    const line = doc.lineAt(Math.min(e.stop, doc.length));
    if (used.has(line.number)) continue;
    used.add(line.number);
    const [text, cls] = e.kind === "reduce" ? ["⟶ " + clip(e.result, 48), ""] : [clip(e.text.replace("\n", "; ")), e.kind === "error" ? "err" : "wrn"];
    out.push(Decoration.widget({ widget: new Ghost(text, cls), side: 1 }).range(line.to));
  }
  return out;
}

function show(end) {
  if (view.state.doc.toString() !== sentSrc) return;
  results = live.slice();
  const len = sentSrc.length, evs = flat(), errs = evs.filter((e) => e.kind === "error").length, reds = evs.filter((e) => e.kind === "reduce").length;
  view.dispatch({ effects: setMarks.of(Decoration.set(ghosts(), true)) });
  view.dispatch(CM.setDiagnostics(view.state, evs.filter((e) => e.kind === "error" || e.kind === "warning")
    .map((e) => ({ from: Math.min(e.start, len), to: Math.min(Math.max(e.stop, e.start), len), severity: e.kind, message: e.text }))));
  if (end) {
    $("#stop").hidden = true;
    status(errs ? `${errs} ${errs === 1 ? "error" : "errors"}` : reds ? `${reds} ${reds === 1 ? "reduction" : "reductions"}, no errors` : "No errors");
  } else pending(true);
  renderHere(); renderAll();
}

/* Trees built from △ are drawn: application grafts a branch onto the root.
   Unknown names keep their label. Returns null for anything else. */
function parseTree(text) {
  if (!text.includes("△") || /[^\s()△]\(/.test(text)) return null; // d(x) is a call, not a graft
  const toks = text.match(/[()]|[^\s()]+/g); let i = 0;
  const atom = () => {
    const t = toks[i++];
    if (t === "(") { const r = expr(); if (toks[i++] !== ")") throw 0; return r; }
    if (t === undefined || t === ")" || (t !== "△" && !/^['\p{L}…][\p{L}\d'*-]*$/u.test(t)) || t === "λ") throw 0;
    return { label: t === "△" ? "" : t, kids: [] };
  };
  const expr = () => { const h = atom(), kids = []; while (i < toks.length && toks[i] !== ")") kids.push(atom()); return { label: h.label, kids: [...h.kids, ...kids] }; };
  try { const r = expr(); return i === toks.length ? r : null; } catch { return null; }
}
const count = (t) => t.kids.reduce((n, k) => n + count(k), 1);
function drawTree(t, name) {
  const G = 22, H = 26, out = [[], []]; let x = 0, deep = 0;
  const wide = (n) => (n.label ? Math.max(1, (n.label.length * 9 + 8) / G) : 1);
  const place = (n, d) => { // leaves left to right, a parent above the middle of its branches
    deep = Math.max(deep, d); n.y = d;
    if (!n.kids.length) { const w = wide(n); n.x = x + w / 2; x += w; }
    else { n.kids.forEach((k) => place(k, d + 1)); n.x = (n.kids[0].x + n.kids.at(-1).x) / 2; }
  };
  place(t, 0);
  const X = (n) => n.x * G, Y = (n) => n.y * H + 14;
  const walk = (n) => {
    for (const k of n.kids) { out[0].push(`<line x1="${X(n)}" y1="${Y(n)}" x2="${X(k)}" y2="${Y(k)}"/>`); walk(k); }
    out[1].push(n.label ? `<text x="${X(n)}" y="${Y(n) + 5}">${esc(n.label)}</text>` : `<circle cx="${X(n)}" cy="${Y(n)}" r="4.5"/>`);
  };
  walk(t);
  const w = Math.max(x * G, 24), h = deep * H + 28;
  return `<svg class="tree" role="img" aria-label="${esc(name)}, drawn as a tree with ${count(t)} nodes" viewBox="0 0 ${w} ${h}" style="width:${w}px">${out[0].join("")}${out[1].join("")}</svg>`;
}
function pictures(e) {
  const a = parseTree(e.input), b = parseTree(e.result);
  const showA = a && b && e.nsteps && count(a) <= 24, showB = b && count(b) <= 600;
  if (!showB) return "";
  return `<div class="trees">${showA ? drawTree(a, "Input") + `<span class="to">⟶</span>` : ""}${drawTree(b, "Result")}</div>`;
}
const stepPicture = (s, i) => {
  if (i > 11 || s.eq === "memo") return "";
  const a = parseTree(s.f), b = parseTree(s.t);
  return a && b && count(a) <= 16 && count(b) <= 16 ? `<div class="trees small">${drawTree(a, "Before")}<span class="to">⟶</span>${drawTree(b, "After")}</div>` : "";
};

const certLine = (c) => (c.ok === true ? `<span class="ok">certificate checked</span>${c.trusted ? ", " + plural(c.trusted, "trusted equation") : ""}${c.memo ? `, trusting ${plural(c.memo, "stored value")}` : ""}` : c.ok === false ? `<span class="bad">certificate rejected</span>` : `<span class="warn">not certified: ${esc(c.why)}</span>`);
const plural = (n, w) => `${n} ${w}${n === 1 ? "" : "s"}`;
const kinds = {
  reduce(e) {
    const more = e.nsteps - e.steps.length;
    return `<p class="in">${esc(e.input)}</p><p class="big${e.result.length > 160 ? " long" : ""}">${esc(e.result)}</p>${pictures(e)}
      <p class="meta">sort ${esc(e.sort)} in ${esc(e.module.replace(/\s*([[\]()_])\s*/g, "$1"))}, ${plural(e.rewrites, "rewrite")}, ${certLine(e.cert)}</p>
      <ol>${e.steps.map((s, i) => `<li><div>${esc(s.f)} <b>⟶</b> ${s.eq === "memo" ? "its stored normal form" : esc(s.t)}${stepPicture(s, i)}<span class="eq">${s.eq === "memo" ? "computed once, because it is declared memo" : s.b && !s.eq.startsWith("eq") ? (s.eq === "retract" ? "retract" : "built in") : esc(s.eq)}</span>${s.s.length ? `<span class="sb">${esc(s.s.join(",  "))}</span>` : ""}${(s.c || []).map((c) => `<span class="sb">because ${esc(c)} ⟶ true</span>`).join("")}</div></li>`).join("")}</ol>
      ${more > 0 || e.overflow ? `<p class="meta">${e.overflow ? "Later steps were not recorded." : `${more} more steps not shown.`}</p>` : ""}`;
  },
  module(e) {
    const row = (k, xs) => (xs.length ? `<dt>${k}</dt><dd>${xs.map((x) => `<div>${x}</div>`).join("")}</dd>` : "");
    const plain = (xs) => (xs.length ? [esc(xs.join("  "))] : []);
    return `<p class="big">${esc(e.name)}</p><p class="meta">${e.mk === "th" ? "theory" : "object"}${e.params.length ? ` with parameter ${esc(e.params.join(", "))}` : ""}</p>
      <dl>${row("imports", plain(e.imports.filter((n) => !n.startsWith("%"))))}${row("sorts", plain(e.sorts))}${row("subsorts", e.subs.map(esc))}
      ${row("operators", e.ops.map((o) => `${esc(o.n)} : ${esc(o.r)}${o.a.length ? ` <i>[${esc(o.a.join(" "))}]</i>` : ""}`))}${row("variables", plain(e.vars))}${row("equations", e.eqs.map(esc))}</dl>`;
  },
  error: (e) => `<p class="msg bad">${esc(e.text)}</p>`, warning: (e) => `<p class="msg warn">${esc(e.text)}</p>`,
  info: (e) => `<p class="msg">${esc(e.text)}</p>`, note: (e) => `<p class="msg">${esc(e.text)}</p>`,
};

let hereKey = "";
function current() {
  const doc = view.state.doc, line = doc.lineAt(view.state.selection.main.head);
  // the command that touches the cursor's line, else the last one before it
  return results.find((c) => c.events.length && c.start <= line.to && c.stop >= line.from) ||
    results.filter((c) => c.events.length && c.stop < line.from).pop() || null;
}
function renderHere() {
  const c = current(), n = c ? view.state.doc.lineAt(Math.min(c.start, view.state.doc.length)).number : 0;
  const html = `<h2>At the cursor<span>${c ? "line " + n : ""}</span></h2>` + (c ? c.events.slice().sort((a, b) => (b.kind === "error") - (a.kind === "error")).map((e) => kinds[e.kind](e)).join("") : `<p class="meta">Nothing here yet. Put the cursor on a command.</p>`);
  if (html !== hereKey) { $("#here").innerHTML = hereKey = html; }
  for (const b of document.querySelectorAll("#all button")) b.setAttribute("aria-current", c != null && +b.dataset.c === results.indexOf(c));
}
function renderAll() {
  const doc = view.state.doc, rows = [];
  results.forEach((c, i) => c.events.forEach((e) => {
    if (e.kind === "module" || e.kind === "info") return;
    const n = doc.lineAt(Math.min(e.kind === "reduce" ? c.start : e.start, doc.length)).number;
    const body = e.kind === "reduce" ? `${esc(clip(e.input, 160))}\n<em>${esc(clip(e.result, 240))}</em>` : esc(e.text);
    rows.push(`<button data-c="${i}" data-pos="${e.kind === "reduce" ? c.start : e.start}" class="${{ error: "bad", warning: "warn", note: "note" }[e.kind] || ""}"><span class="ln">${n}</span><span>${body}</span></button>`);
  }));
  $("#all").innerHTML = `<h2>All output<span>${rows.length}</span></h2>` + (rows.join("") || `<p class="meta">Add a reduce command to see a result.</p>`);
  renderHere();
}

/* ---------- controls ---------- */
function firstReduce() { const m = /^(\s*)reduce /m.exec(view.state.doc.toString()); return m ? m.index + m[0].length : 0; }
function openFile(n) {
  if (file !== n && ready) worker.postMessage({ type: "file", name: file, text: textOf(file) });
  file = n; store.set("file", n);
  results = []; stopped = null; hereKey = "";
  view.setState(makeState(textOf(n)));
  view.dispatch({ selection: { anchor: firstReduce() } });
  status("Running…"); fillPicker(); renderAll(); run();
}
$("#file").onchange = (e) => openFile(e.target.value);
$("#new").onclick = () => {
  let i = 1; while (scratch().includes("untitled-" + i)) i++;
  const n = "untitled-" + i;
  store.set("scratch", [...scratch(), n].join("\n"));
  if (!scratch().includes(n)) { status("This browser blocks saving, so new documents are off"); return; }
  store.set("doc:" + n, "obj HELLO is\n  sort Greeting .\n  ops hello bye : -> Greeting .\n  eq hello = bye .\nendo\n\nreduce hello .\n");
  openFile(n); view.focus();
};
$("#reset").onclick = () => { // undoable, like any other edit
  view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: library.get(file) } }); view.focus();
};
$("#copy").onclick = async (e) => {
  const b = e.currentTarget;
  try { await navigator.clipboard.writeText(view.state.doc.toString()); b.textContent = "Copied"; } catch { b.textContent = "Copy blocked"; }
  setTimeout(() => (b.textContent = "Copy"), 1400);
};
$("#stop").onclick = () => halt("Stopped.");
$("#all").onclick = (e) => {
  const b = e.target.closest("button"); if (!b) return;
  view.dispatch({ selection: { anchor: Math.min(+b.dataset.pos, view.state.doc.length) }, effects: EditorView.scrollIntoView(+b.dataset.pos, { y: "center" }) });
  view.focus(); $("#info").scrollTop = 0;
};
{
  const g = $("#grip"), m = $("main"), set = (p) => { p = Math.max(25, Math.min(75, p)); m.style.setProperty("--w", p + "%"); store.set("w", p); };
  if (+store.get("w")) set(+store.get("w"));
  g.onpointerdown = (e) => { g.setPointerCapture(e.pointerId); g.onpointermove = (v) => set((v.clientX / innerWidth) * 100); };
  g.onpointerup = g.onpointercancel = () => (g.onpointermove = null);
  g.onkeydown = (e) => { const d = { ArrowLeft: -3, ArrowRight: 3 }[e.key]; if (d) set((+store.get("w") || 56) + d); };
}

/* ---------- start ---------- */
async function bytes(url, label) {
  const r = await fetch(url); if (!r.ok) throw new Error(url + " " + r.status);
  const parts = []; let n = 0;
  for (const rd = r.body.getReader(); ;) { const { done, value } = await rd.read(); if (done) break; parts.push(value); n += value.length; status(`${label} ${(n / 1e6).toFixed(1)} MB`); }
  return new Uint8Array(await new Blob(parts).arrayBuffer());
}
async function start(d) {
  try {
    const lib = await (await fetch("library.json")).json();
    for (const f of lib) f.name === "prelude" ? (prelude = f.text) : library.set(f.name, f.text);
    const last = d?.file || store.get("file");
    if (last && (library.has(last) || scratch().includes(last))) file = last;
    if (d?.src != null && d.src !== textOf(file)) store.set("doc:" + file, d.src);
    view.setState(makeState(textOf(file)));
    const head = d?.head ?? firstReduce();
    view.dispatch({ selection: { anchor: Math.min(head, view.state.doc.length) } });
    fillPicker();
    wasm = rocq ? true : await bytes("engine/obj3.wasm", "Loading interpreter…");
    status("Starting…"); boot(); run();
  } catch (e) { console.error(e); status("Could not load the interpreter. Reload to try again."); }
}
window.claude?.hot?.snapshot?.(() => ({ file, src: view.state.doc.toString(), head: view.state.selection.main.head }));
window.claude?.hot?.ready ? window.claude.hot.ready(start) : start(window.claude?.hot?.data ?? {});
}
