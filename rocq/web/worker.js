// Adapt the extracted command loop to the editor's byte-offset protocol.
let job, resolveEngine;
const engine = new Promise(resolve => { resolveEngine = resolve; });
Object.defineProperty(self, "obj3", {set: resolveEngine});
self.onunhandledrejection = e => postMessage({type:"fatal", text:String(e.reason)});
importScripts("obj3.js");

function decode(raw, bytes) {
  const [a,b,cmd,...lines] = raw.split("\n");
  const start = Number(a);
  let stop = Number(b);
  while (stop > start && [9,10,12,13,32].includes(bytes[stop-1])) stop--;
  const events = [];
  const emit = e => events.push({...e,start,stop});
  let r;
  for (const line of lines) {
    if (!line || /^={10,}$/.test(line)) continue;
    let m;
    if ((m = /^reduce in (.*?) : (.*)$/.exec(line))) {
      r = {kind:"reduce",module:m[1],input:m[2],steps:[],nsteps:0,cert:{why:"no certificate"}};
    } else if (r && (m = /^  \[(.*?)\] (.*?) ---> (.*)$/.exec(line))) {
      if (++r.nsteps <= 100) r.steps.push({eq:"Rule "+m[1],f:m[2],t:m[3],s:[]});
    } else if (r && line.startsWith("rewrites: ")) {
      r.rewrites = Number(line.slice(10));
    } else if (r && (m = /^result (.*?): (.*)$/.exec(line))) {
      r.sort=m[1]; r.result=m[2];
      if (r.sort==="Err") emit({kind:"error",text:r.result});
      else emit(r);
    } else if (r && line.startsWith("certificate: ")) {
      const cert = line.slice(13);
      const checked = /^checked \(\d+ steps, \d+ conditions, (\d+) trusted built-in equations\)$/.exec(cert);
      if (cert.includes("trace limit")) r.overflow=true;
      Object.assign(r.cert, checked ? {ok:true,trusted:Number(checked[1])} :
        cert==="REJECTED" ? {ok:false} : {why:cert});
    } else {
      const kind = /^Error:/.test(line) ? "error" : /^Warning:/.test(line) ? "warning" :
        /^(?:---|\*\*\*)>/.test(line) ? "note" : "info";
      emit({kind,text:line});
    }
  }
  return {start,stop,cmd,events};
}

function call(fn, arg) {
  const s = fn(arg);
  if (s.startsWith("!")) throw new Error(s.slice(1));
  return s;
}
function pump(j) {
  if (job !== j) return;
  try {
    const out=[], t=performance.now();
    let end=false;
    do {
      const raw=call(j.fn,"S");
      if (!raw) { end=true; break; }
      out.push(decode(raw,j.bytes));
    } while (performance.now()-t < 25);
    postMessage({type:"results",id:j.id,out,end});
    if (!end) setTimeout(()=>pump(j),0);
  } catch(e) { postMessage({type:"crash",text:String(e)}); }
}
onmessage = async ({data:d}) => {
  try {
    const fn=await engine;
    const add=f=>call(fn,"F"+f.name+"\n"+f.text);
    if (d.type==="init") {
      d.files.forEach(add);
      call(fn,"I"+d.prelude);
      postMessage({type:"ready"});
    } else if (d.type==="file") add(d);
    else if (d.type==="run") {
      call(fn,"R"+d.name+"\n"+d.src);
      job={fn,id:d.id,bytes:new TextEncoder().encode(d.src)};
      pump(job);
    }
  } catch(e) { postMessage({type:d.type==="init"?"fatal":"crash",text:String(e)}); }
};
