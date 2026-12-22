// Run the actual generated Wasm under Node. Compare reduction results in order.
const fs = require("node:fs");
const assert = require("node:assert/strict");
const [prelude,...files] = require("../_build/site/library.json");
const results = s => s.split("\n").filter(l=>l.startsWith("result "));
function run(fn, name, src) {
  fn("R"+name+"\n"+src);
  let out="";
  for(let i=0;i<10000;i++) {
    const step=fn("S");
    if(!step) return out;
    if(step.startsWith("!")) throw Error(step);
    out+=step.split("\n").slice(3).join("\n")+"\n";
  }
  throw Error("command limit");
}
const timeout=setTimeout(()=>{throw Error("Wasm failed to start")},15000);
Object.defineProperty(globalThis,"obj3",{set(fn){
  clearTimeout(timeout);
  setImmediate(()=>{
    assert.equal(fn("I"+prelude.text),"");
    for(const f of files) fn("F"+f.name+"\n"+f.text);
    let count=0, failed=0;
    for(const f of files){
      console.log(f.name);
      const path="tests/expected/examples/"+f.name.replaceAll("/","_")+".obj.txt";
      const expected=results(fs.readFileSync(path,"utf8"));
      try {
        const out=run(fn,f.name,f.text);
        assert.deepEqual(results(out),expected);
        assert.doesNotMatch(out,/certificate: REJECTED/);
        count+=expected.length;
      } catch(e) { console.error(f.name,e.message.slice(0,320)); failed++; }
    }
    console.log(files.length-failed,"of",files.length,"documents matched,",count,"results");
    assert.match(run(fn,"test","reduce in RAT : 1/2 + 1/3 ."),/result NzRat: 5\/6\ncertificate: checked/);
    if(failed) process.exitCode=1;
  });
}});
require("../_build/site/obj3.js");
