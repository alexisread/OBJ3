import re,os,sys
roots={'Init':'/home/claude/tc/lean/src/lean','Std':'/home/claude/tc/lean/src/lean','Lean':'/home/claude/tc/lean/src/lean','Obj3':sys.argv[1],'Main':sys.argv[1]}
seen=[];st=set()
def path(m): return os.path.join(roots[m.split('.')[0]],m.replace('.','/')+'.lean')
def go(m):
    if m in st: return
    st.add(m)
    s=open(path(m)).read()
    s=re.sub(r'/-.*?-/','',s,flags=re.S); s=re.sub(r'--.*','',s)
    imps=re.findall(r'^\s*(?:public\s+)?(?:meta\s+)?import\s+(?:all\s+)?([\w.]+)',s,flags=re.M)
    if not re.match(r'\s*(module\s+)?prelude\b',s): imps=['Init']+imps
    for i in imps: go(i)
    seen.append(m)
for r in sys.argv[2:]: go(r)
print('\n'.join(seen))
