# réunit les conflits mot à mot (insertions des deux côtés) ; dit ce qui n'est pas une simple insertion
import re,sys,subprocess,difflib
T=lambda s:re.findall(r"\s+|[\wÀ-ÿ’\-]+|.",s,re.S)
for p in sys.argv[1:]:
    base=T(subprocess.run(['git','show',':1:'+p],capture_output=True,text=True).stdout)
    a=T(subprocess.run(['git','show',':2:'+p],capture_output=True,text=True).stdout); b=T(subprocess.run(['git','show',':3:'+p],capture_output=True,text=True).stdout)
    def ops(x): return [(i1,i2,x[j1:j2]) for t,i1,i2,j1,j2 in difflib.SequenceMatcher(None,base,x,False).get_opcodes() if t!='equal']
    A,B=ops(a),ops(b); al=[(o[0],o[1],0,o[2]) for o in A]+[(o[0],o[1],1,o[2]) for o in B if o not in A]; al.sort(key=lambda o:(o[0],o[1],o[2]))
    out=[];pos=0
    for s,e,w,n in al:
        if s<pos: print(p,'CHEVAUCHE',''.join(base[max(0,s-10):e+3])[:120],'|',''.join(n)[:160]); continue
        out+=base[pos:s]+n; pos=e
    out+=base[pos:]; open(p,'w',encoding='utf8').write(''.join(out))
