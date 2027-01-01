#!/usr/bin/env python3
"""python3 outils-jeux/reunion/fin.py FILE…   during a merge: settles the conflicts word by word, with git merge-file (fast on very long lines).
Words changed on one side only are taken; of two ?v=N the larger is kept; where both sides changed the same words, the conflict stays and is shown."""
import re,subprocess,sys,tempfile,os
def mots(t): return re.findall(r'\w+|\s+|[^\w\s]',t)
def g(*a): return subprocess.run(a,capture_output=True)
for f in sys.argv[1:]:
    g('git','checkout','--conflict=diff3','--',f); s=open(f,encoding='utf8').read(); reste=0
    def un(m):
        global reste
        t=[x if x is not None else '' for x in m.groups()]; d=tempfile.mkdtemp(); n=[]
        o,b,e=t
        vs={}                                                  # the larger version on every side, so that versions never clash
        for x in (o,e):
            for k,v in re.findall(r'([\w./-]+\.(?:js|css|json))\?v=(\d+)',x): vs[k]=max(vs.get(k,0),int(v))
        h=lambda x:re.sub(r'([\w./-]+\.(?:js|css|json))\?v=(\d+)',lambda q:'%s?v=%d'%(q[1],vs.get(q[1],int(q[2]))),x)
        o,b,e=h(o),h(b),h(e)
        for k,x in zip('obe',(o,b,e)):
            p=os.path.join(d,k); open(p,'w',encoding='utf8').write(''.join(w.replace('\n','\\n')+'\n' for w in mots(x))); n.append(p)
        r=g('git','merge-file','-p',*n); out=r.stdout.decode()
        if r.returncode==0: return ''.join(l.replace('\\n','\n') for l in out.split('\n')[:-1])
        reste+=1
        print('==',f,'hunk left,',r.returncode,'word conflicts')
        for c in re.findall(r'<<<<<<< .*?\n(.*?)=======\n(.*?)>>>>>>> [^\n]*',out,flags=re.S)[:8]: print('   OURS  ',c[0].replace('\n','')[:400],'\n   THEIRS',c[1].replace('\n','')[:400])
        return '<<<<<<< ours\n'+t[0]+'=======\n'+t[2]+'>>>>>>> theirs\n'
    s=re.sub(r'<<<<<<< [^\n]*\n(.*?)\|\|\|\|\|\|\| [^\n]*\n(.*?)=======\n(.*?)>>>>>>> [^\n]*\n',un,s,flags=re.S); open(f,'w',encoding='utf8').write(s); print(f,'settled' if not reste else '%d left'%reste)
