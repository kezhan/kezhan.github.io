import re,sys
p=sys.argv[1];s=open(p,encoding='utf8').read()
s,n=re.subn(r'<<<<<<< [^\n]*\n(.*?)=======\n(.*?)>>>>>>> [^\n]*\n',lambda m:m[1].rstrip('\n')+'\n\n'+m[2],s,flags=re.S);assert n;open(p,'w',encoding='utf8').write(s)
