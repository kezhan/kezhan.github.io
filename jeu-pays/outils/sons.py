# Les hymnes : ceux que rejoue outils/rejouer.py, et celui du Luxembourg (enregistrement du United States Navy Band, domaine public). Raccourcis, avec leur forme pour le dessin.
# python3 outils/sons.py <dossier des .wav et .ogg>  ->  sons/xx.mp3 et ondes.js
import subprocess, sys, struct, os, json
ICI=os.path.dirname(os.path.dirname(os.path.abspath(__file__))); D=sys.argv[1]
COUPE=json.load(open(os.path.join(ICI,'outils','sons.json')))      # { code: [début, durée] } en secondes
t=open(os.path.join(ICI,'ondes.js')).read(); o=json.loads(t[t.index('R.Ondes = ')+10:t.index('; if (')])      # un son absent du dossier garde sa forme déjà dessinée
for k,(a,d) in COUPE.items():
    f=next((os.path.join(D,k+x) for x in('.wav','.ogg') if os.path.exists(os.path.join(D,k+x))),'')
    if not os.path.exists(f): print('gardé' if k in o else 'absent',k); continue
    out=os.path.join(ICI,'sons',k+'.mp3')
    subprocess.run(['ffmpeg','-v','error','-y','-ss',str(a),'-t',str(d),'-i',f,'-ac','1','-ar','32000','-af',f'loudnorm=I=-18:TP=-2,afade=t=in:d=0.1,afade=t=out:st={d-2.5}:d=2.5','-b:a','56k','-map_metadata','-1',out],check=True)
    r=subprocess.run(['ffmpeg','-v','error','-i',out,'-f','s16le','-ar','4000','-ac','1','-'],check=True,capture_output=True).stdout
    v=struct.unpack('<%dh'%(len(r)//2),r); n=44; m=[(sum(x*x for x in v[i*len(v)//n:(i+1)*len(v)//n])*n/len(v))**.5 for i in range(n)]; M=max(m)
    o[k]=[round(x/M,2) for x in m]; print(k,len(v)/4000,'s',os.path.getsize(out)//1024,'Ko')
open(os.path.join(ICI,'ondes.js'),'w').write("/* La forme de chaque musique, pour le dessin. Fabriqué par outils/sons.py : ne pas modifier à la main. */\n(function (R) { R.Ondes = "+json.dumps(o)+"; if (typeof module !== 'undefined' && module.exports) module.exports = R.Ondes; })(typeof window !== 'undefined' ? window : globalThis);\n")
