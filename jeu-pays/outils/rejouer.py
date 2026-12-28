# Les hymnes rejoués ici : la partition (notes et durées, .mid) devient un petit orchestre calculé, sans aucun enregistrement.
# python3 outils/rejouer.py <dossier des .mid> <dossier de sortie> nl id …   ->  <sortie>/xx.wav ; ensuite outils/sons.py en fait des .mp3
import sys, os, wave, numpy as np, mido
SR=32000; ENT, SOR=sys.argv[1], sys.argv[2]; os.makedirs(SOR, exist_ok=True)
def notes(f):
    t=0; on={}; L=set()
    for x in mido.MidiFile(f):
        t+=x.time
        if x.type=='note_on' and x.velocity: on.setdefault((x.channel,x.note),[]).append(t)
        elif x.type in('note_off','note_on') and on.get((x.channel,x.note)): L.add((round(on[(x.channel,x.note)].pop(0),3),round(t,2),x.note))
    d={}
    for a,b,n in L: d[(a,n)]=max(d.get((a,n),0),b)      # deux pistes identiques n'en font qu'une
    return sorted((a,b,n) for (a,n),b in d.items())
def son(f, d, h, att, rel, vib, freins):
    n=int((d+rel)*SR); t=np.arange(n)/SR; ph=2*np.pi*f*t+(0.055*f/220*np.sin(2*np.pi*5.1*t)*np.clip((t-0.25)*3,0,1) if vib else 0); s=np.zeros(n)
    for i,a in enumerate(h,1):
        if f*i<SR*0.45: s+=a*np.sin(i*ph+i*0.7)*np.exp(-t*freins*(i-1))
    e=np.minimum(1,t/att)*np.where(t<d,1,np.exp(-(t-d)*5/rel)); return s*e
CHANT=[1,0.42,0.30,0.12,0.09,0.04,0.02]; CORDES=[1,0.5,0.33,0.2,0.13,0.09,0.06,0.04]; BASSE=[1,0.6,0.25,0.1]
rng=np.random.default_rng(3)
for k in sys.argv[3:]:
    L=notes(os.path.join(ENT,k+'.mid')); T=max(b for _,b,_ in L)+2.5; o=np.zeros((int(T*SR)+SR,2))
    for a,b,n in L:
        haut=not any(x<=a+0.02 and y>a+0.05 and m>n for x,y,m in L); bas=n<50; f=440*2**((n-69)/12); d=max(0.12,b-a); i=int((a+0.02)*SR)
        if haut and not bas: v=son(f,d*0.96,CHANT,0.035,0.16,d>0.4,0.5)*0.34; v2=son(f*1.0025,d*0.96,CORDES,0.09,0.25,d>0.4,0.6)*0.12; m=max(len(v),len(v2)); w=np.zeros(m); w[:len(v)]+=v; w[:len(v2)]+=v2; p=0.5
        elif bas: w=son(f,d*0.92,BASSE,0.03,0.22,False,1.2)*0.26; p=0.42
        else: x=son(f*0.998,d,CORDES,0.08,0.28,False,0.9); w=(x+son(f*1.002,d,CORDES,0.08,0.28,False,0.9))*0.062; p=0.66 if n%2 else 0.36
        o[i:i+len(w),0]+=w*(1-p); o[i:i+len(w),1]+=w*p
    n=len(o); r=int(1.5*SR); e=np.exp(-np.arange(r)/SR*4.2)[:,None]; q=rng.normal(size=(r,2))*e; q[:int(0.012*SR)]=0; c=np.cumsum(q,0); q[8:]=(c[8:]-c[:-8])/8; q/=np.sqrt((q**2).sum(0)); N=1<<int(np.ceil(np.log2(n+r)))
    o=o*0.86+0.3*np.fft.irfft(np.fft.rfft(o,N,axis=0)*np.fft.rfft(q,N,axis=0),N,axis=0)[:n]; o=np.tanh(o/np.abs(o).max()*1.1)*0.8
    with wave.open(os.path.join(SOR,k+'.wav'),'wb') as w: w.setnchannels(2); w.setsampwidth(2); w.setframerate(SR); w.writeframes((o*32767).astype('<i2').tobytes())
    print(k,round(T,1),'s',len(L),'notes')
