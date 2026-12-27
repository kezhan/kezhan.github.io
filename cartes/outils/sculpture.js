// Le sculpteur : un buste en volume (surfaces par distances), éclairé et peint par un programme de carte graphique, calculé une fois et gardé en image.
// rendre(page, o, taille) : o = { b: le buste (options ci-dessous), decor: GLSL de decor(p) -> vec2(distance, matière), mats: GLSL des matières, fond: [haut, bas], lumiere: [clé, contre-jour] } -> image webp en base64.
'use strict';
function v3(h) { if (Array.isArray(h)) return 'vec3(' + h.map(function (x) { return (+x).toFixed(4); }).join(',') + ')'; return 'vec3(' + [1, 3, 5].map(function (i) { return Math.pow(parseInt(h.substr(i, 2), 16) / 255, 2.2).toFixed(4); }).join(',') + ')'; }
function f(x) { return (+x || 0).toFixed(4); }
var BASE = `
precision highp float; precision highp int;
uniform vec2 taille; uniform vec2 coin;
float h1(vec3 p){ p=fract(p*.3183099+.1); p*=17.; return fract(p.x*p.y*p.z*(p.x+p.y+p.z)); }
float bruit(vec3 x){ vec3 i=floor(x), f=fract(x); f=f*f*(3.-2.*f); return mix(mix(mix(h1(i),h1(i+vec3(1,0,0)),f.x),mix(h1(i+vec3(0,1,0)),h1(i+vec3(1,1,0)),f.x),f.y),mix(mix(h1(i+vec3(0,0,1)),h1(i+vec3(1,0,1)),f.x),mix(h1(i+vec3(0,1,1)),h1(i+vec3(1,1,1)),f.x),f.y),f.z); }
float fbm(vec3 p){ return bruit(p)*.5+bruit(p*2.03)*.25+bruit(p*4.1)*.125+bruit(p*8.3)*.0625; }
float su(float a,float b,float k){ float h=clamp(.5+.5*(b-a)/k,0.,1.); return mix(b,a,h)-k*h*(1.-h); }
float ss(float a,float b,float k){ return -su(-a,b,k); }      // a moins b
float si(float a,float b,float k){ return -su(-a,-b,k); }
float ell(vec3 p,vec3 r){ float k0=length(p/r),k1=length(p/(r*r)); return k0*(k0-1.)/k1; }
float cap(vec3 p,vec3 a,vec3 b,float r){ vec3 pa=p-a,ba=b-a; float h=clamp(dot(pa,ba)/dot(ba,ba),0.,1.); return length(pa-ba*h)-r; }
float cone(vec3 p,vec3 a,vec3 b,float r1,float r2){ vec3 pa=p-a,ba=b-a; float h=clamp(dot(pa,ba)/dot(ba,ba),0.,1.); return length(pa-ba*h)-mix(r1,r2,h); }
float boite(vec3 p,vec3 b,float r){ vec3 q=abs(p)-b+r; return length(max(q,0.))+min(max(q.x,max(q.y,q.z)),0.)-r; }
float tore(vec3 p,float R,float r){ return length(vec2(length(p.xy)-R,p.z))-r; }
float cyl(vec3 p,float r,float h,float e){ vec2 d=vec2(length(p.xz)-r,abs(p.y)-h)+e; return min(max(d.x,d.y),0.)+length(max(d,0.))-e; }
mat2 rot(float a){ float c=cos(a),s=sin(a); return mat2(c,-s,s,c); }
vec2 mi(vec2 a,vec2 b){ return a.x<b.x?a:b; }
`;
function shader(o) {
  var b = o.b || {}, coupe = b.coupe || '', barbe = { courte: 1, moyenne: 2, longue: 3 }[b.barbe] || 0, chauve = coupe === 'degarni';
  var D = '#define NU ' + f(o.nu ? 1 : 0) + '\n#define PEAU ' + v3(b.peau || '#f3cdb0') + '\n#define CHEV ' + v3(b.chev || '#4a3427') + '\n#define POIL ' + v3(b.poil || b.chev || '#4a3427') + '\n#define HABIT ' + v3(b.habit || '#5b6b8c') + '\n#define HABIT2 ' + v3(b.habit2 || '#f4efe4') + '\n#define IRIS ' + v3(b.yeux || '#5a3a22') + '\n#define COIFFE ' + v3(b.turban || '#efe6d2') + '\n#define AGE ' + f(b.age === undefined ? 0.3 : b.age) + '\n#define ENFANT ' + f(b.enfant ? 1 : 0) + '\n#define TOURNE ' + f(b.tourne === undefined ? 0.32 : b.tourne) + '\n#define PENCHE ' + f(b.penche || 0) + '\n#define SOURIRE ' + f(b.sourire === undefined ? 1 : b.sourire) + '\n';
  var cheveux = {
    court: 'float ha=q.y-q.z*.55; float co=smoothstep(.62,.98,abs(q.x)); float a1=ell(q-vec3(.03,.27,-.10),vec3(1.04,1.05,1.07))-mch-.05*fbm(vec3(q.x*2.6+q.y*2.,q.y*2.,q.z*2.6)); a1=si(a1,-(ha-.29+.62*co-.10*sin(q.x*2.4+.9)),.05); float a2=ell(q-vec3(.18,.92,.52),vec3(.70,.24,.36))-mch-.03*sin(q.x*9.+q.z*7.); a2=si(a2,-(ha-.20),.06); d=su(a1,a2,.16);',
    bataille: 'float t1=fbm(q*2.6+3.)*.55+abs(sin(q.x*5.+fbm(q*2.)*4.))*.07; d=si(ell(q-vec3(0,.34,-.14),vec3(1.10,1.10,1.10))-t1, -(q.y-q.z*.55-.22+.70*smoothstep(.62,1.0,abs(q.x))+.10*sin(q.x*8.+2.*q.y)), .08)*.7;',
    long: 'float ond=.05*sin(q.y*6.+q.x*3.); float a1=si(ell(q-vec3(0,.2,-.08),vec3(1.06,1.1,1.1))-mch,-(q.y*1.0-q.z*.66-.20+.75*smoothstep(.45,1.0,abs(q.x))-.22*(1.-smoothstep(.0,.5,abs(q.x)))*0.), .05); vec3 z1=vec3(abs(q.x)-ond,q.y,q.z); float a2=cone(z1,vec3(.86,.2,-.16),vec3(1.05,-1.75,-.12),.34,.36)-mch; float a3=ell(q-vec3(0,-.6,-.62),vec3(.98,1.4,.5))-mch; d=su(a1,su(a2,a3,.2),.14);',
    perruque: 'vec3 z1=vec3(abs(q.x),q.y,q.z); float bo=.09*sin(q.y*9.+3.*q.z)*sin(q.z*7.+q.x*5.); float a1=si(ell(q-vec3(0,.28,-.1),vec3(1.12,1.16,1.14))-bo-mch,-(q.y*1.0-q.z*.62-.20+.75*smoothstep(.45,1.0,abs(q.x))-.22*(1.-smoothstep(.0,.5,abs(q.x)))*0.), .06); float a2=cone(z1,vec3(.98,.35,-.1),vec3(1.12,-1.7,.12),.40,.44)-bo*1.4-mch; float a3=ell(q-vec3(0,-.5,-.62),vec3(1.1,1.5,.5))-bo; d=su(a1,su(a2,a3,.2),.18)*.85;',
    chignon: 'float ra=.05*exp(-q.x*q.x*60.); float a1=si(ell(q-vec3(0,.24,-.09),vec3(1.12,1.12,1.10))-mch-.05*sin(abs(q.x)*7.+q.y*3.)+ra,-(q.y-q.z*.60-.24+.95*smoothstep(.40,1.0,abs(q.x))), .06); float a2=ell(q-vec3(0,1.42,-.30),vec3(.42,.34,.40))-mch-.02*sin(atan(q.x,q.z+.3)*3.+q.y*16.); d=su(a1,a2,.05);',
    tresses: 'vec3 z1=vec3(abs(q.x),q.y,q.z); float a1=si(ell(q-vec3(0,.18,-.07),vec3(1.02,1.07,1.06))-mch,-(q.y*1.0-q.z*.62-.20+.75*smoothstep(.45,1.0,abs(q.x))-.22*(1.-smoothstep(.0,.5,abs(q.x)))*0.), .05); float a2=cone(z1,vec3(.92,-.2,-.05),vec3(.86,-1.75,.5),.2,.13)-.05*abs(sin(q.y*8.)); d=su(a1,a2,.1);',
    afro: 'float a1=si(ell(q-vec3(0,.36,-.16),vec3(1.24,1.16,1.18))-.09*fbm(q*7.)-.03*sin(q.x*26.)*sin(q.y*26.)*sin(q.z*26.),-(q.y-q.z*.55-.16+.80*smoothstep(.60,1.05,abs(q.x))),.07); d=a1*.8;',
    carre: 'vec3 z1=vec3(abs(q.x),q.y,q.z); float a1=si(ell(q-vec3(0,.2,-.08),vec3(1.07,1.1,1.1))-mch,-(q.y-q.z*.62-.16+.75*smoothstep(.45,1.0,abs(q.x))),.05); float a2=cone(z1,vec3(.92,.2,-.16),vec3(.98,-.62,-.02),.32,.28)-mch; float a3=ell(q-vec3(0,-.25,-.60),vec3(.98,.86,.48))-mch; d=su(a1,su(a2,a3,.2),.14);',
    degarni: 'float a1=ell(vec3(abs(q.x),q.y,q.z)-vec3(.84,.18,-.22),vec3(.26,.46,.56))-mch*1.6; float a2=ell(q-vec3(0,.05,-.72),vec3(.8,.55,.36))-mch; d=su(a1,a2,.2);'
  }[coupe] || '';
  var coiffe = {
    turban: 'float w=q.y*1.25+q.x*.42*sign(sin(q.y*2.+1.)); float pli=abs(sin((q.y+.30*q.x+.18*q.z)*11.))*.045; float a=ell(q-vec3(0,.72,-.08),vec3(1.16,.72,1.16))-pli; a=ss(a,ell(q-vec3(0,-.3,.12),vec3(1.0,.94,1.05)),.06); r=mi(r,vec2(a*.85,8.)); r=mi(r,vec2(ell(q-vec3(0,.72,1.06),vec3(.13,.16,.09)),9.));',
    nemes: 'float a=ell(q-vec3(0,.26,-.08),vec3(1.08,1.06,1.1)); a=si(a,-(q.y*1.-q.z*.6+.02),.05); vec3 z1=vec3(abs(q.x),q.y,q.z); float a2=boite(z1-vec3(1.06,-.72,-.1),vec3(.34-.16*(q.y+.7),1.15,.14),.1); float a4=boite(z1-vec3(.72,-1.62,.42),vec3(.24,.62,.08),.06); a=su(a,a2,.24); a=su(a,a4,.1)-.012*sin(q.y*26.+q.z*10.); r=mi(r,vec2(a*.85,8.)); float bd=max(abs(q.y-q.z*.6+.02-.06)-.07,abs(ell(q-vec3(0,.26,-.08),vec3(1.1,1.08,1.12)))-.03); r=mi(r,vec2(bd*.8,9.)); r=mi(r,vec2(cap(q,vec3(0,.72,1.0),vec3(0,.98,1.08),.07),9.));',
    voile: 'float a=ell(q-vec3(0,.16,-.12),vec3(1.16,1.18,1.16)); float a2=cone(q,vec3(0,-.5,-.25),vec3(0,-1.7,-.2),1.02,1.12); a=su(a,a2,.3)-.018*sin(q.x*9.+q.y*5.+2.*q.z); a=ss(a,ell(q-vec3(0,-.10,.95),vec3(.80,.92,1.0)),.08); r=mi(r,vec2(a*.8,8.));',
    fleurs: 'for(int i=0;i<4;i++){ float t=-.54+float(i)*.36; vec3 c=vec3(1.05*sin(t),1.02*cos(t)+.12,.42); vec3 z=q-c; float an=atan(z.y,z.x); float fl=ell(z,vec3(.23+.045*sin(an*5.),.23+.045*sin(an*5.),.12)); r=mi(r,vec2(fl*.6,13.)); r=mi(r,vec2(length(z-vec3(0,0,.12))-.065,9.)); }',
    laurier: 'for(int i=0;i<7;i++){ float t=.28+float(i)*.28; vec3 c=vec3(1.05*cos(t)*sign(q.x),.62+.12*sin(t),1.02*sin(t)-.05); vec3 z=q-c; z.xz*=rot(sign(q.x)*(t+.4)); z.xy*=rot(.5*sign(q.x)); r=mi(r,vec2(ell(z,vec3(.07,.09,.21)),12.)); }'
  }[b.coiffe] || '';
  var habit = {      // les vêtements sont des coques posées sur le torse (brut), découpées par un dessin vu de face
    chemise: 'float V=zz.x-.40*(p.y+2.95); float av=smoothstep(.0,.3,p.z); float ve=max(brut-.05,p.z>.1?-(V+.02):-1.); r=mi(r,vec2(ve*.7,6.)); r=mi(r,vec2(max(to-.0,V-.06)*.8,7.)); float cr=abs(p.x)-(.085+.05*clamp(-1.7-p.y,0.,1.)); r=mi(r,vec2(max(brut-.055,max(cr,max(p.y+1.72,-p.z)))*.6,13.)); r=mi(r,vec2(ell(p-vec3(0,-1.66,.60),vec3(.13,.11,.10)),13.)); float rv=max(brut-.10,max(-V+.0,V-.24+.35*max(0.,p.y+1.95))); rv=max(rv,-p.z+.05); r=mi(r,vec2((rv-.012)*.6,6.2)); vec3 k=zz-vec3(.27,-1.50,.44); k.xz*=rot(.55); k.xy*=rot(.55); k.yz*=rot(-.35); r=mi(r,vec2(boite(k,vec3(.20,.15,.03),.03),7.)); r=mi(r,vec2(tore((p-vec3(0,-1.42,-.02)).xzy,.52,.09),7.));',
    collerette: 'r=mi(r,vec2(brut*.8,6.)); float bo=length(vec2(p.x,fract(p.y*3.)/3.-.16)); r=mi(r,vec2(max(bo-.045,abs(brut)-.05)*.6,9.)); float an=atan(p.x,p.z+.05); float R=length(vec2(p.x,p.z+.05)); for(int i=0;i<3;i++){ float on=.055*sin(an*20.+float(i)*2.1); float a=max(abs(p.y+1.28+float(i)*.115-on+.16*(R-.6))-.035,abs(R-.74)-.37+.03*float(i)); r=mi(r,vec2((a-.012)*.5,7.)); }',
    jabot: 'float V=zz.x-.22*(p.y+3.7); r=mi(r,vec2(max(brut-.06,p.z>.1?-V:-1.)*.7,6.)); r=mi(r,vec2(to*.8,7.)); float on=.04*sin(p.x*20.+sin(p.y*7.)*1.6)+.045*sin(p.y*15.+p.x*2.); float a=ell(p-vec3(0,-1.98,.66),vec3(.30,.56,.20))-on; r=mi(r,vec2(a*.55,7.)); r=mi(r,vec2((cyl(p-vec3(0,-1.26,-.02),.54,.17,.06)-.018*sin(p.y*32.+.5*sin(atan(p.x,p.z)*5.)))*.7,7.)); float rv=max(brut-.13,max(-V,V-.20)); rv=max(rv,-p.z+.05); r=mi(r,vec2((rv-.015)*.6,6.2)); vec2 bb=vec2(zz.x-.62+.1*(p.y+2.),fract(p.y*3.2)/3.2-.16); r=mi(r,vec2(max(length(bb)-.045,abs(brut-.12)-.05)*.6,9.));',
    drape: 'r=mi(r,vec2(to*.8,6.)); float an=p.x*.78+p.y; float pl=.045*sin(an*19.+sin(p.x*3.)+2.*fbm(p*1.5)); float a=max(brut-.10-pl,abs(an+1.92)-.40+.1*sin(p.x*2.)); r=mi(r,vec2((a-.02)*.6,7.)); float a2=max(brut-.13-pl,abs(zz.x-.86)-.34); a2=max(a2,p.x); r=mi(r,vec2((a2-.02)*.6,7.));',
    bijou: 'r=mi(r,vec2(to*.8,6.)); float R=length(vec2(p.x*.92,(p.y+1.05)*.95)); for(int i=0;i<4;i++){ float RR=.62+float(i)*.125; float an=atan(p.x,p.y+1.05); float pe=max(abs(R-RR)-.052,abs(brut-.03)-.05)-.01*sin(an*34.); pe=max(pe,-p.z); r=mi(r,vec2(pe*.6,mod(float(i),2.)<.5?9.:14.)); }',
    rond: 'r=mi(r,vec2(to*.8,6.)); r=mi(r,vec2((tore((p-vec3(0,-1.40,-.02)).xzy,.56,.085)-.012*sin(atan(p.x,p.z)*70.)),7.)); float bo=length(vec2(p.x,fract(p.y*2.6)/2.6-.19)); r=mi(r,vec2(max(max(bo-.05,abs(brut)-.05),-p.z)*.6,9.));',
    nu: 'r=mi(r,vec2(to*.8,1.));'
  }[b.col || 'rond'];
  return BASE + D + `
vec3 tete(vec3 p){ p.y-=PENCHE*0.; p-=vec3(0,-.9,0); p.xz*=rot(-TOURNE*.55); p.xy*=rot(PENCHE); p+=vec3(0,-.9,0); return p; }
${o.decor || 'vec2 decor(vec3 p){ return vec2(1e3,0.); }'}
float crane(vec3 q){ vec3 z=vec3(abs(q.x),q.y,q.z);
  float d=ell(q-vec3(0,.16,-.06),vec3(1.0,.98,.98));
  d=su(d,ell(q-vec3(0,-.34,.12),vec3(.84,.62,.76)),.34);
  d=su(d,ell(z-vec3(.46,-.30,.50),vec3(.36,.30,.32)),.26);
  d=su(d,ell(q-vec3(0,-.78,.50),vec3(.24,.15,.20)),.24);
  return d; }
float barbeD(vec3 q,float m){ ${barbe ? `float L=${f([0, .05, .38, .95][barbe])}; float d=ell(q-vec3(0,-.62,.30),vec3(.80,.56,.66)); d=su(d,cone(q,vec3(0,-.80,.44),vec3(0,-.92-L,.60),.50,${f([0, .40, .36, .22][barbe])}),.3); vec3 z=vec3(abs(q.x),q.y,q.z); d=su(d,ell(z-vec3(.78,-.18,.10),vec3(.16,.42,.26)),.16); d=ss(d,ell(q-vec3(0,-.10,.98),vec3(.56,.32,.52)),.10); d=ss(d,ell(q-vec3(0,-.50,1.10),vec3(.22,.075,.40)),.05); return d-m;` : 'return 1e3;'} }
vec2 buste(vec3 p){
  vec3 q=tete(p), z=vec3(abs(q.x),q.y,q.z); vec2 r=vec2(1e3,0.);
  float gd=length(q-vec3(0,0,0));
  if(gd<3.2){
    float d=crane(q);
    // le nez
    float n=ell(q-vec3(0,-.16,1.00),vec3(.135-.02*ENFANT,.115,.13)); n=su(n,cone(q,vec3(0,.10,.92),vec3(0,-.12,.99),.05,.07),.10); d=su(d,n,.07);
    // les oreilles
    vec3 o=z-vec3(.97,-.04,-.02); o.xz*=rot(.45); float e=ell(o,vec3(.09,.26,.18)); e=ss(e,ell(o-vec3(.07,.02,.04),vec3(.06,.17,.10)),.04); d=su(d,e,.05);
    // la bouche
    float cb=.62*SOURIRE*q.x*q.x; vec3 b=q-vec3(0,-.52+cb,.90-.40*q.x*q.x); float lev=1e3; float cr=max(length(vec2(b.y,b.z))-.030,abs(q.x)-.27); d=ss(d,cr,.035); d=ss(d,ell(z-vec3(.30,-.465,.88),vec3(.045,.05,.06)),.05); float li=ell(b-vec3(0,-.075,.03),vec3(.15,.035,.05)); d=su(d,li,.06);
    // rides
    d+=AGE*(.012*smoothstep(.55,.9,AGE)*(sin(q.y*34.+q.x*2.)*smoothstep(.45,.6,q.y)*smoothstep(1.02,.85,q.y)*smoothstep(.3,.7,q.z)) + .03*exp(-pow((z.x-.36-.16*(-.25-z.y))*15.,2.))*smoothstep(-.62,-.45,z.y)*smoothstep(-.10,-.25,z.y));
    r=vec2(d,cr<.008?1.5:1.);
    // les yeux : des perles brillantes, à fleur de peau, et une petite paupière
    vec3 yc=vec3(.355,.075,.862); vec3 w=z-yc; w.xz*=rot(-.36); float oe=ell(w,vec3(.098,.138,.075)); r=mi(r,vec2(oe,3.));
    float ci=ell(w-vec3(.01,.02,-.012),vec3(.118,.142,.074)); ci=max(ci,-(w.y-.045-.5*w.x)); r=mi(r,vec2(ci,4.5));
    // les sourcils
    vec3 s=z-vec3(.37,.37,.93-.62*(z.x-.05)*(z.x-.05)); s.xy*=rot(-.02+.85*(z.x-.37)); float so=ell(s,vec3(.19,.042+.02*AGE,.06))-.022*fbm(q*vec3(16,30,16)); r=mi(r,vec2(so*.8,4.));
    ${b.lunettes ? 'vec3 lu=z-vec3(.35,.04,1.07); lu.xz*=rot(-.16); float g=tore(lu,.30,.022); g=min(g,cap(z,vec3(0,.10,1.12),vec3(.07,.09,1.11),.02)); g=min(g,cap(z,vec3(.64,.09,.98),vec3(.99,.10,.05),.018)); r=mi(r,vec2(g,10.));' : ''}
    ${b.moustache || barbe ? 'vec3 mo=z-vec3(.0,-.385,1.02); float mm=cone(z,vec3(.03,-.385,1.09),vec3(.33,-.46,.90),.085,.035)-.03*fbm(q*vec3(12,26,12)); r=mi(r,vec2(mm*.8,5.));' : ''}
    ${barbe ? 'float ba=barbeD(q,.07*fbm(vec3(q.x*5.,q.y*2.6,q.z*5.)+.4*sin(q.y*3.))+.014*sin(q.x*30.+3.*sin(q.y*5.))); r=mi(r,vec2(ba*.72,5.));' : ''}
    ${cheveux ? 'float mch=.05*fbm(vec3(q.x*6.,q.y*3.,q.z*6.))+.009*sin(q.x*34.+5.*sin(q.y*3.+q.z*3.)); float dh=1e3; { float d; ' + cheveux + ' dh=d; } r=mi(r,vec2(dh*.8,4.));' : ''}
    { ${coiffe} }
  }
  // le cou et le corps
  float co=cone(p,vec3(0,-.75,-.08),vec3(0,-1.62,-.14),.42-.06*ENFANT,.52); if(co<r.x+.1){ r=mi(r,vec2(su(r.x,co,r.y<1.3?.12:.001),r.y<1.3&&r.x<co?r.y:1.)); }
  p.y=(p.y+.72)*1.16-.9; p.xz*=1.16; float ep=.03*fbm(p*2.2)+.03*sin(p.x*5.+3.*fbm(p*1.6))*smoothstep(-1.6,-2.4,p.y); vec3 zz=vec3(abs(p.x),p.y,p.z);
  float to=ell(p-vec3(0,-2.62,-.10),vec3(1.30-.20*ENFANT,1.16,.84)); to=su(to,ell(zz-vec3(.96-.14*ENFANT,-2.16,-.12),vec3(.50,.50,.48)),.40); to=su(to,cone(zz,vec3(1.22-.18*ENFANT,-2.4,-.08),vec3(1.40-.18*ENFANT,-4.2,.08),.42,.40),.22)-ep; to=su(to,ell(p-vec3(0,-3.9,-.08),vec3(1.22,1.5,.86)),.3); float brut=to; to=ss(to,ell(p-vec3(0,-1.16,.06),vec3(.56,.46,.54)),.06);
  { ${habit} }
  return r; }
vec2 map(vec3 p){ vec2 r=buste(p); return mi(r,decor(p)); }
vec3 nor(vec3 p){ vec2 e=vec2(.0016,-.0016); return normalize(e.xyy*map(p+e.xyy).x+e.yyx*map(p+e.yyx).x+e.yxy*map(p+e.yxy).x+e.xxx*map(p+e.xxx).x); }
float ombre(vec3 o,vec3 d){ float r=1.,t=.05; for(int i=0;i<36;i++){ float h=map(o+d*t).x; r=min(r,9.*h/t); t+=clamp(h,.03,.35); if(r<.01||t>7.) break; } return clamp(r,0.,1.); }
float occ(vec3 p,vec3 n){ float s=0.,k=1.; for(int i=1;i<=5;i++){ float h=.05*float(i)*float(i)*.55; s+=(h-map(p+n*h).x)*k; k*=.72; } return clamp(1.-1.5*s,0.,1.); }
vec3 fondc(vec2 u){ vec3 c=mix(${v3(o.fond ? o.fond[1] : '#8fb0c4')},${v3(o.fond ? o.fond[0] : '#3f5f86')},smoothstep(-.7,.8,u.y)); c+=${v3(o.lumiere ? o.lumiere[1] : '#ffe0b0')}*.35*exp(-dot(u-vec2(.45,.25),u-vec2(.45,.25))*2.6);
  ${o.peindre || ''} return c; }
struct Mat{ vec3 c; float br; float ru; float sss; vec3 em; };
Mat matiere(float m,vec3 p,inout vec3 n){ Mat a; a.c=vec3(.5); a.br=.2; a.ru=24.; a.sss=0.; a.em=vec3(0); vec3 q=tete(p); vec3 z=vec3(abs(q.x),q.y,q.z);
  if(m<1.3){ a.c=PEAU; float jo=1.15*exp(-dot(z-vec3(.60,-.24,.78),z-vec3(.60,-.24,.78))*13.)+.8*exp(-dot(q-vec3(0,-.22,1.12),q-vec3(0,-.22,1.12))*40.)+.5*exp(-dot(z-vec3(1.,0,0),z-vec3(1.,0,0))*7.); a.c=mix(a.c,a.c*vec3(1.12,.62,.55),clamp(jo*.85,0.,.85)); a.c*=.93+.14*fbm(q*7.); a.c*=1.-.06*bruit(q*60.); a.br=.32; a.ru=20.; a.sss=1.; if(m>1.1) a.c*=vec3(.94,.84,.82); }
  else if(m<1.6){ a.c=PEAU*vec3(.35,.12,.10); a.br=.1; }
  else if(m<2.5){ a.c=mix(PEAU,vec3(.62,.13,.11),.52); a.br=.5; a.ru=34.; a.sss=.6; }
  else if(m<3.5){ vec3 w=z-vec3(.355,.075,.862); a.c=mix(IRIS*.55,vec3(.008,.006,.006),smoothstep(.075,.035,length((w.xy-vec2(0,-.02))*vec2(1.25,.9)))); float sg=sign(q.x); vec2 e1=vec2(w.x*sg+.028,w.y-.055), e2=vec2(w.x*sg-.030,w.y+.055); a.em=vec3(1.7)*smoothstep(.034,.024,length(e1))+vec3(.5)*smoothstep(.018,.010,length(e2)); a.br=1.; a.ru=160.; }
  else if(m<5.6){ a.c=m>4.4&&m<4.6?vec3(.02,.014,.012):(m<4.4?CHEV:POIL); float br=bruit(vec3(q.x*46.+6.*sin(q.y*3.),q.y*5.,q.z*46.)); float br2=bruit(vec3(q.x*110.+9.*sin(q.y*4.),q.y*9.,q.z*110.)); a.c*=.55+.75*br+.35*br2; n=normalize(n+.55*vec3(br-.5,.15*(br2-.5),br2-.5)); a.br=.42; a.ru=26.; a.sss=.15; if(m>4.4&&m<4.6) a.br=.1; }
  else if(m<6.5){ a.c=HABIT*(m>6.1?1.25:1.); float t=sin(p.x*150.)*sin(p.y*150.+p.z*60.); a.c*=.90+.10*t+.12*fbm(p*5.); a.br=.10; a.ru=9.; }
  else if(m<7.5){ a.c=HABIT2; a.c*=.94+.06*sin(p.x*130.)*sin(p.y*130.); a.br=.1; a.ru=10.; a.sss=.25; }
  else if(m<8.5){ a.c=COIFFE; ${b.coiffe === 'nemes' ? 'a.c=mix(a.c,vec3(.035,.12,.34),smoothstep(-.2,.2,sin(q.y*17.+abs(q.x)*4.)));' : ''} a.c*=.9+.12*fbm(q*9.)+.05*sin(q.x*120.)*sin(q.y*120.); a.br=.12; a.ru=10.; a.sss=.2; }
  else if(m<9.5){ a.c=vec3(.83,.53,.12); a.br=1.5; a.ru=46.; }
  else if(m<10.5){ a.c=vec3(.09,.06,.045); a.br=.9; a.ru=70.; }
  else if(m<12.5){ a.c=vec3(.13,.27,.06)*(.7+.6*bruit(p*14.)); a.br=.35; a.ru=30.; a.sss=.3; }
  else if(m<13.5){ a.c=${v3(b.cravate || '#33415f')}; a.c*=.85+.2*sin((p.x+p.y)*46.); a.br=.3; a.ru=22.; }
  else if(m<14.5){ a.c=vec3(.03,.30,.29); a.br=.9; a.ru=60.; }
  ${o.mats || ''}
  return a; }
vec3 couleur(vec2 u){
  vec3 ro=vec3(${f(o.cam ? o.cam[0] : 0)},${f(o.cam ? o.cam[1] : -.35)},${f(o.cam ? o.cam[2] : 9.4)}), ta=vec3(${f(o.vise ? o.vise[0] : .98)},${f(o.vise ? o.vise[1] : -.42)},0.); vec3 w=normalize(ta-ro),s=normalize(cross(w,vec3(0,1,0))),v=cross(s,w); vec3 rd=normalize(u.x*s+u.y*v+${f(o.zoom || 3.05)}*w);
  float t=5.; vec2 h=vec2(0); bool vu=false; for(int i=0;i<150;i++){ h=map(ro+rd*t); if(h.x<.0011*t*.4){ vu=true; break; } t+=h.x*.82; if(t>17.) break; }
  vec3 bg=fondc(u); if(!vu) return NU>.5?vec3(-1.):bg;
  vec3 p=ro+rd*t,n=nor(p); Mat a=matiere(h.y,p,n); vec3 L=normalize(vec3(-.62,.78,.86)), R=normalize(vec3(.86,.35,-.72)), F=normalize(vec3(.75,.05,.8));
  float o=occ(p,n), sh=ombre(p+n*.012,L), nl=dot(n,L); vec3 KC=${v3(o.lumiere ? o.lumiere[0] : '#fff0dc')}*2.05, RC=${v3(o.lumiere ? o.lumiere[1] : '#ffdca8')};
  float wrap=clamp((nl+.42)/1.42,0.,1.); vec3 dif=mix(vec3(clamp(nl,0.,1.)),pow(vec3(wrap),vec3(1.,1.45,1.7)),a.sss*.75)*mix(vec3(sh),pow(vec3(sh),vec3(.55,.95,1.05)),a.sss);
  vec3 amb=mix(bg*.55+vec3(.05),vec3(.62,.68,.78),.5+.5*n.y)*.62*o; float ff=clamp(dot(n,F),0.,1.); vec3 c=a.c*(KC*dif*(.55+.45*o)+amb+RC*.34*ff*o);
  vec3 H=normalize(L-rd); float sp=pow(clamp(dot(n,H),0.,1.),a.ru)*a.br; c+=sp*KC*sh*.42; vec3 H2=normalize(F-rd); c+=pow(clamp(dot(n,H2),0.,1.),a.ru*1.5)*a.br*.20*vec3(1.);
  float fr=pow(clamp(1.+dot(n,rd),0.,1.),2.6); c+=RC*fr*clamp(dot(n,R)*.7+.45,0.,1.)*1.25*o*(.35+a.c*1.4); if(h.y>8.6&&h.y<9.5){ vec3 re=reflect(rd,n); c+=a.c*(.55*smoothstep(-.1,.7,re.y)+.7*smoothstep(.55,.9,re.x)); }
  c+=a.em; return c; }
void main(){ float al=0.; vec3 c=vec3(0); vec2 px=gl_FragCoord.xy+coin; for(int j=0;j<2;j++) for(int i=0;i<2;i++){ vec2 u=(2.*(px-.5+vec2(float(i)*.5+.25,float(j)*.5+.25))-taille)/taille.y; vec3 k=couleur(u); if(k.x<-.5) continue; al+=.25; k=k*(2.51*k+.03)/(k*(2.43*k+.59)+.14); c+=k*.25; } if(al>.01) c/=al; vec2 u=(2.*px-taille)/taille.y; c=pow(clamp(c,0.,1.),vec3(1./2.2)); c+=(h1(vec3(px,1.))-.5)*.012; gl_FragColor=vec4(c*al,al); }`;
}
async function rendre(page, o, taille) {
  return page.evaluate(async function (a) {
    var T = a.taille, P = 64, g = document.createElement('canvas'); g.width = g.height = P; var gl = g.getContext('webgl', { preserveDrawingBuffer: true, premultipliedAlpha: true, alpha: true, antialias: false }), pr = gl.createProgram();
    [[gl.VERTEX_SHADER, 'attribute vec2 a;void main(){gl_Position=vec4(a,0.,1.);}'], [gl.FRAGMENT_SHADER, a.code]].forEach(function (s) { var x = gl.createShader(s[0]); gl.shaderSource(x, s[1]); gl.compileShader(x); if (!gl.getShaderParameter(x, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(x).slice(0, 600)); gl.attachShader(pr, x); });
    gl.linkProgram(pr); gl.useProgram(pr); var b = gl.createBuffer(); gl.bindBuffer(gl.ARRAY_BUFFER, b); gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW); var l = gl.getAttribLocation(pr, 'a'); gl.enableVertexAttribArray(l); gl.vertexAttribPointer(l, 2, gl.FLOAT, false, 0, 0);
    var c = document.createElement('canvas'); c.width = c.height = T; var x = c.getContext('2d'); gl.uniform2f(gl.getUniformLocation(pr, 'taille'), T, T); var co = gl.getUniformLocation(pr, 'coin');
    for (var j = 0; j < T; j += P) for (var i = 0; i < T; i += P) { gl.uniform2f(co, i, j); gl.drawArrays(gl.TRIANGLES, 0, 3); gl.finish(); x.drawImage(g, i, T - P - j); }
    return c.toDataURL(a.nu ? 'image/png' : 'image/webp', 0.9).split(',')[1];
  }, { code: shader(o), taille: taille || 512, nu: o.nu });
}
module.exports = { rendre: rendre, shader: shader, v3: v3 };
if (require.main === module) (async function () {      // un essai : node cartes/outils/sculpture.js sortie.webp '{"b":{…}}' [taille]
  var n = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await n.newPage(), d = Date.now();
  try { require('fs').writeFileSync(process.argv[2], await rendre(p, JSON.parse(process.argv[3]), +process.argv[4] || 512), 'base64'); console.log(Date.now() - d, 'ms'); } catch (e) { console.log(e.message.slice(0, 900)); } await n.close();
})();
