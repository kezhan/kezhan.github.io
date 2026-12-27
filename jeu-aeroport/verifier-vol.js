// node jeu-aeroport/verifier-vol.js : le vol se tient-il ? L'équilibre, le décollage face au vent, le plané, le décrochage, sans dessin.
'use strict';
import('./physique.js').then(P => {
  let n = 0, ko = 0; const dit = (ok, t) => { n++; if (!ok) { ko++; console.log('✗ ' + t); } }, plat = () => 0, oui = () => true, dt = 1 / 60, sans = { x: 0, z: 0 };
  const decolle = w => { const e = P.neuf({ v: w.z }); let t = 0; while (e.sol && t < 90) { P.pas(e, { gaz: 1, sx: 0, sy: 0 }, w, dt, { seul: true, protege: true }, plat, oui); t += dt; } return { d: e.roule, v: e.v, t }; };
  const calme = decolle(sans), face = decolle({ x: 0, z: 10 }), dos = decolle({ x: 0, z: -10 }); console.log('roulage (m) : calme %d, face %d, dos %d ; vitesse d’air %d km/h', calme.d | 0, face.d | 0, dos.d | 0, calme.v * 3.6 | 0);
  dit(face.d < calme.d * .6 && dos.d > calme.d * 1.5 && dos.d < 600, 'le vent change le roulage'); dit(Math.abs(face.v - dos.v) < 1.5, 'même vitesse d’air au décollage');
  const vol = (o, m, s, w, opt, f) => { const e = P.neuf(Object.assign({ sol: false, y: 500, v: 50 }, o)); for (let t = 0; t < s; t += dt) { P.pas(e, m, w || sans, dt, Object.assign({ protege: true }, opt), plat, oui); if (f) f(e, t); } return e; };
  let e = vol({}, { gaz: .8, sx: 0, sy: 0 }, 60); dit(Math.abs(e.y - 500) < 12 && Math.abs(e.L - P.G) < .1, 'tout droit, la portance égale le poids : ' + e.y); console.log('croisière à 80 % des gaz : %d km/h', e.v * 3.6 | 0);
  e = vol({}, { gaz: 1, sx: 0, sy: 1 }, 20); dit(e.y > 580, 'il monte : ' + e.y); e = vol({}, { gaz: .9, sx: 1, sy: 0 }, 5); dit(e.cap > .5 && e.x > 0, 'à droite, il tourne à droite'); e = vol({}, { gaz: .9, sx: -1, sy: 0 }, 5); dit(e.cap < -.5, 'à gauche'); dit(e.L > P.G * 1.2, 'incliné, l’aile doit porter plus');
  e = vol({ v: 42 }, { gaz: 0, sx: 0, sy: 0 }, 40, sans, { moteur: false }); const f = -e.z / (500 - e.y); console.log('plané : finesse %s', f.toFixed(1)); dit(f > 8.5 && f < 10, 'finesse ' + f);
  const pl = s => { const x = vol({ v: 38, y: 2000 }, { gaz: 0, sx: 0, sy: s }, 150, sans, { moteur: false }); return -x.z / (2000 - x.y); }; dit(pl(1) < pl(0) - .5, 'tirer ne fait pas planer plus loin');
  let max = 0; vol({ v: 45 }, { gaz: 0, sx: 0, sy: .5 }, 60, sans, { moteur: false }, x => { max = Math.max(max, x.y + x.v * x.v / 2 / P.G); }); dit(max <= 500 + 45 * 45 / 2 / P.G + 1, 'sans moteur, l’énergie ne monte pas : ' + max);
  let d = 0; e = vol({ v: 40 }, { gaz: 0, sx: 0, sy: 1 }, 25, sans, { moteur: false, protege: false }, x => { if (x.decroche) d++; }); dit(d > 0, 'trop cabré, il décroche'); const av = e.y; for (let i = 0; i < 400; i++) P.pas(e, { gaz: 1, sx: 0, sy: -.6 }, sans, dt, { protege: false }, plat, oui); dit(!e.decroche && e.v > 30, 'nez baissé, il revole : ' + e.v + ' ' + (av - e.y)); 
  d = 0; vol({ v: 40 }, { gaz: 0, sx: 0, sy: 1 }, 25, sans, { moteur: false }, x => { if (x.decroche) d++; }); dit(!d, 'protégé, il ne décroche pas');
  const a = vol({}, { gaz: .8, sx: 0, sy: 0 }, 30), b = vol({}, { gaz: .8, sx: 0, sy: 0 }, 30, { x: 5, z: 0 }); dit(Math.abs(b.x - a.x - 150) < 1, 'le vent de côté emporte : ' + (b.x - a.x));
  for (let i = 0; i < 300; i++) { const x = P.neuf({ sol: false, y: 300, v: 20 + Math.random() * 60, pente: Math.random() - .5 }); for (let k = 0; k < 900; k++) P.pas(x, { gaz: Math.random(), sx: Math.random() * 2 - 1, sy: Math.random() * 2 - 1 }, { x: 3, z: 4 }, .03, { protege: i % 2 === 0, moteur: i % 3 > 0 }, plat, oui); dit(isFinite(x.x + x.y + x.z + x.v) && x.v < 130, 'valeurs folles'); }
  console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
