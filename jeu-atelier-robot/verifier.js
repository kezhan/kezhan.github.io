// node jeu-atelier-robot/verifier.js : chaque défi a une solution que la simulation réussit (sur tous ses tapis, et dans le miroir) ; le texte Python affiché dit la même chose que les blocs :
// un deuxième lecteur, écrit à part, lit seulement le texte et doit faire rouler le robot au même endroit, au même moment. Et python3, s'il est là, relit chaque texte.
'use strict';
const fs = require('fs'), path = require('path'), S = require('./sim.js'), P = require('./python.js'), D = require('./defis.js'); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v && ko++ < 30) console.log('✗ ' + t); };
const pres = (a, b, e) => Math.abs(a - b) <= (e || 1e-6);

/* ---------- la physique, refaite à la main ---------- */
const plat = { l: 1000, h: 1000, depart: [500, 500, 0] }, va = (r, p, t) => S.executer(r, t || plat, P.numeroter(p)), PI = 3.141592653589793;
for (const d of [4, 5.6, 8]) for (const e of [12, 16]) {
  let q = va({ d, e }, [{ t: 'A', n: 3 }]); ok(pres(q.x, 500 + PI * d * 3) && pres(q.y, 500) && pres(q.g, 3) && pres(q.d, 3), 'trois tours de roue de ' + d);
  q = va({ d, e }, [{ t: 'V', c: 'D', a: 90 }]); ok(pres(q.a, 90) && pres(q.x, 500) && pres(q.g, e / (4 * d)) && pres(q.d, -e / (4 * d)), 'quart de tour ' + d + ' ' + e);
  q = va({ d, e }, [{ t: 'P', c: 'G', n: 1 }]); ok(pres(q.a, -360 * d / e), 'pivoter d’un tour de roue');
  const R = e / 2 * 90 / 30, v = PI * d * 0.9, demi = PI * R / v; q = va({ d, e }, [{ t: 'M', g: 60, d: 30 }, { t: 'W', s: demi }]); ok(pres(q.x, 500, 0.01) && pres(q.y, 500 + 2 * R, 0.01) && pres(q.a, 180, 0.01), 'demi-rond de rayon ' + R + ' : ' + q.x + ' ' + q.y);
  q = va({ d, e }, [{ t: 'M', g: 50, d: 50 }, { t: 'W', s: 2.5 }]); ok(pres(q.x, 500 + PI * d * 2.5), 'vitesse');
}
{ const e = new S.Etat({ d: 4, e: 12 }, { l: 200, h: 200, depart: [50, 100, 0], murs: [[90, 0, 90, 200]], plots: [[70, 150, 5]] }); ok(pres(e.distance(), 40 - 6.4), 'écho sur un mur ' + e.distance()); e.a = 45; ok(pres(e.distance(), Math.SQRT2 * 40 - 6.4, 1e-6), 'écho en biais'); e.x = 70; e.a = 90; ok(pres(e.distance(), 45 - 6.4), 'écho sur un cône'); e.a = 180; ok(e.distance() === 100, 'rien devant'); }

/* ---------- un deuxième lecteur : il ne connaît que le texte ---------- */
function lire(texte) {
  const L = texte.replace(/\n$/, '').split('\n').map(t => ({ p: /^ */.exec(t)[0].length, t: t.trim() })); let i = 0;
  const cond = t => { let m; if ((m = /^(not )?contact\(\)$/.exec(t))) return e => e.touche === !m[1]; if ((m = /^couleur\(\) (==|!=) "(noir|blanc|rouge|vert)"$/.exec(t))) return e => (e.couleur() === m[2]) === (m[1] === '=='); if ((m = /^distance\(\) (<|>) (\d+)$/.exec(t))) return e => m[1] === '<' ? e.distance() < +m[2] : e.distance() > +m[2]; throw new Error('question inconnue : ' + t); };
  function bloc(p) {
    const l = []; while (i < L.length && L[i].p === p) {
      const t = L[i++].t; let m;
      if ((m = /^(avance|recule|gauche|droite|pivote_gauche|pivote_droite|attends)\((\d+(\.\d+)?)\)$/.exec(t))) l.push([m[1], +m[2]]); else if ((m = /^moteurs\((-?\d+), (-?\d+)\)$/.exec(t))) l.push(['moteurs', +m[1], +m[2]]); else if (t === 'stop()') l.push(['stop']); else if (t === 'pass') l.push(['pass']);
      else if ((m = /^for i in range\((\d+)\):$/.exec(t))) l.push(['for', +m[1], bloc(p + 4)]); else if (t === 'while True:') l.push(['toujours', bloc(p + 4)]); else if ((m = /^while (.+):$/.exec(t))) l.push(['while', cond(m[1]), bloc(p + 4)]);
      else if ((m = /^if (.+):$/.exec(t))) { const a = bloc(p + 4); let b = []; if (L[i] && L[i].p === p && L[i].t === 'else:') { i++; b = bloc(p + 4); } l.push(['if', cond(m[1]), a, b]); } else throw new Error('ligne inconnue : ' + t);
    } if (!l.length) throw new Error('bloc vide'); return l;
  }
  const r = bloc(0); if (i !== L.length) throw new Error('décalage à la ligne ' + (i + 1)); return r;
}
function* jouer(e, l) {
  for (const o of l) {
    if (e.fin) return; const q = o[1], pi = q / 360 * e.r.e / e.r.d; let t = e.t;
    switch (o[0]) {
      case 'avance': yield* e.tourner(1, 1, q); break; case 'recule': yield* e.tourner(-1, -1, q); break; case 'droite': yield* e.tourner(1, -1, pi); break; case 'gauche': yield* e.tourner(-1, 1, pi); break; case 'pivote_droite': yield* e.tourner(1, -1, q); break; case 'pivote_gauche': yield* e.tourner(-1, 1, q); break;
      case 'moteurs': e.vg = q; e.vd = o[2]; break; case 'attends': yield* e.attendre(q); break; case 'stop': e.vg = e.vd = 0; break;
      case 'for': for (let k = 0; k < q && !e.fin; k++) yield* jouer(e, o[2]); break; case 'if': yield* jouer(e, q(e) ? o[2] : o[3]); break;
      case 'toujours': while (!e.fin) { t = e.t; yield* jouer(e, q); if (!e.fin && e.arrive()) e.fin = 'but'; else if (!e.fin && e.t === t) { yield* e.pas(); if (e.arrive()) e.fin = 'but'; } } break;
      case 'while': while (!e.fin && q(e)) { t = e.t; yield* jouer(e, o[2]); if (!e.fin && e.t === t) yield* e.pas(); } break;
    }
  }
}
const TEXTES = []; let compares = 0;
function pareil(robot, tapis, prog, nom) {
  const t = P.texte(prog); TEXTES.push(t); let l; try { l = lire(t); } catch (x) { ok(false, nom + ' : ' + x.message + '\n' + t); return; } const a = new S.Etat(robot, tapis), b = new S.Etat(robot, tapis), A = S.derouler(a, prog), B = jouer(b, l); let k = 0, x, y;
  do { x = A.next(); y = B.next(); k++; if (x.done || y.done) break; if (k % 25 === 0 && !(pres(a.x, b.x) && pres(a.y, b.y) && pres(a.a, b.a))) return ok(false, nom + ' : le texte et les blocs se séparent à ' + a.t.toFixed(2) + ' s'); } while (k < 20000);
  ok(x.done === y.done && pres(a.x, b.x) && pres(a.y, b.y) && pres(a.a, b.a) && pres(a.t, b.t) && (a.fin === b.fin || a.fin === 'fini' && !b.fin), nom + ' : le texte ne finit pas comme les blocs ' + a.fin + ' ' + b.fin); compares++;
  // chaque ligne sait de quel bloc elle vient, chaque bloc a sa ligne et ses mots
  const e = P.ecrire(prog); ok(e.map(z => '    '.repeat(z.p) + z.t).join('\n') + '\n' === t, nom); P.parcourir(prog, b => { ok(e.some(z => z.id === b.id), nom + ' : bloc sans ligne'); ok(P.mots(b) && !/undefined|NaN/.test(P.mots(b)), nom + ' : bloc sans mots'); });
}

/* ---------- les défis ---------- */
const plein = d => Object.assign({}, d.robot, d.monte ? { [d.monte]: true } : {}), types = p => { const s = new Set(); P.parcourir(p, b => s.add(b.t === 'V' ? b.c : b.t)); return s; };
const nu = p => { const l = []; P.parcourir(p, b => { const q = P.copie(b); delete q.id; if (q.c instanceof Array) q.c = 0; if (q.s) q.s = 0; l.push(JSON.stringify(q)); }); return l; };
for (const d of D.liste) {
  const N = (d.autres || []).length + 1, t0 = d.id + ' « ' + d.nom + ' »'; ok(/^[4]$|^7$/.test(String(d.serie)) && d.niv >= 3 && d.niv <= 12, t0);
  ok([d.dit, d.aide, d.idee, d.loin].every(t => t && !/ [,.]|\.\.\.|['"]|undefined/.test(t)) && d.dit.length < 170 && d.aide.length < 150 && d.idee.length < 110 && d.loin.length < 260, t0 + ' : textes ' + [d.dit, d.aide, d.idee, d.loin].map(t => t && t.length));
  for (const sens of [0, 1]) {
    const tp = i => sens ? D.miroirTapis(D.tapisDe(d, i)) : D.tapisDe(d, i), pr = p => P.numeroter(sens ? P.miroir(p) : p), nom = t0 + (sens ? ' (miroir)' : '');
    if (d.genre === 'prevoir') {
      ok(d.essais.length >= 2, nom); const ch = d.essais.map((e, i) => { const q = S.executer(plein(d), tp(i), pr(e)); ok(/fini|but/.test(q.fin) && S.longueur(q.chemin) > 15, nom + ' essai ' + i + ' : ' + q.fin); pareil(plein(d), tp(i), pr(e), nom); return q.chemin; });
      const T = Math.min(d.tapis.l, d.tapis.h * 1.5); ch.forEach((c, i) => {
        ok(S.comparer(c, c, T).ok, nom + ' : le bon trait est accepté'); const trembl = S.regulier(c, 40).map((p, k) => [p[0] + 2.5 * Math.sin(k * 2.1), p[1] + 2.5 * Math.cos(k * 1.7)]); ok(S.comparer(trembl, c, T).ok, nom + ' : un trait qui tremble est accepté');
        ok(!S.comparer([c[0], [c[0][0] - 12, c[0][1]]], c, T).ok, nom + ' : un trait à l’envers est refusé'); const h = c.map(p => [p[0], 2 * c[0][1] - p[1]]); if (Math.max(...c.map(p => Math.abs(p[1] - c[0][1]))) > 14) ok(!S.comparer(h, c, T).ok, nom + ' essai ' + i + ' : virage du mauvais côté refusé ' + JSON.stringify(S.comparer(h, c, T)));
        ok(!S.comparer(S.regulier(c, 60).slice(0, 30), c, T).ok, nom + ' essai ' + i + ' : la moitié du chemin est refusée');
      }); continue;
    }
    const sol = pr(d.sol), rob = Object.assign(plein(d), d.solRobot);
    for (let i = 0; i < N; i++) { const q = S.executer(rob, tp(i), sol); ok(q.gagne && q.t < 45, nom + ' tapis ' + i + ' : la solution rate (' + S.cause(q, tp(i)) + ', ' + q.t.toFixed(1) + ' s)'); pareil(rob, tp(i), sol, nom); }
    ok(!S.executer(rob, tp(0), []).gagne || d.id === 'x', nom + ' : gagné sans rien faire');
    if (d.prog && d.prog.length) { const dep = pr(d.prog); let gagne = true; for (let i = 0; i < N; i++) { const q = S.executer(plein(d), tp(i), dep); gagne = gagne && q.gagne; } ok(!gagne, nom + ' : le programme de départ gagne déjà'); pareil(plein(d), tp(0), dep, nom + ' départ'); }
  }
  if (d.genre === 'prevoir') continue;
  if (d.cmd && !d.fixe) { ok(P.compter(d.sol) <= d.max, t0 + ' : trop de blocs'); const deja = types(d.prog || []); for (const x of types(d.sol)) ok(d.cmd.includes(x) || deja.has(x), t0 + ' : bloc ' + x + ' pas proposé'); }
  if (d.simple && d.genre !== 'monter') P.parcourir(P.numeroter(d.sol), b => ok(!(b.t === 'A' && b.n !== 1) && !(b.t === 'V' && b.a !== 90), t0 + ' : un nombre à régler dans un défi en images'));
  if (d.genre === 'monter') ok(nu(d.prog).join() === nu(d.sol).join(), t0 + ' : seul le robot change');
  if (d.genre === 'reparer') {      // un seul réglage sépare l'erreur de la solution
    const a = nu(d.prog), b = nu(d.sol), rob = d.solRobot ? Object.keys(d.solRobot).length : 0; let ec; if (a.length === b.length) ec = a.filter((x, i) => x !== b[i]).length + rob; else ec = Math.abs(a.length - b.length) + rob; ok(ec === 1, t0 + ' : ' + ec + ' réglages à changer');
    ok(d.pourquoi && d.pourquoi.r.length === 3 && d.pourquoi.r.every(x => x.length === 3 && x[0].length < 45 && x[2].length < 120), t0 + ' : la question de l’ingénieur');
  }
  if (d.monte) ok(!D.tapisDe(d, 0)[d.monte] && !d.robot[d.monte], t0 + ' : le capteur est déjà monté');
}
ok(new Set(D.liste.map(d => d.id)).size === D.liste.length && D.liste.length >= 30, 'des défis, sans doublon : ' + D.liste.length);
ok(D.miroirMots('à gauche puis à droite') === 'à droite puis à gauche', 'les mots du miroir');

/* ---------- des programmes au hasard : tous les blocs, toutes les valeurs, blocs vides compris ---------- */
let g = 7; const h = k => { g = (g * 1103515245 + 12345) % 2147483648; return Math.floor(g / 2147483648 * k); }, un = l => l[h(l.length)];
const q = () => un([{ q: 'couleur', v: un(P.COULEURS), non: h(2) === 1 }, { q: 'distance', op: un(['<', '>']), v: 5 * (1 + h(10)) }, { q: 'contact', non: h(2) === 1 }]), hasard = p => { const l = []; for (let i = h(4); i >= 0; i--) { const t = un(p ? 'ARVPMWSJBTQI'.split('') : 'ARVPMWSJ'.split('')), b = { t }; if ('ARP'.includes(t)) b.n = (1 + h(8)) / 2; if ('VP'.includes(t)) b.c = un(['G', 'D']); if (t === 'V') b.a = un([30, 45, 60, 90, 120, 144]); if (t === 'M') { b.g = 10 * (h(21) - 10); b.d = 10 * (h(21) - 10); } if (t === 'W') b.s = (1 + h(8)) / 2; if ('JQI'.includes(t)) b.k = q(); if (t === 'B') b.n = 2 + h(4); if ('BTQI'.includes(t)) b.c = h(5) ? hasard(p - 1) : []; if (t === 'I' && h(2)) b.s = h(4) ? hasard(p - 1) : []; l.push(b); } return l; };
for (let i = 0; i < 500; i++) { const d = un(D.liste); pareil({ d: un([4, 8]), e: un([12, 16]), contact: h(2) === 1 }, D.tapisDe(d, 0), P.numeroter(hasard(2)), 'programme au hasard ' + i); }

/* ---------- le vrai Python relit tout ---------- */
const py = require('child_process').spawnSync('python3', ['-I', '-c', 'import ast,json,sys\nfor t in json.load(sys.stdin): ast.parse(t)'], { input: JSON.stringify(TEXTES), encoding: 'utf8' }); if (py.error) console.log('· python3 absent : syntaxe relue par notre lecteur seulement'); else ok(py.status === 0, 'python3 refuse un texte : ' + String(py.stderr).slice(-300));

/* ---------- les fiches ---------- */
if (fs.existsSync(path.join(__dirname, 'fiches.js'))) { const F = require('./fiches.js'); D.liste.forEach(d => { if (d.fiche) ok(F.liste[d.fiche - 1], d.id + ' : fiche ' + d.fiche); }); F.liste.forEach((f, i) => { ok(f.titre && f.faire.length >= 2 && f.materiel && f.question && f.astuce, 'fiche ' + (i + 1)); if (f.prog) { const p = P.numeroter(f.prog); lire(P.texte(p)); n++; } ok(D.liste.some(d => d.fiche === i + 1), 'fiche ' + (i + 1) + ' : aucun défi n’y mène'); }); } else ok(false, 'les fiches manquent');
console.log(ko ? ko + ' erreur(s) sur ' + n : 'Tout est bon : ' + n + ' contrôles, ' + D.liste.length + ' défis, ' + compares + ' programmes comparés avec leur texte Python' + (py.error ? '.' : ', relus par python3.')); process.exit(ko ? 1 : 0);
