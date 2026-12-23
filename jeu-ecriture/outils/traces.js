// Mesure la reconnaissance du tracé : des centaines de tracés simulés (graine fixe), envoyés au jeu comme de vrais
// événements de pointeur, pour chaque modèle, chaque trait, chaque phase, aux deux âges.
//   - tracés JUSTES mais maladroits (doivent être acceptés) : exact, tremblé, très tremblé, extrême (tremblement x 2,4,
//     décalage x 1,5 et taille de 0,8 à 1,25 à la fois : pour voir la marge, on n'exige pas qu'ils passent tous), décalé, lent, rapide, plus petit, plus grand,
//     maladroit (tout à la fois), en deux fois (crayon levé au milieu) ;
//   - tracés FAUX (doivent être refusés, avec un conseil) : à l'envers, un autre trait d'abord (ordre), une autre forme
//     (droit au lieu de courbe, miroir, trait d'une autre fiche), gribouillage, tapotement, mauvaise hauteur (7 ans).
//
//   python3 -m http.server 8732                    (depuis la racine du dépôt)
//   node jeu-ecriture/outils/traces.js             (le jeu tel qu'il est sur le disque, tablette 1180x820)
//   node jeu-ecriture/outils/traces.js --ref HEAD~3   (le jeu tel qu'il était à ce commit : pour comparer avant / après)
//   node jeu-ecriture/outils/traces.js --ecran 390x844 --graine 7 --json /tmp/t.json --detail
const { chromium } = require('playwright');
const { execSync } = require('child_process');
const fs = require('fs');
const path = require('path');
const A = process.argv.slice(2), opt = (n, d) => { const i = A.indexOf('--' + n); return i < 0 ? d : A[i + 1]; };
const URL0 = opt('url', 'http://127.0.0.1:8732/jeu-ecriture/'), REF = opt('ref', ''), ECRAN = opt('ecran', '1180x820').split('x').map(Number);
const GRAINE = +opt('graine', 2026), JSON_OUT = opt('json', ''), DETAIL = A.indexOf('--detail') >= 0, SEUL_AGE = opt('age', '');
const RACINE = path.resolve(__dirname, '..', '..');
// l'accès direct à une fiche (CahierEcriture.va) n'existait pas dans les anciennes versions : on l'y glisse pour pouvoir les mesurer
const VA = "va: function (a, id, r, ph) { age = String(a); document.body.dataset.age = age; etape = M.ETAPES[age].filter(function (e) { return e.id === id; })[0]; liste = fichesDe(etape); ecrits = []; rang = r || 0; iPhase = ph || 0; ecran('ecrire'); lance(); return liste.length; },";

// ---------- ce qui tourne dans la page ----------
function dansLaPage(arg) {
  var GRAINE = arg.GRAINE, SEUL_AGE = arg.SEUL_AGE;
  var C = window.CahierEcriture, M = window.Modeles, toile = document.getElementById('encre');
  var s = GRAINE >>> 0;
  function alea() { s = (s + 0x6D2B79F5) >>> 0; var t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }
  function entre(a, b) { return a + (b - a) * alea(); }
  var nId = 10;
  function ev(type, p, id) { toile.dispatchEvent(new PointerEvent(type, { pointerId: id, pointerType: 'touch', clientX: p.x, clientY: p.y, bubbles: true, cancelable: true, isPrimary: true, button: 0, buttons: type === 'pointerup' ? 0 : 1, width: 22, height: 22, pressure: 0.5 })); }
  function trace(pts) { var id = nId++, i; ev('pointerdown', pts[0], id); for (i = 1; i < pts.length; i++) ev('pointermove', pts[i], id); ev('pointerup', pts[pts.length - 1], id); }
  function long(P) { var l = 0, i; for (i = 1; i < P.length; i++) l += Math.hypot(P[i].x - P[i - 1].x, P[i].y - P[i - 1].y); return l; }
  function echant(P, pas) {              // un point tous les « pas » pixels
    if (P.length < 2) return P.slice();
    var out = [P[0]], reste = pas, i, a, b, d, u;
    for (i = 1; i < P.length; i++) { a = P[i - 1]; b = P[i]; d = Math.hypot(b.x - a.x, b.y - a.y); if (!d) continue; u = reste; while (u <= d) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; } reste = u - d; }
    var f = P[P.length - 1], l = out[out.length - 1]; if (Math.hypot(f.x - l.x, f.y - l.y) > 0.3) out.push(f);
    return out;
  }
  function centre(P) { var x = 0, y = 0; P.forEach(function (p) { x += p.x; y += p.y; }); return { x: x / P.length, y: y / P.length }; }
  function tremble(P, amp, grain) {      // la main qui tremble : une ondulation lente, plus un petit bruit à chaque point
    var l1 = entre(70, 120), l2 = entre(28, 46), f1 = entre(0, 6.3), f2 = entre(0, 6.3), s0 = 0;
    return P.map(function (p, i) {
      var a = P[Math.max(0, i - 1)], b = P[Math.min(P.length - 1, i + 1)], d = Math.hypot(b.x - a.x, b.y - a.y) || 1, nx = -(b.y - a.y) / d, ny = (b.x - a.x) / d;
      if (i) s0 += Math.hypot(p.x - P[i - 1].x, p.y - P[i - 1].y);
      var o = amp * (0.62 * Math.sin(6.283 * s0 / l1 + f1) + 0.38 * Math.sin(6.283 * s0 / l2 + f2));
      return { x: p.x + nx * o + entre(-grain, grain), y: p.y + ny * o + entre(-grain, grain) };
    });
  }
  function decale(P, dx, dy) { return P.map(function (p) { return { x: p.x + dx, y: p.y + dy }; }); }
  function echelle(P, kx, ky, c) { c = c || centre(P); return P.map(function (p) { return { x: c.x + (p.x - c.x) * kx, y: c.y + (p.y - c.y) * (ky === undefined ? kx : ky) }; }); }
  function boite(P) { var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 }; P.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); return b; }
  function ecartMoyen(Pa, Pb) {          // à quel point deux traits se ressemblent (posés au même départ), en pixels
    var n = 40, a = echant(Pa, long(Pa) / n), b = echant(Pb, long(Pb) / n), m = Math.min(a.length, b.length), i, s2 = 0;
    for (i = 0; i < m; i++) s2 += Math.hypot(a[i].x - a[0].x - b[i].x + b[0].x, a[i].y - a[0].y - b[i].y + b[0].y);
    return s2 / m;
  }

  // les tracés justes : (trait attendu en pixels, âge, ligne d'écriture en pixels) -> points
  var P4 = { amp: 9, grain: 2, dec: 14, petit: 0.85, grand: 1.18 }, P7 = { amp: 6, grain: 1.5, dec: 9, petit: 0.87, grand: 1.15 };
  // Sur un petit écran l'écriture est petite et la main ralentit : le tremblement, le décalage et l'écart entre deux points
  // ne dépassent jamais une part de l'interligne à l'écran (I = 100 k pixels).
  var JUSTES = {
    exact: function (E) { return echant(E, 6); },
    tremble: function (E, R, I) { return tremble(echant(E, 5), Math.min(R.amp, 0.12 * I), Math.min(R.grain, 0.03 * I)); },
    'tres-tremble': function (E, R, I) { return tremble(echant(E, 5), Math.min(R.amp * 1.6, 0.19 * I), Math.min(R.grain * 1.3, 0.04 * I)); },
    extreme: function (E, R, I) { var a = entre(0, 6.283), k = entre(0.8, 1.25), d = 1.5 * Math.min(R.dec, 0.18 * I); return decale(echelle(tremble(echant(E, 6), Math.min(R.amp * 2.4, 0.28 * I), Math.min(R.grain * 1.5, 0.05 * I)), k), d * Math.cos(a), d * Math.sin(a)); },
    decale: function (E, R, I) { var a = entre(0, 6.283), d = Math.min(R.dec, 0.18 * I); return decale(echant(E, 6), d * Math.cos(a), d * Math.sin(a)); },
    lent: function (E, R, I) { var P = tremble(echant(E, 1.5), Math.min(2.5, 0.05 * I), 0.7), out = []; P.forEach(function (p) { out.push(p); if (alea() < 0.06) { out.push({ x: p.x + 0.3, y: p.y }); out.push({ x: p.x, y: p.y + 0.3 }); } }); return out; },
    rapide: function (E, R, I) { return echant(E, Math.max(8, Math.min(28, 0.35 * I))); },
    petit: function (E, R) { return echelle(echant(E, 6), R.petit); },
    grand: function (E, R) { return echelle(echant(E, 6), R.grand); },
    maladroit: function (E, R, I) { var a = entre(0, 6.283), k = entre(0.9, 1.12), d = 0.6 * Math.min(R.dec, 0.18 * I); return decale(echelle(tremble(echant(E, 7), Math.min(R.amp * 0.75, 0.1 * I), Math.min(R.grain, 0.03 * I)), k), d * Math.cos(a), d * Math.sin(a)); }
  };
  var FAUX = {
    envers: function (E) { return echant(E.slice().reverse(), 6); },
    droit: function (E) { return long(E) > 1.5 * Math.hypot(E[E.length - 1].x - E[0].x, E[E.length - 1].y - E[0].y) + 30 ? null : 'sans objet'; },   // rempli plus bas
    gribouille: function (E) {
      // des allers-retours au hasard autour du trait attendu, au moins six, dans un cadre d'au moins 110 px de côté
      var b = boite(E), cx = (b.x0 + b.x1) / 2, cy = (b.y0 + b.y1) / 2, w = Math.max(110, b.x1 - b.x0), h = Math.max(110, b.y1 - b.y0), L = Math.max(260, long(E) * entre(0.8, 1.6)), P = [{ x: cx + entre(-w, w) / 2, y: cy + entre(-h, h) / 2 }], l = 0;
      while (l < L || P.length < 7) { var q = { x: cx + entre(-0.55 * w, 0.55 * w), y: cy + entre(-0.55 * h, 0.55 * h) }; l += Math.hypot(q.x - P[P.length - 1].x, q.y - P[P.length - 1].y); P.push(q); }
      return echant(P, 7);
    },
    tape: function (E) { var p = alea() < 0.5 ? E[0] : { x: E[0].x + entre(-60, 60), y: E[0].y + entre(-60, 60) }; return [p, { x: p.x + 1, y: p.y }, { x: p.x + 1, y: p.y + 1 }]; }
  };

  function ouvre(age, id, rang, ph) { C.va(age, id, rang, ph); }
  function etat() { return C.etat(); }
  function avanceJusqua(ti) {            // écrit proprement les traits d'avant
    var garde = 0;
    while (!etat().fini && etat().ti < ti && garde++ < 40) { var E = C.attendu(); trace(E.length < 2 ? [E[0], { x: E[0].x + 1, y: E[0].y }] : echant(E, 6)); }
    return etat().ti === ti && !etat().fini;
  }
  function joue(pts) {                   // rend ce que le jeu en a pensé
    var a = etat(); trace(pts); var b = etat();
    if (b.fini || b.faits !== a.faits || (!a.libre && b.ti !== a.ti)) return { v: 'accepte', vu: b.vu };
    if (b.pos !== a.pos) return { v: 'partiel', vu: b.vu };
    if (b.fautes > a.fautes) return { v: 'refuse', raison: b.raison, conseil: b.conseil, aide: b.aides > a.aides || !!b.conseil, vu: b.vu };
    return { v: 'rien', conseil: b.conseil, aide: b.aides > a.aides, vu: b.vu };
  }

  var res = [], ages = SEUL_AGE ? [SEUL_AGE] : ['4', '7'];
  ages.forEach(function (age) {
    var R = age === '4' ? P4 : P7;
    M.ETAPES[age].forEach(function (e) {
      var nb = C.va(age, e.id, 0, 0), rang, ph;
      for (rang = 0; rang < nb; rang++) for (ph = 0; ph < e.phases.length; ph++) {
        ouvre(age, e.id, rang, ph); var st = etat(), nt = st.traits, ti, libre = st.libre;
        for (ti = 0; ti < (libre ? 1 : nt); ti++) {
          var E0 = (ouvre(age, e.id, rang, ph), avanceJusqua(ti), C.attendu());
          if (!E0 || etat().ti !== ti) continue;
          var point = E0.length < 2, base = { age: age, etape: e.id, fiche: st.fiche, phase: e.phases[ph], ti: ti, point: point, long: Math.round(long(E0)), k: st.k };
          function essai(nom, juste, fab) {
            ouvre(age, e.id, rang, ph); if (!avanceJusqua(ti)) return;
            var E = C.attendu(), pts = fab(E); if (!pts || pts === 'sans objet') return;
            var r = joue(pts), o = { nom: nom, juste: juste }, k2; for (k2 in base) o[k2] = base[k2]; o.v = r.v; o.raison = r.raison || ''; o.conseil = r.conseil || ''; o.aide = !!r.aide; o.vu = r.vu || null; res.push(o);
          }
          if (point) {                   // un point à poser : un tapotement dessus est juste, un grand trait est faux
            essai('point', true, function (E) { return [E[0], { x: E[0].x + 1.5, y: E[0].y + 1 }]; });
            essai('point-decale', true, function (E) { var a = entre(0, 6.283); return [{ x: E[0].x + R.dec * Math.cos(a), y: E[0].y + R.dec * Math.sin(a) }, { x: E[0].x + R.dec * Math.cos(a) + 2, y: E[0].y + R.dec * Math.sin(a) + 1 }]; });
            essai('point-trait', false, function (E) { return echant([E[0], { x: E[0].x + 150, y: E[0].y + 40 }], 6); });
            continue;
          }
          Object.keys(JUSTES).forEach(function (nom) { essai(nom, true, function (E) { return JUSTES[nom](E, R, 100 * st.k); }); });
          if (long(E0) > 330) {          // en deux fois : on lève le crayon vers le milieu, puis on repart de là
            ouvre(age, e.id, rang, ph);
            if (avanceJusqua(ti)) {
              var E = echant(C.attendu(), 6), m = Math.round(E.length * entre(0.4, 0.6)), r1 = joue(E.slice(0, m + 1)), r2 = { v: 'rien' };
              if (r1.v === 'partiel') { var E2 = C.attendu(); r2 = joue(echant(E2, 6)); }
              var o = { nom: 'deux-fois', juste: true }, k2; for (k2 in base) o[k2] = base[k2];
              o.v = r1.v === 'accepte' ? 'accepte' : r1.v === 'partiel' && r2.v === 'accepte' ? 'accepte' : r1.v === 'partiel' ? 'partiel' : r1.v; o.raison = r1.raison || r2.raison || ''; o.conseil = r1.conseil || r2.conseil || ''; res.push(o);
            }
          }
          // ----- les faux -----
          var corde = Math.hypot(E0[E0.length - 1].x - E0[0].x, E0[E0.length - 1].y - E0[0].y), L0 = long(E0);
          if (corde > 45) essai('envers', false, FAUX.envers);                  // un rond fermé « à l'envers » repart du même point : voir « miroir »
          if (L0 > 1.5 * corde + 30 && corde > 40) essai('droit', false, function (E) { return echant([E[0], E[E.length - 1]], 6); });
          (function () {                 // le miroir : la même forme retournée (le rond qui tourne du mauvais côté)
            var b = boite(E0), cx = E0[0].x, mir = E0.map(function (p) { return { x: 2 * cx - p.x, y: p.y }; });
            if (ecartMoyen(E0, mir) > Math.max(30, 0.5 * st.k * 100)) essai('miroir', false, function (E) { var c = E[0].x; return echant(E.map(function (p) { return { x: 2 * c - p.x, y: p.y }; }), 6); });
            void b;
          })();
          if (!libre && nt > 1 && ti < nt - 1) essai('ordre', false, function () { var Ek = C.attendu(ti + 1); return Ek.length < 2 ? null : echant(Ek, 6); });
          (function () {                 // le trait d'une autre fiche de la même page, posé au bon départ
            var autres = []; for (var r2 = 0; r2 < nb; r2++) if (r2 !== rang) autres.push(r2);
            if (!autres.length) return; var r3 = autres[Math.floor(alea() * autres.length)];
            ouvre(age, e.id, r3, ph); var Ea = C.attendu(0); if (!Ea || Ea.length < 2) return;
            if (ecartMoyen(E0, Ea) < Math.max(34, 0.45 * st.k * 100) || Math.abs(long(Ea) - L0) < 0.0) return;   // trop ressemblants : rien à en dire
            essai('autre', false, function (E) { return echant(decale(Ea, E[0].x - Ea[0].x, E[0].y - Ea[0].y), 6); });
          })();
          essai('gribouille', false, FAUX.gribouille);
          essai('tape', false, FAUX.tape);
          if (age === '7') {             // les hauteurs sur les lignes : la boucle qui ne monte qu'à mi-hauteur, le corps deux fois trop haut
            var b0 = boite(E0), ligne = C.attendu(0)[0].y, hautPx = (b0.y1 - b0.y0), kk = st.k;
            if (hautPx > 190 * kk) essai('trop-petit', false, function (E) { var b = boite(E); return echant(echelle(E, 1, 0.58, { x: 0, y: b.y1 }), 6); });
            else if (hautPx > 60 * kk && hautPx < 130 * kk && L0 > 90 * kk) essai('trop-grand', false, function (E) { var b = boite(E); return echant(echelle(E, 1, 1.9, { x: 0, y: b.y1 }), 6); });
            void ligne;
          }
        }
      }
    });
  });
  return res;
}

function tableau(res) {
  const juste = ['exact', 'tremble', 'tres-tremble', 'extreme', 'decale', 'lent', 'rapide', 'petit', 'grand', 'maladroit', 'deux-fois', 'point', 'point-decale'];
  const faux = ['envers', 'ordre', 'droit', 'miroir', 'autre', 'gribouille', 'tape', 'trop-petit', 'trop-grand', 'point-trait'];
  const groupes = { '4 ans gestes': r => r.age === '4' && /^geste/.test(r.fiche), '4 ans chiffres+capitales': r => r.age === '4' && !/^geste/.test(r.fiche), '7 ans lettres': r => r.age === '7' && r.fiche.length <= 5, '7 ans mots+phrases': r => r.age === '7' && r.fiche.length > 5 };
  const pc = (a, b) => b ? (100 * a / b).toFixed(1).padStart(5) + ' % (' + a + '/' + b + ')' : '      —';
  let out = '';
  for (const g in groupes) {
    const R = res.filter(groupes[g]); if (!R.length) continue;
    out += '\n== ' + g + ' ==\n  JUSTES (à accepter)        accepté d\'un coup       accepté ou « continue »   refusé\n';
    let tj = [0, 0, 0, 0];
    juste.forEach(n => { const r = R.filter(x => x.nom === n); if (!r.length) return; const a = r.filter(x => x.v === 'accepte').length, p = r.filter(x => x.v === 'partiel').length, f = r.length - a - p; tj[0] += a; tj[1] += p; tj[2] += f; tj[3] += r.length; out += '  ' + n.padEnd(14) + pc(a, r.length).padEnd(26) + pc(a + p, r.length).padEnd(26) + f + '\n'; });
    out += '  ' + 'TOTAL'.padEnd(14) + pc(tj[0], tj[3]).padEnd(26) + pc(tj[0] + tj[1], tj[3]).padEnd(26) + tj[2] + '\n';
    out += '  FAUX (à refuser)           refusé avec une aide    ignoré (sans rien dire)   accepté à tort (dont « continue »)\n';
    let tf = [0, 0, 0, 0];
    faux.forEach(n => { const r = R.filter(x => x.nom === n); if (!r.length) return; const f = r.filter(x => (x.v === 'refuse' && x.conseil) || (x.v === 'rien' && x.aide)).length, i = r.filter(x => (x.v === 'rien' && !x.aide) || (x.v === 'refuse' && !x.conseil)).length, a = r.filter(x => x.v === 'accepte').length, p = r.filter(x => x.v === 'partiel').length; tf[0] += f; tf[1] += i; tf[2] += a + p; tf[3] += r.length; out += '  ' + n.padEnd(14) + pc(f, r.length).padEnd(26) + pc(i, r.length).padEnd(26) + (a + p) + ' (' + p + ')\n'; });
    out += '  ' + 'TOTAL'.padEnd(14) + pc(tf[0], tf[3]).padEnd(26) + pc(tf[1], tf[3]).padEnd(26) + tf[2] + '\n';
  }
  return out;
}

(async () => {
  const b = await chromium.launch(), ctx = await b.newContext({ viewport: { width: ECRAN[0], height: ECRAN[1] }, hasTouch: true });
  await ctx.addInitScript(() => { try { if (!localStorage.getItem('cahier-ecriture')) localStorage.setItem('cahier-ecriture', JSON.stringify({ son: false, main: 'd', prenom: 'Léa-Rose', fait: { 4: {}, 7: {} }, cours: { 4: {}, 7: {} }, ecrit: { 4: {}, 7: {} }, carnet: { 4: {}, 7: {} } })); } catch (e) { } });
  const p = await ctx.newPage(), erreurs = [];
  p.on('pageerror', e => erreurs.push(e.message)); p.on('console', m => { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
  if (REF) {
    for (const f of ['jeu.js', 'modeles.js', 'style.css', 'index.html']) {
      let src = execSync('git show ' + REF + ':jeu-ecriture/' + f, { cwd: RACINE, maxBuffer: 1 << 26 }).toString();
      if (f === 'jeu.js' && !/\bva: function/.test(src)) src = src.replace('garde: function () { return JSON.parse(JSON.stringify(etat)); }', VA + ' garde: function () { return JSON.parse(JSON.stringify(etat)); }');
      await p.route(u => new URL(u).pathname === '/jeu-ecriture/' + (f === 'index.html' ? '' : f), r => r.fulfill({ body: src, contentType: f.endsWith('.js') ? 'text/javascript' : f.endsWith('.css') ? 'text/css' : 'text/html' }));
    }
  }
  await p.goto(URL0); await p.waitForFunction(() => window.CahierEcriture && window.CahierEcriture.va);
  const t0 = Date.now(), res = await p.evaluate(dansLaPage, { GRAINE, SEUL_AGE });
  console.log('Tracés simulés : ' + res.length + ' — écran ' + ECRAN.join('x') + ', graine ' + GRAINE + (REF ? ', version ' + REF : ', version du disque') + ' (' + ((Date.now() - t0) / 1000).toFixed(1) + ' s)');
  console.log(tableau(res));
  if (DETAIL) {
    console.log('-- justes refusés --'); res.filter(r => r.juste && r.v !== 'accepte' && r.v !== 'partiel').forEach(r => console.log('  ' + [r.age, r.etape, r.fiche, r.phase, 't' + r.ti, r.nom, r.v, r.raison, '«' + r.conseil + '»'].join(' | ')));
    console.log('-- faux acceptés --'); res.filter(r => !r.juste && (r.v === 'accepte' || r.v === 'partiel')).forEach(r => console.log('  ' + [r.age, r.etape, r.fiche, r.phase, 't' + r.ti, r.nom, r.v].join(' | ')));
    console.log('-- faux ignorés sans aide (ni conseil ni démonstration) --'); const ig = {}; res.filter(r => !r.juste && r.v === 'rien' && !r.aide).forEach(r => { ig[r.nom] = (ig[r.nom] || 0) + 1; }); console.log('  ' + JSON.stringify(ig));
  }
  if (erreurs.length) console.log('ERREURS DE PAGE :', erreurs.slice(0, 5));
  if (JSON_OUT) fs.writeFileSync(JSON_OUT, JSON.stringify(res));
  await b.close();
  process.exit(erreurs.length ? 1 : 0);
})();
