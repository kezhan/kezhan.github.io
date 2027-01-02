#!/usr/bin/env node
/* The small real task before a hidden game (jeu-ville/avant.js, avant-lieux.js ; ticket GR47).
 *   node jeu-ville/outils/avant.js --sans-jeu      the data and every gesture, without a screen (a second)
 *   python3 -m http.server 8123 &                  (from the root of the site)
 *   node jeu-ville/outils/avant.js [--captures folder] [--ages 5,8,12] [--taille 1180x820] [--langue en] [--ville berlin]
 * Without a screen: every line of TACHES leads to a game that really stands in that place, each of the twelve first places has its task, every sentence is whole ;
 * then each task, at the three levels, eight times running: never the same twice, a wrong gesture is not enough and explains, the right one is enough.
 * In the game: the card of the game opens with its task and « Jouer » at once ; a finger does the wrong gesture, then the right one ; the words change, the sentence that leads to the game comes ;
 * a true finger (the mouse) on two kinds ; a foreign city says its number in its own language ; « Jouer » pressed before anything is done opens the game.
 * Two pages at a time, about two minutes. Exit code 1 at the slightest trouble. */
'use strict';
const path = require('path'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; }, a = n => process.argv.includes('--' + n);
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), [LW, LH] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), AGES = arg('ages', '5,8,12').split(',').map(Number), VILLE0 = arg('ville', 'paris'), soucis = [];
const ok = (c, m) => { if (!c) { soucis.push(m); console.log('   ✗ ' + m); } return c; }, T2 = 2 * Math.PI, { sin, cos, abs, round } = Math;
const glisse = (x0, y0, x1, y1) => [['bas', x0, y0], ['bouge', x1, y1], ['haut'], ['attend', .4]];
/* What the finger does, from the state e of a task: { tot: a wrong gesture, then what it must explain ; l: the right one }. Each: [['bas', x, y], ['bouge', x, y], ['haut'], ['attend', seconds]…] */
const FAIRE = {
  peser(e) { const veut = new Set(); let r = e.M; e.pd.slice().sort((p, q) => q.m - p.m).forEach(p => { if (p.m <= r) { r -= p.m; veut.add(p.i); } }); const trop = e.pd.find(p => p.on && !veut.has(p.i)), manque = e.pd.find(p => !p.on && veut.has(p.i));      // one weight at a time: the others move on the pan
    return { tot: [...e.pd.flatMap(p => glisse(p.x, p.y - 14, 450, 230)), ['attend', 2]], dit: /trop de poids/, l: trop ? glisse(trop.x, trop.y - 14, 300, 372) : manque ? glisse(manque.x, manque.y - 14, 450, 230) : [['attend', 2]] }; },
  pendule(e) {
    const r = e.petite ? 62 : 102, a0 = e.petite ? (e.t % 720) / 720 * T2 : (e.t % 60) / 60 * T2, vers = c => { const da = e.petite ? (c % 720) / 720 * T2 - a0 : (c - e.t) / 60 * T2, n = Math.max(2, Math.ceil(abs(da) / .25)), l = [['bas', 205 + sin(a0) * r, 210 - cos(a0) * r]]; for (let i = 1; i <= n; i++) { const b = a0 + da * i / n; l.push(['bouge', 205 + sin(b) * r, 210 - cos(b) * r]); } l.push(['haut'], ['attend', 1]); return l; };
    return { tot: vers(e.petite ? e.c + 60 : e.c - 15), dit: e.petite ? /petite aiguille/ : /Ta pendule dit \d+ h( \d\d)?\. Le tableau dit/, l: vers(e.c) };
  },
  ajuster(e) { const vers = v => [['bas', 505, 215], ['bouge', 505, 215 - (v - e.v) * 260], ['haut'], ['attend', 1.5]]; return { tot: vers(e.c + (e.v > e.c ? .16 : -.16)), dit: e.corde ? /Ta corde sonne plus (grave|aigu)/ : /encore flou/, l: vers(e.c) }; },
  trouver(e) { const t = q => [['bas', q.x, q.y - 12 * q.s], ['haut'], ['attend', 1]]; return { tot: t(e.it.find(q => !q.bon)), dit: !e.niv && e.modele ? /pas le même dessin/ : e.genre === 'panneau' ? /Celui-ci est/ : e.genre === 'lettre' ? /Ici, c’est «\s.\s»\. On cherche «\s.\s», la minuscule de «\s.\s»/ : /Ici, c’est le \d+\. On cherche le \d+/, l: t(e.it.find(q => q.bon)) }; },
  verser(e) {
    if (e.pichet) { const C = e.C[0], v = s => [['bas', 500, 120], ['bouge', 342, 80], ['attend', s], ['haut'], ['attend', 1.2]], l = []; let niv = C.niv; while (niv > C.c + C.tol * .6) { l.push(['bas', 290, 250], ['haut']); niv = Math.max(0, niv - .06); } if (niv < C.c - C.tol * .6) l.push(...v((C.c - niv) / .3)); l.push(['attend', 1.5]); return { tot: v(C.c / .3 + .6), dit: e.niv > 1 ? /à peu près \d+ millilitres : c’est trop/ : /au-dessus du trait/, l }; }
    const sec = e.C.find(C => !C.soif), v = (C, s) => [['bas', 70, 70], ['bouge', C.x - 50, 110], ['attend', s], ['haut'], ['attend', 1.4]];
    return { tot: v(sec, 1), dit: /n’avait pas soif/, l: [...e.C.filter(C => C.soif && C.niv < C.c - C.tol * .6).flatMap(C => v(C, (C.c - C.niv) / .34)), ['attend', 2]] };
  },
  ranger(e) {
    const tri = e.it.slice().sort((p, q) => p.v - q.v), y = e.y - (e.decor === 'lames' ? 128 : 40), range = l => l.every((q, i) => !i || l[i - 1].v < q.v), ech = (l, i, j) => { [l[i], l[j]] = [l[j], l[i]]; return [['bas', e.xs[j], y], ['bouge', (e.xs[i] + e.xs[j]) / 2, y - 20], ['bouge', e.xs[i], y], ['haut'], ['attend', .2]]; };
    const it = e.it.slice(), l = []; tri.forEach((q, i) => { const j = it.indexOf(q); if (j !== i) l.push(...ech(it, i, j)); }); l.push(['attend', 3]);
    // two exchanges that do not put things in order: the rule must then be said
    const mal = e.it.slice(), tot = []; for (let n = 0; n < 2; n++) for (let i = 0, fait = 0; i < mal.length && !fait; i++) for (let j = i + 1; j < mal.length && !fait; j++) { const c = mal.slice(); [c[i], c[j]] = [c[j], c[i]]; if (!range(c)) { tot.push(...ech(mal, i, j)); fait = 1; } }
    return { tot, dit: null, regle: 1, l };
  }
};
const propre = e => JSON.parse(JSON.stringify(e, (k, v) => k === 'S' ? undefined : v));

async function sansEcran() {
  const racine = path.join(__dirname, '..'), { TACHES, DOUZE, PARLE, LANGUE: LG, nombre } = await import(path.join(racine, 'avant-lieux.js')), { GESTES } = await import(path.join(racine, 'avant.js')), { LIENS } = await import(path.join(racine, 'liens-jeux.js'));
  const S = { bruit() {}, note() {}, dire() {} }, vues = new Set(); let n = 0;
  DOUZE.forEach(l => ok(TACHES[l] && Object.keys(TACHES[l]).length, 'pas de tâche dans un des douze premiers lieux : ' + l)); ok(DOUZE.length === 12, 'les douze premiers lieux sont ' + DOUZE.length);
  for (const v in PARLE) ok(LG[PARLE[v]], 'langue inconnue pour ' + v);
  [[7, 'de', 'sieben'], [47, 'de', 'siebenundvierzig'], [21, 'de', 'einundzwanzig'], [56, 'lb', 'sechsafofzeg'], [21, 'lb', 'eenanzwanzeg'], [41, 'lb', 'eenavéierzeg'], [47, 'zh', '四十七'], [12, 'zh', '十二'], [10, 'zh', '十'], [74, 'en', 'seventy-four'], [12, 'es', 'doce'], [47, 'es', null], [5, 'it', null]].forEach(([v, l, m]) => ok(nombre(v, l) === m, v + ' en ' + l + ' : ' + nombre(v, l)));
  for (const lieu in TACHES) for (const jeu in TACHES[lieu]) {
    const d = TACHES[lieu][jeu], G = GESTES[d.g]; ok(LIENS[lieu] && LIENS[lieu][jeu], lieu + ' · ' + jeu + ' : ce jeu n’est pas dans ce lieu (liens-jeux.js)'); if (!ok(G && FAIRE[d.g], lieu + ' · ' + jeu + ' : geste inconnu ' + d.g) || vues.has(d)) continue; vues.add(d);
    [d.dit, d.fin, d.regle].forEach(s => [].concat(s || []).forEach(t => ok(typeof t === 'string' && t.length > 12 && /[.!?…]$/.test(t), lieu + ' · ' + jeu + ' : phrase bancale « ' + t + ' »')));
    for (let niv = 0; niv < 3; niv++) for (const o of [{ ville: 'fr', page: 'fr' }, { ville: 'de', page: 'fr' }].slice(0, d.g === 'trouver' ? 2 : 1)) {
      let avant = ''; const tous = new Set(), nom = lieu + ' · ' + jeu + ' · niveau ' + niv + (o.ville !== o.page ? ' · ' + o.ville : '');
      for (let k = 0; k < 8; k++) {
        const e = G.neuf(d, niv, k, o), etat = JSON.stringify(propre(e)), F = FAIRE[d.g](propre(e)); e.S = S; let px = 0, py = 0; n++;
        ok(etat !== avant, nom + ' : deux fois de suite la même chose (' + k + ')'); avant = etat; tous.add(etat);
        const jouer = l => l.forEach(([quoi, x, y]) => { if (quoi === 'attend') for (let s = x; s > 0; s -= .03) G.pas(e, .03); else if (quoi === 'bas') { px = x; py = y; G.bas && G.bas(e, x, y); } else if (quoi === 'haut') G.haut && G.haut(e, px, py); else { const m = Math.max(1, Math.ceil(Math.hypot(x - px, y - py) / 12)), x0 = px, y0 = py; for (let i = 1; i <= m; i++) { const qx = x0 + (x - x0) * i / m, qy = y0 + (y - y0) * i / m; G.bouge && G.bouge(e, qx, qy, qx - px, qy - py); px = qx; py = qy; } } });
        ok(!G.fait(e), nom + ' : fait avant d’avoir rien fait'); for (let s = 0; s < 3; s += .03) G.pas(e, .03); ok(!G.fait(e), nom + ' : se fait tout seul');
        const sel = G.aide(e, .5); ok(sel && isFinite(sel[0]) && isFinite(sel[1]) && sel[0] > -5 && sel[0] < 605 && sel[1] > -5 && sel[1] < 405, nom + ' : le doigt fantôme sort du dessin (' + sel + ')');
        jouer(F.tot); ok(!G.fait(e), nom + ' : le mauvais geste suffit (' + k + ')'); if (F.dit) ok(F.dit.test(e.mot || ''), nom + ' : le mauvais geste n’explique rien (« ' + (e.mot || '') + ' »)'); if (F.regle) ok(e.mot && e.mot.length > 12, nom + ' : deux essais ratés sans un mot');
        for (let t = 0; t < 12 && !G.fait(e); t++) jouer(FAIRE[d.g](propre(e)).l); ok(G.fait(e), nom + ' : le bon geste ne suffit pas (' + k + ', ' + etat.slice(0, 160) + ')');
        [d.dit, d.fin].forEach(s => { const t = [].concat(s)[Math.min(niv, [].concat(s).length - 1)].replace(/\{=?(n2|h2|n|h|x|y)\}/g, (m, c) => e[c] === undefined ? m : e[c]); ok(!/[{}]|undefined|NaN/.test(t), nom + ' : phrase à trous « ' + t + ' »'); });
        if (e.plus) ok(/[.!?]$/.test(e.plus) && !/undefined|null/.test(e.plus), nom + ' : ' + e.plus); if (o.ville === 'de' && niv && e.genre === 'nombre') ok(nombre(e.n, 'de') === e.dit && /allemand/.test(e.plus), nom + ' : le nombre n’est pas dit en allemand (' + e.dit + ')');
      }
      ok(tous.size >= 3, nom + ' : ' + tous.size + ' façons seulement en huit fois');
    }
  }
  console.log('Sans écran : ' + vues.size + ' tâches, ' + Object.keys(TACHES).length + ' lieux, ' + Object.values(TACHES).reduce((s, l) => s + Object.keys(l).length, 0) + ' jeux servis, ' + n + ' parties.'); return TACHES;
}

async function dansLeJeu(TACHES) {
  const { chromium } = require('playwright'), b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const fr = (p, s = '#texte') => p.evaluate(s => ((document.querySelector(s) || {}).textContent || '').replace(/[\u00a0\u202f]/g, ' '), s),      /* the French the game wrote, with plain spaces */
     paires = Object.keys(TACHES).flatMap(l => Object.keys(TACHES[l]).map(j => [l, j]));
  const une = async (age, ville, liste) => {
    const nom = age + ' ans' + (ville !== VILLE0 ? ' à ' + ville : ''), c = await b.newContext({ viewport: { width: LW, height: LH }, hasTouch: true, isMobile: LW < 700 }), p = await c.newPage(); let ne = 0; p.on('pageerror', e => ne++ < 3 && ok(false, nom + ' : erreur : ' + e.message));
    try {
      await p.goto(URL0 + '?ville=' + ville + '&essai' + (LANGUE ? '&langue=' + LANGUE : '')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 40000 }); await p.waitForTimeout(2000);
      const vues = new Set(), agir = l => p.evaluate(l => { const h = VILLE.avantOuvert; l.forEach(([q, x, y]) => q === 'attend' ? h.avance(x) : q === 'bas' ? h.bas(x, y) : q === 'haut' ? h.haut() : h.bouge(x, y)); }, l);
      // the engine is given whole strokes: a move is cut in small steps here
      const pas = l => { const r = []; let px = 0, py = 0; l.forEach(q => { if (q[0] === 'bas') { [px, py] = [q[1], q[2]]; r.push(q); } else if (q[0] === 'bouge') { const m = Math.max(1, Math.ceil(Math.hypot(q[1] - px, q[2] - py) / 12)), x0 = px, y0 = py; for (let i = 1; i <= m; i++) r.push(['bouge', x0 + (q[1] - x0) * i / m, y0 + (q[2] - y0) * i / m]); [px, py] = [q[1], q[2]]; } else r.push(q); }); return r; };
      const etat = () => p.evaluate(() => JSON.parse(JSON.stringify(VILLE.avantOuvert.e, (k, v) => k === 'S' ? undefined : v)));
      for (const [lieu, jeu] of liste) {
        const d = TACHES[lieu][jeu], k = vues.has(d) ? 1 : 0, qui = nom + ' · ' + lieu + ' · ' + jeu, la = await p.evaluate(([l, j, k]) => { const h = VILLE.avant(l, j, k); return h ? { g: h.d.g } : null; }, [lieu, jeu, k]);
        if (!ok(la, qui + ' : la tâche ne s’ouvre pas')) continue;
        const boutons = await p.evaluate(() => [...document.querySelectorAll('#suite button')].filter(b => b.offsetWidth && !b.disabled).map(b => b.textContent.trim())), dit = await fr(p);
        ok(/Jouer/.test(boutons[0] || ''), qui + ' : « Jouer » n’est pas là tout de suite (' + boutons + ')'); ok(dit.length > 20 && !/[{}]|undefined/.test(dit), qui + ' : la consigne « ' + dit + ' »'); ok(await p.evaluate(() => { const c = document.querySelector('canvas.avant'), r = c && c.getBoundingClientRect(); return !!r && r.width >= 240 && r.bottom <= innerHeight + 1 && r.top >= 0; }), qui + ' : le dessin n’est pas tout entier à l’écran');
        const F = FAIRE[la.g](await etat()); await agir(pas(F.tot)); const mot = await fr(p); ok(!await p.$('canvas.avant[data-fait]'), qui + ' : le mauvais geste suffit'); if (F.dit) ok(F.dit.test(mot), qui + ' : le mauvais geste n’explique rien (« ' + mot + ' »)'); else ok(mot !== dit, qui + ' : deux essais ratés sans un mot');
        if (!vues.has(d) && CAPT) await p.screenshot({ path: path.join(CAPT, 'avant-' + age + '-' + lieu + '-' + jeu + '-erreur.png') });
        for (let t = 0; t < 12 && !await p.$('canvas.avant[data-fait]'); t++) await agir(pas(FAIRE[la.g](await etat()).l)); await p.waitForTimeout(120);
        const fin = await fr(p); ok(await p.$('canvas.avant[data-fait]'), qui + ' : le bon geste ne suffit pas (« ' + fin + ' »)'); ok(fin !== mot && fin.length > 20 && !/[{}]|undefined/.test(fin), qui + ' : la fin « ' + fin + ' »'); ok(await p.$('#carte p.note.avant'), qui + ' : la phrase qui mène au jeu ne vient pas');
        ok(await p.evaluate(() => { const b = document.querySelector('#suite button'), r = b.getBoundingClientRect(), c = document.getElementById('carte').getBoundingClientRect(); return r.width > 0 && c.bottom <= innerHeight + 1; }), qui + ' : la carte dépasse de l’écran à la fin');
        if (!vues.has(d) && CAPT) await p.screenshot({ path: path.join(CAPT, 'avant-' + age + '-' + lieu + '-' + jeu + '.png') }); vues.add(d);
      }
      // a true finger: a tap, then a long stroke
      const vrai = async (lieu, jeu, k) => {      // the drawing is measured at each stroke: the card moves when its words change ; the game's time follows the pictures, which are slow here
        await p.evaluate(([l, j, k]) => { VILLE.avant(l, j, k); }, [lieu, jeu, k]); await p.waitForTimeout(600); const e = await etat(), g = await p.evaluate(() => VILLE.avantOuvert.d.g), P = async (x, y) => { const r = await p.evaluate(() => { const q = document.querySelector('canvas.avant').getBoundingClientRect(); return [q.left, q.top, q.width / 600, q.height / 400]; }); return [r[0] + x * r[2], r[1] + y * r[3]]; };
        for (const q of FAIRE[g](e).l) { if (q[0] === 'bas') { await p.mouse.move(...await P(q[1], q[2])); await p.mouse.down(); } else if (q[0] === 'bouge') await p.mouse.move(...await P(q[1], q[2]), { steps: 6 }); else if (q[0] === 'haut') await p.mouse.up(); else await p.waitForTimeout(Math.min(1500, q[1] * 1000 + 150)); }
        ok(await p.waitForSelector('canvas.avant[data-fait]', { timeout: 25000 }).catch(() => null), nom + ' · ' + lieu + ' · ' + jeu + ' : avec un vrai doigt, le geste ne marche pas (« ' + await fr(p) + ' »)'); };
      await vrai('caserne', 'jeu-pompiers', 2); await vrai('station', 'jeu-train', 2); await vrai('station', 'jeu-horloge', 2);
      if (ville !== VILLE0) { await p.evaluate(() => { VILLE.avant('caserne', 'jeu-pompiers', 4); }); await p.waitForTimeout(200); const e = await etat(); if (age >= 7) ok(e.voix !== undefined && /veut dire \d+ en /.test(e.plus || ''), nom + ' : le numéro n’est pas dit dans la langue de la ville (' + e.dit + ')'); else ok(!e.dit, nom + ' : un mot étranger avant de savoir lire'); if (CAPT) await p.screenshot({ path: path.join(CAPT, 'avant-' + age + '-' + ville + '.png') }); }
      // nothing blocks: « Jouer » pressed before anything is done opens the game
      await p.evaluate(() => { VILLE.avant('poste', 'jeu-poste', 0); }); await p.waitForTimeout(200); await Promise.all([p.waitForURL(/\/jeu-poste\//, { timeout: 15000 }).catch(() => ok(false, nom + ' : « Jouer » n’ouvre pas le jeu avant la tâche')), p.click('#suite button')]);
      console.log(nom + ' : ' + vues.size + ' tâches jouées');
    } catch (e) { ok(false, nom + ' : ' + e.message.split('\n').slice(0, 3).join(' | ')); }
    await c.close().catch(() => 0);
  };
  const file = AGES.map(g => [g, VILLE0, paires]); if (!LANGUE) file.push([9, 'berlin', [['station', 'jeu-metro']]], [5, 'berlin', [['station', 'jeu-metro']]]);
  if (arg('ville', '')) file.length = AGES.length; const suite = async () => { while (file.length) await une(...file.shift()); }; await Promise.all([suite(), suite()]); await b.close();
}

(async () => { const T = await sansEcran(); if (!a('sans-jeu')) await dansLeJeu(T); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0); })();
