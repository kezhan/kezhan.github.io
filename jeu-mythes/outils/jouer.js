#!/usr/bin/env node
// node jeu-mythes/outils/jouer.js [LxH] [--captures=DOSSIER] : un robot joue les trente-deux scènes en touchant et en tirant, se trompe exprès, demande un indice, lit chaque page, raconte à son tour.
// Puis : son coupé, page quittée, clavier, rythme normal, mouvement réduit, mémoire abîmée ou refusée, points du joueur. Les tailles vont ensemble : environ une minute.
'use strict';
const path = require('path'), C = require('../../outils-jeux/tous.js'), L = require('../recits.js').liste, D = (process.argv.find(a => /^--captures=/.test(a)) || '').slice(11), Q = process.argv.find(a => /^\d+x\d+$/.test(a)); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
async function ouvrir(nav, l, h, base, o = {}) {
  const c = await nav.newContext({ viewport: { width: l, height: h }, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' }), p = await c.newPage(), t = l + 'x' + h + ' ' + (o.nom || ''); p.setDefaultTimeout(9000);
  p.on('pageerror', e => ok(false, t + e.message)); p.on('console', m => { if (m.type() === 'error') ok(false, t + m.text()); }); p.on('request', r => { if (!r.url().startsWith(base) && !/^(blob|data):/.test(r.url())) ok(false, t + 'adresse extérieure ' + r.url()); });
  await p.addInitScript(() => { window.__dit = []; window.__tu = 0; if (window.speechSynthesis) { speechSynthesis.speak = u => __dit.push(u.text); speechSynthesis.cancel = () => { __tu++; }; } }); if (o.avant) await p.addInitScript(o.avant);
  if (o.joueur) { await p.goto(base + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: String(a) }).id); }, o.joueur); }
  await p.goto(base + 'jeu-mythes/' + (o.lent ? '' : '?presse')); await p.waitForFunction('window.Jeu'); const A = { p, t, c, etat: () => p.evaluate(() => Jeu.etat()) };
  A.clic = s => p.locator(s).first().click(); A.dit = () => p.evaluate(() => __dit[__dit.length - 1]);
  A.regarder = async nom => {      // rien ne déborde, tout se touche, rien n'est coupé, et ce qui est écrit est dit
    await p.waitForTimeout(40); const e = await p.evaluate(() => {
      const z = x => (x.querySelector('.zone') || x).getBoundingClientRect(), nom = x => x.id || x.getAttribute('aria-label') || x.textContent.slice(0, 20), scene = document.body.className === 'e-scene';
      const vus = [...document.querySelectorAll('button, a, #scene [role=button]')].filter(x => x.getClientRects().length && !x.closest('#joueurs-pastille')), dit = s => s.replace(/Māui/g, 'Maoui').replace(/ā/g, 'a').replace(/\u00a0/g, ' ');
      return { petits: vus.filter(x => z(x).width < 43.5 || z(x).height < 43.5).map(x => nom(x) + ' ' + Math.round(z(x).width) + 'x' + Math.round(z(x).height)), dehors: vus.filter(x => { const q = z(x), cx = q.left + q.width / 2, cy = q.top + q.height / 2; return cx < 4 || cx > innerWidth - 4 || scene && (cy < 4 || cy > innerHeight - 4); }).map(nom), large: document.documentElement.scrollWidth - innerWidth, haut: scene ? document.documentElement.scrollHeight - innerHeight : 0,
        coupes: [...document.querySelectorAll('#bulle, .gros, .mot, .avis, .rep, .affiche b, .affiche small, #titre, #parole, .reponse')].filter(x => x.getClientRects().length && (x.scrollWidth > x.clientWidth + 2 || x.scrollHeight > x.clientHeight + Math.max(3, parseFloat(getComputedStyle(x).fontSize) * 0.22))).map(x => x.className || x.id), sale: /undefined|NaN|null|\[object/.test(document.body.innerText), bulle: scene || document.body.className === 'e-accueil' ? dit(document.querySelector('#bulle').textContent) : '', reste: (r => r && r.textContent ? dit(r.textContent) : '')(document.querySelector('.reponse')), dit: __dit[__dit.length - 1] || '' };
    });
    ok(!e.petits.length && !e.dehors.length && e.large <= 0 && e.haut <= 0 && !e.coupes.length && !e.sale && (!e.bulle || e.bulle === e.dit) && (!e.reste || e.dit.includes(e.reste)), t + nom + ' ' + JSON.stringify(Object.fromEntries(Object.entries(e).filter(([k, v]) => Array.isArray(v) ? v.length : v)))); if (D) await p.screenshot({ path: path.join(D, l + '-' + nom.replace(/ /g, '-') + '.png') }); return e;
  };
  return A;
}
const PAS = () => { const t = Jeu.etat().theatre, q = t.pas; if (!q) return { fini: t.fini }; const o = q.o && Theatre.el(q.o), r = o && (o.querySelector('.zone') || o).getBoundingClientRect(), c = r && { x: r.left + r.width / 2, y: r.top + r.height / 2 }, v = q.vers && Theatre.ecran(q.vers[0], q.vers[1]), d = q.de && Theatre.ecran(q.de[0], q.de[1]); return { o: q.o, fil: q.fil, a: c || d, vers: v, touche: q.fil || !c ? v : c }; };
const tirer = async (p, a, b, k) => { await p.mouse.move(a.x, a.y); await p.mouse.down(); await p.mouse.move(b.x, b.y, { steps: k || 5 }); await p.mouse.up(); };
/* une scène, jusqu'au bouton Suite ; tire : on fait glisser au lieu de toucher */
async function scene(A, r, i, tire, erreur) {
  const { p, t } = A, nom = r.id + '-' + (i + 1); let e = await A.etat(), g = 0, tours = 0; ok(e.ecran === 'scene' && e.recit === r.id && e.k === i, t + nom + ' : la bonne scène'); await A.regarder(nom);
  if (erreur) { await A.clic('#aide'); ok(await A.dit() === (await p.evaluate(x => x.replace(/Māui/g, 'Maoui').replace(/ā/g, 'a'), r.scenes[i].aide)), t + nom + ' : l’indice est dit'); const s = await p.evaluate(PAS); if (s.a && s.vers && !s.fil && s.o) { await tirer(p, s.a, { x: s.a.x + (s.vers.x > s.a.x ? -24 : 24), y: s.a.y }); ok(!(await A.etat()).theatre.fini, t + nom + ' : lâché trop loin, rien n’est perdu'); } }
  for (; tours < 220; tours++) { const s = await p.evaluate(PAS); if (s.fini) break; if (!s.touche) { await p.waitForTimeout(15); continue; } g++; if (tire && s.vers && s.a) await tirer(p, s.a, s.vers); else await p.mouse.click(s.touche.x, s.touche.y); await p.waitForTimeout(12); if (g === 2) await A.regarder(nom + '-milieu'); }
  await p.waitForFunction(() => !document.querySelector('#suite').hidden).catch(() => ok(false, t + nom + ' : bloquée')); await A.regarder(nom + '-fin'); return g;
}
async function apres(A, r, tout) {
  const { p, t } = A; await A.regarder(r.id + '-sens'); if (tout) for (const x of [r.loin, r.versions]) { await A.clic('.gros.clair'); ok((await A.dit()).slice(-25) === x.replace(/Māui/g, 'Maoui').replace(/ā/g, 'a').slice(-25), t + r.id + ' : plus loin est dit'); } if (tout) await A.regarder(r.id + '-loin'); await A.clic('.gros');
  for (const [quoi, k] of [['mot', 3], ['avis', 4]]) { await A.regarder(r.id + '-' + quoi); ok(await p.locator('.' + quoi).count() === k, t + r.id + ' ' + quoi); for (let j = 0; j < k; j++) { await p.locator('.' + quoi).nth(j).click(); await A.regarder(r.id + '-' + quoi + (j + 1)); } await A.clic('.rang .gros'); }
  await A.regarder(r.id + '-bravo');
}
async function raconter(A, r, faute) {
  const { p, t } = A; ok((await A.etat()).ecran === 'raconter', t + 'raconter'); await A.regarder(r.id + '-raconter'); if (faute) { await A.clic('.tableau[data-i="3"]'); ok(/Pas encore/.test(await A.dit()), t + 'une image trop tôt : on le dit'); }
  for (let i = 0; i < 4; i++) await A.clic('.tableau[data-i="' + i + '"]'); await A.regarder(r.id + '-ordre'); await A.clic('.rang .gros');
  for (let j = 0; j < 3; j++) { await A.regarder(r.id + '-quiz' + j); if (faute) { await A.clic('.rep[data-j="0"]'); await A.regarder(r.id + '-rate' + j); } await A.clic('.rep[data-j="1"]'); await A.regarder(r.id + '-oui' + j); await A.clic('.rang .gros'); } ok((await A.etat()).ecran === 'conteur', t + 'conteur'); await A.regarder(r.id + '-conteur');
}
async function partie(nav, l, h, base, tire) {
  const A = await ouvrir(nav, l, h, base), { p, t } = A; await A.regarder('accueil'); ok(await p.locator('.affiche').count() === 8 && await p.locator('.affiche.ici').count() === 1 && await p.locator('#retour').isVisible(), t + 'huit affiches, une qui brille'); let g = 0;
  for (const [j, r] of L.entries()) { const t0 = Date.now(); await A.clic('[data-va="' + r.id + '"]'); for (let i = 0; i < 4; i++) { g += await scene(A, r, i, tire !== (i % 2 === 1), (i + j) % 2 === 0); await A.clic('#suite'); } await apres(A, r, true); await A.clic('.rang .gros'); await raconter(A, r, j % 2 === 0); await A.clic('.gros.clair'); if (process.env.TEMPS) console.log(r.id, Date.now() - t0); }
  ok(await p.locator('.affiche .etoile').count() === 8, t + 'huit étoiles'); await A.regarder('accueil-fini'); const m = await p.evaluate(() => JSON.parse(localStorage.getItem('mythes-v1'))); ok(Object.keys(m[4]).length === 8 && Object.keys(m[7]).length === 8, t + 'la partie est gardée'); await p.reload(); await p.waitForFunction('window.Jeu'); ok(await p.locator('.affiche .etoile').count() === 8, t + 'elle se retrouve'); await A.c.close(); return g;
}
const vite = async (A, id, conte) => { const r = L.find(x => x.id === id); await A.p.evaluate(x => Jeu.ouvrir(x), id); for (let i = 0; i < 4; i++) { await scene(A, r, i, false); await A.clic('#suite'); } if (conte) { if (/joueur/.test(A.t)) await A.p.waitForTimeout(6200);      // une réussite n'est payée qu'une fois en six secondes
    await A.p.evaluate(x => Jeu.page(x, 'raconter'), id); await raconter(A, r); } };
async function reste(nav, base) {
  let A = await ouvrir(nav, 390, 844, base, { nom: 'joueur ', joueur: 6 }); const solde = () => A.p.evaluate(() => JSON.parse(localStorage.getItem('joueurs-compte-' + Joueurs.courant().id) || '{"lignes":[]}').lignes.filter(x => x.j === 'jeu-mythes').map(x => x.p));
  await vite(A, 'yi', true); await A.p.waitForTimeout(400); let s = await solde(); ok(s.length === 2 && s.every(x => x >= 1), 'joueur : jouer, puis raconter, donnent des points ' + JSON.stringify(s)); await A.p.waitForTimeout(6200); await vite(A, 'yi'); await A.p.waitForTimeout(2000); s = await solde(); ok(s.length <= 3 && (s[2] || 0) <= 1, 'joueur : rejouer rapporte peu ' + JSON.stringify(s)); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'abîmée ', avant: () => { localStorage.setItem('mythes-v1', '{"4":[1,"x"],"7":3}'); localStorage.setItem('mythes-v1-journal', '{"muet"'); } }); ok(await A.p.locator('.etoile').count() === 0, 'mémoire abîmée'); await A.clic('.affiche.ici'); ok((await A.etat()).ecran === 'scene', 'mémoire abîmée : on joue'); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'refusée ', avant: () => { Object.defineProperty(window, 'localStorage', { get() { throw new Error('refusé'); } }); } }); await vite(A, 'maui', true); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'calme ', calme: true }); await vite(A, 'thor'); await A.c.close();
}
async function vrai(nav, base) {      // au rythme normal : la main qui guide, le doigt, le clavier, la voix
  const A = await ouvrir(nav, 390, 844, base, { nom: 'rythme normal ', lent: true }), { p } = A; await p.evaluate(() => Jeu.scene('ariane', 2)); await p.waitForFunction(() => +document.querySelector('#main').style.opacity === 1); ok(true, 'la main guide');
  const chemin = await p.evaluate(() => { const f = document.querySelector('.reste'), l = f.getTotalLength(), r = []; for (let i = 0; i <= 60; i++) { const q = f.getPointAtLength(l * i / 60), e = Theatre.ecran(q.x, q.y); r.push([e.x, e.y]); } return r; }); await p.mouse.move(...chemin[0]); await p.mouse.down(); for (const c of chemin) await p.mouse.move(c[0], c[1], { steps: 3 }); await p.mouse.up(); await p.waitForFunction(() => !document.querySelector('#suite').hidden).catch(() => ok(false, 'le fil suivi d’un seul geste mène à la porte'));
  await p.evaluate(() => Jeu.scene('ariane', 1)); await p.focus('#scene [data-o="thesee"]'); for (let i = 0; i < 40 && !(await A.etat()).theatre.fini; i++) { await p.keyboard.press('Enter'); await p.waitForTimeout(20); } ok((await A.etat()).theatre.fini, 'le labyrinthe se fait au clavier');
  await p.evaluate(() => Jeu.scene('thor', 1)); const s = await p.evaluate(PAS); await tirer(p, s.a, { x: 30, y: 800 }); ok(/Pose-le/.test(await A.dit()), 'lâché trop loin : on dit où'); await p.waitForTimeout(500); const v = await p.evaluate(PAS); ok(Math.abs(v.a.x - s.a.x) < 3 && Math.abs(v.a.y - s.a.y) < 3, 'et l’objet revient'); await tirer(p, v.a, v.vers); ok((await p.evaluate(PAS)).o !== v.o, 'bien posé, il reste');
  await p.evaluate(() => Jeu.scene('jumeaux', 2)); for (let i = 0; i < 400 && !(await A.etat()).theatre.fini; i++) { const b = await p.evaluate(PAS); if (b.touche) await p.mouse.click(b.touche.x, b.touche.y); await p.waitForTimeout(60); } ok((await A.etat()).theatre.fini, 'la balle, au rythme normal');
  await A.clic('#son'); const d = await p.evaluate(() => __dit.length); await p.evaluate(() => Jeu.ouvrir('yi')); await A.clic('#aide'); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === d, 'son coupé : aucune voix'); await p.reload(); await p.waitForFunction('window.Jeu'); ok(await p.getAttribute('#son', 'aria-pressed') === 'true' && (await A.etat()).recit === 'yi', 'le silence et l’adresse sont retenus'); await A.clic('#son'); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === 1, 'réécouter');
  const tu = await p.evaluate(() => __tu); await p.evaluate(() => window.dispatchEvent(new Event('pagehide'))); ok(await p.evaluate(() => __tu) > tu, 'quitter la page fait taire'); await A.c.close();
}
(async () => {
  const { chromium } = require('playwright'), s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port + '/', nav = await chromium.launch(), T = Q ? [Q.split('x').map(Number)] : [[360, 640], [667, 375], [390, 844], [1024, 768]];
  const f = T.map(([l, h], i) => partie(nav, l, h, base, i % 2 === 1)); if (!Q) f.push(reste(nav, base), vrai(nav, base)); await Promise.all(f.map(x => x.catch(e => ok(false, String(e.stack).slice(0, 500)))));
  await nav.close(); s.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
