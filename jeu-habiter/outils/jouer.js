#!/usr/bin/env node
// node jeu-habiter/outils/jouer.js [LxH] [etoile : la marche ★] [--captures=DOSSIER] [--seul=id,id] : un robot joue les dix-sept situations avec de vrais gestes (glisser, toucher puis toucher), se trompe exprès, et regarde chaque écran.
// Puis, sans taille donnée : temps réel, son, clavier, mémoire abîmée ou refusée, points du joueur. Donner une taille par commande pour rester sous la minute.
'use strict';
const path = require('path'), C = require('../../outils-jeux/tous.js'), V = require('../situations.js'), S = require('./solution.js'), arg = k => (process.argv.find(a => a.startsWith('--' + k + '=')) || '').slice(k.length + 3), D = arg('captures'), SEUL = arg('seul'), Q = process.argv.find(a => /^\d+x\d+$/.test(a)), NB = V.liste.length; let n = 0, ko = 0;
const LISTE = V.liste.filter(x => !SEUL || SEUL.split(',').includes(x.id)), ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
async function ouvrir(nav, l, h, base, o = {}) {
  const c = await nav.newContext({ viewport: { width: l, height: h }, hasTouch: true }), p = await c.newPage(), t = l + 'x' + h + ' ' + (o.nom || ''); p.setDefaultTimeout(9000);
  p.on('pageerror', e => ok(false, t + e.message)); p.on('response', r => { if (r.status() >= 400) ok(false, t + r.status() + ' ' + r.url()); }); p.on('request', r => { if (!r.url().startsWith(base) && !/^(blob|data):/.test(r.url())) ok(false, t + 'sort du site : ' + r.url()); });
  await p.addInitScript(() => { window.__dit = []; window.__tu = 0; if (window.speechSynthesis) { speechSynthesis.speak = u => __dit.push(u.text); speechSynthesis.cancel = () => { __tu++; }; } }); if (o.avant) await p.addInitScript(o.avant);
  if (o.joueur) { await p.goto(base + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: String(a) }).id); }, o.joueur); }
  await p.goto(base + 'jeu-habiter/?graine=' + (o.graine || l) + (o.lent ? '' : '&presse')); await p.waitForFunction('window.Habiter');
  const A = { p, t, c, clic: s => p.locator(s).first().click(), bulle: () => p.evaluate(() => document.querySelector('#bulle').textContent), etat: () => p.evaluate(() => { const e = Habiter.etat(); return { id: e.id, k: e.k, n: e.n, i: e.i, main: e.main, verrou: e.verrou, occupe: e.occupe, faits: Object.keys(e.faits), fin: e.fin, e: JSON.parse(JSON.stringify(e.e)) }; }) };
  A.repos = () => p.waitForFunction(() => { const e = Habiter.etat(); return !e.occupe && !e.verrou || e.fin; });
  A.centre = s => p.evaluate(s => { const g = document.querySelector('#scene ' + s), r = (g.querySelector('.prise, .cible') || g).getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }, s);
  // un endroit peut être couvert par des pièces : on vise un point libre
  A.libre = z => p.evaluate(z => { const r = document.querySelector('#scene [data-z="' + z + '"] .cible').getBoundingClientRect(); for (const a of [0.5, 0.3, 0.7, 0.15, 0.85]) for (const b of [0.5, 0.2, 0.8, 0.08, 0.92]) { const X = r.left + r.width * a, Y = r.top + r.height * b, e = document.elementFromPoint(X, Y), g = e && e.closest('[data-z], [data-g], [data-p]'); if (g && g.dataset.z === z) return [X, Y]; } return null; }, z);
  A.geste = async (c, glisse) => {
    if (c.b !== undefined) return p.locator('#outils .gros').nth(c.b).click(); if (c.g) { const q = await A.centre('[data-g="' + c.g + '"]'); return p.mouse.click(q[0], q[1]); }
    const a = await A.centre('[data-p="' + c.p + '"]');
    if (glisse) { const b = await A.centre('[data-z="' + c.z + '"]'); await p.mouse.move(a[0], a[1]); await p.mouse.down(); await p.mouse.move((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, { steps: 2 }); await p.mouse.move(b[0], b[1], { steps: 2 }); return p.mouse.up(); }
    const b = await A.libre(c.z); if (!b) { ok(false, t + 'endroit entièrement couvert ' + JSON.stringify(c)); return A.geste(c, true); } if ((await A.etat()).main !== c.p) { await p.touchscreen.tap(a[0], a[1]); await p.waitForFunction(q => Habiter.etat().main === q, c.p); }      // déjà en main : la toucher encore la reposerait
    await p.touchscreen.tap(b[0], b[1]);
  };
  A.regarder = async nom => {      // rien ne déborde, tout se touche, rien n'est coupé
    await p.waitForTimeout(40); const e = await p.evaluate(() => {
      const F = document.querySelector('#feuille:not([hidden])'), vus = [...document.querySelectorAll('button, a, #scene [data-g], #scene [data-p], #plan [data-l]')].filter(x => x.getClientRects().length && !x.closest('#joueurs-pastille')), l = F ? vus.filter(x => F.contains(x)) : vus, r = x => (x.querySelector && x.querySelector('.prise') || x).getBoundingClientRect(), nom = x => x.id || x.getAttribute('aria-label') || x.textContent.slice(0, 20), stand = document.body.className === 'e-stand', S = document.querySelector('#scene').getBoundingClientRect(), mots = stand && !F ? [...document.querySelectorAll('#scene text')].filter(x => x.textContent) : [];
      return { petits: l.filter(x => r(x).width < 43.5 || r(x).height < 43.5).map(x => nom(x) + ' ' + Math.round(r(x).width) + 'x' + Math.round(r(x).height)), dehors: stand && !F ? l.filter(x => r(x).left < -1 || r(x).right > innerWidth + 1 || r(x).top < -1 || r(x).bottom > innerHeight + 1).map(nom) : [], large: document.documentElement.scrollWidth - innerWidth, haut: stand ? Math.max(0, document.documentElement.scrollHeight - innerHeight) : 0, coupes: mots.filter(x => r(x).left < S.left - 1 || r(x).right > S.right + 1 || r(x).top < S.top - 1 || r(x).bottom > S.bottom + 1).map(x => x.textContent), minuscule: mots.filter(x => r(x).height < 12.5).map(x => x.textContent + ' ' + r(x).height.toFixed(1)), serre: [...document.querySelectorAll('button')].filter(x => x.getClientRects().length && x.scrollWidth > x.clientWidth + 2).map(nom) };
    });
    ok(!e.petits.length, t + nom + ' : trop petit ' + e.petits); ok(!e.dehors.length, t + nom + ' : hors de l’écran ' + e.dehors); ok(e.large <= 0, t + nom + ' : déborde de ' + e.large); ok(e.haut <= 1, t + nom + ' : il faut faire défiler de ' + e.haut); ok(!e.coupes.length, t + nom + ' : texte coupé ' + e.coupes); ok(!e.minuscule.length, t + nom + ' : texte minuscule ' + e.minuscule); ok(!e.serre.length, t + nom + ' : bouton trop serré ' + e.serre); if (D) await p.screenshot({ path: path.join(D, l + 'x' + h + '-' + nom + '.png') });
  };
  return A;
}
let tourne = 0;
async function jouer(A, x, soigne) {      // d'un bout à l'autre ; soigne : on regarde et l'on se trompe
  const { p, t } = A; let vues = {}, garde = 0, rate = 0;
  while (garde++ < 90) {
    await A.repos(); const s = await A.etat(); if (s.fin) break; const q = x.etapes[s.i], ici = x.id + '-' + (s.i + 1), neuf = !vues[s.i]; vues[s.i] = 1; if (soigne && neuf) await A.regarder(ici);
    if (q.pari) { await p.locator('.parier').nth(tourne++ % q.pari.length).click(); await p.waitForFunction(k => Habiter.etat().k > k, s.k); continue; }
    if (q.choix) { if (soigne && neuf) { rate++; await A.clic('.reponse[data-n="1"]'); ok((await A.etat()).n === s.n + 1, t + ici + ' : la question ratée revient à la fin'); } await A.clic('.reponse[data-n="0"]'); await p.waitForFunction(k => { const e = Habiter.etat(); return e.fin || e.k > k && !e.verrou; }, s.k); continue; }
    if (soigne && neuf) { const f = S.travers(x, s.e); if (f) { await A.geste(f, tourne++ % 2); const b = await A.etat(); ok(JSON.stringify(b.e) === JSON.stringify(s.e) && b.k === s.k, t + ici + ' : un geste de travers ne coûte rien'); ok(await A.bulle() !== x.etapes[s.i].dit, t + ici + ' : un conseil'); if (D) await p.screenshot({ path: path.join(D, t.trim() + '-' + ici + '-conseil.png') }); } }
    const c = S.coup(x, s.e), av = JSON.stringify(s.e); await A.geste(c, tourne++ % 2); await p.waitForFunction(([a, k]) => { const e = Habiter.etat(); return JSON.stringify(e.e) !== a || e.k !== k; }, [av, s.k]).catch(() => 0); const b = await A.etat(); ok(JSON.stringify(b.e) !== av || b.k > s.k, t + ici + ' : le geste ' + JSON.stringify(c) + ' agit'); if (JSON.stringify(b.e) === av && b.k === s.k) return;
    if (soigne && neuf) { await A.repos(); if ((await A.etat()).k === s.k) await A.regarder(ici + '-apres'); }
  }
  const f = await A.etat(); ok(f.fin && f.faits.includes(x.id), t + x.id + ' : réussie'); if (!soigne || !f.fin) return; ok(f.n === x.etapes.length + rate, t + x.id + ' : longueur ' + f.n); await A.regarder(x.id + '-fin'); const b = p.locator('.tourne').first(); await b.click(); ok(await b.locator('span').isVisible() && await p.evaluate(() => __dit.at(-1).length > 20), t + x.id + ' : la réponse se montre et se dit');
}
async function partie(nav, l, h, base) {
  const A = await ouvrir(nav, l, h, base), { p, t } = A; await A.regarder('accueil'); ok(await p.locator('.carte.ici').count() === 1, t + 'une carte brille');
  for (let i = 0; i < 5; i++) { const q = await p.evaluate(i => { const r = document.querySelector('[data-l="' + i + '"]').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height * 0.4]; }, i); await p.evaluate(() => scrollTo(0, 0)); await p.mouse.click(q[0], q[1]); ok(await p.locator('[data-l="' + i + '"][aria-pressed="true"]').count() === 1 && await p.locator('.carte').count() > 3, t + 'le lieu ' + (i + 1) + ' s’ouvre'); await p.evaluate(() => scrollTo(0, 0)); await A.regarder('lieu-' + (i + 1)); }
  for (const x of LISTE) { await p.evaluate(i => Habiter.ouvrir(i), x.id); await jouer(A, x, true); }
  if (!SEUL) { await p.evaluate(() => Habiter.accueil()); ok((await A.etat()).faits.length === NB, t + 'tout est réussi'); await A.regarder('accueil-fini'); await p.reload(); await p.waitForFunction('window.Habiter'); ok((await A.etat()).faits.length === NB, t + 'et retenu'); await p.evaluate(() => Habiter.ouvrir('marseille')); await p.setViewportSize({ width: h, height: l }); await A.regarder('marseille-tourne'); }
  await A.c.close();
}
/* la marche ★ : un enfant de trois ans ; une erreur à chaque question, et le bouton qui la met et l'enlève */
async function etoile(nav, l, h, base) {
  const PE = require('../petits.js'), A = await ouvrir(nav, l, h, base, { nom: 'étoile ', joueur: 3 }), { p, t } = A, dit = () => p.evaluate(() => __dit.at(-1)), ids = V.liste.filter(x => PE.liste[x.id]).map(x => x.id); await A.regarder('accueil-etoile'); ok(await p.evaluate(() => Habiter.etat().petit) && await p.locator('.carte.ici').count() === 1, t + 'la marche ★ est proposée');
  for (const [n, id] of ids.entries()) {
    if (n) await A.clic('#suite'); else await A.clic('.carte.ici'); const x = V.un(id), q = PE.etape(x); ok((await A.etat()).id === id, t + 'étoile : ' + id); let vu = -1;
    for (let g = 0; g < 60; g++) {
      await A.repos(); const s = await A.etat(); if (s.fin) break; const neuf = vu !== s.i; vu = s.i; if (neuf) await A.regarder('etoile-' + id + s.i);
      if (q.etapes[s.i].duo) { await A.clic('.reponse[data-n="1"]'); ok(await p.locator('.reponse.faux').count() === 1 && (await A.etat()).n === s.n, t + id + ' : une erreur est expliquée'); await A.regarder('etoile-' + id + s.i + '-rate'); await A.clic('.reponse[data-n="0"]'); await p.waitForFunction(() => Habiter.etat().fin); continue; }
      const av = JSON.stringify(s.e); await A.geste(S.coup(x, s.e), g % 2); await p.waitForFunction(([a, k]) => { const e = Habiter.etat(); return JSON.stringify(e.e) !== a || e.k !== k; }, [av, s.k]);
    }
    ok((await A.etat()).fin, t + id + ' : réussie'); await A.regarder('etoile-' + id + '-fin');
  }
  ok(await p.evaluate(() => Object.keys(Habiter.etat().petits).length) === ids.length && !(await A.etat()).faits.length, t + 'gardé à part'); await A.clic('#suite'); ok(await p.locator('.carte.ici').count() === 0 && /rejouer|again/.test(await dit()), t + 'tout est joué');
  await A.clic('#etoile'); ok(!(await p.evaluate(() => Habiter.etat().petit)), t + 'le bouton enlève ★'); await p.evaluate(i => Habiter.ouvrir(i), ids[0]); ok((await A.etat()).n === V.un(ids[0]).etapes.length, t + 'la vraie situation revient'); await A.c.close();
}
async function reste(nav, base) {
  let A = await ouvrir(nav, 390, 844, base, { nom: 'vrai temps ', lent: true }), p = A.p; await p.evaluate(() => Habiter.ouvrir('lapaz')); await A.clic('.parier'); await A.repos(); await A.clic('#outils button'); await p.waitForTimeout(1200); let e = await A.etat(); ok(e.occupe && e.e.k > 0 && e.e.k < 1, 'le voyage se déroule sous les yeux'); if (D) await p.screenshot({ path: path.join(D, 'voyage-en-cours.png') }); await A.clic('#maison'); await p.waitForTimeout(300); ok((await A.etat()).id === null, 'partir au milieu');
  await p.evaluate(() => Habiter.ouvrir('voir')); await A.clic('.parier'); await A.repos(); const a = await A.centre('[data-p="p0"]'); await p.mouse.move(...a); await p.mouse.down(); await p.mouse.move(a[0] + 30, a[1] + 40, { steps: 3 }); ok(await p.locator('.vole').count() === 1, 'la pièce suit le doigt'); await p.evaluate(() => scrollTo(0, 0)); await p.mouse.move(a[0], a[1]); await p.mouse.move(2, 60); await p.mouse.up(); ok((await A.etat()).e.mis.every(v => !v) && await p.locator('.vole').count() === 0, 'lâchée nulle part, elle revient');
  await p.locator('[data-p="p0"]').focus(); await p.keyboard.press('Enter'); ok((await A.etat()).main === 'p0', 'clavier : prendre'); await p.locator('[data-z="z0"]').focus(); await p.keyboard.press('Enter'); ok((await A.etat()).e.mis[0] === 1, 'clavier : poser'); await A.geste({ p: 'p1', z: 'z2' }); const c = await A.bulle(); await A.clic('#redire'); ok(await A.bulle() !== c && /image/.test(await A.bulle()), 'réécouter ramène la consigne');
  const tu = await p.evaluate(() => __tu); await p.evaluate(() => window.dispatchEvent(new Event('pagehide'))); ok(await p.evaluate(() => __tu) > tu, 'quitter fait taire'); await A.clic('#son'); const d = await p.evaluate(() => __dit.length); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === d, 'son coupé'); await p.reload(); await p.waitForFunction('window.Habiter'); ok(await p.getAttribute('#son', 'aria-pressed') === 'true', 'silence retenu'); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'joueur ', joueur: 5 }); p = A.p; const solde = () => p.evaluate(() => JSON.parse(localStorage.getItem('joueurs-compte-' + Joueurs.courant().id) || '{"lignes":[]}').lignes.filter(x => x.j === 'jeu-habiter').map(x => x.p)), F = V.un('gois'); ok(await p.evaluate(() => Habiter.conseil().niv) <= 6, 'petit joueur : une situation facile brille'); await p.evaluate(() => document.querySelector('#etoile').click());      // la suite essaie la vraie situation
  await p.evaluate(() => Habiter.ouvrir('gois')); await A.clic('.parier'); await A.repos(); await p.waitForTimeout(500); ok((await solde()).length === 0, 'ni le pari ni le geste ne donnent de point'); await jouer(A, F, false); await p.waitForTimeout(700); const s = await solde(); ok(s.length === 1 && s[0] > 0, 'une situation réussie donne des points ' + JSON.stringify(s)); await A.clic('#encore'); await jouer(A, F, false); await p.waitForTimeout(700); ok((await solde()).length === 1, 'une seule fois'); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'grand ', joueur: 11 }); ok(await A.p.evaluate(() => Habiter.conseil().niv) >= 8, 'grand joueur : plus loin'); await A.c.close();
  for (const v of ['{"faits":[1]}', '[]', 'xx', '{"faits":{"inconnu":1,"gois":"1"}}', 'null']) { A = await ouvrir(nav, 390, 844, base, { nom: 'abîmé ', avant: 'try { localStorage.setItem("habiter-v1", ' + JSON.stringify(v) + '); } catch (e) {}' }); ok((await A.etat()).faits.length === 0 && await A.p.locator('.carte').count() > 4, 'mémoire abîmée ' + v); await A.c.close(); }
  A = await ouvrir(nav, 390, 844, base, { nom: 'refusé ', avant: 'Object.defineProperty(window, "localStorage", { get: function () { throw new Error("non"); } });' }); await A.clic('.carte.ici'); await jouer(A, V.un('voir'), false); await A.c.close();
}
(async () => {
  const s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch(), T = Q ? [Q] : ['390x844', '844x390', '1024x768', '768x1024', '320x568']; if (D) require('fs').mkdirSync(D, { recursive: true });
  const PET = process.argv.includes('etoile'), l = T.map(q => () => (PET ? etoile : partie)(nav, ...q.split('x').map(Number), base)); if (!Q && !SEUL && !PET) l.push(() => reste(nav, base)); if (process.argv.includes('--reste')) l.splice(0, 9, () => reste(nav, base)); await Promise.all([0, 1, 2].map(async () => { let f; while ((f = l.shift())) await f().catch(e => ok(false, String(e).split('\n').slice(0, 3).join(' '))); }));
  await nav.close(); s.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
