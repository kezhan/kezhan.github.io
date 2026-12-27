#!/usr/bin/env node
// node jeu-terre/outils/jouer.js [LxH] [--captures=DOSSIER] [--seul=id,id] : un robot fait les dix-sept expériences avec de vrais gestes, se trompe exprès, et regarde chaque écran.
// Puis : animations en vrai temps, son coupé, page quittée, clavier, mémoire abîmée, mémoire refusée, points du joueur (jamais pour un pari ni un geste). Les tailles vont ensemble : une minute environ.
'use strict';
const path = require('path'), C = require('../../outils-jeux/tous.js'), X = require('../experiences.js'), P = require('../physique.js'), D = (process.argv.find(a => /^--captures=/.test(a)) || '').slice(11), SEUL = (process.argv.find(a => /^--seul=/.test(a)) || '').slice(7), Q = process.argv.find(a => /^\d+x\d+$/.test(a)); let n = 0, ko = 0;
const LISTE = X.liste.filter(x => !SEUL || SEUL.split(',').includes(x.id)), ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, plat = t => String(t).replace(/[\u00a0\u202f]/g, ' ');
async function ouvrir(nav, l, h, base, o = {}) {
  const c = await nav.newContext({ viewport: { width: l, height: h }, hasTouch: true }), p = await c.newPage(), t = l + 'x' + h + ' ' + (o.nom || ''); p.setDefaultTimeout(12000);
  p.on('pageerror', e => ok(false, t + e.message)); p.on('response', r => { if (r.status() >= 400) ok(false, t + r.status() + ' ' + r.url()); }); p.on('request', r => { if (!r.url().startsWith(base) && !/^(blob|data):/.test(r.url())) ok(false, t + 'sort du site : ' + r.url()); });
  await p.addInitScript(() => { window.__dit = []; window.__tu = 0; if (window.speechSynthesis) { speechSynthesis.speak = u => __dit.push(u.text); speechSynthesis.cancel = () => { __tu++; }; } }); if (o.avant) await p.addInitScript(o.avant);
  if (o.joueur) { await p.goto(base + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: String(a) }).id); }, o.joueur); }
  await p.goto(base + 'jeu-terre/?graine=' + (o.graine || l) + (o.lent ? '' : '&presse')); await p.waitForFunction('window.Terre');
  const A = { p, t, c, clic: s => p.locator(s).first().click(), etat: () => p.evaluate(() => { const e = Terre.etat(); return { id: e.id, k: e.k, n: e.n, i: e.i, verrou: e.verrou, occupe: e.occupe, faits: Object.keys(e.faits), fin: e.fin, e: JSON.parse(JSON.stringify(e.e, (k, v) => k === 'img' ? undefined : v)) }; }) };
  A.regarder = async nom => {      // rien ne déborde, tout se touche, rien n'est caché, et ce qui est écrit est dit
    await p.waitForTimeout(60); const e = await p.evaluate(() => {
      const vus = [...document.querySelectorAll('button, a, input, #scene [data-g]')].filter(x => x.getClientRects().length && !x.closest('#joueurs-pastille')), F = document.querySelector('#feuille:not([hidden])'), l = F ? vus.filter(x => F.contains(x)) : vus, r = x => x.getBoundingClientRect(), nom = x => x.id || x.getAttribute('aria-label') || x.textContent.slice(0, 20), stand = document.body.className === 'e-stand', S = document.querySelector('#scene').getBoundingClientRect();
      const mots = stand && !F ? [...document.querySelectorAll('#scene text')].filter(x => x.textContent) : [];
      return { petits: l.filter(x => r(x).width < 43.5 || r(x).height < 43.5).map(x => nom(x) + ' ' + Math.round(r(x).width) + 'x' + Math.round(r(x).height)), dehors: stand && !F ? l.filter(x => r(x).left < -1 || r(x).right > innerWidth + 1 || r(x).top < -1 || r(x).bottom > innerHeight + 1).map(nom) : [], large: document.documentElement.scrollWidth - innerWidth, haut: stand ? Math.max(0, document.documentElement.scrollHeight - innerHeight) : 0, texteDehors: mots.filter(x => r(x).left < S.left - 1 || r(x).right > S.right + 1 || r(x).top < S.top - 1 || r(x).bottom > S.bottom + 1).map(x => x.textContent), minuscule: mots.filter(x => r(x).height < 10).map(x => x.textContent + ' ' + r(x).height.toFixed(1)),
        caches: F ? [] : l.filter(x => { const q = r(x), y = document.elementFromPoint(q.left + q.width / 2, q.top + q.height / 2); return y && q.top >= 0 && q.bottom <= innerHeight && !x.contains(y) && !x.closest('#scene') && !y.closest('#joueurs-pastille'); }).map(nom), coupes: [...document.querySelectorAll('#bulle, .carte b, .gros, .mots h2, .mots p')].filter(x => x.getClientRects().length && (x.scrollWidth > x.clientWidth + 1 && x.clientWidth || x.scrollHeight > x.clientHeight + 4)).map(x => x.textContent), bulle: document.querySelector('#bulle').textContent, dit: __dit[__dit.length - 1] || '', faux: /NaN|undefined|null/.test(document.body.innerText) }; });
    ok(!e.petits.length && !e.dehors.length && e.large <= 0 && !e.haut && !e.caches.length && !e.coupes.length && !e.texteDehors.length && !e.minuscule.length && !e.faux && e.bulle.length > 5, t + nom + ' ' + JSON.stringify(e)); if (!/-fin|-loin/.test(nom) && nom !== 'accueil') ok(plat(e.bulle) === plat(e.dit), t + nom + ' : la voix ne dit pas la bulle : ' + e.dit); if (D) await p.screenshot({ path: path.join(D, l + 'x' + h + '-' + nom + '.png') }); return e;
  };
  A.regler = (k, v) => p.evaluate(([k, v]) => { const r = document.querySelector('#outils [data-k="' + k + '"]'); r.value = v; r.dispatchEvent(new Event('input', { bubbles: true })); }, [k, v]);
  A.repos = () => p.waitForFunction(() => { const e = Terre.etat(); return !e.occupe; }, null, { timeout: 15000 });
  A.bouton = async nom => { await p.locator('#outils button', { hasText: nom }).first().click(); await A.repos(); };
  A.toucher = async g => { const q = await p.evaluate(g => { const r = document.querySelector('#scene [data-g="' + g + '"]').getBoundingClientRect(), s = document.querySelector('#dessin svg').getBoundingClientRect(), h = Math.max(r.top, s.top), b = Math.min(r.bottom, s.bottom); return [s.left + s.width / 2, g === 'c1' ? h + 14 : (h + b) / 2]; }, g); await p.mouse.click(q[0], q[1]); };
  A.attendre = (k, quoi) => p.waitForFunction(k => { const e = Terre.etat(); return e.k >= k && (!e.verrou || e.k === e.n); }, k, { timeout: 6000 }).catch(() => ok(false, t + quoi + ' : l’étape ' + k + ' n’est pas passée'));
  return A;
}
/* ce qu'il faut faire à chaque étape d'action ; tout passe par les vrais boutons et de vrais touchers */
const B = nom => A => A.bouton(nom), R = (k, v) => A => A.regler(k, v), suite = (...l) => async A => { for (const f of l) await f(A); }, jusque = (f, nom) => async A => { for (let i = 0; i < 90 && !f((await A.etat()).e); i++) await A.bouton(nom); };
const encore = nom => async A => { const k = (await A.etat()).k; for (let i = 0; i < 6 && (await A.etat()).k === k; i++) { await A.bouton(nom); await A.p.waitForTimeout(140); } };      // recommencer tant que l'étape n'est pas passée
const glisser = async (A, g, x, y) => { const q = await A.p.evaluate(([g, x, y]) => { const r = document.querySelector('#scene [data-g="' + g + '"]').getBoundingClientRect(), s = document.querySelector('#dessin svg').getBoundingClientRect(), k = Math.min(s.width / 360, s.height / 300); return [r.left + r.width / 2, r.top + r.height / 2, s.left + (s.width - 360 * k) / 2 + x * k, s.top + (s.height - 300 * k) / 2 + y * k]; }, [g, x, y]); await A.p.mouse.move(q[0], q[1]); await A.p.mouse.down(); await A.p.mouse.move(q[2], q[3], { steps: 6 }); await A.p.mouse.up(); await A.repos(); };
const GESTES = {
  temps: [0, R('i', 5), R('i', 11), 0, R('i', 14)], dedans: [0, R('km', 1500), B('Envoyer'), R('km', 6300)],
  faille: [0, jusque(e => e.F.seismes.length >= 1, 'Cinquante'), 0, jusque(e => e.F.seismes.length >= 4, 'Cinquante')],
  epicentre: [0, B('secousse'), suite(R('d', 30), R('d', 65)), suite(B('Station B'), R('d', 60), B('Station C'), R('d', 35)), A => glisser(A, 'etoile', 8 + 92 * 344 / 180, 26 + 58 * 344 / 180)],
  immeuble: [0, suite(R('ts', 1), B('Secouer')), suite(R('ts', 2.5), B('Secouer')), suite(B('Poser'), R('ts', 1), B('Secouer'))],
  goutte: [0, B('évaporer'), B('Neiger'), suite(B('Fondre'), B('Couler')), B('mille')], meteo: [0, suite(B('Un jour'), B('Un jour'), B('Un jour')), B('Trente'), suite(R('plus', 2), B('Trente'))],
  glace: [0, R('q', 100)], serre: [0, B('Attendre'), suite(R('g', 78), encore('Attendre')), suite(R('g', 84), encore('Attendre'))],
  gestes: [0, async A => { await A.bouton('voiture'); ok((await A.etat()).e.rang === 0 && /petit/.test(await A.p.textContent('#bulle')), A.t + 'gestes : un mauvais choix donne une aide'); for (const g of P.GESTES) await A.bouton(g.nom); }, B('éolienne')],
  baignoire: [0, B('Voir'), suite(R('but', 50), B('Voir'), R('but', 0), B('Voir'))], carotte: [0, R('ka', 20), R('ka', 130), 0, B('Ajouter')],
  plaques: [0, async A => { await glisser(A, 'g', 150, 150); }, suite(B('Gauche'), R('km', 300)), R('km', -300)],
  roches: [0, async A => { await A.bouton('Empiler'); ok((await A.etat()).e.r === 'granite' && /grains/.test(await A.p.textContent('#bulle')), A.t + 'roches : un geste impossible donne une aide'); await A.bouton('Pluie'); }, B('Empiler'), B('Enfouir'), suite(B('Chauffer'), B('Refroidir'))],
  couches: [0, async A => { await A.toucher('c4'); ok((await A.etat()).e.rang === 0, A.t + 'couches : se tromper ne casse rien'); for (const c of ['c1', 'c2', 'c3', 'c4']) await A.toucher(c); }],
  dater: [0, R('t', 704), 0, R('t', 2112)], annee: [0, R('h', 5.5), R('h', 23.2), B('Agrandir')]
};
async function stand(A, x, regarder = true) {
  let rate = false; for (let k = 0; k < 30; k++) {
    const s = await A.etat(); if (s.k >= s.n || s.fin) break; const q = x.etapes[s.i], g = (GESTES[x.id] || [])[s.i], revient = k >= x.etapes.length;
    if (regarder) await A.regarder(x.id + '-' + (k + 1)); if (q.pari) await A.clic('.parier[data-n="' + (k % q.pari.length) + '"]'); else if (q.choix) { if (!rate && !revient) { rate = true; await A.clic('.reponse:not([data-n="0"])'); ok(await A.p.locator('.reponse.faux').count() === 1 && (await A.etat()).n === x.etapes.length + 1, A.t + x.id + ' : une erreur se voit, et la question reviendra'); } await A.clic('.reponse[data-n="0"]'); } else await g(A); await A.attendre(s.k + 1, x.id);
  }
  ok((await A.etat()).k === x.etapes.length + (x.etapes.some(q => q.choix) ? 1 : 0), A.t + x.id + ' : la question ratée est revenue une fois');
  await A.p.waitForFunction(() => Terre.etat().fin && /^Tu as compris/.test(__dit[__dit.length - 1] || '')).catch(() => ok(false, A.t + x.id + ' : pas de fin')); if (!regarder) return; const v = await A.regarder(x.id + '-fin'); ok([x.idee, x.sait, x.peut].every(t => plat(v.dit).includes(t)), A.t + x.id + ' : l’idée, la preuve et l’usage sont dits');
}
async function partie(nav, l, h, base) {
  const A = await ouvrir(nav, l, h, base), { p, t, clic } = A; await A.regarder('accueil'); ok(await p.locator('.carte').count() === 17 && await p.locator('.carte.ici').count() === 1, t + 'dix-sept cartes, une qui brille');
  if (SEUL) { for (const x of LISTE) { await p.evaluate(id => Terre.ouvrir(id), x.id); await stand(A, x); } return A.c.close(); }
  await clic('.carte.ici'); ok((await A.etat()).id === 'temps' && /océan Atlantique/.test(await p.evaluate(() => __dit.at(-1))), t + 'on joue tout de suite');
  for (const [i, x] of X.chemin.entries()) { ok((await A.etat()).id === x.id, t + 'Continuer mène à ' + x.id); await stand(A, x); if (!i) { await clic('#plusloin'); ok((await p.evaluate(() => __dit.at(-1))) === x.loin, t + 'plus loin est lu'); } if (!i || x.id === 'baignoire') { if (i) await clic('#plusloin'); await A.regarder(x.id + '-loin'); } await clic('#suite'); }
  ok((await A.etat()).faits.length === 17 && await p.locator('.etoile').count() === 17, t + 'dix-sept étoiles'); await A.regarder('accueil-fini'); await p.reload(); await p.waitForFunction('window.Terre'); ok(await p.locator('.etoile').count() === 17, t + 'les étoiles restent');
  await p.evaluate(() => Terre.ouvrir('dedans')); await p.setViewportSize({ width: h, height: l }); await p.waitForTimeout(80); await A.regarder('dedans-tourne'); await A.c.close();
}
/* en vrai temps : le jeu attend la fin d'un geste, on ne relance pas par-dessus, et partir au milieu ne casse rien */
async function vrai_temps(nav, base) {
  const A = await ouvrir(nav, 390, 844, base, { nom: 'vrai temps ', lent: true }), { p } = A; await p.evaluate(() => Terre.ouvrir('faille')); await A.clic('.parier'); await A.attendre(1, 'faille');
  for (let i = 0; i < 12 && !(await A.etat()).e.F.seismes.length; i++) { await p.locator('#outils button', { hasText: 'Cinquante' }).click(); await p.waitForTimeout(80); if (!(await A.etat()).e.F.seismes.length) await A.repos(); }
  await p.waitForTimeout(700); let e = await A.etat(); ok(e.occupe && e.k === 1, 'le séisme se voit avant la suite'); await p.locator('#outils button').first().click({ force: true }); ok((await A.etat()).e.F.t === e.e.F.t, 'toucher pendant le séisme ne relance pas'); if (D) await p.screenshot({ path: path.join(D, 'faille-seisme.png') }); await A.attendre(2, 'faille');
  await p.evaluate(() => Terre.ouvrir('serre')); await A.clic('.parier'); await A.attendre(1, 'serre'); await p.locator('#outils button').click(); await p.waitForTimeout(500); await A.clic('#maison'); await p.waitForTimeout(400); ok((await A.etat()).id === null, 'partir au milieu');
  await p.evaluate(() => Terre.ouvrir('temps')); await A.clic('.parier'); await A.regler('i', 5); await p.waitForTimeout(150); await A.regler('i', 9); await p.waitForTimeout(900); ok((await A.etat()).k === 1, 'passer sur la bonne réponse ne suffit pas'); await A.regler('i', 5); await A.attendre(2, 'temps');
  await p.evaluate(() => Terre.ouvrir('plaques')); await A.clic('.parier'); await A.attendre(1, 'plaques'); await glisser(A, 'd', 210, 150); e = await A.etat(); ok(e.e.km > 200, 'la plaque se tire au doigt : ' + e.e.km);
  const avant = await p.evaluate(() => __tu); await p.evaluate(() => window.dispatchEvent(new Event('pagehide'))); ok(await p.evaluate(() => __tu) > avant, 'quitter la page fait taire');
  await A.clic('#son'); const d = await p.evaluate(() => __dit.length); await p.evaluate(() => Terre.ouvrir('glace')); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === d, 'son coupé : aucune voix'); await p.reload(); await p.waitForFunction('window.Terre'); ok(await p.getAttribute('#son', 'aria-pressed') === 'true', 'le silence est retenu'); await A.clic('#son'); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === 1, 'réécouter');
  await p.evaluate(() => Terre.ouvrir('couches')); await A.clic('.parier'); await A.attendre(1, 'couches'); await p.locator('#scene [data-g="c1"]').focus(); await p.keyboard.press('Enter'); ok((await A.etat()).e.rang === 1 && await p.evaluate(() => document.activeElement.dataset.g) === 'c1', 'le clavier choisit et garde sa place'); await A.c.close();
}
async function memoire(nav, base) {
  let A = await ouvrir(nav, 390, 844, base, { nom: 'joueur ', joueur: 7 }); const solde = () => A.p.evaluate(() => { const j = Joueurs.courant(); return JSON.parse(localStorage.getItem('joueurs-compte-' + j.id) || '{"lignes":[]}').lignes.filter(x => x.j === 'jeu-terre').map(x => x.p); });
  await A.p.evaluate(() => Terre.ouvrir('glace')); await A.clic('.parier'); await A.attendre(1, 'glace'); await A.regler('q', 100); await A.attendre(2, 'glace'); await A.p.waitForTimeout(600); ok((await solde()).length === 0, 'joueur : ni le pari ni le geste ne donnent de point'); await A.clic('#maison');
  await A.p.evaluate(() => Terre.ouvrir('glace')); await stand(A, X.liste.find(x => x.id === 'glace'), false); await A.p.waitForTimeout(700); let s = await solde(); ok(s.length === 1 && s[0] > 0, 'joueur : une expérience comprise donne des points ' + JSON.stringify(s)); await A.clic('#encore'); await stand(A, X.liste.find(x => x.id === 'glace'), false); await A.p.waitForTimeout(700); ok((await solde()).length === 1, 'joueur : une seule fois'); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'grand ', joueur: 11 }); ok(await A.p.evaluate(() => Terre.conseil().niv) >= 9, 'joueur avancé : la carte qui brille est plus loin'); await A.c.close();
  for (const v of ['{"faits":[1]}', '[]', 'xx', '{"faits":{"inconnu":1,"temps":"1"}}', 'null']) { A = await ouvrir(nav, 390, 844, base, { nom: 'abîmé ', avant: 'try { localStorage.setItem("terre-v1", ' + JSON.stringify(v) + '); } catch (e) {}' }); ok(await A.p.locator('.carte').count() === 17 && await A.p.locator('.etoile').count() === 0, 'mémoire abîmée ' + v); await A.c.close(); }
  A = await ouvrir(nav, 390, 844, base, { nom: 'refusé ', avant: 'Object.defineProperty(window, "localStorage", { get: function () { throw new Error("non"); } });' }); await A.clic('.carte.ici'); await stand(A, X.chemin[0], false); ok((await A.etat()).fin, 'sans mémoire, on joue'); await A.c.close();
}
(async () => {
  const s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch(), T = Q ? [Q] : ['360x640', '390x844', '667x375', '1024x768']; if (D) require('fs').mkdirSync(D, { recursive: true });
  const l = T.map(q => () => partie(nav, ...q.split('x').map(Number), base)); if (!Q && !SEUL) l.push(() => vrai_temps(nav, base), () => memoire(nav, base)); await Promise.all([0, 1, 2].map(async () => { let f; while ((f = l.shift())) await f().catch(e => ok(false, String(e).split('\n').slice(0, 3).join(' '))); }));
  await nav.close(); s.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
