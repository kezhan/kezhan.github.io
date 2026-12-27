#!/usr/bin/env node
// node jeu-philo/outils/jouer.js [LxH] [--captures=DOSSIER] [--seul=id,id] : un robot explore les dix-sept questions avec de vrais gestes, change d'avis, se trompe exprès, et regarde chaque écran.
// Puis : animations en vrai temps, son coupé, page quittée, clavier, mémoire abîmée, mémoire refusée, points du joueur (jamais pour un avis), et la preuve qu'aucun avis n'est gardé. Les tailles vont ensemble : une minute environ.
'use strict';
const path = require('path'), C = require('../../outils-jeux/tous.js'), X = require('../questions.js'), T = require('../penseurs.js'), G = require('./gestes.js'), D = (process.argv.find(a => /^--captures=/.test(a)) || '').slice(11), SEUL = (process.argv.find(a => /^--seul=/.test(a)) || '').slice(7), Q = process.argv.find(a => /^\d+x\d+$/.test(a)), NB = X.liste.length; let n = 0, ko = 0;
const LISTE = X.liste.filter(x => !SEUL || SEUL.split(',').includes(x.id)), ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, plat = t => String(t).replace(/[\u00a0\u202f]/g, ' ');
async function ouvrir(nav, l, h, base, o = {}) {
  const c = await nav.newContext({ viewport: { width: l, height: h }, hasTouch: true }), p = await c.newPage(), t = l + 'x' + h + ' ' + (o.nom || ''); p.setDefaultTimeout(12000);
  p.on('pageerror', e => ok(false, t + e.message)); p.on('response', r => { if (r.status() >= 400) ok(false, t + r.status() + ' ' + r.url()); }); p.on('request', r => { if (!r.url().startsWith(base) && !/^(blob|data):/.test(r.url())) ok(false, t + 'sort du site : ' + r.url()); });
  await p.addInitScript(() => { window.__dit = []; window.__tu = 0; if (window.speechSynthesis) { speechSynthesis.speak = u => __dit.push(u.text); speechSynthesis.cancel = () => { __tu++; }; } }); if (o.avant) await p.addInitScript(o.avant);
  if (o.joueur) { await p.goto(base + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: String(a) }).id); }, o.joueur); }
  await p.goto(base + 'jeu-philo/?graine=' + (o.graine || l) + (o.lent ? '' : '&presse')); await p.waitForFunction('window.Philo');
  const A = { p, t, c, clic: s => p.locator(s).first().click(), bulle: () => p.textContent('#bulle'), etat: () => p.evaluate(() => { const e = Philo.etat(); return { id: e.id, k: e.k, n: e.n, i: e.i, verrou: e.verrou, occupe: e.occupe, faits: Object.keys(e.faits), fin: e.fin, e: JSON.parse(JSON.stringify(e.e)) }; }) };
  A.regarder = async nom => {      // rien ne déborde, tout se touche, rien n'est caché, et ce qui est écrit est dit
    await p.waitForTimeout(60); const e = await p.evaluate(() => {
      const vus = [...document.querySelectorAll('button, a, input, #scene [data-g]')].filter(x => x.getClientRects().length && !x.closest('#joueurs-pastille')), F = document.querySelector('#feuille:not([hidden])'), l = F ? vus.filter(x => F.contains(x)) : vus, r = x => x.getBoundingClientRect(), nom = x => x.id || x.getAttribute('aria-label') || x.textContent.slice(0, 20), stand = document.body.className === 'e-stand', S = document.querySelector('#scene').getBoundingClientRect();
      const mots = stand && !F ? [...document.querySelectorAll('#scene text')].filter(x => x.textContent) : [];
      return { petits: l.filter(x => r(x).width < 43.5 || r(x).height < 43.5).map(x => nom(x) + ' ' + Math.round(r(x).width) + 'x' + Math.round(r(x).height)), dehors: stand && !F ? l.filter(x => r(x).left < -1 || r(x).right > innerWidth + 1 || r(x).top < -1 || r(x).bottom > innerHeight + 1).map(nom) : [], large: document.documentElement.scrollWidth - innerWidth, haut: stand ? Math.max(0, document.documentElement.scrollHeight - innerHeight) : 0, texteDehors: mots.filter(x => r(x).left < S.left - 1 || r(x).right > S.right + 1 || r(x).top < S.top - 1 || r(x).bottom > S.bottom + 1).map(x => x.textContent), minuscule: mots.filter(x => r(x).height < 10).map(x => x.textContent + ' ' + r(x).height.toFixed(1)),
        // un mot qui sort de sa fiche, ou deux textes l'un sur l'autre
        chevauche: mots.flatMap((a, i) => mots.slice(i + 1).filter(b => { const p = r(a), q = r(b), h = Math.min(p.bottom, q.bottom) - Math.max(p.top, q.top); return Math.min(p.right, q.right) - Math.max(p.left, q.left) > 2 && h > 0.55 * Math.min(p.height, q.height); }).map(b => a.textContent + ' / ' + b.textContent)),
        caches: F ? [] : l.filter(x => { const q = r(x), y = document.elementFromPoint(q.left + q.width / 2, q.top + q.height / 2); return y && q.top >= 0 && q.bottom <= innerHeight && !x.contains(y) && !x.closest('#scene') && !y.closest('#joueurs-pastille'); }).map(nom), coupes: [...document.querySelectorAll('#bulle, .carte b, .gros, .route h2, .visage b, .liens a')].filter(x => x.getClientRects().length && (x.scrollWidth > x.clientWidth + 1 && x.clientWidth || x.scrollHeight > x.clientHeight + 4)).map(x => x.textContent),
        bulle: document.querySelector('#bulle').textContent, dit: __dit[__dit.length - 1] || '', choix: F ? [] : [...document.querySelectorAll('.question .gros')].map(x => x.textContent), faux: /NaN|undefined|null/.test(document.body.innerText + document.querySelector('#scene').textContent) }; });
    ok(!e.petits.length && !e.dehors.length && e.large <= 0 && !e.haut && !e.caches.length && !e.coupes.length && !e.texteDehors.length && !e.minuscule.length && !e.chevauche.length && !e.faux && e.bulle.length > 5, t + nom + ' ' + JSON.stringify(e)); if (!/-fin|-loin/.test(nom) && nom !== 'accueil') ok(plat(e.dit).startsWith(plat(e.bulle)) && e.choix.every(c => plat(e.dit).includes(plat(c))), t + nom + ' : la voix ne dit pas tout : ' + e.dit); if (D) await p.screenshot({ path: path.join(D, l + 'x' + h + '-' + nom + '.png') }); return e;
  };
  A.regler = (k, v) => p.evaluate(([k, v]) => { const r = document.querySelector('#outils [data-k="' + k + '"]'); r.value = v; r.dispatchEvent(new Event('input', { bubbles: true })); }, [k, v]);
  A.repos = () => p.waitForFunction(() => !Philo.etat().occupe, null, { timeout: 15000 });
  A.bouton = async nom => { await p.locator('#outils button', { hasText: nom }).first().click(); await A.repos(); };
  A.toucher = async g => { const q = await p.evaluate(g => { const r = document.querySelector('#scene [data-g="' + g + '"]').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height * 0.6]; }, g); await p.mouse.click(q[0], q[1]); };
  A.attendre = (k, quoi) => p.waitForFunction(k => { const e = Philo.etat(); return e.k >= k && (!e.verrou || e.k === e.n); }, k, { timeout: 6000 }).catch(() => ok(false, t + quoi + ' : l’étape ' + k + ' n’est pas passée'));
  A.conseil = async (motif, quoi) => ok(motif.test(plat(await A.bulle())), t + quoi + ' : conseil attendu, lu « ' + await A.bulle() + ' »'); return A;
}
/* les gestes de la fiche, avec les vrais boutons et de vrais touchers */
async function geste(A, x, i) {
  const l = G.liste(x, (await A.etat()).e, i);
  for (const g of l) { const v = g.slice(2); if (g[0] === 't') { await A.toucher(v); await A.repos(); } else if (g[0] === 'b') await A.bouton(v); else { const [k, n] = v.split('='); await A.regler(k, +n); await A.p.waitForTimeout(30); } }
}
async function question(A, x, regarder = true) {
  let rate = null; const E = x.etapes, { p, t } = A;
  for (let n = 0; n < 40; n++) {
    const s = await A.etat(); if (s.k >= s.n || s.fin) break; const q = E[s.i], revient = rate && rate.i === s.i;
    if (regarder) await A.regarder(x.id + '-' + (s.k + 1) + (revient ? '-revient' : ''));
    if (q.avis) { const l = await p.locator('.parier').allTextContents(); ok(q.pari ? l.length === q.avis.length : plat(l.at(-1)) === 'Je ne sais pas', t + x.id + ' : on peut ne pas savoir ' + l); const der = s.i === E.length - 1; await A.clic('.parier[data-n="' + (der ? 1 : 0) + '"]'); }
    else if (q.qui) await A.bouton('Continuer');
    else if (q.choix) {
      const mots = async () => JSON.stringify((await p.locator('.reponse').allTextContents()).sort());
      if (!rate) { rate = { i: s.i, mots: await mots() }; await A.clic('.reponse:not([data-n="0"])'); ok(await p.locator('.reponse.faux').count() === 1 && (await A.etat()).n === E.length + 1, t + x.id + ' : une erreur se voit, et la question reviendra'); } else if (revient) ok(rate.mots === await mots(), t + x.id + ' : la question revient, pareille');
      await A.clic('.reponse[data-n="0"]');
    } else await geste(A, x, s.i);
    await A.attendre(s.k + 1, x.id);
  }
  ok((await A.etat()).k === E.length + 1, t + x.id + ' : la question ratée est revenue une fois'); const fin = await p.evaluate(() => __dit.slice(-3).join(' ')); ok(/changé d’avis|C’est ton avis|gardes ton avis/.test(fin), t + x.id + ' : l’avis est accueilli, jamais corrigé : ' + fin);
  await p.waitForFunction(() => Philo.etat().fin && /^Une question à emporter/.test(__dit[__dit.length - 1] || '')).catch(() => ok(false, t + x.id + ' : pas de fin')); if (!regarder) return; const v = await A.regarder(x.id + '-fin'); ok(await p.evaluate(() => { const l = [...document.querySelectorAll('clipPath')].map(q => q.id); return new Set(l).size === l.length; }), t + x.id + ' : chaque portrait a sa propre découpe'); ok([x.retiens, x.dit1, x.dit2].every(m => plat(v.dit).includes(plat(m))), t + x.id + ' : la question et les deux voix sont dites');
}
async function partie(nav, l, h, base) {
  const A = await ouvrir(nav, l, h, base), { p, t, clic } = A; await A.regarder('accueil'); ok(await p.locator('.carte').count() === NB && await p.locator('.carte.ici').count() === 1 && await p.locator('.visage').count() === T.ordre.length, t + NB + ' questions, une qui brille, et tous les visages');
  if (SEUL) { for (const x of LISTE) { await p.evaluate(id => Philo.ouvrir(id), x.id); await question(A, x); } return A.c.close(); }
  await p.locator('.visages').scrollIntoViewIfNeeded(); ok(await p.evaluate(() => [...document.querySelectorAll('.visages image')].every(i => /portraits\//.test(i.getAttribute('href')))), t + 'les vrais portraits'); if (D) { await p.locator('.frise').screenshot({ path: path.join(D, l + 'x' + h + '-frise.png') }); }
  for (const k of ['sartre', 'laozi', 'ghazali', 'epictete']) { await clic('.visage[data-qui="' + k + '"]'); const v = await A.regarder('penseur-' + k + '-fin'); ok(plat(v.dit).includes(plat(T.tous[k].idee)) && await p.locator('.credit a').count() === (T.tous[k].img ? 1 : 0), t + k + ' : la fiche est lue, avec son crédit'); await p.keyboard.press('Escape'); ok(await p.locator('#feuille').isHidden() && await p.evaluate(() => document.activeElement.dataset.qui) === k, t + 'Échap ferme la fiche et rend la place'); }
  await p.evaluate(() => scrollTo(0, 0)); await clic('.carte.ici'); ok((await A.etat()).id === X.liste[0].id && /Touche une planche/.test(await p.evaluate(() => __dit.at(-1))), t + 'on joue tout de suite');
  for (const [i, x] of X.liste.entries()) { ok((await A.etat()).id === x.id, t + 'la suite mène à ' + x.id); await question(A, x); await clic('#plusloin'); ok((await p.evaluate(() => __dit.at(-1))) === x.loin, t + 'plus loin est lu'); await A.regarder(x.id + '-loin'); await clic('#suite'); }
  ok((await A.etat()).faits.length === NB && await p.locator('.etoile').count() === NB, t + 'toutes les étoiles'); await A.regarder('accueil-fini'); await p.reload(); await p.waitForFunction('window.Philo'); ok(await p.locator('.etoile').count() === NB, t + 'les étoiles restent');
  const garde = await p.evaluate(() => JSON.stringify(Object.keys(localStorage).filter(k => /philo/.test(k)).map(k => [k, localStorage.getItem(k)]))); ok(!/avis|Oui|Non/.test(garde) && Object.values(JSON.parse(JSON.parse(garde).find(q => q[0] === 'philo-v1')[1]).faits).every(v => v === 1), t + 'aucun avis gardé : ' + garde);
  await p.evaluate(() => Philo.ouvrir('nombre')); await p.setViewportSize({ width: h, height: l }); await p.waitForTimeout(80); await A.regarder('nombre-tourne'); await A.c.close();
}
/* en vrai temps : le jeu attend la fin d'une animation, et partir au milieu ne casse rien */
async function vrai_temps(nav, base) {
  const A = await ouvrir(nav, 390, 844, base, { nom: 'vrai temps ', lent: true }), { p } = A; await p.evaluate(() => Philo.ouvrir('gateau')); await A.regler('c', 30); await p.locator('#outils button').first().click(); await p.waitForTimeout(120); const e = await A.etat(); ok(e.occupe, 'le sort tourne, sous les yeux'); await p.locator('#outils button').first().click({ force: true }); if (D) await p.screenshot({ path: path.join(D, 'gateau-tirage.png') });
  await A.clic('#maison'); await p.waitForTimeout(400); ok((await A.etat()).id === null, 'partir au milieu'); await p.evaluate(() => Philo.ouvrir('bateau')); await A.toucher('p0'); await A.attendre(1, 'bateau'); ok(/Change toutes les autres/.test(await A.bulle()), 'et rejouer ailleurs');
  const avant = await p.evaluate(() => __tu); await p.evaluate(() => window.dispatchEvent(new Event('pagehide'))); ok(await p.evaluate(() => __tu) > avant, 'quitter la page fait taire'); const m = await p.evaluate(() => __tu); await A.clic('#maison'); ok(await p.evaluate(() => __tu) > m, 'quitter une question fait taire');
  // on change vraiment d'avis, on le garde, ou on ne sait pas : trois accueils, aucun reproche
  for (const [a, b, motif] of [[0, 1, /Tu as changé d’avis/], [0, 0, /Tu gardes ton avis/], [2, 2, /Les philosophes aussi/]]) { await p.evaluate(() => Philo.ouvrir('reve')); await p.locator('.parier').nth(a).click(); await A.attendre(1, 'reve'); for (let n = 0; n < 12; n++) { const s = await A.etat(), q = X.liste.find(x => x.id === 'reve').etapes[s.i]; if (q.avis) break; if (q.si) await geste(A, X.liste.find(x => x.id === 'reve'), s.i); else await A.clic(q.qui ? '#outils .gros' : '.reponse[data-n="0"]'); await A.attendre(s.k + 1, 'reve'); } await p.locator('.parier').nth(b).click(); ok(motif.test(await A.bulle()), 'avis ' + a + ' puis ' + b + ' : ' + await A.bulle()); }
  await A.clic('#son'); const d = await p.evaluate(() => __dit.length); await p.evaluate(() => Philo.ouvrir('sable')); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === d, 'son coupé : aucune voix'); await p.reload(); await p.waitForFunction('window.Philo'); ok(await p.getAttribute('#son', 'aria-pressed') === 'true', 'le silence est retenu'); await A.clic('#son'); await A.clic('#redire'); ok(await p.evaluate(() => __dit.length) === 1, 'réécouter');
  await p.evaluate(() => Philo.ouvrir('elephant')); await p.locator('#scene [data-g="z0"]').focus(); await p.keyboard.press('Enter'); ok((await A.etat()).e.vu[0] === 1 && await p.evaluate(() => document.activeElement.dataset.g) === 'z0', 'le clavier touche l’éléphant et garde sa place'); await A.c.close();
}
async function memoire(nav, base) {
  let A = await ouvrir(nav, 390, 844, base, { nom: 'joueur ', joueur: 7 }); const solde = () => A.p.evaluate(() => { const j = Joueurs.courant(); return JSON.parse(localStorage.getItem('joueurs-compte-' + j.id) || '{"lignes":[]}').lignes.filter(x => x.j === 'jeu-philo').map(x => x.p); }), V = X.liste.find(x => x.id === 'reve');
  await A.p.evaluate(() => Philo.ouvrir('reve')); await A.clic('.parier'); await A.attendre(1, 'reve'); await geste(A, V, 1); await A.attendre(2, 'reve'); await A.p.waitForTimeout(600); ok((await solde()).length === 0, 'joueur : ni l’avis ni le geste ne donnent de point'); await A.clic('#maison');
  await A.p.evaluate(() => Philo.ouvrir('reve')); await question(A, V, false); await A.p.waitForTimeout(700); let s = await solde(); ok(s.length === 1 && s[0] > 0, 'joueur : une question explorée donne des points ' + JSON.stringify(s)); await A.clic('#encore'); await question(A, V, false); await A.p.waitForTimeout(700); ok((await solde()).length === 1, 'joueur : une seule fois'); await A.c.close();
  A = await ouvrir(nav, 390, 844, base, { nom: 'grand ', joueur: 11 }); ok(await A.p.evaluate(() => Philo.conseil().niv) >= 7, 'joueur avancé : la question qui brille est plus loin'); await A.c.close();
  for (const v of ['{"faits":[1]}', '[]', 'xx', '{"faits":{"inconnu":1,"reve":"1"}}', 'null']) { A = await ouvrir(nav, 390, 844, base, { nom: 'abîmé ', avant: 'try { localStorage.setItem("philo-v1", ' + JSON.stringify(v) + '); } catch (e) {}' }); ok(await A.p.locator('.carte').count() === NB && await A.p.locator('.etoile').count() === 0, 'mémoire abîmée ' + v); await A.c.close(); }
  A = await ouvrir(nav, 390, 844, base, { nom: 'refusé ', avant: 'Object.defineProperty(window, "localStorage", { get: function () { throw new Error("non"); } });' }); await A.p.evaluate(() => Philo.ouvrir('reve')); await question(A, V, false); ok((await A.etat()).fin, 'sans mémoire, on joue'); await A.c.close();
}
(async () => {
  const s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch(), T = Q ? [Q] : ['360x640', '390x844', '667x375', '1024x768']; if (D) require('fs').mkdirSync(D, { recursive: true });
  const l = T.map(q => () => partie(nav, ...q.split('x').map(Number), base)); if (!Q && !SEUL) l.push(() => vrai_temps(nav, base), () => memoire(nav, base)); await Promise.all([0, 1, 2].map(async () => { let f; while ((f = l.shift())) await f().catch(e => ok(false, String(e).split('\n').slice(0, 3).join(' '))); }));
  await nav.close(); s.close(); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
