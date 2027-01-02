#!/usr/bin/env node
/* Takes a train at the station of the open city with a finger (ticket GR44, jeu-ville/quai.js).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/train.js [--captures folder] [--parties train5,train9,train12,fauche6] [--taille 1180x820] [--langue en]
 * The ticket is paid to the cent and says the coach and the seat, not the platform ; the board follows the hour of the city ; a wrong line is explained by what it says (another place, another hour, a train that does not
 * stop there, a later one) and after two the right one lights up ; a wrong platform sends back to the line ; a wrong coach says its number ; at 11 one stands at a mark before the train comes, a wrong mark shows which
 * coach stops there and lets one walk on ; a wrong seat says its number ; at the right one the train leaves, with its delay counted, and the journal keeps the journey. With an empty purse one carries a suitcase.
 * Every thing touched is wide enough for a finger. Exit code 1 at the slightest trouble. */'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'train5,train9,train12,fauche6').split(','), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), soucis = [];
const fr = (p, s = '#texte') => p.evaluate(s => (document.querySelector(s) || {}).textContent || '', s), attendre = (p, ms = 350) => p.waitForTimeout(ms);
const suite = (p, n = 1) => p.click(`#suite button:nth-child(${n})`), dire = (p, re) => p.evaluate(re => { const b = [...document.querySelectorAll('#suite button')].find(b => new RegExp(re).test(b.textContent)); if (b) b.click(); return !!b; }, re);
const large = async (p, s) => { const q = await (await p.$(s)).boundingBox(); return q.width >= 43.5 && q.height >= 43.5; };

async function poser(p, du) { let r = du; for (const v of [2000, 1000, 500, 200, 100, 50, 20, 10]) { const q = await p.$(`#choix.pieces button[aria-label="${v < 100 ? v + ' c' : v / 100}"]`); while (q && r >= v) { await q.click(); r -= v; } } await p.click('#suite button'); await attendre(p); return r; }

async function train(o, age, fauche) {
  const { p, cap, ok } = await o(age), n = age < 7 ? 0 : age < 11 ? 1 : 2, but0 = 1;
  const id = await p.evaluate(() => (VILLE.boutiques.find(x => x.g === 'station') || {}).id); if (!ok(id, 'pas de station dans cette ville')) return;
  await p.evaluate(id => VILLE.entrer(id), id); await p.waitForFunction(() => VILLE.dedans && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 1200);
  await p.evaluate(f => { VILLE.fermer(); if (f && VILLE.garde.solde()) VILLE.garde.regler(VILLE.garde.solde(), () => {}, []); VILLE.tousLesJeux(); }, fauche); await attendre(p, 500);
  const solde0 = await p.evaluate(() => VILLE.garde.solde()), R = await p.evaluate(async ([n, b]) => { const m = await import('./quai.js?v=1'), G = m.GARES[n], v = m.voyage(n, 0, n ? undefined : b); return { G, v, villes: m.VILLES, lieux: m.LIEUX, repere: m.REPERES[G.voitures - v.voiture], places: n ? 24 : 8 }; }, [n, but0]), G = R.G, v = R.v;
  ok(await dire(p, 'Prendre le train'), 'le guide ne propose pas le train'); await attendre(p); await cap('guichet');
  if (!n) { ok(await p.evaluate(() => document.querySelectorAll('#choix.buts button').length) === 3, 'on ne choisit pas où aller'); ok(await large(p, `[data-but="${but0}"]`), 'une destination est trop petite pour un doigt'); await p.click(`[data-but="${but0}"]`); } else ok(await dire(p, 'Prendre mon billet'), 'on ne peut pas prendre de billet'); await attendre(p);
  if (fauche) { ok(await dire(p, 'Aider à porter'), 'sans argent, on ne propose pas d’aider : ' + await fr(p)); await attendre(p); await suite(p); await attendre(p); }
  else { ok(await p.$('#choix.pieces'), 'le guichet ne demande pas les pièces : ' + await fr(p)); ok(await poser(p, G.prix) === 0, 'le prix du billet ne se pose pas au centime'); await attendre(p, 500); const reste = await p.evaluate(() => VILLE.garde.solde()); ok(reste === solde0 - G.prix, 'le porte-monnaie n’a pas payé le billet : ' + solde0 + ' - ' + G.prix + ' → ' + reste); }
  // the board
  const E = () => p.evaluate(() => VILLE.laGare.etat()); ok((await E()).etape === 'tableau', 'on n’arrive pas au tableau : ' + await fr(p)); ok(await p.evaluate(() => document.querySelectorAll('[data-ligne]').length) === G.lignes.length, 'le tableau n’a pas toutes ses lignes'); for (let i = 0; i < G.lignes.length; i++) ok(await large(p, `[data-ligne="${i}"]`), 'une ligne du tableau est trop petite pour un doigt');
  const billet = await fr(p, '.billetTrain'); ok(billet.includes(v.voiture) && billet.includes(v.place) && !/[Vv]oie \d/.test(billet), 'le billet ne dit pas la voiture et la place, ou dit la voie : ' + billet);
  const heures = await p.evaluate(() => [...document.querySelectorAll('[data-ligne] u')].map(u => u.textContent)); ok(new Set(heures).size === heures.length, 'deux trains à la même heure : ' + heures); await cap('tableau');
  const faux = G.lignes.map((l, i) => i).filter(i => i !== v.ligne), autre = n === 1 ? v.bons.find(i => i !== v.ligne) : n ? v.bons.find(i => i !== v.ligne) : faux[0], ailleurs = faux.find(i => !v.bons.includes(i));
  await p.click(`[data-ligne="${ailleurs}"]`); await attendre(p, 250); ok((n > 1 ? /sans passer par/ : n ? /Ton billet dit/ : /cherche son image/).test(await fr(p)), 'un train qui va ailleurs n’est pas expliqué : ' + await fr(p));
  await p.click(`[data-ligne="${autre}"]`); await attendre(p, 250); if (n) ok((n > 1 ? /un autre y passe avant/ : /pas l’heure de ton billet/).test(await fr(p)), 'le mauvais train pour la bonne ville n’est pas expliqué : ' + await fr(p));
  ok(await p.$(`[data-ligne="${v.ligne}"].aide`), 'après deux erreurs, la bonne ligne ne s’allume pas'); ok((await E()).etape === 'tableau', 'une mauvaise ligne fait avancer'); await cap('tableau-aide'); await p.click(`[data-ligne="${v.ligne}"]`); await attendre(p);
  // the platform
  ok(await p.evaluate(() => document.querySelectorAll('[data-voie]').length) === G.voies, 'il n’y a pas toutes les voies'); for (let k = 1; k <= G.voies; k++) ok(await large(p, `[data-voie="${k}"]`), 'une voie est trop petite pour un doigt'); await cap('voies');
  await p.click(`[data-voie="${v.voie % G.voies + 1}"]`); await attendre(p, 250); ok(/pas cette voie/.test(await fr(p)) && (await E()).etape === 'voie', 'une mauvaise voie n’est pas expliquée'); await p.click(`[data-voie="${v.voie}"]`); await attendre(p);
  // the coach
  if (n < 2) { ok(await p.evaluate(() => document.querySelectorAll('[data-voiture]').length) === G.voitures, 'le train n’a pas toutes ses voitures'); for (let k = 1; k <= G.voitures; k++) ok(await large(p, `[data-voiture="${k}"]`), 'une voiture est trop petite pour un doigt'); await cap('train');
    const f = v.voiture % G.voitures + 1; await p.click(`[data-voiture="${f}"]`); await attendre(p, 250); ok(new RegExp('voiture ' + f + '\\.').test(await fr(p)) && (await E()).etape === 'voiture', 'une mauvaise voiture ne dit pas son numéro : ' + await fr(p)); await p.click(`[data-voiture="${v.voiture}"]`); await attendre(p); }
  else { ok(await p.evaluate(() => document.querySelectorAll('[data-repere]').length) === G.voitures, 'le quai n’a pas tous ses repères'); for (const r of 'ABCDEF') ok(await large(p, `[data-repere="${r}"]`), 'un repère est trop petit pour un doigt'); await cap('quai');
    const j = 'ABCDEF'.indexOf(R.repere), f = (j + 2) % 6; await p.click(`[data-repere="${'ABCDEF'[f]}"]`); await attendre(p, 400); ok(new RegExp('voiture ' + (G.voitures - f) + '\\.').test(await fr(p)) && (await E()).etape === 'repere' && !(await p.$('#suite button')), 'au mauvais repère, on ne voit pas quelle voiture s’arrête : ' + await fr(p)); await cap('quai-faux');
    await p.click(`[data-repere="${R.repere}"]`); await attendre(p, 400); ok(/juste devant toi/.test(await fr(p)), 'au bon repère, la voiture n’est pas devant soi : ' + await fr(p)); await cap('quai-bon'); ok(await dire(p, 'Monter'), 'on ne peut pas monter'); await attendre(p); }
  // the seat
  ok(await p.evaluate(() => document.querySelectorAll('[data-place]').length) === R.places, 'la voiture n’a pas tous ses sièges'); const nums = await p.evaluate(() => [...document.querySelectorAll('[data-place]')].map(g => +g.dataset.place)); ok(new Set(nums).size === nums.length && nums.includes(v.place), 'les numéros des sièges se répètent, ou le mien manque');
  for (const k of [nums[0], nums[nums.length - 1], v.place]) ok(await large(p, `[data-place="${k}"]`), 'un siège est trop petit pour un doigt'); await cap('places');
  const fp = nums.find(k => k !== v.place && (k - v.place) % 2 !== 0); await p.click(`[data-place="${fp}"]`); await attendre(p, 250); ok(new RegExp('place ' + fp + '\\.').test(await fr(p)) && (await E()).etape === 'place', 'un mauvais siège ne dit pas son numéro : ' + await fr(p));
  await p.click(`[data-place="${v.place}"]`); await attendre(p, 500); const F = await E(); ok(F.etape === 'parti', 'le train ne part pas'); ok(await p.evaluate(() => VILLE.journal.trains === 1), 'le journal ne garde pas le voyage');
  if (n) { const l = G.lignes[v.ligne], arrets = [...l[3], l[1]]; ok(F.rang === arrets.indexOf(v.but) + 1, 'le rang de l’arrêt est faux'); ok((await fr(p, '.gare p')).includes(R.villes[v.but]), 'les arrêts ne nomment pas ma ville'); if (G.retards && G.retards[v.ligne]) ok(/retard/.test(await fr(p)), 'le retard n’est pas compté : ' + await fr(p)); }
  await cap('depart'); await suite(p); await attendre(p); ok(await dire(p, 'Prendre le train'), 'après le voyage, on ne revient pas au guide');
}
const PARTIES = { train5: o => train(o, 5), train9: o => train(o, 9), train12: o => train(o, 12), fauche6: o => train(o, 6, true) };

(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const une = async nom => {
    const ok = (v, t) => { if (!v) { soucis.push(nom); console.log('  ! ' + nom + ' : ' + t); } return v; }; let c;
    const o = async age => { c = await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: true }); const p = await c.newPage(); let n = 0; p.on('pageerror', e => n++ < 2 && ok(false, 'erreur : ' + e.message)); p.on('response', r => r.status() >= 400 && r.url().startsWith(new URL(URL0).origin) && ok(false, r.status() + ' ' + r.url()));
      const cap = k => CAPT ? p.screenshot({ path: CAPT + '/' + nom + '-' + k + '.png' }) : null;
      await p.goto(URL0 + '?ville=paris' + (arg('net', '') ? '' : '&essai') + (LANGUE ? '&langue=' + LANGUE : '')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 30000 }); await p.waitForTimeout(2500); return { p, cap, ok }; };
    try { await PARTIES[nom](o); console.log(nom + ' : jouée'); } catch (e) { ok(false, e.message.split('\n').slice(0, 4).join(' | ')); }
    if (c) await c.close().catch(() => 0);
  };
  const file = VOULUES.filter(n => PARTIES[n] || console.log('partie inconnue : ' + n)), suivre = async () => { while (file.length) await une(file.shift()); };
  await Promise.all([suivre(), suivre()]); await b.close(); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0);
})();
