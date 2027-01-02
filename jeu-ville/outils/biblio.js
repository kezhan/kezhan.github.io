#!/usr/bin/env node
/* Borrows a book at the library of the open city with a finger, and brings it back (ticket GR44, jeu-ville/pret.js).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/biblio.js [--captures folder] [--parties biblio5,biblio9,biblio12] [--taille 1180x820] [--langue en]
 * The catalogue offers three books ; from 7 up a wrong bay says between which numbers it goes ; the shelf is in order, every book is wide enough for a finger, a book pulled for nothing says whether to look further on or before
 * (by the number, then by the letters), and after three the right one leans out ; the calendar begins this week, a wrong day says how many days away it is, the right one is the day of the loan (7, 21 or 30 days later, across
 * the end of a month) and is stamped on the card ; the book is then brought back early, on the very day or late: the days are counted, and being late costs nothing. Exit code 1 at the slightest trouble. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'biblio5,biblio9,biblio12').split(','), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), soucis = [];
const fr = (p, s = '#texte') => p.evaluate(s => (document.querySelector(s) || {}).textContent || '', s), attendre = (p, ms = 350) => p.waitForTimeout(ms);
const suite = (p, n = 1) => p.click(`#suite button:nth-child(${n})`), dire = (p, re) => p.evaluate(re => { const b = [...document.querySelectorAll('#suite button')].find(b => new RegExp(re).test(b.textContent)); if (b) b.click(); return !!b; }, re);
const large = async (p, s) => { const q = await (await p.$(s)).boundingBox(); return q.width >= 43.5 && q.height >= 43.5; };

async function biblio(o, age, jour, retour, attendu) {
  const { p, cap, ok } = await o(age), n = age < 7 ? 0 : age < 11 ? 1 : 2, i = 1;
  const R = await p.evaluate(async ([n, i, jour]) => { const m = await import('./pret.js?v=1'), e = m.RAYONS[n].envies[i], L = m.RAYONS[n].baies[e[1]], [y, mo, j] = jour.split('-').map(Number), d = new Date(y, mo - 1, j + m.PRET[n], 12);
    return { baie: e[1], rang: e[2], L: L.map(m.cote), trie: L.every((c, k) => !k || m.compare(L[k - 1], c)[0] < 0), pret: m.PRET[n], lignes: m.LIGNES[n], rendre: d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2), dit: m.ecritJour(d), memeNombre: L.findIndex((c, k) => k !== e[2] && c[0] === L[e[2]][0]) }; }, [n, i, jour]);
  ok(R.trie, 'le rayon n’est pas rangé dans l’ordre');
  const id = await p.evaluate(() => (VILLE.boutiques.find(x => x.g === 'biblio') || {}).id); if (!ok(id, 'pas de bibliothèque dans cette ville')) return;
  await p.evaluate(id => VILLE.entrer(id), id); await p.waitForFunction(() => VILLE.dedans && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 1200);
  await p.evaluate(j => { VILLE.fermer(); VILLE.biblio.jour(j); VILLE.tousLesJeux(); }, jour); await attendre(p, 500);
  ok(await dire(p, 'Emprunter'), 'le guide ne propose pas d’emprunter un livre'); await attendre(p);
  ok(await p.evaluate(() => document.querySelectorAll('#choix.catalogue button').length) === 3, 'le catalogue n’a pas trois livres'); await cap('catalogue'); await p.click(`#choix button[data-envie="${i}"]`); await attendre(p);
  // the bay
  if (n) { ok(await p.evaluate(() => document.querySelectorAll('[data-baie]').length) === 3, 'il n’y a pas trois rayons'); for (let k = 0; k < 3; k++) ok(await large(p, `[data-baie="${k}"]`), 'un rayon est trop petit pour un doigt'); await cap('baies');
    await p.click(`[data-baie="${(R.baie + 1) % 3}"]`); await attendre(p); ok(/n’est pas entre/.test(await fr(p)) && await p.$('[data-baie]'), 'un mauvais rayon n’est pas expliqué : ' + await fr(p)); await p.click(`[data-baie="${R.baie}"]`); await attendre(p); }
  // the shelf
  ok(await p.evaluate(() => document.querySelectorAll('[data-livre]').length) === 8, 'le rayon n’a pas huit livres'); for (let k = 0; k < 8; k++) ok(await large(p, `[data-livre="${k}"]`), 'un livre est trop petit pour un doigt'); await cap('rayon');
  const avant = R.rang > 1 ? 0 : -1, apres = R.rang < 7 ? 7 : -1, tirer = async k => { await p.click(`[data-livre="${k}"]`); await attendre(p, 250); return fr(p); };
  if (avant >= 0) ok((n ? /plus loin/ : /Tu cherches une pastille/).test(await tirer(avant)), 'un livre rangé avant ne dit pas de chercher plus loin : ' + await fr(p)); if (apres >= 0) ok((n ? /avant/ : /Tu cherches une pastille/).test(await tirer(apres)), 'un livre rangé après ne dit pas de chercher avant : ' + await fr(p));
  if (n === 1) ok(R.memeNombre >= 0 && /Le nombre est le bon/.test(await tirer(R.memeNombre)), 'même nombre, autres lettres : ce n’est pas dit : ' + await fr(p)); else if (!n) ok(/La couleur est la bonne/.test(await tirer(R.rang - 1)), 'même couleur, autre lettre : ce n’est pas dit : ' + await fr(p)); else await tirer(R.rang - 1);
  ok(await p.$(`[data-livre="${R.rang}"].aide`), 'après trois livres sortis pour rien, le bon ne penche pas'); ok(await p.evaluate(() => VILLE.biblio.etat().etape) === 'rayon', 'un mauvais livre fait avancer'); await cap('rayon-aide');
  await tirer(R.rang); await attendre(p);
  // the date
  ok(await p.evaluate(() => document.querySelectorAll('[data-jour]').length) === R.lignes * 7, 'le calendrier n’a pas le bon nombre de jours'); ok(await large(p, '[data-jour="0"]') && await large(p, `[data-jour="${R.pret}"]`), 'un jour du calendrier est trop petit pour un doigt'); await cap('calendrier');
  await p.click('[data-jour="1"]'); await attendre(p, 250); ok(/demain/.test(await fr(p)), 'demain n’est pas dit : ' + await fr(p)); await p.click(`[data-jour="${R.pret - 7 > 1 ? R.pret - 7 : R.pret - 2}"]`); await attendre(p, 250); ok(/c’est dans \d+ jours/.test(await fr(p)), 'un mauvais jour ne dit pas dans combien de jours il est : ' + await fr(p));
  ok(await p.$(`[data-jour="${R.pret}"].aide`), 'après deux jours faux, le bon ne se montre pas'); await cap('calendrier-aide'); await p.click(`[data-jour="${R.pret}"]`); await attendre(p); ok((await fr(p)).includes(R.dit), 'le bon jour n’est pas dit en toutes lettres (' + R.dit + ') : ' + await fr(p)); await cap('date');
  ok(await dire(p, 'Tamponner'), 'on ne peut pas tamponner la carte'); await attendre(p);
  const L = await p.evaluate(() => VILLE.journal.livres); ok(L && L.length === 1 && L[0].r === R.rendre && L[0].c === R.L[R.rang] && L[0].p === jour, 'la carte ne garde pas le bon livre ou la bonne date : ' + JSON.stringify(L) + ' au lieu de ' + R.rendre); ok(await p.$('.carteBib') && await p.evaluate(() => VILLE.journal.carteBib > 999), 'pas de carte de lecteur'); ok((await fr(p)).includes(R.dit), 'la carte ne dit pas la date'); await cap('carte');
  // bringing it back
  await suite(p); await attendre(p); await p.evaluate(j => VILLE.biblio.jour(j), retour); ok(await dire(p, 'Rendre'), 'avec un livre dans le sac, le guide ne propose pas de le rendre'); await attendre(p); ok(await p.evaluate(() => document.querySelectorAll('#choix.catalogue button').length) === 1, 'le livre à rendre n’est pas proposé'); await p.click('#choix button'); await attendre(p);
  ok(attendu.test(await fr(p)) && /retourne à son adresse/.test(await fr(p)), 'le retour ne compte pas les jours : ' + await fr(p)); ok(await p.evaluate(() => VILLE.journal.livres.length) === 0, 'le livre rendu reste sur la carte'); await cap('rendu');
  await suite(p); await attendre(p); ok(await dire(p, 'Emprunter'), 'après le retour, on ne revient pas au guide');
}
const PARTIES = { biblio5: o => biblio(o, 5, '2027-02-26', '2027-03-05', /jour même/), biblio9: o => biblio(o, 9, '2027-01-20', '2027-02-08', /2 jours avant/), biblio12: o => biblio(o, 12, '2027-01-30', '2027-03-04', /3 jours de retard[^]*ne coûte rien/) };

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
