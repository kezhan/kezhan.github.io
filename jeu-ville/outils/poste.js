#!/usr/bin/env node
/* Sends a letter at the post office of the open city with a finger, and comes back for the answer (ticket GR44, jeu-ville/courrier.js).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/poste.js [--captures folder] [--parties poste5,poste9,poste12,fauche9] [--taille 1180x820] [--langue en]
 * From 7 up each sheet slipped in weighs what the module says, the screen shows it and the price is the line of the table ; at 11 the screen is mute until one weighs, and a letter over 20 g says by how much ; the strips of the
 * address laid in the wrong order are explained and given back, one's own address on the front too ; the right order (name, street, town ; oneself on the back) leads to the stamp, which costs exactly the price of the weight ;
 * the stamp sticks only top right ; the letter drops in the slot and the card says whether it leaves today or tomorrow ; the same day no answer, another day the answer tells how many sheets it read.
 * With an empty purse one helps to sort and the stamp is given. Every thing touched is wide enough for a finger. Exit code 1 at the slightest trouble. */'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'poste5,poste9,poste12,fauche9').split(','), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), soucis = [];
const fr = (p, s = '#texte') => p.evaluate(s => (document.querySelector(s) || {}).textContent || '', s), attendre = (p, ms = 350) => p.waitForTimeout(ms);
const suite = (p, n = 1) => p.click(`#suite button:nth-child(${n})`), dire = (p, re) => p.evaluate(re => { const b = [...document.querySelectorAll('#suite button')].find(b => new RegExp(re).test(b.textContent)); if (b) b.click(); return !!b; }, re);
const large = async (p, s) => { const q = await (await p.$(s)).boundingBox(); return q.width >= 43.5 && q.height >= 43.5; };

async function poser(p, du) { let r = du; for (const v of [2000, 1000, 500, 200, 100, 50, 20, 10]) { const q = await p.$(`#choix.pieces button[aria-label="${v < 100 ? v + ' c' : v / 100}"]`); while (q && r >= v) { await q.click(); r -= v; } } await p.click('#suite button'); await attendre(p); return r; }

async function poste(o, age, plus, fauche) {
  const { p, cap, ok } = await o(age), n = age < 7 ? 0 : age < 11 ? 1 : 2;
  const R = await p.evaluate(async ([n, plus]) => { const m = await import('./courrier.js?v=1'), f = n ? 2 + plus : 1, ph = n > 1, d = m.pese(n, f, ph), d1 = m.pese(n, f - 1, ph); return { f, ph, d, prix: m.tarif(d)[1], d1, prix1: m.tarif(d1)[1], g: m.grammes(d), g1: m.grammes(d1) }; }, [n, plus]);
  const id = await p.evaluate(() => (VILLE.boutiques.find(x => x.g === 'poste') || {}).id); if (!ok(id, 'pas de poste dans cette ville')) return;
  await p.evaluate(id => VILLE.entrer(id), id); await p.waitForFunction(() => VILLE.dedans && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 1200);
  await p.evaluate(f => { VILLE.fermer(); VILLE.laPoste.jour('2027-03-10'); if (f && VILLE.garde.solde()) VILLE.garde.regler(VILLE.garde.solde(), () => {}, []); VILLE.tousLesJeux(); }, fauche); await attendre(p, 500);
  const solde0 = await p.evaluate(() => VILLE.garde.solde()); if (fauche) ok(solde0 < 100, 'le robot n’a pas su vider le porte-monnaie (' + solde0 + ')');
  ok(await dire(p, 'Écrire à Mei'), 'le guide ne propose pas d’écrire'); await attendre(p);
  // what goes in the envelope
  let prix = 100;
  if (n) { const poids = () => p.evaluate(() => +document.querySelector('.courrier svg').dataset.poids), ecran = () => p.evaluate(() => document.querySelector('.courrier svg').textContent), peser = async () => { if (n > 1) { ok(await dire(p, 'Peser'), 'on ne peut pas peser'); await attendre(p); } };
    for (const k of ['pile', 'enveloppe', ...(n > 1 ? ['photo'] : [])]) ok(await large(p, `[data-k="${k}"]`), k + ' : trop petit pour un doigt'); await cap('enveloppe');
    if (n > 1) { ok(/\? g/.test(await ecran()), 'à 11 ans, la balance parle avant qu’on pèse'); await p.click('[data-k="photo"]'); await attendre(p, 200); }
    for (let k = 0; k < plus; k++) { await p.click('[data-k="pile"]'); await attendre(p, 200); }
    ok(await poids() === R.d, 'le poids est faux : ' + await poids() + ' au lieu de ' + R.d); await peser(); if (n > 1) { ok((await fr(p)).includes(R.g), 'la pesée ne dit pas le poids : ' + await fr(p)); ok((R.d > 200 ? /de trop/ : /petit prix/).test(await fr(p, '.courrier p.dit')), 'plus ou moins de 20 g : ce n’est pas dit : ' + await fr(p, '.courrier p.dit')); }
    ok((await ecran()).includes(R.g), 'l’écran ne montre pas ' + R.g); ok(await p.evaluate(() => document.querySelectorAll('.courrier svg rect[fill="#ffe08a"]').length) === 1, 'le tableau n’allume pas une ligne'); await cap('pesee');
    if (R.prix > R.prix1) { await p.click('[data-k="enveloppe"]'); await attendre(p, 200); await peser(); ok(await poids() === R.d1 && (await ecran()).includes(R.g1), 'reprendre une feuille ne l’enlève pas de la balance'); await cap('allegee'); await p.click('[data-k="pile"]'); await attendre(p, 200); await peser(); }
    prix = R.prix; ok(await dire(p, 'Fermer'), 'on ne peut pas fermer l’enveloppe'); await attendre(p); }
  // the address
  const bandes = n ? ['nom', 'rue', 'ville', 'moi'] : ['nom', 'rue', 'ville']; for (const k of bandes) ok(await large(p, `[data-bande="${k}"]`), 'la bande ' + k + ' est trop petite pour un doigt'); await cap('adresse');
  for (const k of ['ville', 'nom', 'rue']) await p.click(`[data-bande="${k}"]`); if (n) await p.click('[data-bande="moi"]'); await attendre(p, 800); ok(/Recommence/.test(await fr(p)) && await p.$('[data-bande="nom"]:not(:disabled)'), 'une adresse à l’envers n’est pas expliquée et rendue : ' + await fr(p)); await cap('adresse-fausse');
  if (n) { for (const k of ['nom', 'rue', 'ville', 'moi']) await p.click(`[data-bande="${k}"]`); await attendre(p, 800); ok(/au dos/.test(await fr(p)), 'sa propre adresse devant : ce n’est pas expliqué : ' + await fr(p)); ok(await p.evaluate(() => document.querySelectorAll('#choix.bandes button b').length) > 0, 'après deux essais, les bandes ne portent pas leur rang'); }
  for (const k of ['nom', 'rue', 'ville']) await p.click(`[data-bande="${k}"]`); if (n) { await dire(p, 'Retourner'); await attendre(p, 200); await p.click('[data-bande="moi"]'); await attendre(p, 100); await cap('dos'); } await attendre(p, 900);
  // the stamp
  if (fauche) { ok(await dire(p, 'Aider à trier'), 'sans argent, on ne propose pas d’aider : ' + await fr(p)); await attendre(p); await suite(p); await attendre(p); }
  else { ok(await p.$('#choix.pieces'), 'la caisse ne demande pas les pièces : ' + await fr(p)); await cap('caisse'); ok(await poser(p, prix) === 0, 'le prix du timbre ne se pose pas au centime'); await attendre(p, 500); const reste = await p.evaluate(() => VILLE.garde.solde()); ok(reste === solde0 - prix, 'le porte-monnaie n’a pas payé le timbre : ' + solde0 + ' - ' + prix + ' → ' + reste); }
  ok(await p.evaluate(() => VILLE.laPoste.etat().etape) === 'timbre', 'on n’arrive pas au timbre : ' + await fr(p)); for (const k of ['hg', 'hd', 'bg', 'bd']) ok(await large(p, `[data-coin="${k}"]`), 'un coin est trop petit pour un doigt');
  await p.click('[data-coin="bg"]'); await attendre(p, 200); ok(/en haut à droite/.test(await fr(p)) && !(await p.$('#suite button')), 'un mauvais coin n’est pas expliqué'); await p.click('[data-coin="hd"]'); await attendre(p, 300); await cap('timbre'); ok(await dire(p, 'boîte'), 'le timbre collé ne mène pas à la boîte'); await attendre(p);
  // the box
  ok(await large(p, '[data-k="fente"]'), 'la fente est trop petite pour un doigt'); await cap('boite'); await p.click('[data-k="fente"]'); await attendre(p, 1400);
  const E = await p.evaluate(() => VILLE.laPoste.etat()); ok(E.etape === 'partie', 'la lettre ne part pas'); if (n) ok((E.avant ? /part aujourd’hui/ : /partira demain/).test(await fr(p)), 'la levée n’est pas dite : ' + await fr(p));
  const L = await p.evaluate(() => VILLE.journal.lettre); ok(L && L.f === R.f && !!L.ph === (n > 1) && L.j === '2027-03-10', 'le journal ne garde pas la lettre : ' + JSON.stringify(L)); await cap('partie');
  // the answer: not the same day, but another day
  await suite(p); await attendre(p); ok(!(await dire(p, 'réponse')), 'la réponse arrive le jour même'); await p.evaluate(() => { VILLE.fermer(); VILLE.laPoste.jour('2027-03-12'); VILLE.tousLesJeux(); }); await attendre(p); ok(await dire(p, 'réponse'), 'un autre jour, pas de réponse'); await attendre(p);
  ok((R.f > 1 ? new RegExp(R.f + ' feuilles') : /Merci pour ta lettre.!/).test(await fr(p)) && (n > 1) === /sur mon mur/.test(await fr(p)) && !/glisse une photo/.test(await fr(p)), 'la réponse ne parle pas de ce qu’on a envoyé : ' + await fr(p)); ok(await p.evaluate(() => !VILLE.journal.lettre), 'la réponse lue reste à lire'); await cap('reponse');
}
const PARTIES = { poste5: o => poste(o, 5, 0), poste9: o => poste(o, 9, 2), poste12: o => poste(o, 12, 1), fauche9: o => poste(o, 9, 0, true) };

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
