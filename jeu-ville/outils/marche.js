#!/usr/bin/env node
/* Goes to the market of the open city with a finger (ticket GR44, jeu-ville/etal.js).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/marche.js [--captures folder] [--parties marche5,marche9,marche12,loin6] [--taille 1180x820] [--langue en]
 * The stall shows the fruit of the month and one that is not in season ; every crate is wide enough for a finger ; from 7 up « Combien pour un kilo ? » works the price of a kilo out for each slate ;
 * on the scales each touch adds a handful and the weight grows, too little and too much are said, a touch on the tray takes a handful back ; the price is the weight counted times the price of a kilo ;
 * the change is taken coin by coin: going past the note is said, stopping short too ; at 12 the price is not written, a wrong change says which price it means, and the second time the sum is shown ;
 * the basket says what the slates said, the purse has paid the price, no more. Without enough money, one helps with the crates and the fruit is given. Exit code 1 at the slightest trouble. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'marche5,marche9,marche12,loin6').split(','), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), soucis = [];
const fr = (p, s = '#texte') => p.evaluate(s => (document.querySelector(s) || {}).textContent || '', s), attendre = (p, ms = 350) => p.waitForTimeout(ms);
const suite = (p, n = 1) => p.click(`#suite button:nth-child(${n})`), dire = (p, re) => p.evaluate(re => { const b = [...document.querySelectorAll('#suite button')].find(b => new RegExp(re).test(b.textContent)); if (b) b.click(); return !!b; }, re);
const large = async (p, s) => { const q = await (await p.$(s)).boundingBox(); return q.width >= 43.5 && q.height >= 43.5; };

async function marche(o, age, mois, choix) {
  const { p, cap, ok } = await o(age), n = age < 7 ? 0 : age < 11 ? 1 : 2;
  const R = await p.evaluate(async ([n, mois]) => { const m = await import('./etal.js?v=1'); return { Q: m.OFFRES[n], k: m.OFFRES[n].map(m.auKilo), F: m.PAIRES[mois - 1].map(x => m.FRUITS[x]), mois: m.MOIS[mois - 1], but: m.BUT[n] }; }, [n, mois]), q = R.Q[choix], k = R.k[choix];
  ok(R.F[0].s.includes(mois) && !R.F[1].s.includes(mois), 'le fruit de saison de ce mois n’est pas de saison, ou l’autre l’est');
  const id = await p.evaluate(() => (VILLE.boutiques.find(x => x.g === 'marche') || {}).id); if (!ok(id, 'pas de marché dans cette ville')) return;
  await p.evaluate(id => VILLE.entrer(id), id); await p.waitForFunction(() => VILLE.dedans && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 1200);
  const solde0 = await p.evaluate(() => VILLE.garde.solde()); await p.evaluate(m => { VILLE.fermer(); VILLE.auMarche.mois(m); VILLE.tousLesJeux(); }, mois); await attendre(p, 500);
  ok(await dire(p, 'marché'), 'le guide ne propose pas de faire le marché'); await attendre(p);
  // the stall
  ok(await p.evaluate(() => document.querySelectorAll('[data-cagette]').length) === R.Q.length, 'le nombre de cagettes est faux'); ok((await fr(p)).includes(R.mois), 'l’étal ne dit pas le mois : ' + await fr(p));
  for (let i = 0; i < R.Q.length; i++) ok(await large(p, `[data-cagette="${i}"]`), 'une cagette est trop petite pour un doigt'); if (!LANGUE) ok((await fr(p, '.etal svg')).includes(R.F[0].nom) && (await fr(p, '.etal svg')).includes(R.F[1].nom), 'les ardoises ne nomment pas les fruits'); await cap('etal');
  if (n) { ok(await dire(p, 'Combien pour un kilo'), 'pas d’aide pour le prix au kilo'); await attendre(p); const l = await p.evaluate(() => [...document.querySelectorAll('.etal li')].map(x => x.textContent)); ok(l.length === 3 && l.every((t, i) => t.includes(String(R_k(i)))), 'l’aide ne donne pas le prix du kilo : ' + l.join(' / ')); await cap('etal-aide'); }
  function R_k(i) { return (R.k[i] / 100).toFixed(R.k[i] % 100 ? 2 : 0).replace('.', ','); }
  await p.click(`[data-cagette="${choix}"]`); await attendre(p); ok(/la saison des/.test(await fr(p)) && (q[0] ? /viennent de loin/ : /bon moment/).test(await fr(p)), 'la cagette choisie ne dit rien de la saison : ' + await fr(p)); await cap('saison'); await suite(p); await attendre(p);
  // the scales
  const poids = async () => +(await p.getAttribute('.etal svg', 'data-poids')), plus = () => p.click('[data-k="cagette"]'), moins = () => p.click('[data-k="plateau"]');
  ok(await large(p, '[data-k="cagette"]') && await large(p, '[data-k="plateau"]'), 'la cagette ou le plateau de la balance est trop petit pour un doigt'); ok(await poids() === 0, 'la balance ne part pas de zéro');
  await suite(p); await attendre(p); ok(/vide|pas encore|presque rien/i.test(await fr(p)), 'peser un plateau vide passe : ' + await fr(p));
  await plus(); const p1 = await poids(); await plus(); const p2 = await poids(); ok(p1 > 0 && p2 > p1, 'une poignée n’ajoute pas de poids'); await moins(); ok(await poids() === p1, 'toucher le plateau ne reprend pas la poignée');
  let compte;
  if (!n) { for (let i = 0; i < 5; i++) await plus(); await attendre(p, 800); await suite(p); await attendre(p); ok(/trop/.test(await fr(p)), 'trop de fruits passe : ' + await fr(p)); await cap('balance-trop'); while (await poids() > R.but) await moins(); compte = R.but; }
  else if (n < 2) { await suite(p); await attendre(p); ok(/pas encore 2 kilos/.test(await fr(p)), 'moins de 2 kilos passe : ' + await fr(p)); while (await poids() < R.but) await plus(); ok(await poids() < R.but + 300, 'on dépasse 2 kilos de plus de 300 g en une poignée'); compte = R.but; }
  else { while (await poids() < 700) await plus(); compte = Math.floor(await poids() / 100) * 100; }
  await attendre(p, 900); await cap('balance'); await suite(p); await attendre(p, 500);
  // the purse: enough, or one helps with the crates
  const P = compte * k / 1000; let paye = P;
  if (await p.evaluate(() => !document.querySelector('.etal svg[data-somme]'))) { ok(await dire(p, 'ranger les cagettes'), 'sans assez d’argent, rien n’est proposé : ' + await fr(p)); await attendre(p); await suite(p); await attendre(p); paye = 0; console.log('  (' + age + ' ans : porte-monnaie trop léger, les fruits sont offerts)'); }
  else {
    const E = await p.evaluate(() => VILLE.auMarche.etat()), du = E.billet - P, somme = async () => +(await p.getAttribute('.etal svg', 'data-somme')), piece = v => p.click(`#choix button[data-v="${v}"]`);
    ok(E.prix === P && E.billet > P, 'le prix n’est pas le poids compté multiplié par le prix du kilo : ' + JSON.stringify(E) + ' pour ' + P); for (const b of await p.$$('#choix button')) { const r = await b.boundingBox(); ok(r.width >= 43.5 && r.height >= 43.5, 'une pièce est trop petite pour un doigt'); }
    const juste = async () => { let r = du - await somme(); for (const v of [500, 200, 100, 50, 20, 10]) while (r >= v && await p.$(`#choix button[data-v="${v}"]`)) { await piece(v); r -= v; await attendre(p, 80); } return r; };
    await cap('monnaie');
    if (!n) { await piece(200); await piece(200); if (du < 400) { ok(/dépassé/.test(await fr(p)), 'dépasser le billet n’est pas dit : ' + await fr(p)); await cap('monnaie-trop'); await dire(p, 'Reprendre'); await attendre(p); } else await dire(p, 'Reprendre'); ok(await somme() === 200, 'reprendre une pièce ne la reprend pas'); ok(await juste() === 0, 'la monnaie ne tombe pas juste'); await attendre(p, 1100); }
    else if (n < 2) { await piece(100); await suite(p); await attendre(p); ok(/Continue/.test(await fr(p)), 'une monnaie trop courte passe : ' + await fr(p)); ok(await juste() === 0, 'la monnaie ne tombe pas juste'); await cap('monnaie-juste'); await suite(p); await attendre(p); }
    else { ok(!/le prix/.test(await fr(p, '.etal svg')), 'à 12 ans, le prix est déjà sur le ruban'); await piece(10); await suite(p); await attendre(p); ok(/auraient donc coûté/.test(await fr(p)), 'une monnaie fausse ne dit pas quel prix elle suppose : ' + await fr(p)); await cap('monnaie-fausse'); await suite(p); await attendre(p); ok(/Comptons ensemble/.test(await fr(p)) && /le prix|price/.test(await p.evaluate(() => document.querySelector('.etal svg').textContent)), 'à la deuxième erreur, le calcul n’est pas montré : ' + await fr(p)); await cap('monnaie-aide'); ok(await juste() === 0, 'la monnaie ne tombe pas juste'); await suite(p); await attendre(p); }
  }
  // the basket
  const t = await fr(p); ok(/dans ton panier/.test(t) && t.includes(R.F[q[0]].nom), 'le panier n’est pas dit : ' + t); ok(q[0] ? /venus de loin/.test(t) : R.Q.length < 3 ? /fruits de saison/.test(t) : k > Math.min(...R.k) ? /À l’autre étal/.test(t) : /le moins cher/.test(t), 'le panier ne dit pas ce que disaient les ardoises : ' + t);
  const reste = await p.evaluate(() => VILLE.garde.solde()), gains = reste - (solde0 - paye); ok(gains >= 0 && gains <= 300, 'le porte-monnaie n’a pas payé le prix : ' + solde0 + ' → ' + reste + ' pour ' + paye); ok(await p.evaluate(() => VILLE.journal.marches === 1), 'le journal ne garde pas le marché'); await cap('panier');
  await suite(p); await attendre(p); ok(await dire(p, 'marché'), 'après le panier, on ne revient pas au guide');
}
const PARTIES = { marche5: o => marche(o, 5, 1, 0), marche9: o => marche(o, 9, 6, 0), marche12: o => marche(o, 12, 10, 2), loin6: o => marche(o, 6, 4, 1) };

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
