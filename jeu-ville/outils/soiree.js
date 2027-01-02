#!/usr/bin/env node
/* Plays a whole evening at the theatre and at the cinema of the open city, with a finger (ticket GR44).
 *   python3 -m http.server 8123 &      (from the root of the site)
 *   node jeu-ville/outils/soiree.js [--captures folder] [--parties soiree5,soiree9,soiree12,cinema9,retard9] [--taille 1180x820] [--langue en]
 * The programme is read ; the hour of the end is set on the ribbon (a wrong hour is explained, the second one is shown) ; a seat touched on the plan draws what one sees from it, and two seats do not show the same thing ;
 * seats that do not touch are said ; the bill is the sum of the seats (a child pays half), paid to the cent ; the ticket says the row and the number ; the hour is brought forward with one touch ;
 * in the hall the floor rises, one does not walk through the seats, a wrong seat says how far the right one is, the right one seats the eye there ; the light goes down, the turn is done again (wrong twice: the button lights up), one claps,
 * the hour is then the hour of the end and the game behind the show is offered. retard9: one comes after the beginning, then after the end: nothing is lost.
 * Two pages at a time, about two minutes. Exit code 1 at the slightest trouble. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'soiree5,soiree9,soiree12,cinema9,retard9').split(','), [W, H] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), soucis = [];
const fr = (p, s = '#texte') => p.evaluate(s => (document.querySelector(s) || {}).textContent || '', s);      // the French the game wrote, whatever the language of the page
const suite = (p, n = 1) => p.click(`#suite button:nth-child(${n})`), attendre = (p, ms = 350) => p.waitForTimeout(ms);
// pays a sum to the cent with the coins offered
async function poser(p, du) { let r = du; for (const v of [2000, 1000, 500, 200, 100, 50, 20, 10]) { const q = await p.$(`#choix.pieces button[aria-label="${v < 100 ? v + ' c' : v / 100}"]`); while (q && r >= v) { await q.click(); r -= v; } } await p.click('#suite button'); await attendre(p); return r; }
// touches a seat as a finger does: in its cell of the plan, or, on a small screen, its row on the plan and then the seat in the enlarged row ; what is touched must be 44 px at least
const large = async (p, s) => { const q = await (await p.$(s)).boundingBox(); if (q.width < 43.5 || q.height < 43.5) throw new Error('trop petit pour un doigt : ' + s + ' ' + Math.round(q.width) + 'x' + Math.round(q.height)); };
const siege = async (p, r, k) => { if (await p.$('.rangee')) { const a = `.planSalle .rang[data-r="${r}"]`, b = `.rangee button[data-k="${k}"]`; await large(p, a); await p.click(a); await large(p, b); await p.click(b); } else { const a = `.siege[data-r="${r}"][data-k="${k}"] .doigt`; await large(p, a); await p.click(a); } };
// how much of the picture of a seat is not one flat colour, and a number that changes when the picture changes
const image = p => p.evaluate(() => { const c = document.querySelector('.vueSalle canvas'), d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data; let s = 0, v = new Set(); for (let i = 0; i < d.length; i += 4 * 97) { s = (s * 31 + d[i] + d[i + 1] * 3 + d[i + 2] * 7) % 1000003; v.add(d[i] >> 4 << 8 | d[i + 1] >> 4 << 4 | d[i + 2] >> 4); } return [s, v.size]; });

async function soiree(o, age, genre, retard) {
  const { p, cap, ok } = await o(age), n = age < 7 ? 0 : age < 11 ? 1 : 2, N = [1, 2, 3][n], i = retard ? 0 : 1;
  const R = await p.evaluate(async ([genre, n, i]) => { const m = await import('./soiree.js?v=3'), P = [...m.prises(i + (genre === 'cinema' ? 3 : 0))]; return { h: m.HEURES[n][i], d: m.duree(m.dureeDe(genre, n, i)), prix: [0, 1, 2, 3, 4, 5].map(r => [0, 1, 2, 3, 4, 5, 6, 7].map(k => m.prixDe(n, r, k))), prises: P, titre: m.SPECTACLES[genre][i].titre, jeu: m.SPECTACLES[genre][i].jeu }; }, [genre, n, i]);
  const id = await p.evaluate(g => (VILLE.boutiques.find(x => x.g === g) || {}).id, genre); if (!ok(id, 'pas de ' + genre + ' dans cette ville')) return;
  const guide = async () => { await p.evaluate(() => { VILLE.fermer(); VILLE.tousLesJeux(); }); await attendre(p, 500); };
  await p.evaluate(id => VILLE.entrer(id), id); await p.waitForFunction(() => VILLE.dedans && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 1200); const solde0 = await p.evaluate(() => VILLE.garde.solde()); await guide();
  ok(await p.evaluate(() => /programme|séances/.test(document.querySelector('#suite button').textContent)), 'le guide ne propose pas le programme'); await suite(p); await attendre(p);
  ok(await p.evaluate(() => document.querySelectorAll('.programme button').length) === 3, 'le programme n’a pas trois spectacles'); ok(n ? /Il est \d+ h/.test(await fr(p)) : /aiguille/.test(await fr(p)), 'le programme ne dit pas l’heure : ' + await fr(p)); await cap('programme');
  await p.click(`.programme button:nth-child(${i + 1})`); await attendre(p);
  // the hour of the end
  if (n) { const affiche = () => p.evaluate(() => document.querySelector('.horaire .regle b').textContent), fin = R.h * 60 + R.d, min = async () => { const t = /(\d+) h ?(\d*)/.exec(await affiche()); return +t[1] * 60 + (+t[2] || 0); };
    ok(/commence à/.test(await fr(p)), 'on ne demande pas l’heure de la fin : ' + await fr(p)); await cap('fin'); await suite(p); await attendre(p); ok(/Pas encore/.test(await fr(p)) && !await p.$('.planSalle'), 'une heure trop tôt n’est pas expliquée : ' + await fr(p));
    if (age === 9 && !retard) { await suite(p); await attendre(p); ok(/Comptons ensemble/.test(await fr(p)) && await min() === fin, 'à la deuxième erreur, le ruban ne montre pas la fin'); await cap('fin-aide'); }
    else { const pas = n > 1 ? 5 : 15; for (let k = 0; k < 60 && await min() !== fin; k++) await p.click(`.horaire .regle button[data-pas="${await min() < fin ? 'plus' : 'moins'}"]`); ok((await min() - fin) % pas === 0, 'le pas du réglage est faux'); }
    await suite(p); await attendre(p, 500); }
  // the plan: what one sees from a seat
  ok(await p.$('.planSalle svg') && await p.$('.vueSalle canvas'), 'pas de plan de la salle'); const im0 = await image(p); ok(im0[1] > 12, 'la première vue est vide : ' + im0); ok(await p.evaluate(P => P.every(c => document.querySelector(`.siege[data-r="${Math.floor(c / 8)}"][data-k="${c % 8}"]`).classList.contains('pris')), R.prises), 'les places prises ne sont pas grisées');
  await siege(p, 2, 3); await attendre(p); const chapeau = await image(p); await cap('vue-chapeau'); await siege(p, 3, 2); await attendre(p); const pilier = await image(p); await cap('vue-pilier'); ok(chapeau[1] > 12 && pilier[1] > 12 && chapeau[0] !== pilier[0] && chapeau[0] !== im0[0], 'deux places montrent la même image');
  if (n) ok(/Un pilier cache/.test(await fr(p, '.vueSalle figcaption')) && R.prix[3][2] < R.prix[3][4], 'la place derrière le pilier n’est pas moins chère');
  if (N > 1) { await siege(p, 3, 2); if (await p.$('.siege.choisi')) await siege(p, 2, 3); }      // nothing kept
  // free seats side by side, in row E or F, away from the pillar
  const libres = await p.evaluate(N => { for (const r of [4, 5, 2]) for (let k = 0; k + N <= 8; k++) if ([...Array(N)].every((_, j) => !document.querySelector(`.siege[data-r="${r}"][data-k="${k + j}"]`).classList.contains('pris'))) return [...Array(N)].map((_, j) => [r, k + j]); return null; }, N); if (!ok(libres, 'pas de places libres côte à côte')) return;
  if (N > 1) { await p.evaluate(() => document.querySelectorAll('.siege.choisi').forEach(g => g.dispatchEvent(new MouseEvent('click', { bubbles: true })))); await siege(p, libres[0][0], libres[0][1]); await suite(p); await attendre(p); ok(/Il faut encore/.test(await fr(p)), 'une seule place pour plusieurs n’est pas dite : ' + await fr(p));
    const loin = await p.evaluate(([r, k]) => { const g = [...document.querySelectorAll('.siege:not(.pris)')].find(g => Math.abs(+g.dataset.r - r) > 1); return [+g.dataset.r, +g.dataset.k]; }, libres[0]); for (let j = 1; j < N - 1; j++) await siege(p, libres[j][0], libres[j][1]); await siege(p, loin[0], loin[1]); await suite(p); await attendre(p); ok(/ne se touchent pas/.test(await fr(p)), 'des places séparées ne sont pas dites : ' + await fr(p)); await siege(p, loin[0], loin[1]); await siege(p, libres[N - 1][0], libres[N - 1][1]); }
  else await siege(p, libres[0][0], libres[0][1]);
  await attendre(p); ok(await p.evaluate(() => document.querySelectorAll('.siege.choisi').length) === N, 'le nombre de places choisies est faux'); await cap('plan'); await suite(p); await attendre(p, 500);
  // the till
  const pr = libres.map(([r, k]) => R.prix[r][k]), du = N > 2 ? pr[0] / 2 + pr[1] / 2 + pr[2] : pr.reduce((a, b) => a + b, 0); ok(await p.$('#choix.pieces'), 'la caisse ne demande pas les pièces : ' + await fr(p)); if (N > 1) ok(await p.evaluate(N => document.querySelectorAll('.addition p').length === N + 1, N), 'la feuille des billets n’a pas une ligne par place'); await cap('caisse');
  if (N > 1) { await p.click('#choix.pieces button'); await p.click('#suite button'); await attendre(p); ok(/Il manque/.test(await fr(p)), 'payer trop peu passe'); await suite(p, 2); await attendre(p); }
  ok(await poser(p, du) === 0, 'la somme ne se pose pas au centime'); await attendre(p, 400); let B = await p.evaluate(() => VILLE.journal.billet);
  ok(B && B.r === libres[0][0] && B.k === libres[0][1] && B.prix === du && B.h === R.h && B.amis.length === N - 1, 'le billet est faux : ' + JSON.stringify(B) + ' pour ' + du); { const reste = await p.evaluate(() => VILLE.garde.solde()), gains = reste - (solde0 - du); ok(solde0 < du || gains >= 0 && gains <= 300 && gains % 100 === 0, 'le porte-monnaie n’a pas payé : ' + solde0 + ' - ' + du + ' → ' + reste); }      /* a thing understood for the first time earns one curio: the hour of the end, the ticket */ ok(await p.$('.billet') && await p.evaluate(B => document.querySelector('.billet .ou i').textContent === 'ABCDEF'[B.r] && +document.querySelector('.billet .ou u').textContent === B.k + 1, B), 'le billet ne montre pas la rangée et la place'); await cap('billet');
  // the hour
  if (retard) { await suite(p, 2); await p.evaluate(h => VILLE.nuit(h), R.h + R.d / 60 + 1); await guide(); await suite(p); await attendre(p); ok(/reste bon/.test(await fr(p)) && await p.evaluate(() => !!VILLE.journal.billet), 'après la fin, le billet est perdu : ' + await fr(p)); await cap('apres-la-fin');
    await p.evaluate(h => { VILLE.fermer(); VILLE.nuit(h); }, R.h + .3); await guide(); await suite(p); await attendre(p); ok(/a commencé/.test(await fr(p)), 'en retard, on ne le dit pas : ' + await fr(p)); await suite(p); }
  else { ok(/Avancer/.test(await p.evaluate(() => document.querySelector('#suite button').textContent)), 'on ne peut pas avancer l’heure'); await suite(p); }
  await p.waitForFunction(() => VILLE.dedans && VILLE.dedans.salle && !document.querySelector('#voile:not(.parti)'), null, { timeout: 30000 }); await attendre(p, 900); if (!retard) ok(Math.abs(await p.evaluate(() => VILLE.journal.heure) - (R.h - .25)) < .05, 'l’heure n’a pas avancé d’un coup');
  ok(/Cherche ta place/.test(await fr(p)) && (!retard || /Chut/.test(await fr(p))), 'dans la salle, on ne dit pas de chercher sa place : ' + await fr(p)); await cap('salle'); await suite(p); await attendre(p);
  // the hall: the floor rises, the seats stop the walker, the aisle does not
  ok(await p.evaluate(() => { const S = VILLE.dedans.S; return S.haut(0, -3) > S.haut(0, -12) + .5 && S.passe(0, -5, 0, 0, -6) && !S.passe(0, -5, 0, -1.65, -7.35) && !S.passe(0, -13, 0, 0, -15); }), 'le sol ou les fauteuils de la salle ne sont pas ceux d’une salle');
  const devant = async (r, k) => { await p.evaluate(async ([r, k]) => { const m = await import('./salle-spectacle.js?v=2'), q = m.place(r, k); VILLE.poser(q.x, q.z - .6, Math.PI); }, [r, k]); await attendre(p, 700); };
  /* a finger on a seat: one goes round by the aisle and stops in front of it ; the stick pushed sideways against the end of a row slides to the way in */
  { const q = await p.evaluate(async () => { const m = await import('./salle-spectacle.js?v=2'), q = m.place(2, 5); VILLE.poser(0, -1.5, Math.PI); return q; }); await attendre(p, 1300); const v = await p.evaluate(q => VILLE.surEcran(q.x, q.y + .5, q.z), q); await p.touchscreen.tap((v[0] + 1) / 2 * W, (1 - v[1]) / 2 * H); await attendre(p, 5200);
    const e = await p.evaluate(() => { const e = VILLE.etat; return [e.x, e.z, e.proche]; }); ok(Math.abs(e[0] - q.x) < .5 && Math.abs(e[1] - (q.z - .45)) < .35 && /asseoir/.test(e[2]), 'un doigt sur un fauteuil n’y mène pas : ' + JSON.stringify(e) + ' pour ' + JSON.stringify(q));
    ok(await p.evaluate(() => { const D = VILLE.dedans, a = { x: 0, z: -10 }; return D.cale(a, -1, 0, .3) && a.z > -10 && !D.cale({ x: 0, z: -9.6 }, -1, 0, .3); }), 'poussé de côté contre un bout de rang, on ne glisse pas vers l’entrée du rang'); }
  const faux = [B.r > 2 ? B.r - 2 : B.r + 1, B.k > 3 ? B.k - 3 : B.k + 2]; await devant(...faux); ok(/asseoir/.test(await p.evaluate(() => document.querySelector('#agir').hidden ? '' : document.querySelector('#agir').textContent)), 'devant un fauteuil, rien n’est proposé'); await cap('rangee'); await p.click('#agir'); await attendre(p);
  ok(n ? /Ton billet dit/.test(await fr(p)) && /rangées? plus/.test(await fr(p)) && /places? plus à (droite|gauche)/.test(await fr(p)) : /Ton billet montre/.test(await fr(p)), 'une mauvaise place n’est pas expliquée : ' + await fr(p)); ok(!await p.evaluate(() => VILLE.dedans.assis), 'on s’assoit à la mauvaise place'); await cap('mauvaise-place'); await suite(p);
  await devant(B.r, B.k); await p.click('#agir'); await attendre(p, 600); ok(await p.evaluate(B => { const a = VILLE.dedans.assis; return a && a[0] === B.r && a[1] === B.k && !VILLE.dedans.S.passe(0, 0, 0, 0, -5); }, B), 'on n’est pas assis à sa place'); ok(/vue que tu avais choisie/.test(await fr(p)), 'assis, on ne le dit pas : ' + await fr(p)); await cap('assis');
  // the show
  await suite(p); await p.waitForSelector('#choix.echo button', { timeout: 20000 }); ok(retard || Math.abs(await p.evaluate(() => VILLE.journal.heure) - R.h) < .05, 'le spectacle ne commence pas à son heure'); await cap('a-toi');
  const ordre = () => p.evaluate(() => VILLE.soir.etat().ordre), seq = await ordre(); ok(seq && seq.length === [2, 3, 4][n], 'le tour n’a pas la bonne longueur : ' + seq);
  if (age === 9) { for (let t = 0; t < 2; t++) { await p.click(`#choix.echo button[data-k="${(seq[0] + 1) % 3}"]`); await p.waitForSelector('#choix.echo button:not(:disabled)', { timeout: 20000 }); } ok(await p.$('#choix.echo button.la'), 'après deux erreurs, aucun bouton ne s’allume'); await cap('aide'); }
  for (const k of seq) { await p.click(`#choix.echo button[data-k="${k}"]`); await attendre(p, 250); } await p.waitForSelector('#suite button[data-bravo]', { timeout: 8000 }); await cap('bravo');
  for (let t = 0; t < 5; t++) { await p.click('#suite button[data-bravo]'); await attendre(p, 150); } await attendre(p, 1300);
  ok(/se rallume/.test(await fr(p)) && await p.evaluate(() => !VILLE.journal.billet && VILLE.journal.soirs === 1), 'la fin n’est pas dite, ou le billet reste : ' + await fr(p)); ok(Math.abs(await p.evaluate(() => VILLE.journal.heure) - (R.h + R.d / 60) % 24) < .05, 'après le spectacle, il n’est pas l’heure de la fin'); ok(await p.evaluate(() => /Jouer|Play/.test(document.querySelector('#suite').innerText)), 'le jeu derrière le spectacle n’est pas proposé'); await cap('fin-du-spectacle');
  await p.click('#suite button:last-child'); await attendre(p, 600); ok(await p.evaluate(() => !VILLE.dedans.assis && VILLE.dedans.S.passe(0, -5, 0, 0, -6) && VILLE.perso.objet.visible), 'on ne se relève pas'); await p.evaluate(() => VILLE.poser(0, -1, 0)); await attendre(p, 600); ok(/Ressortir|Go back out|out/i.test(await p.evaluate(() => document.querySelector('#agir').innerText)), 'on ne peut pas ressortir de la salle');
  await p.click('#agir'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 30000 }); await attendre(p, 800); await cap('dehors');
}
const PARTIES = { soiree5: o => soiree(o, 5, 'theatre'), soiree9: o => soiree(o, 9, 'theatre'), soiree12: o => soiree(o, 12, 'theatre'), cinema9: o => soiree(o, 8, 'cinema'), retard9: o => soiree(o, 10, 'theatre', true) };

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
