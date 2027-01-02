#!/usr/bin/env node
/* The money of the open city (ticket K51): the rules (jeu-ville/sous.js) by the numbers, then the cards (sous-cartes.js) played in the game at 5, 8, 12 and as an adult.
 *   node jeu-ville/outils/sous.js --sans-jeu          the rules only, no screen
 *   node jeu-ville/outils/sous.js [--captures folder] [--ages 5,8,12,30] [--taille 1180x820] [--langue en]
 * What it checks. Rules: one purse (what goes in the jar leaves the purse and comes back whole), a stand is never the same two days running, thinking pays and a loss is possible but never more than what was put in,
 * lent lemons never leave a debt, the pay shares in ten coins and waits, every job has places with games. Cards: the purse leads to them, a child never sees a wage, the finger really fills the jar,
 * a whole stand is held (lemons, price, glasses handed over) and the purse moves by exactly the result, the adult shares the pay with the finger, nothing leaves the screen. */
const path = require('path'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; }, a = n => process.argv.includes('--' + n);
const URL0 = arg('url', (process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'), CAPT = arg('captures', ''), [LW, LH] = arg('taille', '1180x820').split('x').map(Number), LANGUE = arg('langue', ''), AGES = arg('ages', '5,8,12,30').split(',').map(Number), soucis = [];
const ok = (c, m) => { if (!c) soucis.push(m); return !!c; };

async function regles() {
  const S = await import('file://' + path.resolve(__dirname, '../sous.js')), { LIENS } = await import('file://' + path.resolve(__dirname, '../liens-jeux.js')), { JOURNEES } = await import('file://' + path.resolve(__dirname, '../journees.js'));
  // the jar
  const b = { n: 1200, e: 3000, s: 1800, t: 0 }; ok(S.mettre(b, 500) && b.n === 700 && b.t === 500, 'tirelire : une pièce mise ne quitte pas le porte-monnaie comme il faut'); ok(!S.mettre(b, 1000) && b.n === 700, 'tirelire : on met plus que ce qu’on a'); ok(S.reprendre(b, 500) && b.n === 1200 && b.t === 0 && !S.reprendre(b, 500), 'tirelire : ce qu’on reprend ne revient pas entier');
  [1000, 2500, 4000, 12000].forEach(p => ok(p / S.unite(p) <= 12 && p % S.unite(p) === 0, 'tirelire : ' + p + ' ne se remplit pas en pièces entières'));
  // the stand
  let parties = 0; for (let niv = 0; niv < 3; niv++) { let avant = '', sans = 0; for (let k = 0; k < 12; k++) { const J = S.jour(k, niv), cle = J.temps + J.gens.join(), m = S.meilleur(J); parties++;
    ok(cle !== avant, 'stand ' + niv + '/' + k + ' : deux jours de suite pareils'); avant = cle; ok(J.gens.every(g => g >= J.prix[0] && g <= J.prix[J.prix.length - 1] + 50), 'stand ' + niv + '/' + k + ' : un passant hors des prix');
    ok(m.gain > 0, 'stand ' + niv + '/' + k + ' : même en comptant bien, on ne gagne rien'); ok(m.citrons > 0 && m.citrons < J.citrons, 'stand ' + niv + '/' + k + ' : le mieux est de tout prendre, il n’y a rien à penser');
    let pire = 0, mots = {}; for (let c = 0; c <= J.citrons; c++) J.prix.forEach(p => { const r = S.bilan(J, c, p); pire = Math.min(pire, r.gain); mots[r.mot] = 1; ok(r.gain >= -r.frais && r.vendus <= r.verres && r.recette === r.vendus * p, 'stand ' + niv + '/' + k + ' : comptes faux à ' + c + ' citrons, prix ' + p); const l = S.bilan(J, Math.min(2, c), p, true); ok(l.gain >= 0, 'stand ' + niv + '/' + k + ' : des citrons avancés laissent une dette'); });
    if (pire >= 0) sans++; ok(mots.trop && mots.bien && (mots.cher || J.gens.every(g => g >= J.prix[J.prix.length - 1])), 'stand ' + niv + '/' + k + ' : il manque une explication (' + Object.keys(mots) + ')');
    const bb = { n: 1000, e: 3000, s: 2000, t: 0 }, s = S.etat({}), r = S.bilan(J, m.citrons, m.prix); S.regler(bb, s, r, 7); ok(bb.n === 1000 + r.gain && bb.e - bb.s === 1000 + r.gain && s.fois === 1 && s.j[1] === 1, 'stand ' + niv + '/' + k + ' : le porte-monnaie ne bouge pas du résultat'); } if (niv) ok(sans <= 2, 'stand, niveau ' + niv + ' : ' + sans + ' jours sur 12 où l’on ne peut pas perdre, le risque n’existe presque pas'); }
  const s3 = S.etat({}); [0, 1, 2].forEach(() => S.regler({ n: 0, e: 0, s: 0 }, s3, S.bilan(S.jour(0, 1), 1, 200), 9)); ok(S.exercice(s3, 9) && !S.exercice(s3, 10), 'stand : après trois fois dans la journée on ne s’exerce pas, ou le lendemain reste fermé');
  ok(S.peutMettre({ n: 50 }, S.jour(0, 1)) === 0 && S.peutMettre({ n: 350 }, S.jour(0, 2)) === 1, 'stand : on peut mettre plus que ce qu’on a');
  // the wage
  Object.keys(JOURNEES).forEach(k => ok(S.METIERS[k], 'paie : le métier ' + k + ' n’a pas de lieux')); Object.keys(S.METIERS).forEach(k => { ok(JOURNEES[k], 'paie : ' + k + ' n’est pas une journée'); const v = S.savoirs(k, LIENS, {}); ok(v.reste.length >= 3, 'paie : ' + k + ' n’a que ' + v.reste.length + ' jeux à apprendre'); S.METIERS[k].forEach(g => ok(LIENS[g], 'paie : ' + k + ' cite un lieu sans jeux, ' + g)); });
  const v = S.savoirs('poste', LIENS, { 'jeu-poste': 4 }); ok(v.sus.length === 1 && S.mensuel(1) === S.BASE + S.PAR_SAVOIR && S.mensuel(40) === S.mensuel(S.SAVOIRS), 'paie : ce qu’on sait ne fait pas monter la paie');
  const s = S.etat({}); s.depuis.poste = 100; s.depuis.ecole = 100; const d1 = S.du(s, [['poste', 0]], 101), d30 = S.du(s, [['poste', 0]], 130), d60 = S.du(s, [['poste', 0]], 160), deux = S.du(s, [['poste', 0], ['ecole', 8]], 130);
  ok(d1.brut === 1000 && d30.brut === 2000 && d60.brut === 4000 && deux.brut > d30.brut, 'paie : ce qui est dû n’attend pas (' + [d1.brut, d30.brut, d60.brut, deux.brut] + ')'); s.paye = 130; ok(S.du(s, [['poste', 0]], 130).brut === 0 && S.du(s, [['poste', 0]], 145).brut === 1000, 'paie : payée deux fois le même jour, ou rien quinze jours après');
  [1000, 2000, 7000].forEach(x => { const f = S.fiche(x); ok(f.part * 10 === x && f.commune + f.net === x && f.commune === f.part * S.COMMUNE && f.part % 50 === 0, 'paie : ' + x + ' ne se partage pas en dix pièces'); });
  // where it comes from
  const c = S.comptes({ n: 2600, e: 6400, s: 3300, t: 500 }, { 'trajet-poste': 1, 'vu-1': 1 }, Object.assign(S.etat({}), { rec: 900, cout: 400 }), S.points({ solde: 7, lignes: [{ p: 5, q: 'jeu', j: 'jeu-poste' }, { p: 3, q: 'plus', v: 'lit' }, { p: 2, q: 'plus' }, { p: -3, q: 'moins', u: 'achat', m: 'Retrait : dans mon porte-monnaie de Curiopolis' }] })), V = Object.fromEntries(c.vient), A = Object.fromEntries(c.va);
  ok(V.appris === 500 && V.vrai === 300 && V.parents === 200 && V.travail === 1000 && V.stand === 900 && V.depart === 3000 && V.trouve === 1200, 'comptes : d’où vient l’argent est faux ' + JSON.stringify(V)); ok(A.achats === 2900 && A.citrons === 400 && A.tirelire === 500 && A.poche === 2600 && A.banque === 700, 'comptes : où il va est faux ' + JSON.stringify(A));
  console.log('Sans écran : ' + parties + ' jours de stand, ' + Object.keys(S.METIERS).length + ' métiers.'); return S;
}

(async () => {
  const S = await regles(); if (a('sans-jeu')) return fin();
  const { chromium } = require('playwright'), b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  for (const age of AGES) {
    const nom = age + ' ans', c = await b.newContext({ viewport: { width: LW, height: LH }, hasTouch: true, isMobile: LW < 700 }), p = await c.newPage(); let ne = 0; p.on('pageerror', e => ne++ < 3 && ok(false, nom + ' : erreur : ' + e.message));
    const photo = async n => { if (CAPT) await p.screenshot({ path: path.join(CAPT, 'sous-' + age + '-' + n + (LANGUE ? '-' + LANGUE : '') + '.png') }); }, texte = () => p.evaluate(() => document.getElementById('texte').textContent.replace(/[\u00a0\u202f]/g, ' ')), boutons = () => p.evaluate(() => [...document.querySelectorAll('#suite button')].map(x => x.textContent));
    const bourse = () => p.evaluate(() => { const b = VILLE.sous.M.bourse; return { n: b.n, e: b.e, s: b.s, t: b.t || 0 }; }), P = async (x, y) => p.evaluate(([x, y]) => { const q = document.querySelector('canvas.sous').getBoundingClientRect(); return [q.left + x / 600 * q.width, q.top + y / 400 * q.height]; }, [x, y]);
    const glisse = async (x0, y0, x1, y1) => { await p.mouse.move(...await P(x0, y0)); await p.mouse.down(); await p.mouse.move(...await P((x0 + x1) / 2, (y0 + y1) / 2), { steps: 4 }); await p.mouse.move(...await P(x1, y1), { steps: 4 }); await p.mouse.up(); await p.waitForTimeout(90); }, touche = async (x, y) => { await p.mouse.move(...await P(x, y)); await p.mouse.down(); await p.mouse.up(); await p.waitForTimeout(90); };
    const dansEcran = async quoi => { const r = await p.evaluate(() => { const c = document.getElementById('carte').getBoundingClientRect(), v = document.querySelector('canvas.sous'), q = v && v.getBoundingClientRect(); return { c: [c.left, c.top, c.right, c.bottom], q: q && [q.left, q.top, q.right, q.bottom, q.width] }; }); ok(r.c[0] >= -1 && r.c[2] <= LW + 1 && r.c[3] <= LH + 1, nom + ' · ' + quoi + ' : la carte sort de l’écran'); if (r.q) ok(r.q[4] >= 240 && r.q[0] >= 0 && r.q[2] <= LW + 1, nom + ' · ' + quoi + ' : le dessin est trop petit ou coupé (' + Math.round(r.q[4]) + ' px)'); };
    try {
      await p.goto(URL0 + '?ville=paris&essai' + (LANGUE ? '&langue=' + LANGUE : '')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 40000 }); await p.waitForTimeout(1500);
      ok(await p.evaluate(() => !!(VILLE.sous && VILLE.sous.M)), nom + ' : le robot ne voit pas le journal ou les cartes'); const grand = age >= S.ADULTE;
      // from the purse to the card
      await p.evaluate(() => VILLE.garde.bourse()); await p.waitForTimeout(300); const lb = await boutons(), vers = LANGUE ? lb.findIndex(x => /money/i.test(x) && /where/i.test(x)) : lb.indexOf('D’où vient mon argent ?'); ok(vers >= 0, nom + ' : le porte-monnaie ne mène pas à « D’où vient mon argent ? » (' + lb.join(' | ') + ')');
      if (vers >= 0) await p.click('#suite button:nth-child(' + (vers + 1) + ')'); else await p.evaluate(() => VILLE.sous.ouvrir()); await p.waitForTimeout(300);
      const l1 = await boutons(), lignes = await p.evaluate(() => [...document.querySelectorAll('.envies.sous p')].map(x => x.dataset.k)); ok(lignes.includes('depart') && lignes.includes('poche'), nom + ' : la carte ne montre ni le départ ni le porte-monnaie (' + lignes + ')');
      ok(l1.length === (grand ? 4 : 3), nom + ' : ' + (grand ? 'un adulte n’a pas sa paie' : 'un enfant voit un salaire') + ' (' + l1.join(' | ') + ')'); await dansEcran('mon argent'); await photo('argent');
      // the jar, with a real finger
      const b0 = await bourse(); await p.evaluate(() => { VILLE.sous.tirelire(); }); await p.waitForTimeout(400); await dansEcran('tirelire'); const u = await p.evaluate(() => VILLE.sous.ouvert.e.u), but = await p.evaluate(() => VILLE.sous.ouvert.e.but), t0 = await texte();
      await glisse(70, 250, 200, 120); let b1 = await bourse(); ok(b1.t === 0 && b1.n === b0.n, nom + ' · tirelire : une pièce lâchée à côté compte quand même');
      await glisse(70, 250, 440, 215); b1 = await bourse(); ok(b1.t === u && b1.n === b0.n - u, nom + ' · tirelire : le doigt ne met pas la pièce (' + JSON.stringify(b1) + ')'); ok(await texte() !== t0, nom + ' · tirelire : rien ne dit ce qui a changé'); await photo('tirelire');
      await glisse(440, 215, 120, 270); b1 = await bourse(); ok(b1.t === 0 && b1.n === b0.n, nom + ' · tirelire : on ne peut pas reprendre sa pièce');
      const fois = Math.min(10, Math.ceil(but / u)); for (let i = 0; i < fois; i++) await glisse(70, 250, 440, 215); b1 = await bourse(); if (b0.n >= but) ok(b1.t === but && await p.$('canvas.sous[data-fait]'), nom + ' · tirelire : pleine, elle ne le dit pas (' + b1.t + ' sur ' + but + ')'); else ok(b1.t > 0 && b1.t + b1.n === b0.n, nom + ' · tirelire : des curios ont disparu');
      await photo('tirelire-pleine'); const lt = await boutons(); await p.click('#suite button:nth-child(' + lt.length + ')'); await p.waitForTimeout(250); b1 = await bourse(); ok(b1.t === 0 && b1.n === b0.n, nom + ' · tirelire : vidée, tout ne revient pas');
      // a whole stand: a bad day first (too many lemons, the dearest price), then the best one
      for (const [quoi, k] of [['mal', 0], ['bien', 1]]) {
        const av = await bourse(); await p.evaluate(k => { VILLE.sous.stand(k); }, k); await p.waitForTimeout(400); await dansEcran('stand'); const J = await p.evaluate(() => VILLE.sous.ouvert.e.J), niv = Math.min(2, age < 7 ? 0 : age < 11 ? 1 : 2), m = S.meilleur(S.jour(k, niv)), citrons = quoi === 'mal' ? J.citrons : m.citrons, prix = quoi === 'mal' ? J.prix[J.prix.length - 1] : m.prix;
        if (quoi === 'mal') { await p.click('#suite button'); await p.waitForTimeout(150); ok(await p.evaluate(() => VILLE.sous.ouvert.e.phase) === 'avant', nom + ' · stand : il ouvre sans citronnade'); await glisse(78, 318, 80, 150); ok(await p.evaluate(() => VILLE.sous.ouvert.e.citrons) === 0, nom + ' · stand : un citron lâché à côté est pressé'); }
        for (let i = 0; i < citrons; i++) await glisse(78, 318, 212, 300); ok(await p.evaluate(() => VILLE.sous.ouvert.e.citrons) === citrons, nom + ' · stand : le doigt ne presse pas ' + citrons + ' citrons');
        const x = 250 + (412 - 250) * J.prix.indexOf(prix) / (J.prix.length - 1); await glisse(250 + 162 * J.prix.indexOf(await p.evaluate(() => VILLE.sous.ouvert.e.prix)) / (J.prix.length - 1), 106, x, 106); ok(await p.evaluate(() => VILLE.sous.ouvert.e.prix) === prix, nom + ' · stand : le doigt ne règle pas le prix à ' + prix); await photo('stand-' + quoi);
        ok((await bourse()).n === av.n, nom + ' · stand : des curios partent avant l’ouverture'); await p.click('#suite button'); await p.waitForTimeout(300);
        for (let i = 0; i < 80 && await p.evaluate(() => VILLE.sous.ouvert.e.phase) === 'vente'; i++) { if (await p.evaluate(() => VILLE.sous.ouvert.e.attend)) await touche(505, 310); else await p.waitForTimeout(250); if (i === 6) await photo('vente-' + quoi); }
        ok(await p.evaluate(() => VILLE.sous.ouvert.e.phase) === 'bilan', nom + ' · stand : la vente ne finit pas'); const r = await p.evaluate(() => VILLE.sous.ouvert.e.r), att = S.bilan(S.jour(k, niv), citrons, prix), ap = await bourse();
        ok(r && r.gain === att.gain && r.vendus === att.vendus, nom + ' · stand ' + quoi + ' : le résultat n’est pas celui des règles (' + (r && r.gain) + ' au lieu de ' + att.gain + ')'); ok(ap.n === av.n + att.gain, nom + ' · stand ' + quoi + ' : le porte-monnaie bouge de ' + (ap.n - av.n) + ' au lieu de ' + att.gain);
        if (quoi === 'mal' && niv) ok(att.gain < 0, nom + ' · stand : la mauvaise journée ne perd rien'); if (quoi === 'bien') ok(att.gain > 0, nom + ' · stand : la bonne journée ne gagne rien'); ok((await texte()).length > 60, nom + ' · stand : le bilan ne dit presque rien'); ok((await boutons()).length === 3, nom + ' · stand : il manque « autrement », « un autre jour » ou « continuer »'); await dansEcran('bilan'); await photo('bilan-' + quoi); }
      // the pay
      await p.evaluate(() => { VILLE.sous.paie(20000); }); await p.waitForTimeout(300);
      if (!grand) { ok(!await p.$('canvas.sous') && (await boutons()).length === 3, nom + ' : un enfant reçoit une paie'); }
      else {
        ok(!await p.$('canvas.sous') && (await boutons()).length === 2, nom + ' · paie : sans métier, il y a une paie'); await photo('paie-sans');
        await p.evaluate(() => { VILLE.sous.M.faits['trajet-poste'] = 1; VILLE.sous.M.faits['trajet-ecole'] = 1; VILLE.sous.paie(20000); }); await p.waitForTimeout(400); await dansEcran('paie'); const av = await bourse(), F = await p.evaluate(() => VILLE.sous.ouvert.e.F); ok(F.brut === 1000 && F.net === 800, nom + ' · paie : le premier jour ne donne pas 10 curios dont 8 pour soi (' + JSON.stringify(F) + ')');
        for (let i = 0; i < 9; i++) await glisse(430, 346, 480, 150); ok(await p.evaluate(() => VILLE.sous.ouvert.e.poche) === 8 && !await p.$('canvas.sous[data-fait]'), nom + ' · paie : on peut tout garder pour soi'); ok(/10/.test(await texte()), nom + ' · paie : rien n’explique la boîte commune'); await photo('paie');
        await glisse(235, 290, 120, 150); await glisse(170, 290, 120, 150); await p.waitForTimeout(300); ok(await p.$('canvas.sous[data-fait]'), nom + ' · paie : deux pièces dans la boîte ne finissent pas la paie'); const ap = await bourse(); ok(ap.n === av.n + 800, nom + ' · paie : le porte-monnaie reçoit ' + (ap.n - av.n) + ' au lieu de 800'); await photo('paie-faite');
        await p.evaluate(() => { VILLE.sous.paie(20000); }); await p.waitForTimeout(200); ok(!await p.$('canvas.sous'), nom + ' · paie : payée deux fois le même jour'); await p.evaluate(() => { VILLE.sous.paie(20030); }); await p.waitForTimeout(200); ok(await p.evaluate(() => VILLE.sous.ouvert && VILLE.sous.ouvert.e.F.brut) === 4000, nom + ' · paie : un mois après, deux métiers ne donnent pas 40 curios');
      }
      await p.evaluate(() => VILLE.sous.ouvrir()); await p.waitForTimeout(250); const l2 = await p.evaluate(() => [...document.querySelectorAll('.envies.sous p')].map(x => x.dataset.k)); ok(l2.includes('stand') && l2.includes('citrons') && (!grand || l2.includes('salaire')), nom + ' : après le stand' + (grand ? ' et la paie' : '') + ', la carte n’en montre rien (' + l2 + ')'); await dansEcran('mon argent, après'); await photo('argent-apres');
      console.log(nom + ' : argent, tirelire, deux stands' + (grand ? ', paie' : ''));
    } catch (e) { ok(false, nom + ' : ' + e.message.split('\n')[0]); }
    await c.close();
  }
  await b.close(); fin();
})();
function fin() { if (soucis.length) { console.log(soucis.length + ' souci(s) :'); soucis.forEach(s => console.log('  · ' + s)); process.exit(1); } console.log('Aucun souci.'); }
