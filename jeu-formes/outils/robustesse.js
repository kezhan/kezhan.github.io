/* Cas tordus de « L'atelier des formes » : pièces tournées puis rangées (elles ne doivent jamais se chevaucher ni sortir
 * de l'étagère), sauvegarde abîmée, localStorage interdit, paquet de cartes absent, pas de voix, son coupé, mouvement
 * réduit, doubles touchers, deux doigts, rechargement et changement de taille en cours de partie, variété des parties.
 *   node jeu-formes/outils/robustesse.js [--tailles 1180x820,390x844]     (le site doit être servi sur http://localhost:8123) */
const { chromium } = require('playwright'), D = require('../defis.js');
// l'ordre des défis peut changer : on les cherche par leur sorte, et les étoiles se rangent selon « memo »
const rang = (age, type) => D[age].findIndex(d => d.type === type);
const URL0 = 'http://localhost:8123/jeu-formes/';
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const TAILLES = String(arg('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const soucis = []; const note = (ou, q) => { const s = ou + ' : ' + q; if (soucis.indexOf(s) < 0) { soucis.push(s); console.log('  ! ' + s); } };
const TOUT = { son: true, 4: { etoiles: Array(12).fill(3) }, 7: { etoiles: Array(27).fill(3) } };

async function ouvrir(nav, nom, opt, avant) {
  const ctx = await nav.newContext(Object.assign({ viewport: { width: 1024, height: 768 }, hasTouch: true, isMobile: true, locale: 'fr-FR' }, opt || {}));
  const page = await ctx.newPage(); page.setDefaultTimeout(9000);
  const cdp = await ctx.newCDPSession(page);
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) note(nom, 'console : ' + m.text()); });
  page.on('pageerror', e => note(nom, 'erreur JS : ' + e.message));
  if (avant) await avant(page, ctx);
  await page.goto(URL0); await page.waitForSelector('#accueil:not([hidden])');
  const tapXY = (x, y) => page.touchscreen.tap(x, y);
  const tap = async sel => { await page.locator(sel).first().evaluate(n => { const b = n.getBoundingClientRect(); if (b.top < 0 || b.bottom > innerHeight) n.scrollIntoView({ block: 'nearest' }); }); const b = await page.locator(sel).first().boundingBox(); if (!b) throw new Error('introuvable ' + sel); await tapXY(b.x + b.width / 2, b.y + b.height / 2); };
  const glisser = async (x0, y0, x1, y1, id) => {
    const pt = (x, y) => [{ x: Math.round(x), y: Math.round(y), id: id || 1 }];
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(x0, y0) });
    for (let i = 1; i <= 6; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(x0 + (x1 - x0) * i / 6, y0 + (y1 - y0) * i / 6) }); await page.waitForTimeout(10); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  };
  // où toucher la pièce i (un point sûr à l'intérieur), et son point d'attache
  const ouPiece = i => page.evaluate(i => { const E = Atelier.etat, p = E.pieces[i]; let c = [p.x, p.y]; if (p.parts.length > 1) c = Geo.centre(Geo.poser(p.parts[0], p.tours, p.envers, p.x, p.y)); return [E.O.x + c[0] * E.u, E.O.y + c[1] * E.u, E.O.x + p.x * E.u, E.O.y + p.y * E.u]; }, i);
  const defi = async (age, n) => {
    if (await page.locator('#accueil').isVisible()) await tap('.age[data-age="' + age + '"]'); else { await tap('#plan'); }
    await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(520);
    await page.locator('#etapes button[data-n="' + n + '"]').evaluate(b => b.scrollIntoView({ block: 'center' }));
    await tap('#etapes button[data-n="' + n + '"]'); await page.waitForFunction(n => document.body.getAttribute('data-ecran') === 'jeu' && Atelier.etat.n === n && Atelier.etat.pret, n); await page.waitForTimeout(350);
  };
  // pose toutes les pièces libres à leur place (comme outils/jouer.js, en plus court)
  const finir = async () => {
    const ordre = await page.evaluate(() => { const E = Atelier.etat, pris = []; return E.pieces.map((p, i) => { if (p.fige) return null; const k = E.slots.findIndex((s, k) => !s.occupe && s.cle === p.cle && pris.indexOf(k) < 0); pris.push(k); return [i, k]; }).filter(Boolean); });
    for (const [i, k] of ordre) {
      for (let essai = 0; essai < 3; essai++) {
        const plan = await page.evaluate(([i, k]) => { const E = Atelier.etat, G = Geo, p = E.pieces[i], s = E.slots[k], c = G.recentrer(s.pts, s.c), pas = E.defi.pas;
          for (const env of [p.envers, !p.envers]) for (let t = 0; t < 8; t += pas) if (G.memesSommets(G.poser(p.pts, p.tours + t, env), c, 0.02)) return { tours: t / pas, envers: env !== p.envers, x: E.O.x + s.c[0] * E.u, y: E.O.y + s.c[1] * E.u }; return null; }, [i, k]);
        if (!plan) break;
        if (plan.envers) { const a = await ouPiece(i); await tapXY(a[0], a[1]); await page.waitForTimeout(270); await tap('#retourner'); await page.waitForTimeout(270); continue; }
        for (let t = 0; t < plan.tours; t++) { const a = await ouPiece(i); await tapXY(a[0], a[1]); await page.waitForTimeout(270); }
        const a = await ouPiece(i); await glisser(a[0], a[1], plan.x + a[0] - a[2], plan.y + a[1] - a[3]); await page.waitForTimeout(280); break;
      }
      await page.waitForFunction(() => !Atelier.etat.bloque || Atelier.etat.fini);
    }
    return page.waitForSelector('#bravo:not([hidden])', { timeout: 9000 }).then(() => true, () => false);
  };
  return { ctx, page, cdp, tap, tapXY, glisser, ouPiece, defi, finir };
}
// les pièces au repos : aucune ne chevauche l'autre, aucune ne sort de l'étagère
const ETAGERE = () => {
  const E = Atelier.etat, G = Geo, r = [], et = Atelier.zones().etagere, monde = pc => pc.parts.map(m => G.poser(m, pc.tours, pc.envers, pc.x, pc.y));
  const res = E.pieces.filter(pc => pc.reserve && !pc.fige);
  for (let i = 0; i < res.length; i++) for (let j = i + 1; j < res.length; j++) if (G.aireCommune(monde(res[i]), monde(res[j])) > 0.02) r.push(res[i].nom + ' chevauche ' + res[j].nom);
  res.forEach(pc => { let hors = 0; monde(pc).forEach(m => m.forEach(v => { const x = E.O.x + v[0] * E.u, y = E.O.y + v[1] * E.u; hors = Math.max(hors, et.x - x, x - et.x - et.l, et.y - y, y - et.y - et.h); })); if (hors > 1) r.push(pc.nom + ' sort de l’étagère de ' + Math.round(hors) + ' px'); });
  return r;
};

(async () => {
  const nav = await chromium.launch();

  // 1. Le défaut connu : une pièce tournée (ou retournée) sur l'étagère, ou tournée sur la planche puis rapportée.
  for (const [w, h] of TAILLES) {
    const ou = 'étagère ' + w + 'x' + h;
    const { ctx, page, tap, tapXY, glisser, ouPiece, defi } = await ouvrir(nav, ou, { viewport: { width: w, height: h } }, async p => { await p.addInitScript(m => { localStorage.setItem('atelier-formes', m); }, JSON.stringify(TOUT)); });
    for (const age of (process.env.AGES || '4,7').split(',')) {
      const ns = await page.evaluate(a => Defis[a].map((d, i) => /^(puzzle|tangram|pavage)$/.test(d.type) ? i : -1).filter(i => i >= 0), age);
      for (const n of ns) {
        if (process.env.SEUL && process.env.SEUL !== age + ':' + (n + 1)) continue;
        await defi(age, n);
        const lieu = ou + ' ' + age + ' ans défi ' + (n + 1);
        (await page.evaluate(ETAGERE)).forEach(s => note(lieu, 'au départ, ' + s));
        const libres = await page.evaluate(() => Atelier.etat.pieces.map((p, i) => p.fige || p.rond ? -1 : i).filter(i => i >= 0));
        // des touchers au hasard sur les pièces au repos
        for (let k = 0; k < Math.min(10, libres.length * 3); k++) {
          const i = libres[Math.floor(Math.random() * libres.length)], a = await ouPiece(i);
          await tapXY(a[0], a[1]); await page.waitForTimeout(240);
          if (k % 4 === 3 && await page.locator('#retourner').isVisible()) { await tap('#retourner'); await page.waitForTimeout(240); }
        }
        await page.waitForTimeout(520);
        (await page.evaluate(ETAGERE)).forEach(s => note(lieu, 'après des rotations, ' + s));
        // une pièce emmenée sur la planche (hors de la figure), tournée là-bas, puis rapportée
        const i = libres[0], a = await ouPiece(i), z = await page.evaluate(() => { const Z = Atelier.zones(); return { p: Z.planche, e: Z.etagere }; });
        await glisser(a[0], a[1], z.p.x + 60 + a[0] - a[2], z.p.y + 60 + a[1] - a[3]); await page.waitForTimeout(350);
        if (await page.evaluate(i => !Atelier.etat.pieces[i].fige && !Atelier.etat.pieces[i].reserve, i)) {
          let b = await ouPiece(i); await tapXY(b[0], b[1]); await page.waitForTimeout(260);
          b = await ouPiece(i); await glisser(b[0], b[1], z.e.x + z.e.l / 2, z.e.y + z.e.h / 2); await page.waitForTimeout(650);
          if (!await page.evaluate(i => Atelier.etat.pieces[i].reserve, i)) { note(lieu, 'la pièce rapportée n’est pas rangée'); if (process.env.CAPT) { console.log(await page.evaluate(i => { const E = Atelier.etat, p = E.pieces[i]; return JSON.stringify({ x: p.x, y: p.y, t: p.tours, env: p.envers, ok: p.ok, d: p.doigt, bloque: E.bloque, fini: E.fini, u: E.u, O: E.O }); }, i), b, z); await page.screenshot({ path: process.env.CAPT + '-' + age + '-' + (n + 1) + '.png' }); } }
          // lâchée sur les boutons du bas, elle ne doit pas rester dessous
          b = await ouPiece(i); const ind = await page.locator('#indice').boundingBox();
          await glisser(b[0], b[1], ind.x + ind.width / 2 + b[0] - b[2], ind.y + ind.height / 2 + b[1] - b[3]); await page.waitForTimeout(650);
          if (!await page.evaluate(i => Atelier.etat.pieces[i].reserve, i)) note(lieu, 'une pièce lâchée sur les boutons reste dessous');
          (await page.evaluate(ETAGERE)).forEach(s => note(lieu, 'après un retour, ' + s));
        }
      }
      await tap('#plan'); await page.waitForSelector('#carte:not([hidden])'); await tap('#changer'); await page.waitForSelector('#accueil:not([hidden])');
    }
    await ctx.close();
  }

  // 2. Sauvegardes abîmées : le jeu démarre, on joue, l'enregistrement est propre.
  for (const v of ['null', '[]', 'abc', '""', '{"4":null,"7":null}', '{"4":{"etoiles":"abc"},"7":{"etoiles":{}}}', '{"son":"non","4":{"etoiles":[3,"x",null,9,-1]},"7":{"etoiles":[null,null,3]}}', '{"4":{"etoiles":[3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3]},"7":{}}']) {
    const nom = 'sauvegarde ' + v;
    const { ctx, page, tap, defi, finir } = await ouvrir(nav, nom, {}, async p => { await p.addInitScript(x => { if (!sessionStorage.getItem('pose')) { localStorage.setItem('atelier-formes', x); sessionStorage.setItem('pose', '1'); } }, v); });
    await tap('.age[data-age="7"]'); await page.waitForSelector('#carte:not([hidden])');
    if (await page.locator('#etapes button:not(:disabled)').count() < 1) note(nom, 'aucun défi ouvert');
    await tap('#changer'); await defi('4', 0);
    if (!await finir()) note(nom, 'défi non terminé');
    const m = await page.evaluate(() => JSON.parse(localStorage.getItem('atelier-formes')));
    if (!m || !Array.isArray(m[4].etoiles) || !Array.isArray(m[7].etoiles) || m[4].etoiles[0] !== 3 || m[4].etoiles.length > 12 || m[4].etoiles.concat(m[7].etoiles).some(x => [0, 1, 2, 3, null].indexOf(x) < 0)) note(nom, 'enregistrement incorrect : ' + JSON.stringify(m));
    await ctx.close();
  }

  // 3. localStorage interdit : on joue quand même, sans paquet ni erreur.
  { const nom = 'localStorage interdit';
    const { ctx, page, tap, defi, finir } = await ouvrir(nav, nom, {}, async p => { await p.addInitScript(() => { const non = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; Storage.prototype.removeItem = non; }); });
    await defi('4', 0); if (!await finir()) note(nom, 'défi non terminé');
    await page.waitForTimeout(500); await tap('#suivant'); await page.waitForFunction(() => Atelier.etat.n === 1).catch(() => note(nom, 'pas de défi suivant'));
    await ctx.close(); }

  // 4. Paquet de cartes absent et pas de synthèse vocale : la consigne des 4 ans s'affiche, l'étape se termine sans lien mort.
  { const nom = 'sans paquet ni voix';
    const { ctx, page, tap, defi, finir } = await ouvrir(nav, nom, {}, async (p, c) => { await c.route('**/cartes/paquet.js', r => r.abort()); await p.addInitScript(m => { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) {} localStorage.setItem('atelier-formes', m); }, JSON.stringify(TOUT)); });
    await defi('4', 3);
    if (!await page.locator('#consigne').isVisible() || !(await page.textContent('#texte')).trim()) note(nom, 'sans voix, la consigne des 4 ans n’est pas affichée');
    if (await page.locator('#redire').isVisible()) note(nom, 'bouton « écouter » alors qu’il n’y a pas de voix');
    if (!await finir()) note(nom, 'défi non terminé');
    await page.waitForTimeout(400);
    if (await page.locator('#paquet').isVisible()) note(nom, 'lien vers un paquet inexistant');
    if (!/Étape réussie/.test(await page.textContent('#bravoTitre'))) note(nom, 'fin d’étape non annoncée');
    await ctx.close(); }

  // 5. Le paquet : donné à la fin d'une étape, une seule fois même si on rejoue.
  { const nom = 'paquet';
    const m = JSON.parse(JSON.stringify(TOUT)); m[4].etoiles = Array(12).fill(0); [0, 1, 2].forEach(n => { m[4].etoiles[D[4][n].memo] = 3; });
    const { ctx, page, tap, defi, finir } = await ouvrir(nav, nom, {}, async p => { await p.addInitScript(x => { if (!localStorage.getItem('atelier-formes')) localStorage.setItem('atelier-formes', x); }, JSON.stringify(m)); });
    await defi('4', 3); await finir(); await page.waitForTimeout(400);
    if (!await page.locator('#paquet').isVisible()) note(nom, 'pas de paquet à la fin de l’étape');
    else if (!/cartes/.test(await page.getAttribute('#paquet', 'href') || '')) note(nom, 'adresse du paquet : ' + await page.getAttribute('#paquet', 'href'));
    const n1 = await page.evaluate(() => (JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets));
    await page.waitForTimeout(300); await tap('#refaire'); await page.waitForFunction(() => !Atelier.etat.fini); await page.waitForTimeout(400); await finir(); await page.waitForTimeout(400);
    const n2 = await page.evaluate(() => (JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets));
    if (n1 !== 1 || n2 !== 1) note(nom, 'paquets donnés : ' + n1 + ' puis ' + n2 + ' (attendu 1 puis 1)');
    await ctx.close(); }

  // 6. Son coupé et mouvement réduit : rien ne parle, la consigne des 4 ans s'affiche, le jeu se termine.
  { const nom = 'muet, mouvement réduit';
    const { ctx, page, tap, defi, finir } = await ouvrir(nav, nom, { reducedMotion: 'reduce' }, async p => { await p.addInitScript(() => {
      // une voix française factice, pour vérifier que c'est bien le bouton « son » qui la fait taire
      window.__parle = 0; try { speechSynthesis.getVoices = () => [{ lang: 'fr-FR', name: 'essai' }]; speechSynthesis.speak = () => { window.__parle++; }; } catch (e) {} }); });
    await defi('4', 0);
    if (await page.locator('#consigne').isVisible()) note(nom, 'avec une voix française, la consigne des 4 ans devrait rester cachée');
    if (!await page.evaluate(() => window.__parle)) { await page.waitForTimeout(500); if (!await page.evaluate(() => window.__parle)) note(nom, 'la consigne n’est pas dite'); }
    await tap('#son'); await page.waitForTimeout(250); await page.evaluate(() => { window.__parle = 0; });
    if (!await page.locator('#consigne').isVisible()) note(nom, 'son coupé : la consigne des 4 ans reste invisible');
    const rect = await page.evaluate(() => { const c = document.getElementById('consigne').getBoundingClientRect(), p = document.getElementById('planche').getBoundingClientRect(); return c.bottom - p.top; });
    if (rect > 2) note(nom, 'la consigne affichée recouvre la planche de ' + Math.round(rect) + ' px');
    if (!await finir()) note(nom, 'défi non terminé');
    if (await page.evaluate(() => window.__parle)) note(nom, 'la voix parle alors que le son est coupé');
    if (await page.evaluate(() => document.querySelectorAll('#fete > *').length)) note(nom, 'des confettis malgré le mouvement réduit');
    await ctx.close(); }

  // 7. Doubles touchers : sur l'âge (ne lance pas un défi), sur « Suivant » (n'en saute pas un), sur une pièce posée.
  { const nom = 'doubles touchers';
    const { ctx, page, tap, tapXY, defi, finir } = await ouvrir(nav, nom, { viewport: { width: 820, height: 1180 } }, async p => { await p.addInitScript(m => { localStorage.setItem('atelier-formes', m); }, JSON.stringify(TOUT)); });
    for (const age of ['4', '7']) {
      const b = await page.locator('.age[data-age="' + age + '"]').boundingBox();
      for (let y = b.y + 8; y < b.y + b.height; y += 30) {
        await tapXY(b.x + b.width / 2, y); await page.waitForTimeout(60); await tapXY(b.x + b.width / 2, y); await page.waitForTimeout(500);
        if (await page.evaluate(() => document.body.getAttribute('data-ecran')) !== 'carte') { note(nom, 'un double toucher sur « ' + age + ' ans » lance un défi'); break; }
        await tap('#changer'); await page.waitForSelector('#accueil:not([hidden])');
      }
    }
    await defi('4', 0); await finir(); await page.waitForTimeout(600);
    const s = await page.locator('#suivant').boundingBox();
    await tapXY(s.x + s.width / 2, s.y + s.height / 2); await page.waitForTimeout(70); await tapXY(s.x + s.width / 2, s.y + s.height / 2); await page.waitForTimeout(700);
    const n = await page.evaluate(() => Atelier.etat.n); if (n !== 1) note(nom, 'double toucher sur « Suivant » : on arrive au défi ' + (n + 1));
    if (await page.evaluate(() => Atelier.etat.erreurs)) note(nom, 'le double toucher compte une erreur');
    await ctx.close(); }

  // 8. Deux doigts : deux pièces glissées en même temps vers leurs logements, puis un doigt qui reste posé pendant un indice.
  { const nom = 'deux doigts';
    const { ctx, page, cdp, tap, ouPiece, defi } = await ouvrir(nav, nom, {}, async p => { await p.addInitScript(m => { localStorage.setItem('atelier-formes', m); }, JSON.stringify(TOUT)); });
    await defi('4', 0);
    const vers = i => page.evaluate(i => { const E = Atelier.etat, p = E.pieces[i], s = E.slots.find(s => s.cle === p.cle); return [E.O.x + s.c[0] * E.u, E.O.y + s.c[1] * E.u]; }, i);
    const a = await ouPiece(0), b = await ouPiece(1), va = await vers(0), vb = await vers(1);
    const pts = t => [{ x: Math.round(a[0] + (va[0] - a[0]) * t), y: Math.round(a[1] + (va[1] - a[1]) * t), id: 1 }, { x: Math.round(b[0] + (vb[0] - b[0]) * t), y: Math.round(b[1] + (vb[1] - b[1]) * t), id: 2 }];
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pts(0) });
    for (let i = 1; i <= 8; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pts(i / 8) }); await page.waitForTimeout(12); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await page.waitForTimeout(500);
    const poses = await page.evaluate(() => Atelier.etat.pieces.filter(p => p.fige).length);
    if (poses !== 2) note(nom, 'deux pièces glissées ensemble : ' + poses + ' posée(s)');
    if (await page.evaluate(() => Atelier.etat.pieces.some(p => p.doigt !== null || p.leve))) note(nom, 'une pièce reste « tenue » après le lâcher');
    // un doigt tient la dernière pièce, l'autre demande un indice
    const c = await ouPiece(2);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: Math.round(c[0]), y: Math.round(c[1]), id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: Math.round(c[0] - 40), y: Math.round(c[1] - 40), id: 1 }] });
    await page.evaluate(() => { const b = document.getElementById('indice'); b.click(); b.click(); }); await page.waitForTimeout(300);   // le premier indice montre, le second place la pièce
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await page.waitForSelector('#bravo:not([hidden])', { timeout: 6000 }).catch(() => note(nom, 'indice pendant qu’un doigt tient la pièce : le défi reste bloqué'));
    await ctx.close(); }

  // 9. Rechargement et changement de taille en cours de partie.
  { const nom = 'rechargement, rotation de l’écran';
    const { ctx, page, tap, glisser, ouPiece, defi, finir } = await ouvrir(nav, nom);
    await defi('4', 0); await finir(); await page.waitForTimeout(500); await tap('#suivant'); await page.waitForFunction(() => Atelier.etat.n === 1 && Atelier.etat.pret); await page.waitForTimeout(300);
    const a = await ouPiece(0), z = await page.evaluate(() => Atelier.zones().planche);
    await glisser(a[0], a[1], z.x + 50, z.y + z.h - 50); await page.waitForTimeout(300);
    await page.setViewportSize({ width: 768, height: 1024 }); await page.waitForTimeout(500);
    (await page.evaluate(ETAGERE)).forEach(s => note(nom, 'après la rotation de l’écran, ' + s));
    if (await page.evaluate(() => { const E = Atelier.etat; return E.pieces.some(p => { const x = E.O.x + p.x * E.u, y = E.O.y + p.y * E.u; return x < 0 || y < 0 || x > innerWidth || y > innerHeight; }); })) note(nom, 'une pièce est hors de l’écran après la rotation');
    if (!await finir()) note(nom, 'défi non terminé après la rotation de l’écran');
    await page.reload(); await page.waitForSelector('#accueil:not([hidden])'); await tap('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
    if (await page.locator('#etapes button.fait').count() !== 2) note(nom, 'progression perdue au rechargement');
    await page.waitForTimeout(520); await tap('#etapes button[data-n="2"]'); await page.waitForFunction(() => Atelier.etat.n === 2 && Atelier.etat.pret);
    await page.reload(); await page.waitForSelector('#accueil:not([hidden])');     // en plein défi : retour propre à l'accueil
    await page.goBack().catch(() => {});
    await ctx.close(); }

  // 10. Variété : les questions et les figures changent d'une partie à l'autre.
  { const nom = 'variété';
    const { ctx, page, tap, defi } = await ouvrir(nav, nom, {}, async p => { await p.addInitScript(m => { localStorage.setItem('atelier-formes', m); }, JSON.stringify(TOUT)); });
    const vus = { compte: {}, choix: {}, mesure: {}, figure4: {}, tournees: {} };
    for (let k = 0; k < 6; k++) {
      await defi('7', rang(7, 'compte')); vus.compte[JSON.stringify(await page.evaluate(() => Atelier.etat.etape.pts))] = 1;
      await defi('7', rang(7, 'mesure')); vus.mesure[JSON.stringify(await page.evaluate(() => Atelier.etat.etape.dessin))] = 1; vus.choix[await page.$$eval('#reponses button', b => b.map(x => x.textContent).join())] = 1;
    }
    await tap('#plan'); await tap('#changer');
    for (let k = 0; k < 10; k++) { await defi('4', 10); vus.figure4[await page.evaluate(() => Atelier.etat.fig.miroir)] = 1; vus.tournees[await page.evaluate(() => Atelier.etat.pieces.map(p => p.t + ':' + ((p.tours % 8) + 8) % 8).sort().join())] = 1; }
    Object.keys(vus).forEach(k => { if (Object.keys(vus[k]).length < 2) note(nom, k + ' : toujours pareil d’une partie à l’autre'); });
    await ctx.close(); }

  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s).' : '\nRobustesse : tout va bien.');
  process.exit(soucis.length ? 1 : 0);
})();
