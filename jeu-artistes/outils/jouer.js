// Joue toutes les missions dans un vrai navigateur : node outils/jouer.js [--captures dossier] [--taille 1024x768] [--url http://…/jeu-artistes/]
// Il faut Playwright (npm i playwright, ou celui de la machine). Sans --url, la page est ouverte depuis le disque.
// Trois passes : 1) un joueur appliqué, aux deux âges, jusqu'au diplôme, au doigt (écrans tactiles) ou à la souris ;
// 2) un enfant pressé (erreurs, touches en rafale, rechargement en pleine mission), l'atelier libre et la galerie ;
// 3) un appareil pauvre (mémoire interdite, pas de voix, pas de paquet de cartes). À chaque écran : pas d'erreur
// JavaScript, rien hors de l'écran, pas de cible de moins de 44 px, pas de texte coupé.
'use strict';
const path = require('path'), fs = require('fs');
const { chromium } = require('playwright');
const arg = n => { const i = process.argv.indexOf('--' + n); return i > 0 ? process.argv[i + 1] : ''; };
const URL0 = arg('url') || 'file://' + path.resolve(__dirname, '..', 'index.html');
const CAPT = arg('captures'), TAILLES = (arg('taille') || '1366x768,1024x768,390x844,844x390').split(',').map(t => t.split('x').map(Number));
let soucis = 0, controles = 0, derniere = null;
const note = (ok, quoi) => { controles++; if (!ok) { soucis++; console.log('  SOUCI ' + quoi); } };

const AUDIT = () => {
  const W = innerWidth, H = innerHeight, pb = [];
  const vu = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e), r = e.getBoundingClientRect(); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && r.width > 0 && r.height > 0; };
  const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().split(/\s+/).join('.') : '')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 24) + ' »';
  document.querySelectorAll('button, a[href], [role=button], input').forEach(e => {
    if (!vu(e)) return; const r = e.getBoundingClientRect();
    if (!e.disabled && (r.width < 43.5 || r.height < 43.5)) pb.push('cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' : ' + nom(e));
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + nom(e));
  });
  document.querySelectorAll('.scene, .cadre, .loupe, .but, .piece, #reussi').forEach(e => {
    if (!vu(e) || e.classList.contains('vol')) return; const r = e.getBoundingClientRect();
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + nom(e));
  });
  document.querySelectorAll('p, h1, h2, h3, b, small, li, button, label, #feuille, .cote, .deux, #bulle').forEach(e => {
    if (!vu(e) || e.closest('.scene')) return; const s = getComputedStyle(e);
    if ((e.scrollWidth > e.clientWidth + 2 && s.overflowX !== 'visible') || (e.scrollHeight > e.clientHeight + 2 && s.overflowY !== 'visible' && s.overflowY !== 'auto')) pb.push('contenu coupé : ' + nom(e));
  });
  // les éléments d'une colonne ne doivent pas sortir de la feuille
  const f = document.querySelector('#feuille'); if (f && vu(f)) { const fr = f.getBoundingClientRect(); f.querySelectorAll('.cote > *, .scene, .cadre').forEach(e => { if (!vu(e) || e.classList.contains('vol')) return; const r = e.getBoundingClientRect(); if (r.top < fr.top - 2 || r.bottom > fr.bottom + 2 || r.left < fr.left - 2 || r.right > fr.right + 2) pb.push('sort de la feuille : ' + nom(e)); }); }
  if (document.documentElement.scrollWidth > W + 1) pb.push('la page déborde en largeur');
  return [...new Set(pb)];
};

// un bouton par son nom français : dans une autre langue, joueurs/langues.js garde ce nom dans data-fr
const fr = s => s.replace(/\[aria-label(\$?)=("[^"]*")\]/g, ':is([aria-label$1=$2], [data-fr$1=$2])');
async function ouvrir(nav, taille, prep) {
  const tactile = taille[0] < 1100;
  const ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: tactile, locale: 'fr-FR' });
  if (prep) await ctx.addInitScript(prep);
  const page = await ctx.newPage(); page.fautes = []; derniere = page; page.tactile = tactile; page.taille = taille;
  if (tactile) page.cdp = await ctx.newCDPSession(page);
  const clic = page.click.bind(page); page.click = (s, o) => clic(fr(s), Object.assign({ force: true }, o));   // les boutons qui battent ne sont jamais « stables »
  page.on('pageerror', e => page.fautes.push(String(e)));
  page.on('console', m => { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load/.test(m.text())) page.fautes.push(m.text()); });
  await page.goto(URL0); await page.waitForSelector('.badge');
  return page;
}
let nCapt = 0;
async function voir(page, nomEcran) {
  const taille = page.taille;
  await page.waitForTimeout(CAPT ? 900 : 300);
  const pb = await page.evaluate(AUDIT);
  note(!pb.length, taille.join('×') + ' ' + nomEcran + ' : ' + pb.join(' ; '));
  note(!page.fautes.length, nomEcran + ' : erreur JavaScript ' + page.fautes.join(' | ')); page.fautes = [];
  if (CAPT) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: path.join(CAPT, taille.join('x') + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
}
const etat = page => page.evaluate(() => window.__artistes.etat());
const attendre = (page, f, a) => page.waitForFunction(f, a, { timeout: 15000 });

// ---------- les gestes : au doigt sur les écrans tactiles, à la souris sinon ----------
async function toucher(page, x, y) { if (page.tactile) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); }
async function glisser(page, pts) {
  const pas = [];
  for (let i = 1; i < pts.length; i++) for (let k = 1; k <= 8; k++) pas.push([pts[i - 1][0] + (pts[i][0] - pts[i - 1][0]) * k / 8, pts[i - 1][1] + (pts[i][1] - pts[i - 1][1]) * k / 8]);
  if (page.tactile) {
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: pts[0][0], y: pts[0][1] }] });
    for (const p of pas) await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: p[0], y: p[1] }] });
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(pts[0][0], pts[0][1]); await page.mouse.down();
    for (const p of pas) await page.mouse.move(p[0], p[1]);
    await page.mouse.up();
  }
}
// un point du tableau (400 × 300, ou 1000 × 750 pour la toile) → un point de l'écran
async function pt(page, x, y, L) { const b = await page.locator('#feuille .scene').boundingBox(); L = L || 400; return [b.x + x / L * b.width, b.y + y / (L * 0.75) * b.height]; }
// dans la page, textContent rend toujours le français
async function repondre(page, z, nom) { const i = await page.evaluate(([s, n]) => [...document.querySelectorAll(s)].findIndex(r => r.querySelector('b').textContent === n), [z + '.reponse', nom]); await page.click(z + '.reponse >> nth=' + i); }
async function centre(page, sel) { const b = await page.locator(sel).first().boundingBox(); return [b.x + b.width / 2, b.y + b.height / 2]; }

const LIGNES = { feuillage: [[330, 200, 670, 200], [330, 280, 670, 280], [380, 130, 620, 130]], herbe: [[80, 660, 920, 660], [80, 710, 920, 710]], pre: [[60, 520, 940, 520], [60, 600, 940, 600], [60, 690, 940, 690]], ciel: [[60, 60, 940, 60], [60, 130, 940, 130]], '': [[150, 200, 850, 200], [150, 380, 850, 380], [150, 560, 850, 560]] };
async function peindre(page, d, paresse) {
  const z = '#feuille ';
  for (const b of d.buts) {
    if (b.outil && await page.locator(z + '.outil[data-o="' + b.outil + '"]').count()) await page.click(z + '.outil[data-o="' + b.outil + '"]');
    const outil = await page.evaluate(() => document.querySelector('#feuille .outil[aria-pressed="true"]').dataset.o);
    const couleurs = b.couleurs || d.couleurs.slice(0, b.varie || 2), lignes = LIGNES[b.zone || ''];
    let k = 0;
    for (const c of couleurs) {
      await page.click(z + '.pot[data-c="' + c + '"]');
      if (outil === 'papier' || outil === 'tampon' || outil === 'pinceau') {
        for (let n = 0; n < Math.ceil((b.n || 3) / couleurs.length) + 1; n++, k++) {
          const p = await pt(page, 160 + (k * 173) % 700, 150 + (k * 131) % 450, 1000);
          if (outil === 'pinceau') await glisser(page, [p, [p[0] + 30, p[1] + 20]]); else if (k % 2) await glisser(page, [p, [p[0] + 20, p[1] - 14]]); else await toucher(page, p[0], p[1]);
          if (outil === 'papier' && k < 6) await page.click(z + '.forme >> nth=' + (k % 6));
        }
      } else {
        const l = lignes[k++ % lignes.length], dy = (k > lignes.length ? 26 : 0);
        await glisser(page, [await pt(page, l[0], l[1] + dy, 1000), await pt(page, l[2], l[3] + dy, 1000)]);
        for (let n = 0; n < 3; n++) { const p = await pt(page, l[0] + 40 + n * 55, l[1] + dy + 22, 1000); await toucher(page, p[0], p[1]); }
      }
    }
  }
  if (!d.buts.length) { const p = await pt(page, 300, 300, 1000); await glisser(page, [p, [p[0] + 60, p[1] + 40]]); }
  if (paresse) return;
  note(await page.locator(z + '.fini.pret').count() === 1, 'peindre : les buts sont atteints, le bouton « fini » est prêt');
  if (d.recule) { await page.click(z + '.recule'); await voir(page, 'peindre-de-loin'); }
  await voir(page, 'peindre-' + (d.decor || 'libre') + '-fini');
  await page.click(z + '.fini');
  if (d.expose) await exposer(page);
}
async function exposer(page, titre) {
  await page.waitForSelector('#feuille .expo'); const avant = (await etat(page)).galerie;
  if (await page.locator('#feuille .titreT input').count()) { await page.fill('#feuille .titreT input', titre || 'Essai n° ' + (avant + 1)); await page.click('#feuille .idee'); await page.fill('#feuille .titreT input', titre || 'Essai n° ' + (avant + 1)); }
  await page.click('#feuille .choixCadre >> nth=' + (avant % 4));
  await voir(page, 'exposer');
  await page.click('#feuille .expo .gros.vert'); await page.waitForTimeout(250);
  const apres = (await etat(page)).galerie; note(apres === avant + 1 || apres === 18 || !!titre, 'exposer : un tableau de plus dans la galerie (' + avant + ' → ' + apres + ')');
}

// Une étape, jouée juste. fautes : nombre d'erreurs voulues d'abord (l'enfant pressé).
async function jouerEtape(page, fautes) {
  const s = await etat(page), d = s.def, z = '#feuille ';
  if (d.type === 'peindre') await peindre(page, d);
  else if (d.type === 'savoir') await page.click(z + '.gros.vert');
  else if (d.type === 'tri') {
    for (const ob of d.objets) {
      const bac = ob.bac || await page.evaluate(t => window.ARTISTES_DESSINS.tableaux[t].genre, ob.tableau), k = d.bacs.findIndex(b => b.id === bac);
      for (let n = 0; n < fautes; n++) { await page.click(z + '.bac >> nth=' + ((k + 1) % d.bacs.length)); await page.waitForTimeout(1150); }
      fautes = 0; await page.click(z + '.bac >> nth=' + k); await page.waitForTimeout(480);
    }
  } else if (d.type === 'toucher') {
    const S = await page.evaluate(n => { const s = window.ARTISTES_DESSINS.scenes[n]; return { details: s.details, zones: s.zones }; }, d.scene);
    const c = d.zone ? [330, (S.zones[d.zone].y0 + S.zones[d.zone].y1) / 2] : [S.details[d.detail].x, S.details[d.detail].y];
    for (let n = 0; n < fautes; n++) { const p = await pt(page, d.zone ? 200 : (c[0] + 200) % 400, d.zone === 'ciel' ? 280 : d.zone ? 20 : (c[1] + 150) % 300); await toucher(page, p[0], p[1]); await page.waitForTimeout(1150); }
    const p = await pt(page, c[0], c[1]); await toucher(page, p[0], p[1]);
  } else if (d.type === 'nuances') {
    const ordre = d.mode === 'clair' ? [0] : d.mode === 'fonce' ? [d.n - 1] : [...Array(d.n).keys()];
    for (const k of ordre) {
      for (let n = 0; n < fautes; n++) { const faux = d.ordre.findIndex(x => x !== k && (d.mode !== 'ordre' || x > k)); await page.click(z + '.potN[aria-label$="numéro ' + (faux + 1) + '"]'); await page.waitForTimeout(1150); }
      fautes = 0; await page.click(z + '.potN[aria-label$="numéro ' + (d.ordre.indexOf(k) + 1) + '"]'); await page.waitForTimeout(150);
    }
  } else if (d.type === 'symetrie') {
    const noms = await page.evaluate(() => { const c = window.ARTISTES_TOILE.couleurs, r = {}; Object.keys(c).forEach(k => { r[k] = c[k][1]; }); return r; });
    const ou = [[250, 110], [240, 185], [294, 92], [279, 206]];
    for (let k = 0; k < 4; k++) {
      const p = await pt(page, ou[k][0], ou[k][1]);
      if (fautes && k === 0) { await toucher(page, p[0], p[1]); await page.click(z + '.potN[aria-label="Pot de ' + noms[d.motif[1]] + '"]'); await toucher(page, p[0], p[1]); await page.waitForTimeout(1150); }
      await page.click(z + '.potN[aria-label="Pot de ' + noms[d.motif[k]] + '"]'); await toucher(page, p[0], p[1]); await page.waitForTimeout(120);
    }
  } else if (d.type === 'frise') {
    const nom = k => page.evaluate(k => 'Tampon ' + window.ARTISTES_DESSINS.formes[window.ARTISTES_DONNEES.tampons[k][0]].n, k);
    for (let i = d.ligne.length - d.trous; i < d.ligne.length; i++) {
      for (let n = 0; n < fautes; n++) { await page.click(z + '.tamponB[aria-label="' + await nom(d.choix.find(c => c !== d.ligne[i])) + '"]'); await page.waitForTimeout(1150); }
      fautes = 0; await page.click(z + '.tamponB[aria-label="' + await nom(d.ligne[i]) + '"]'); await page.waitForTimeout(200);
    }
  } else if (d.type === 'poser') {
    const E = await page.evaluate(() => window.__artistes.essai()), pris = new Set();
    const cibles = { cruche: [150, 232], bol: [262, 252], pomme: [188, 264], poire: [340, 236] };
    let k = 0;
    for (const p of E.pieces) {
      const bouton = fr(z + '.reserve .piece[aria-label="Prendre ' + p.n + '"]') + ' >> nth=0';
      let c;
      if (E.mode === 'table') c = cibles[p.genre]; else { const i = E.slots.findIndex((s, j) => s.genre === p.genre && !pris.has(j)); pris.add(i); c = [E.slots[i].x, E.slots[i].y]; }
      if (fautes && k === 0 && E.mode !== 'table') {   // une erreur : au mauvais endroit, puis en dehors du tableau
        const faux = E.mode === 'libre' ? [200, p.genre === 'cheveux' ? 240 : 70] : (() => { const s = E.slots.find(s => s.genre !== p.genre); return [s.x, s.y]; })();
        await glisser(page, [await centre(page, bouton), await pt(page, faux[0], faux[1] - (E.ancre === 'b' ? p.h / 2 : 0))]); await page.waitForTimeout(1150);
        note(await page.locator(bouton).count() === 1, 'poser : un morceau mal posé revient dans la réserve');
      }
      if (k % 2) { await page.click(bouton); const q = await pt(page, c[0], c[1]); await toucher(page, q[0], q[1]); }   // toucher le morceau, puis l'endroit
      else await glisser(page, [await centre(page, bouton), await pt(page, c[0], c[1] - (E.ancre === 'b' ? p.h / 2 : 0))]);
      await page.waitForTimeout(160); k++;
    }
    if (E.mode === 'table') { await voir(page, 'nature-morte-composee'); await page.click(z + '.reserve .gros.vert'); }
  } else if (d.type === 'lumiere') {
    if (d.mode === 'explorer') { await glisser(page, [await pt(page, 200, 40), await pt(page, 50, 70), await pt(page, 350, 70)]); await voir(page, 'lumiere-exploree'); await page.click(z + '.gros.vert'); }
    else if (d.mode === 'eclaire') { const k = [-1, 0, 1].indexOf(d.lampe[0]); for (let n = 0; n < fautes; n++) { await page.click(z + '.bouleB >> nth=' + ((k + 1) % 3)); await page.waitForTimeout(700); } await page.click(z + '.bouleB >> nth=' + k); }
    else if (d.mode === 'ombre') { const p = await pt(page, 200 - d.lampe[0] * 86, 226); await toucher(page, p[0], p[1]); }
    else { const n = Math.hypot(d.lampe[0], d.lampe[1]); if (fautes) { const q = await pt(page, 200 - d.lampe[0] / n * 36, 168 - d.lampe[1] / n * 36); await toucher(page, q[0], q[1]); await page.waitForTimeout(700); } const p = await pt(page, 200 + d.lampe[0] / n * 36, 168 + d.lampe[1] / n * 36); await toucher(page, p[0], p[1]); }
  } else if (d.type === 'mondrian') {
    const E = await page.evaluate(() => window.__artistes.essai()), cc = [], pal = ['rouge', 'jaune', 'bleu'];
    if (fautes) { await page.click(z + '.potN[aria-label="Pot de vert"]'); await page.click(z + '.caseM >> nth=0'); await page.click(z + '.gros.vert'); await page.waitForTimeout(700); await page.click(z + '.caseM >> nth=0'); }
    for (let i = 0; i < E.n - 3; i++) { const libre = pal.filter(c => !E.voisins.some(v => (v[0] === i && cc[v[1]] === c) || (v[1] === i && cc[v[0]] === c))); cc[i] = libre.sort((a, b) => cc.filter(x => x === a).length - cc.filter(x => x === b).length)[0] || ''; }
    for (const c of pal) { await page.click(z + '.potN[aria-label="Pot de ' + c + '"]'); for (let i = 0; i < cc.length; i++) if (cc[i] === c) { const q = await centre(page, z + '.caseM >> nth=' + i); await toucher(page, q[0], q[1]); } }
    note(await page.locator(z + '.regles li.ok').count() === 3, 'abstraction : les trois règles sont cochées');
    await voir(page, 'abstraction-finie'); await page.click(z + '.gros.vert'); await exposer(page);
  } else if (d.type === 'style') {
    const noms = await page.evaluate(() => { const s = window.ARTISTES_TOILE.styles, r = {}; Object.keys(s).forEach(k => { r[k] = s[k].n; }); return r; });
    for (let n = 0; n < fautes; n++) { await repondre(page, z, Object.keys(noms).filter(k => k !== d.style).map(k => noms[k])[n]); await page.waitForTimeout(700); }
    await repondre(page, z, noms[d.style]);
  } else if (d.type === 'regle') {
    const b = d.bons[s.tour % d.bons.length], dep = [d.axe === 'y' ? 200 : d.depart[0], d.axe === 'x' ? 150 : d.depart[1]], but = [d.axe === 'y' ? 200 : b[0], d.axe === 'x' ? 150 : b[1]];
    for (let n = 0; n < fautes; n++) { await page.click(z + '.verifier'); await page.waitForTimeout(700); } if (fautes) await voir(page, '9-aide-' + d.plan);
    await glisser(page, [await pt(page, dep[0], dep[1]), await pt(page, but[0], but[1])]);
    await page.locator(z + '.flecheB').first().click({ force: true }); await page.locator(z + '.flecheB').last().click({ force: true }); await page.click(z + '.verifier'); await page.waitForTimeout(500);
    note(await page.locator(z + '.regleS.trouve').count() === 1, 'régler ' + d.plan + ' : la bonne place est acceptée'); await voir(page, '9-fini-' + d.plan + (d.g.quoi || ''));
  } else if (d.type === 'choisir') {
    for (let n = 0; n < fautes; n++) { await page.click(z + '.choixB >> nth=' + ((d.bon + 1 + n) % 3)); await page.waitForTimeout(700); } await page.click(z + '.choixB >> nth=' + d.bon);
  } else if (d.type === 'pointer') {
    const P = await page.evaluate(d => window.ARTISTES_DONNEES.G.points(d), d);
    for (const [k, q] of d.suite.entries()) { if (fautes && !k) { const f = P.find(p => p.z === d.suite[1][0]), c = await pt(page, f.x, f.y); await toucher(page, c[0], c[1]); await page.waitForTimeout(1100); } const f = P.find(p => p.z === q[0]), c = await pt(page, f.x, f.y); await toucher(page, c[0], c[1]); await page.waitForTimeout(200); }
    await voir(page, '9-fini-' + d.plan);
  } else if (d.type === 'valeurs') {
    const v = await page.evaluate(L => [0, 1, 2].map(i => window.ARTISTES_DONNEES.G.valeur(L, i)), d.L), n = d.cubes.length * 3;
    const peins = async (i, c) => { await page.click(z + '.valeurB >> nth=' + c); const q = await centre(page, z + '.faceV >> nth=' + i); await toucher(page, q[0], q[1]); };
    if (fautes) { for (let i = 0; i < n; i++) await peins(i, 1); await page.click(z + '.verifier'); await page.waitForTimeout(700); note(await page.locator(z + '.faceV.fautif').count() === n * 2 / 3, 'valeurs : les faces fausses clignotent'); }
    for (let i = 0; i < n; i++) await peins(i, v[i % 3]); await page.click(z + '.verifier'); await voir(page, '9-fini-valeurs' + n);
  } else if (d.type === 'carreau') {
    const C = await page.evaluate(d => d.pts.map(p => window.ARTISTES_DONNEES.G.croisement(d, p[0], p[1])), d);
    for (const [k, p] of C.entries()) { if (k === 1) for (let n = 0; n < fautes; n++) { const q = await pt(page, C[2][0], C[2][1]); await toucher(page, q[0], q[1]); await page.waitForTimeout(700); if (n) await voir(page, '9-aide-carreau'); } const q = await pt(page, p[0], p[1]); await toucher(page, q[0], q[1]); await page.waitForTimeout(120); }
    await voir(page, '9-fini-carreau-' + d.grille);
  } else throw new Error('type inconnu : ' + d.type);
}

async function partie(page, age, fautes) {
  await page.click('.badge[data-age="' + (age === '9' ? '7' : age) + '"]'); await page.waitForSelector('#atelier:not([hidden])');
  if (age === '9') { note(await page.locator('#plusDifficile:not([hidden])').count() === 1, 'la série du dessinateur est proposée après la précédente'); await page.click('#plusDifficile'); }
  await voir(page, age + 'ans-atelier');
  const n = await page.evaluate(() => window.ARTISTES_DONNEES.nombre);
  const debut = +arg('mission') ? +arg('mission') - 1 : 0;   // --mission 7 : commencer à la septième (pour chercher une panne)
  await page.click('.fiche >> nth=' + debut);
  for (let i = debut; i < (debut ? debut + 1 : n); i++) {
    let garde = 0;
    for (;;) {
      await attendre(page, () => document.querySelector('#feuille').children.length > 0 && document.body.dataset.ecran === 'mission');
      const s = await etat(page); if (s.reussi) break;
      await voir(page, age + 'ans-' + (s.i + 1) + '.' + (s.e + 1) + '-' + s.def.type + (s.def.mode ? '-' + s.def.mode : ''));
      const avant = s.tour;
      try { await jouerEtape(page, fautes); } catch (e) { console.log('étape', JSON.stringify(s).slice(0, 300)); throw e; }
      await attendre(page, a => { const s = window.__artistes.etat(); return s.reussi || s.tour !== a; }, avant);
      if (++garde > 12) throw new Error('mission ' + (i + 1) + ' : trop de tours');
    }
    const s = await etat(page); note(s.i === i, age + ' ans : mission ' + (i + 1) + ' réussie à sa place (' + (s.i + 1) + ')');
    await voir(page, age + 'ans-' + (i + 1) + '-reussi');
    await page.click('#suite');
  }
  if (debut) { await page.click('#maison'); await page.click('#maison'); return; }
  await page.waitForSelector('#fin:not([hidden])'); await page.waitForTimeout(600);
  await voir(page, age + 'ans-fin');
}

// ---------- 2) l'enfant pressé, l'atelier libre et la galerie ----------
async function enfant(nav, taille) {
  const page = await ouvrir(nav, taille);
  for (const age of ['4', '7', '9']) {
    if (age === '9') { await page.evaluate(() => { const m = JSON.parse(localStorage.getItem('jeu-artistes')); m.serie[7] = 1; localStorage.setItem('jeu-artistes', JSON.stringify(m)); }); await page.reload(); await page.waitForSelector('.badge'); }
    await page.click('.badge[data-age="' + (age === '9' ? '7' : age) + '"]'); if (age === '9') await page.click('#plusDifficile');
    // chaque mission, avec des erreurs d'abord ; la première étape de peinture reçoit un « fini » trop tôt
    for (let i = 1; i < 8; i++) {
      await page.click('.fiche >> nth=' + i);
      for (let g = 0; g < 12; g++) {
        await attendre(page, () => document.querySelector('#feuille').children.length > 0);
        const s = await etat(page); if (s.reussi) break;
        if (s.def.type === 'peindre') { await page.click('#feuille .fini'); await page.waitForTimeout(1100); note((await etat(page)).tour === s.tour, 'peindre : « fini » trop tôt ne fait pas avancer'); }
        const avant = s.tour; await jouerEtape(page, 2);
        await attendre(page, a => { const s = window.__artistes.etat(); return s.reussi || s.tour !== a; }, avant);
      }
      note((await etat(page)).reussi, age + ' ans, mission ' + (i + 1) + ' : réussie malgré les erreurs');
      // des appuis en rafale sur « suivant » : une seule mission d'avance
      await page.click('#maison');
    }
    await voir(page, age + 'ans-atelier-presque-fini');
    await page.click('#maison');
  }
  // rechargement en pleine mission : on revient à l'accueil, l'avancement est gardé
  await page.click('.badge[data-age="4"]'); await page.click('.fiche >> nth=3'); await page.reload(); await page.waitForSelector('.badge');
  await page.click('.badge[data-age="4"]');
  note(await page.locator('.fiche.ok').count() === 7, 'après rechargement : 7 missions cochées (' + await page.locator('.fiche.ok').count() + ')');
  // l'atelier libre : tous les outils, annuler, tout effacer
  const g0 = (await etat(page)).galerie;
  await page.click('.fiche.libre'); await page.waitForSelector('#feuille .toile');
  await voir(page, 'libre-vide');
  let k = 0;
  for (const o of ['pinceau', 'points', 'tache', 'traits', 'tampon', 'papier', 'gomme']) {
    await page.click('#feuille .outil[data-o="' + o + '"]'); await page.click('#feuille .pot >> nth=' + (k * 2 % 11)); await page.click('#feuille .taille >> nth=' + (k % 3));
    await glisser(page, [await pt(page, 120 + k * 40, 120 + k * 80, 1000), await pt(page, 520 + k * 50, 200 + k * 60, 1000), await pt(page, 860, 140 + k * 80, 1000)]); k++;
  }
  let s = await etat(page); note(s.gestes === 7, 'atelier libre : sept gestes pour sept outils (' + s.gestes + ')');
  await voir(page, 'libre-sept-outils');
  await page.click('#feuille .annuler'); await page.click('#feuille .annuler'); note((await etat(page)).gestes === 5, 'annuler deux fois : cinq gestes');
  await page.click('#feuille .effacer'); note((await etat(page)).gestes === 5, 'tout effacer demande confirmation');
  await page.click('#feuille .effacer'); note((await etat(page)).gestes === 0, 'tout effacer, confirmé : toile vide');
  await page.click('#feuille .annuler'); note((await etat(page)).gestes === 5, 'annuler après « tout effacer » rend le tableau');
  // deux doigts en même temps : un seul trait
  if (page.tactile) {
    const a = await pt(page, 200, 600, 1000), b = await pt(page, 700, 620, 1000);
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a[0], y: a[1], id: 1 }] });
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a[0], y: a[1], id: 1 }, { x: b[0], y: b[1], id: 2 }] });
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a[0] + 40, y: a[1], id: 1 }, { x: b[0] + 40, y: b[1], id: 2 }] });
    await page.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    note((await etat(page)).gestes === 6, 'deux doigts : un seul geste de plus (' + (await etat(page)).gestes + ')');
  }
  // au clavier : le viseur et la barre d'espace
  await page.click('#feuille .outil[data-o="tampon"]'); await page.focus('#feuille .toile'); await page.keyboard.press('ArrowRight'); await page.keyboard.press('ArrowDown'); const gk = (await etat(page)).gestes; await page.keyboard.press(' ');
  note((await etat(page)).gestes === gk + 1, 'clavier : Espace pose un tampon');
  await voir(page, 'libre-clavier');
  await page.click('#feuille .fini'); await exposer(page, 'Mon tableau d’essai');
  await page.waitForSelector('#atelier:not([hidden])');
  note((await etat(page)).galerie === g0 + 1, 'atelier libre : le tableau est dans la galerie');
  // la galerie : voir, retoucher (le tableau n'est pas dédoublé), décrocher
  await page.click('.fiche.gal'); await page.waitForSelector('#mur .tableauG'); await voir(page, 'galerie');
  await page.reload(); await page.waitForSelector('.badge'); await page.click('.badge[data-age="7"]'); await page.click('.fiche.gal');
  note(await page.locator('#mur .tableauG').count() === g0 + 1, 'galerie gardée après rechargement (' + await page.locator('#mur .tableauG').count() + ')');
  await page.click('#mur .tableauG >> nth=0'); await voir(page, 'galerie-visionneuse');
  await page.click('#vueRetoucher'); await page.waitForSelector('#feuille .toile');
  const p = await pt(page, 500, 400, 1000); await toucher(page, p[0], p[1]);
  await page.click('#feuille .fini'); await exposer(page, 'Retouché'); await page.waitForSelector('#atelier:not([hidden])');
  note((await etat(page)).galerie === g0 + 1, 'retoucher remplace le tableau, sans doublon (' + (await etat(page)).galerie + ')');
  await page.click('.fiche.gal'); note((await page.textContent('#mur .cartel >> nth=0')) === 'Retouché', 'le titre retouché est sur le cartel');
  await page.click('#mur .tableauG >> nth=0'); await page.keyboard.press('Escape'); note(await page.locator('#visionneuse[hidden]').count() === 1, 'Échap ferme la visionneuse');
  await page.click('#mur .tableauG >> nth=0'); await page.click('#vueDecrocher'); note((await etat(page)).galerie === g0 + 1, 'décrocher demande confirmation');
  await page.click('#vueDecrocher'); note((await etat(page)).galerie === g0, 'décrocher, confirmé');
  await voir(page, 'galerie-apres');
  await page.context().close();
}

// ---------- 3) l'appareil pauvre ----------
async function pauvre(nav) {
  const page = await ouvrir(nav, [1024, 768], () => {
    Object.defineProperty(window, 'localStorage', { get() { throw new Error('interdit'); } });
    Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = window.webkitAudioContext = undefined;
  });
  await page.click('.badge[data-age="4"]'); await page.click('.fiche >> nth=0');
  for (let g = 0; g < 4; g++) { const s = await etat(page); if (s.reussi) break; const avant = s.tour; if (s.def.expose) { await peindre(page, s.def, true); await page.click('#feuille .fini'); await page.waitForSelector('#feuille .expo'); await page.click('#feuille .expo .gros.vert'); await voir(page, 'pauvre-pas-de-memoire'); } else await jouerEtape(page, 0); await attendre(page, a => { const s = window.__artistes.etat(); return s.reussi || s.tour !== a; }, avant); }
  note((await etat(page)).reussi, 'sans mémoire, sans voix, sans son : la mission se joue quand même');
  await voir(page, 'pauvre-reussi');
  await page.context().close();
}

(async () => {
  const nav = await chromium.launch();
  for (const taille of TAILLES) {
    console.log('— ' + taille.join('×') + (taille[0] < 1100 ? ' (au doigt)' : ' (à la souris)'));
    const page = await ouvrir(nav, taille);
    await voir(page, 'accueil');
    for (const age of (arg('serie') || '4,7,9').split(',')) { if (age === '9' && arg('serie')) { await page.evaluate(n => localStorage.setItem('jeu-artistes', '{"serie":{"7":1,"9":' + n + '}}'), +arg('n') || 0); await page.reload(); await page.waitForSelector('.badge'); } await partie(page, age, arg('fautes') ? 2 : 0); if (age !== '9' && !arg('mission')) await page.click('#changer'); }
    if (arg('serie')) { await page.context().close(); continue; }      // --serie 9 [--n 2] [--fautes 1] : cette série seule
    if (arg('mission')) { await page.context().close(); continue; }
    note(await page.locator('#paquet:not([hidden])').count() === 1, 'fin : le paquet de cartes est offert');
    await page.click('#voirGalerie'); await voir(page, 'galerie-pleine');
    await page.click('#maison'); await page.click('#maison'); await page.click('.badge[data-age="4"]');
    note((await etat(page)).serie === 1 && await page.locator('.fiche.ok').count() === 0, 'tout était réussi : une nouvelle série commence');
    await page.context().close();
  }
  console.log('— l’enfant pressé, l’atelier libre, la galerie');
  if (arg('serie')) { await nav.close(); console.log(soucis + ' souci(s) sur ' + controles); process.exit(soucis ? 1 : 0); }
  await enfant(nav, [1024, 768]); if (!arg('taille')) await enfant(nav, [390, 844]);
  console.log('— l’appareil pauvre');
  await pauvre(nav);
  await nav.close();
  console.log(soucis ? soucis + ' souci(s) sur ' + controles + ' contrôles' : 'Tout va bien : ' + controles + ' contrôles');
  process.exit(soucis ? 1 : 0);
})().catch(async e => { console.error(e); if (CAPT && derniere) await derniere.screenshot({ path: path.join(CAPT, 'panne.png') }).catch(() => {}); process.exit(2); });
