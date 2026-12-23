// Joue vraiment à « La grande plongée » dans Chromium (WebGL logiciel) et affiche OK / ÉCHEC pour chaque vérification :
// les huit missions des deux âges jusqu'à l'écran de fin (avec une erreur avant chaque réussite), à la souris et au
// doigt, sur cinq tailles d'écran, puis les cas limites (touches répétées, deux doigts, retour à l'accueil, rechargement,
// localStorage interdit, paquet.js absent, pas de voix, pas de WebGL, contexte WebGL perdu, onglet caché…).
//
//   1. servir la racine du site :   python3 -m http.server 8801
//   2. lancer :                     node jeu-3d-ocean/outils/jouer.mjs [adresse] [dossier_captures] [mode]
//        adresse  : http://localhost:8801/jeu-3d-ocean/ par défaut
//        dossier  : où écrire les captures d'écran (par défaut : captures-ocean, dans le dossier courant)
//        mode     : tout (défaut) | parcours | ecrans | limites | perf
//   Il faut Playwright (`npm i playwright` ou un Playwright global) ; rien n'est installé par ce script.
//   Le rendu logiciel est lent : compter 20 à 30 minutes pour « tout » (ou : <LxH> <âge> pour un seul parcours, p. ex. 390x844 7).
import { createRequire } from 'module';
import fs from 'fs';
const { chromium } = createRequire(import.meta.url)('playwright');
const D = await import('../donnees.js');

const URL0 = process.argv[2] || 'http://localhost:8801/jeu-3d-ocean/', OUT = process.argv[3] || 'captures-ocean', MODE = process.argv[4] || 'tout';
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
let fautes = 0, faits = 0;
const note = (ok, m) => { console.log((ok ? 'OK    ' : 'ÉCHEC ') + m); faits++; if (!ok) fautes++; };
const plat = t => t.replace(/(\d)\u202f(?=\d)/g, '$1').replace(/[\u202f\u00a0]/g, ' ');   // sans la typographie fine
const titre = t => console.log('\n— ' + t + ' —');
const ECRANS = {
  '1180x820': { viewport: { width: 1180, height: 820 } },
  '1024x768': { viewport: { width: 1024, height: 768 }, hasTouch: true },
  '820x1180': { viewport: { width: 820, height: 1180 }, hasTouch: true },
  '390x844': { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 },
  '844x390': { viewport: { width: 844, height: 390 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }
};

/* ---- ouvrir une page ---- */
async function ouvrir(b, opts = {}, o = {}) {
  const c = await b.newContext(opts);
  // la police vient de Google Fonts (comme sur tout le site) : ici on répond vide, le jeu doit marcher sans
  await c.route(/fonts\.(googleapis|gstatic)\.com/, r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  if (o.sansPaquet) await c.route(/cartes\/paquet\.js/, r => r.abort());
  if (o.init) await c.addInitScript(o.init);
  const p = await c.newPage(); p.erreurs = []; p.tactile = !!opts.hasTouch; p.octets = 0; p.requetes = [];
  p.on('console', m => { if (m.type() === 'error' && !(o.sansPaquet && /ERR_FAILED|Failed to load resource/.test(m.text()))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push(e.message));
  p.on('response', async r => { try { const n = (await r.body()).length; p.octets += n; p.requetes.push(r.url()); } catch (e) { /* redirection */ } });
  const t0 = Date.now();
  await p.goto(URL0 + (o.q || ''));
  if (!o.sansAttente) { await pret(p); p.tCharge = Date.now() - t0; }
  return p;
}
const pret = p => p.waitForFunction(() => window.__plongee && document.body.dataset.ecran === 'accueil', null, { timeout: 120000 });
const toucher = async (p, x, y) => { if (p.tactile) await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); };
const clic = async (p, sel) => { if (p.tactile) await p.tap(sel, { force: true }); else await p.click(sel, { force: true }); };
const etat = p => p.evaluate(() => { const e = __plongee.etat(), m = __plongee.monde; return Object.assign({}, e, { x: m.sub.x, y: m.sub.y, phare: m.sub.phare, prof: document.querySelector('#prof').textContent, temp: document.querySelector('#temp').textContent }); });
const visible = (p, sel) => p.evaluate(s => { const e = document.querySelector(s); return !!e && !e.hidden && e.getClientRects().length > 0; }, sel);
const sansErreur = (p, quoi) => note(p.erreurs.length === 0, quoi + ' : aucune erreur dans la console' + (p.erreurs.length ? ' → ' + p.erreurs.slice(0, 3).join(' | ') : ''));

/* la scène est-elle vraiment dessinée ? on compte les nuances d'une capture de la toile */
async function nuances(p) {
  const buf = await p.locator('#toile').screenshot();
  return p.evaluate(async src => { const i = new Image(); i.src = src; await i.decode(); const c = document.createElement('canvas'); c.width = 160; c.height = 100; const g = c.getContext('2d'); g.drawImage(i, 0, 0, 160, 100); const d = g.getImageData(0, 0, 160, 100).data, s = new Set(); for (let k = 0; k < d.length; k += 4) s.add((d[k] >> 3) + ',' + (d[k + 1] >> 3) + ',' + (d[k + 2] >> 3)); return s.size; }, 'data:image/png;base64,' + buf.toString('base64'));
}

/* ---- piloter comme un enfant : on touche l'eau du côté où l'on veut aller ---- */
/* les délais se comptent en secondes de jeu (monde.temps) : sur une machine chargée, le rendu logiciel tombe à quelques
 * images par seconde et le jeu, qui borne le pas de temps, avance alors au ralenti */
async function piloter(p, x, y, tol = 2.5, duree = 40) {
  const t0 = await p.evaluate(() => __plongee.monde.temps), fin = Date.now() + 400000;
  while (Date.now() < fin) {
    const r = await p.evaluate(([x, y, tol, t0, duree]) => {
      const m = __plongee.monde, s = m.sub, dx = x - s.x, dy = y - s.y, d = Math.hypot(dx, dy), toile = document.querySelector('#toile');
      if (__plongee.etat().bloque || __plongee.etat().ecran !== 'jeu') return { bloque: true };
      if (d < tol) return { fini: true };
      if (m.temps - t0 > duree) return { bloque: true };
      const a0 = Math.atan2(dy, dx);
      for (const da of [0, 0.35, -0.35, 0.7, -0.7]) for (const f of [1, 0.6, 0.35, 0.2]) {
        const pas = Math.min(da ? Math.max(d, 4) : d, 13 * f), c = m.ecran({ x: s.x + Math.cos(a0 + da) * pas, y: s.y + Math.sin(a0 + da) * pas, z: 0 });
        if (c.x < 6 || c.y < 6 || c.x > innerWidth - 6 || c.y > innerHeight - 6) continue;
        if (document.elementFromPoint(c.x, c.y) !== toile || m.viser(c.x, c.y).animal) continue;
        return { x: c.x, y: c.y };
      }
      return { rien: true };
    }, [x, y, tol, t0, duree]);
    if (r.fini) return true;
    if (r.bloque) return false;
    if (r.x !== undefined) await toucher(p, r.x, r.y);
    await p.waitForTimeout(260);
  }
  return false;
}
/* toucher un animal : s'approcher jusqu'à le voir, attendre qu'il ne soit caché par rien, le toucher */
async function photographier(p, id, delai = 400000) {
  const fin = Date.now() + delai;
  while (Date.now() < fin) {
    const r = await p.evaluate(id => {
      const m = __plongee.monde, s = m.sub, toile = document.querySelector('#toile');
      if (__plongee.etat().bloque) return { bloque: true };
      let a = null, d = Infinity;
      for (const b of m.animaux) if (b.id === id) { const e = Math.hypot(b.pos.x - s.x, b.pos.y - s.y); if (e < d) { d = e; a = b; } }
      const c = m.ecran(a.pos), dans = c.x > 8 && c.y > 8 && c.x < innerWidth - 8 && c.y < innerHeight - 8;
      const libre = dans && a.vu && document.elementFromPoint(c.x, c.y) === toile, vise = libre && m.viser(c.x, c.y).animal === a;
      return { x: a.pos.x, y: a.pos.y, d, c, dans, libre, vise, sx: s.x, sy: s.y, rayon: a.rayon };
    }, id);
    if (r.bloque) {   // une fenêtre est ouverte : la bonne photo, ou un autre animal touché en chemin (on ferme et on repart)
      if (await visible(p, '#photo')) {
        if (await p.evaluate(() => pNom.textContent) === D.animal(id).nom) return true;
        await clic(p, '#pSuite');
      }
      await p.waitForTimeout(300); continue;
    }
    if (r.vise && r.d < 30) {
      await toucher(p, r.c.x, r.c.y);
      try { await p.waitForFunction(() => !document.querySelector('#photo').hidden, null, { timeout: 60000 }); return true; } catch (e) { continue; }
    }
    if (r.d > 9 + r.rayon || !r.dans) await piloter(p, r.x + (r.sx < r.x ? -1 : 1) * (r.rayon + 5), Math.min(-2.5, r.y + 1), 3, 1.2);
    else await p.waitForTimeout(350);   // il est là mais caché (un bouton, un autre animal) : il va bouger
  }
  return false;
}
const lirePhoto = p => p.evaluate(() => ({ sur: pSur.textContent, nom: pNom.textContent, fait: pFait.hidden ? '' : pFait.textContent, infos: pInfos.hidden ? '' : pInfos.textContent, aide: pAide.hidden ? '' : pAide.textContent, img: pImage.naturalWidth + 'x' + pImage.naturalHeight }));

/* ---- les défauts d'écran qu'un script peut voir ---- */
async function examiner(p, nom) {
  const r = await p.evaluate(() => {
    const out = [], vus = [], W = innerWidth, H = innerHeight;
    const vis = e => { if (!e.getClientRects().length) return false; const s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; };
    // tout ce qui se touche fait au moins 44 px et tient dans l'écran
    document.querySelectorAll('button, a').forEach(e => {
      if (!vis(e)) return; const r = e.getBoundingClientRect();
      if (r.width < 43.5 || r.height < 43.5) out.push('cible trop petite ' + (e.id || e.textContent.trim().slice(0, 20)) + ' ' + r.width.toFixed(0) + 'x' + r.height.toFixed(0));
      const cadre = e.closest('.carte, .panneau');   // dans une fenêtre qui défile, on peut dépasser
      if (!cadre && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) out.push('hors écran ' + (e.id || e.textContent.trim().slice(0, 20)));
      vus.push([e, r]);
    });
    // texte coupé : une boîte dont le contenu dépasse sans pouvoir défiler
    document.querySelectorAll('#mission, #mTexte, #mNum, #aide, #zone, #jauge, #prof, #temp, .reperes li, .age, .age .quoi, #qChoix button, .choix > *, .grand, #cPages button, h1, h2, .histoire, #pSur, #cLecture').forEach(e => {
      if (!vis(e)) return; const r = e.getBoundingClientRect();
      if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflowX !== 'auto' && e.clientWidth > 0) out.push('texte qui déborde en largeur ' + (e.id || e.className || e.tagName) + ' « ' + e.textContent.trim().slice(0, 24) + ' »');
      if (!e.closest('.carte, .panneau') && (r.left < -1 || r.right > W + 1 || r.top < -1 || r.bottom > H + 1)) out.push('hors écran ' + (e.id || e.className || e.tagName));
    });
    // l'interface du jeu ne se chevauche pas
    const ids = ['retour', 'maison', 'son', 'mission', 'jauge', 'outils', 'aide'].map(i => document.getElementById(i)).filter(e => e && vis(e));
    for (let i = 0; i < ids.length; i++) for (let j = i + 1; j < ids.length; j++) {
      const a = ids[i].getBoundingClientRect(), b = ids[j].getBoundingClientRect();
      if (a.left < b.right - 1 && b.left < a.right - 1 && a.top < b.bottom - 1 && b.top < a.bottom - 1) out.push('chevauchement ' + ids[i].id + ' / ' + ids[j].id);
    }
    // une fenêtre ou un panneau plus grand que l'écran doit pouvoir défiler jusqu'en bas
    document.querySelectorAll('.carte, .panneau').forEach(e => { if (vis(e) && e.scrollHeight > e.clientHeight + 2 && !/auto|scroll/.test(getComputedStyle(e).overflowY)) out.push('contenu coupé dans ' + (e.id || e.className)); });
    return out;
  });
  note(r.length === 0, nom + ' : rien de coupé, de trop petit ni de superposé' + (r.length ? ' → ' + r.join(' ; ') : ''));
  await p.screenshot({ path: `${OUT}/${nom}.png` });
}

/* ---- jouer une mission : une erreur d'abord (si on le demande), puis la réussite ---- */
const FAUX = { 4: ['clown', 'tortue', 'clown', 'tortue', 'meduse', 'dauphin', 'requin', 'requin'], 7: { 1: 'meduse', 3: 'calmar', 4: 'lanterne', 5: 'calmar' } };
async function jouerMission(p, age, i, erreur, nom) {
  const m = D.MISSIONS[age][i];
  try { await p.waitForFunction(i => __plongee.etat().iMission === i && !__plongee.etat().bloque && document.querySelector('#mTexte').textContent, i, { timeout: 120000 }); }
  catch (e) { note(false, `${nom} : la mission ${i + 1} n'a pas commencé`); return false; }
  const e0 = await etat(p), texte = await p.evaluate(() => document.querySelector('#mTexte').textContent);
  if (plat(texte) !== plat(m.texte)) { note(false, `${nom} : mauvaise consigne à l'écran (« ${texte} »)`); return false; }
  if (m.type === 'photo') {
    if (erreur) {
      const faux = age === 4 ? FAUX[4][i] : FAUX[7][i];
      if (!faux) { /* pas d'erreur prévue pour cette mission */ } else if (await photographier(p, faux)) {
        await p.waitForTimeout(700); const f = await lirePhoto(p), e = await etat(p);
        note(/pas encore/.test(f.sur) && f.aide.length > 10 && e.iMission === i && e.erreurs === e0.erreurs + 1, `${nom} : mauvais animal (${faux}) → pas de punition, un conseil (« ${f.aide.slice(0, 70)}… »)`);
        if (nom) await examiner(p, nom + '-erreur');
        await clic(p, '#pSuite'); await p.waitForTimeout(500);
        const apres = await etat(p); note(!apres.bloque && apres.aideActive, `${nom} : après l'erreur, on rejoue et l'aide (flèche) est active`);
      } else note(false, `${nom} : impossible de photographier ${faux} pour l'erreur`);
    }
    const but = m.cible[m.cible.length - 1];
    if (!await photographier(p, but)) { note(false, `${nom} : impossible de photographier ${but}`); if (nom) await p.screenshot({ path: `${OUT}/${nom}-ECHEC.png` }); return false; }
    await p.waitForTimeout(700); const f = await lirePhoto(p);
    note(/Bravo/.test(f.sur) && f.nom === D.animal(but).nom && f.fait.length > 20 && f.img === '320x240', `${nom} : ${but} photographié (« ${f.fait.slice(0, 60)}… »)`);
    if (nom) await examiner(p, nom + '-photo');
    await clic(p, '#pSuite');
  } else if (m.type === 'profondeur') {
    if (erreur) {   // trop bas d'abord
      // x = 24 : entre le requin et la baleine, personne à photographier par mégarde
      await piloter(p, 24, D.hauteur(190), 2); await p.waitForFunction(() => !document.querySelector('#aide').hidden, null, { timeout: 120000 }).catch(() => {});
      const a = await p.evaluate(() => document.querySelector('#aide').textContent); note(/Trop bas/.test(a), `${nom} : trop bas → « ${a.slice(0, 60)}… »`);
      if (nom) await examiner(p, nom + '-erreur');
    }
    await piloter(p, 24, D.hauteur(100), 0.7);
    await p.waitForFunction(i => __plongee.etat().iMission === i + 1, i, { timeout: 120000 }).catch(() => {});
    const e = await etat(p); note(e.iMission === i + 1, `${nom} : arrêt à 100 m reconnu (profondimètre : ${e.prof})`);
    if (e.iMission !== i + 1) return false;
  } else if (m.type === 'quiz') {
    await piloter(p, 58, D.hauteur(m.sous) - 2.5, 2);
    try { await p.waitForFunction(() => !document.querySelector('#quiz').hidden, null, { timeout: 120000 }); } catch (e) { note(false, `${nom} : la question ne s'ouvre pas`); return false; }
    const e = await etat(p); note(true, `${nom} : question ouverte à ${e.prof}, ${e.temp}`);
    await p.waitForTimeout(500);
    if (nom) await examiner(p, nom + '-question');
    const bon = m.choix.findIndex(c => c.ok);
    if (erreur) {
      for (let k = 0; k < m.choix.length; k++) if (k !== bon) { await clic(p, `#qChoix button:nth-child(${k + 1})`); await p.waitForTimeout(300); }
      const a = await p.evaluate(() => ({ aide: qAide.textContent, suite: qSuite.hidden, n: document.querySelectorAll('#qChoix .non').length }));
      note(a.suite && a.n === m.choix.length - 1 && a.aide.length > 10, `${nom} : mauvaises réponses grisées, un indice, pas de punition (« ${a.aide.slice(0, 50)}… »)`);
      if (nom) await examiner(p, nom + '-erreur');
    }
    await clic(p, `#qChoix button:nth-child(${bon + 1})`); await clic(p, `#qChoix button:nth-child(${bon + 1})`);   // deux fois : ne doit rien casser
    await p.waitForTimeout(400);
    note(await visible(p, '#qSuite'), `${nom} : bonne réponse → explication et bouton Continuer`);
    if (nom) await examiner(p, nom + '-bravo');
    await clic(p, '#qSuite');
  }
  return true;
}

async function parcours(b, taille, age, o = {}) {
  titre(`${age} ans, ${taille}${ECRANS[taille].hasTouch ? ', au doigt' : ', à la souris'}${o.jusqua ? ' (début seulement)' : ''}`);
  const p = await ouvrir(b, ECRANS[taille]);
  note(await nuances(p) > 60, 'accueil : la mer est dessinée derrière le titre');
  await examiner(p, `${taille}-accueil`);
  await clic(p, `.age[data-age="${age}"]`);
  const n = o.jusqua || D.MISSIONS[age].length;
  for (let i = 0; i < n; i++) {
    const nom = `${taille}-${age}ans-m${i + 1}`;
    await p.waitForFunction(i => __plongee.etat().iMission === i && document.querySelector('#mTexte').textContent, i, { timeout: 120000 }).catch(() => {});
    await p.waitForTimeout(900);
    await examiner(p, nom);
    if (!await jouerMission(p, age, i, o.erreurs !== false, nom)) break;
  }
  if (!o.jusqua) {
    await p.waitForFunction(() => __plongee.etat().ecran === 'final', null, { timeout: 120000 }).catch(() => {});
    await p.waitForTimeout(800);
    const f = await p.evaluate(a => ({ ecran: document.body.dataset.ecran, paquet: !fPaquet.hidden, lien: fLien.getAttribute('href'), texte: fTexte.textContent, album: localStorage.getItem('cartes-album-' + a), garde: JSON.parse(localStorage.getItem('jeu-3d-ocean') || '{}') }), age);
    note(f.ecran === 'final' && f.paquet && new RegExp('cartes/index\\.html\\?age=' + age).test(f.lien || ''), `fin : paquet de cartes donné (${f.lien}), album : ${f.album}`);
    // à 7 ans, quatre animaux au moins : tortue, baudroie (missions 4 et 5), cachalot et poulpe dumbo
    note(Object.keys(f.garde.photos || {}).length >= (age === 4 ? 8 : 4) && Object.values(f.garde.photos).every(x => /^data:image\/jpeg/.test(x.img) && typeof x.prof === 'number'), `fin : ${Object.keys(f.garde.photos || {}).length} photos gardées dans localStorage (« ${f.texte.slice(0, 50)}… »)`);
    await examiner(p, `${taille}-${age}ans-final`);
    // rejouer le même jour ne redonne pas de paquet ; explorer librement marche
    await clic(p, '#explorer'); await p.waitForTimeout(600);
    let e = await etat(p); note(e.ecran === 'jeu' && e.libre, 'fin : « Explorer encore » rend la main sans mission');
    await examiner(p, `${taille}-${age}ans-libre`);
    await clic(p, '#bCarnet'); await p.waitForTimeout(500);
    await examiner(p, `${taille}-${age}ans-carnet`);
    await clic(p, '#cPages li:first-child button'); await p.waitForTimeout(200);
    note((await p.evaluate(() => cLecture.textContent)).length > 30, 'carnet : toucher une photo raconte l’animal');
    await clic(p, '#cFermer');
  }
  sansErreur(p, `${taille} ${age} ans`);
  await p.context().close();
}

/* ---- tous les écrans, toutes les tailles (sans rejouer tout le jeu) ---- */
async function ecrans(b) {
  for (const taille of Object.keys(ECRANS)) {
    titre('écrans ' + taille);
    const p = await ouvrir(b, ECRANS[taille]);
    await examiner(p, `${taille}-accueil`);
    for (const age of [4, 7]) {
      await clic(p, `.age[data-age="${age}"]`);
      await p.waitForFunction(() => document.querySelector('#mTexte').textContent && __plongee.etat().iMission === 0, null, { timeout: 120000 });
      await p.waitForTimeout(1200);
      await examiner(p, `${taille}-${age}ans-jeu`);
      await clic(p, '#bAide'); await p.waitForTimeout(300); await examiner(p, `${taille}-${age}ans-aide`);
      await clic(p, '#bCarnet'); await p.waitForTimeout(400); await examiner(p, `${taille}-${age}ans-carnet`); await clic(p, '#cFermer');
      // chaque sorte de mission, en y sautant directement (le parcours complet est joué ailleurs)
      for (const i of age === 7 ? [2, 4, 6, 7] : [7]) {
        await p.evaluate(i => __plongee.aller(i), i); await p.waitForTimeout(1500);
        await examiner(p, `${taille}-${age}ans-saut-m${i + 1}`);
      }
      if (age === 7) { await p.evaluate(() => __plongee.aller(6)); await jouerMission(p, 7, 6, true, `${taille}-7ans-m7`); await p.waitForTimeout(800); await jouerMission(p, 7, 7, false, `${taille}-7ans-m8`); }
      else await jouerMission(p, 4, 7, true, `${taille}-4ans-m8`);
      await p.waitForFunction(() => __plongee.etat().ecran === 'final', null, { timeout: 120000 }).catch(() => {});
      await p.waitForTimeout(600); await examiner(p, `${taille}-${age}ans-final`);
      await clic(p, '#changer'); await p.waitForTimeout(300);
    }
    sansErreur(p, 'écrans ' + taille);
    await p.context().close();
    const q = await ouvrir(b, ECRANS[taille], { q: '?sansgl', sansAttente: true }); await q.waitForTimeout(500);
    note(await visible(q, '#sansgl') && await visible(q, '#sansgl a[href="../jeux/"]'), `${taille} : sans WebGL, un message et le lien de retour`);
    await examiner(q, `${taille}-sansgl`); await q.context().close();
  }
}

/* ---- les cas limites ---- */
async function limites(b) {
  titre('cas limites, 1024 x 768 au doigt');
  let p = await ouvrir(b, ECRANS['1024x768']);
  await clic(p, '.age[data-age="4"]'); await p.waitForFunction(() => document.querySelector('#mTexte').textContent, null, { timeout: 120000 }); await p.waitForTimeout(600);
  // touches très rapides partout dans l'eau et sur les boutons
  for (let k = 0; k < 40; k++) await p.touchscreen.tap(120 + (k * 97) % 800, 200 + (k * 61) % 450);
  for (const s of ['#bAide', '#bPhare', '#bPhare', '#redire', '#bAide', '#bCarnet', '#cFermer', '#bCarnet', '#cFermer', '#son', '#son']) await p.tap(s, { force: true }).catch(() => {});
  await p.waitForTimeout(500);
  let e = await etat(p); note(e.ecran === 'jeu' && e.iMission === 0 && (!e.bloque || await visible(p, '#photo')), 'quarante touches rapides et tous les boutons : le jeu tient debout');
  if (await visible(p, '#photo')) { for (let k = 0; k < 4; k++) await p.tap('#pSuite', { force: true }).catch(() => {}); await p.waitForTimeout(400); }
  // doigt qui glisse : le sous-marin suit le doigt
  e = await etat(p);
  const cdp = await p.context().newCDPSession(p), doigts = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map((q, i) => ({ x: q[0], y: q[1], id: i })) });
  await doigts('touchStart', [[500, 420]]); for (let k = 1; k <= 12; k++) { await doigts('touchMove', [[500 + k * 30, 420 + k * 8]]); await p.waitForTimeout(60); }
  await p.waitForTimeout(1200); await doigts('touchEnd', []);
  let e2 = await etat(p); note(e2.x > e.x + 1.5 || e2.bloque, `doigt qui glisse vers la droite : le sous-marin suit (x ${e.x.toFixed(1)} → ${e2.x.toFixed(1)})`);
  if (await visible(p, '#photo')) { await p.tap('#pSuite', { force: true }); await p.waitForTimeout(300); }
  // deux doigts : le premier guide, le second ne détourne pas le sous-marin et rien ne plante
  await doigts('touchStart', [[300, 400]]); await p.waitForTimeout(80); await doigts('touchStart', [[300, 400], [800, 600]]); await p.waitForTimeout(80);
  await doigts('touchMove', [[280, 420], [820, 580]]); await p.waitForTimeout(200); await doigts('touchEnd', [[820, 580]]); await p.waitForTimeout(100); await doigts('touchEnd', []);
  await p.waitForTimeout(600); e = await etat(p); note(e.ecran === 'jeu' && Number.isFinite(e.x) && Number.isFinite(e.y), 'deux doigts en même temps : pas de blocage');
  if (await visible(p, '#photo')) { await p.tap('#pSuite', { force: true }); await p.waitForTimeout(300); }
  // retour à l'accueil en pleine mission, puis on revient : la partie reprend à la même mission
  // (en tapant partout, l'enfant a pu photographier la tortue, toute proche : la mission 1 est alors déjà finie)
  if ((await etat(p)).iMission === 0) { await jouerMission(p, 4, 0, false, 'limite-m1'); }
  await p.waitForFunction(() => __plongee.etat().iMission === 1 && !__plongee.etat().bloque, null, { timeout: 120000 }); await p.waitForTimeout(800);
  await p.tap('#maison'); await p.waitForTimeout(300);
  e = await etat(p); note(e.ecran === 'accueil' && await visible(p, '.age[data-age="7"]') && !(await visible(p, '#hud')), 'maison en pleine mission : retour au choix de l’âge, plus d’interface de jeu');
  await p.waitForTimeout(1200); e2 = await etat(p); note(e2.ecran === 'accueil' && !e2.bloque, 'aucune fenêtre ni consigne ne surgit après le retour à l’accueil');
  await p.tap('.age[data-age="4"]'); await p.waitForTimeout(1500);
  e = await etat(p); note(e.ecran === 'jeu' && e.iMission === 1, `on revient aux 4 ans : la partie reprend à la mission ${e.iMission + 1}`);
  // rechargement en cours de partie
  await p.reload(); await pret(p);
  const g = await p.evaluate(() => JSON.parse(localStorage.getItem('jeu-3d-ocean')));
  note(g && g.photos && g.photos.tortue && /^data:image\/jpeg/.test(g.photos.tortue.img), 'rechargement : la photo de la tortue est toujours dans le carnet');
  await p.tap('.age[data-age="4"]'); await p.waitForTimeout(1500);
  e = await etat(p); note(e.iMission === 1 && (await p.evaluate(() => compte.textContent)) === '1', `rechargement : la partie des 4 ans reprend à la mission ${e.iMission + 1}, carnet à 1 photo`);
  await p.tap('#maison'); await p.tap('.age[data-age="7"]'); await p.waitForTimeout(1500);
  e = await etat(p); note(e.iMission === 0 && e.age === 7, 'l’autre âge commence bien à la mission 1');
  // onglet caché : tout s'arrête, puis reprend
  const n0 = await p.evaluate(() => { Object.defineProperty(document, 'hidden', { value: true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); return __plongee.monde.images; });
  await p.waitForTimeout(700); const n1 = await p.evaluate(() => __plongee.monde.images);
  const n2 = await p.evaluate(async () => { Object.defineProperty(document, 'hidden', { value: false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); await new Promise(r => setTimeout(r, 900)); return __plongee.monde.images; });
  note(n1 - n0 <= 1 && n2 > n1, `onglet caché : le dessin s’arrête (${n1 - n0} image), puis reprend (${n2 - n1} images)`);
  // fenêtre ouverte : on dessine beaucoup moins souvent
  await p.tap('#bCarnet'); await p.waitForTimeout(600);
  const lent = await p.evaluate(async () => { const a = __plongee.monde.images; await new Promise(r => setTimeout(r, 2000)); return (__plongee.monde.images - a) / 2; });
  note(lent <= 13, `carnet ouvert : la mer n’est redessinée que ${lent.toFixed(1)} fois par seconde`);
  await p.tap('#cFermer');
  // perte du contexte WebGL, puis retour
  await p.evaluate(() => { window.__ext = __plongee.monde.rendu.getContext().getExtension('WEBGL_lose_context'); __ext.loseContext(); });
  await p.waitForTimeout(700);
  e = await etat(p); const msg = await p.evaluate(() => document.body.dataset.ecran + ' / ' + (document.querySelector('#pause') && !document.querySelector('#pause').hidden));
  note(e.ecran === 'jeu', `contexte WebGL perdu : la partie n’est pas jetée (${msg})`);
  await p.evaluate(() => __ext.restoreContext()); await p.waitForTimeout(2500);
  e = await etat(p); note(e.ecran === 'jeu' && await nuances(p) > 40 && e.iMission === 0, 'contexte WebGL rendu : la mer est redessinée, la mission continue');
  await p.screenshot({ path: `${OUT}/limite-contexte-rendu.png` });
  sansErreur(p, 'cas limites'); await p.context().close();

  // contexte perdu pour de bon
  p = await ouvrir(b, ECRANS['1024x768']);
  await p.tap('.age[data-age="7"]'); await p.waitForTimeout(1200);
  await p.evaluate(() => __plongee.monde.rendu.getContext().getExtension('WEBGL_lose_context').loseContext());
  await p.waitForTimeout(9000);
  note(await visible(p, '#sansgl') && await visible(p, '#sansgl a[href="../jeux/"]'), 'contexte WebGL perdu pour de bon : message et lien de retour');
  await p.screenshot({ path: `${OUT}/limite-contexte-perdu.png` });
  sansErreur(p, 'contexte perdu'); await p.context().close();

  titre('localStorage interdit, paquet.js absent, pas de voix, pas de son');
  p = await ouvrir(b, ECRANS['1180x820'], { sansPaquet: true, init: () => {
    const interdit = () => { throw new DOMException('interdit', 'SecurityError'); };
    Object.defineProperty(window, 'localStorage', { get: interdit, configurable: true });
    delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance;
    window.AudioContext = undefined; window.webkitAudioContext = undefined;
  } });
  note(await p.evaluate(() => !window.Paquet && !window.speechSynthesis), 'conditions réunies : pas de Paquet, pas de voix, localStorage lève une exception');
  await p.click('.age[data-age="4"]'); await p.waitForFunction(() => document.querySelector('#mTexte').textContent, null, { timeout: 120000 });
  await jouerMission(p, 4, 0, true, 'limite-sans-rien-m1');
  await p.click('#redire'); await p.click('#son'); await p.click('#son'); await p.click('#bCarnet'); await p.waitForTimeout(300);
  note((await p.evaluate(() => cCompte.textContent)).startsWith('2'), 'sans mémoire : le carnet de la séance marche quand même (2 photos)'); await p.click('#cFermer');
  await p.evaluate(() => __plongee.aller(7)); await p.waitForTimeout(800); await jouerMission(p, 4, 7, false, 'limite-sans-rien-m8');
  await p.waitForFunction(() => __plongee.etat().ecran === 'final', null, { timeout: 120000 }).catch(() => {});
  let f = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !fPaquet.hidden, retour: !!document.querySelector('#final a[href="../jeux/"]') }));
  note(f.ecran === 'final' && !f.paquet && f.retour, 'sans paquet.js ni mémoire : la fin s’affiche, sans promettre de cartes, avec le lien de retour');
  await p.screenshot({ path: `${OUT}/limite-sans-rien-final.png` });
  sansErreur(p, 'sans rien'); await p.context().close();

  titre('pas de WebGL du tout, mouvement réduit, clavier');
  p = await ouvrir(b, ECRANS['1180x820'], { sansAttente: true, init: () => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); }; } });
  await p.waitForTimeout(1500);
  note(await visible(p, '#sansgl') && !(await visible(p, '#charge')) && await visible(p, '#retour'), 'WebGL absent : message clair, lien « Retour aux jeux », pas d’écran vide');
  sansErreur(p, 'sans WebGL'); await p.context().close();

  p = await ouvrir(b, Object.assign({ reducedMotion: 'reduce' }, ECRANS['1180x820']));
  await p.click('.age[data-age="7"]'); await p.waitForFunction(() => document.querySelector('#mTexte').textContent, null, { timeout: 120000 }); await p.waitForTimeout(500);
  // au clavier : flèches pour piloter, Entrée pour photographier, Échap ferme le carnet
  let e0 = await etat(p); await p.keyboard.down('ArrowRight'); await p.waitForTimeout(1500); await p.keyboard.up('ArrowRight'); let e1 = await etat(p);
  note(e1.x > e0.x + 2, `clavier : la flèche droite fait avancer (x ${e0.x.toFixed(1)} → ${e1.x.toFixed(1)})`);
  await p.keyboard.down('ArrowUp'); await p.waitForTimeout(2500); await p.keyboard.up('ArrowUp'); e1 = await etat(p);
  note(e1.y <= -1.29, `on ne sort pas de l’eau par le haut (y = ${e1.y.toFixed(2)})`);
  await p.keyboard.down('ArrowLeft'); await p.waitForTimeout(9000); await p.keyboard.up('ArrowLeft'); e1 = await etat(p);
  note(e1.x >= -62.01, `on ne sort pas du monde à gauche (x = ${e1.x.toFixed(1)})`);
  await p.keyboard.down('ArrowDown'); await p.waitForTimeout(3000); await p.keyboard.up('ArrowDown'); e1 = await etat(p);
  const sol = await p.evaluate(() => __plongee.monde.solSous()); note(e1.y > sol + 1, `on ne traverse pas le fond (sous-marin ${e1.y.toFixed(1)}, sable ${sol.toFixed(1)})`);
  await p.click('#bCarnet'); await p.keyboard.press('Escape'); await p.waitForTimeout(200); note(!(await visible(p, '#carnet')), 'Échap ferme le carnet');
  await jouerMission(p, 7, 0, false, 'limite-calme-m1');
  sansErreur(p, 'mouvement réduit + clavier'); await p.context().close();

  // une vieille sauvegarde (format d'avant) est toujours lue
  p = await ouvrir(b, ECRANS['1180x820'], { init: () => { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem('jeu-3d-ocean', JSON.stringify({ photos: { tortue: { img: 'data:image/jpeg;base64,/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAP//////////////////////////////////////////////////////////////////////////////////////wAALCAABAAEBAREA/8QAFAABAAAAAAAAAAAAAAAAAAAAA//EABQQAQAAAAAAAAAAAAAAAAAAAAD/2gAIAQEAAD8AN//Z', prof: 12 }, licorne: { img: 'x', prof: 1 } }, muet: true })); } } });
  f = await p.evaluate(() => ({ muet: son.getAttribute('aria-pressed') }));
  await p.click('.age[data-age="4"]'); await p.waitForTimeout(1200); await p.click('#bCarnet'); await p.waitForTimeout(300);
  const c = await p.evaluate(() => ({ n: cCompte.textContent, compte: compte.textContent, vu: document.querySelector('#cPages li small').textContent }));
  note(f.muet === 'true' && /^1/.test(c.n) && c.compte === '1' && /12/.test(c.vu), `ancienne sauvegarde relue telle quelle : son coupé, ${c.n} photo, « ${c.vu} » (un animal inconnu est ignoré)`);
  sansErreur(p, 'ancienne sauvegarde'); await p.context().close();
}

/* ---- les chiffres ---- */
async function perf(b) {
  titre('performance, 1180 x 820 (rendu logiciel : seuls les ordres de grandeur comptent)');
  const p = await ouvrir(b, ECRANS['1180x820']);
  const propres = p.requetes.filter(u => !/fonts\./.test(u));
  console.log(`      chargement : ${p.tCharge} ms, ${propres.length} requêtes, ${(p.octets / 1024).toFixed(0)} Ko`);
  note(p.requetes.every(u => u.startsWith(new URL(URL0).origin)), 'aucune ressource externe (police hébergée dans moteur/)');
  await p.click('.age[data-age="7"]'); await p.waitForTimeout(1500);
  const lieux = { recif: [-36, -4], tombant: [3, -22], large: [55, -31], crepuscule: [36, -66], nuit: [58, -116], abysses: [66, -160] };
  let pire = { appels: 0, tri: 0 };
  for (const [nom, [x, y]] of Object.entries(lieux)) {
    const r = await p.evaluate(([x, y]) => {
      const m = __plongee.monde; m.placer(x, y); m.qualite(0, 1);
      for (let i = 0; i < 30; i++) m.maj(1 / 30);
      const gl = m.rendu.getContext(), px = new Uint8Array(4), info = m.rendu.info, l = []; let tm = 0;
      for (let i = 0; i < 20; i++) { const a = performance.now(); m.maj(1 / 60); const b = performance.now(); m.rendre(); gl.readPixels(0, 0, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px); l.push(performance.now() - b); tm += b - a; }
      l.sort((a, b) => a - b);
      return { appels: info.render.calls, tri: info.render.triangles, majMs: +(tm / 20).toFixed(2), renduMs: +l[10].toFixed(1), textures: info.memory.textures, geometries: info.memory.geometries };
    }, [x, y]);
    console.log('      ' + nom.padEnd(11) + JSON.stringify(r));
    pire = { appels: Math.max(pire.appels, r.appels), tri: Math.max(pire.tri, r.tri) };
  }
  // budget : pas plus qu'avant ce contrôle qualité (48 appels et 91 767 triangles au pire, au tombant)
  note(pire.appels <= 50 && pire.tri <= 92000, `au pire ${pire.appels} appels de dessin et ${pire.tri} triangles par image`);
  // la qualité baisse toute seule quand l'appareil peine (ici il peine vraiment : rendu logiciel)
  await p.evaluate(() => { const m = __plongee.monde; m.placer(-36, -4); m.qualite(0); });
  await p.waitForTimeout(12000);
  const q = await p.evaluate(() => ({ niveau: __plongee.monde.niveau, ratio: __plongee.monde.ratio, ips: __plongee.monde.ips }));
  note(q.niveau > 0 || q.ips > 40, `appareil lent : la qualité baisse toute seule (niveau ${q.niveau}, pixels × ${q.ratio.toFixed(2)}, ${q.ips.toFixed(0)} images/s)`);
  sansErreur(p, 'performance'); await p.context().close();
}

const b = await chromium.launch({ args: ARGS });
// une étape qui plante compte pour un ÉCHEC, et les suivantes sont jouées quand même
const etape = async (nom, f) => { try { await f(); } catch (e) { note(false, `${nom} : arrêt inattendu → ${String(e.message || e).split('\n')[0]}`); } };
try {
  if (MODE === 'tout' || MODE === 'parcours') {
    await etape('parcours 1180x820, 4 ans', () => parcours(b, '1180x820', 4)); await etape('parcours 1180x820, 7 ans', () => parcours(b, '1180x820', 7));
    await etape('parcours 390x844, 4 ans', () => parcours(b, '390x844', 4, { erreurs: false })); await etape('parcours 390x844, 7 ans', () => parcours(b, '390x844', 7, { erreurs: false }));
  }
  if (MODE === 'tout' || MODE === 'ecrans') await etape('écrans', () => ecrans(b));
  if (MODE === 'tout' || MODE === 'limites') await etape('cas limites', () => limites(b));
  if (MODE === 'tout' || MODE === 'perf') await etape('performance', () => perf(b));
  if (/^\d+x\d+$/.test(MODE)) { await etape('parcours', () => parcours(b, MODE, +(process.argv[5] || 4))); }
} finally { await b.close(); }
console.log(`\n${faits - fautes} / ${faits} vérifications réussies` + (fautes ? ` — ${fautes} ÉCHEC(S)` : ' — tout est OK'));
process.exit(fautes ? 1 : 0);
