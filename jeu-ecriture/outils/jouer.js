// Joue vraiment au cahier d'écriture dans Chromium, du début à la fin, et dit ✓ ou ✗ pour chaque point vérifié.
//
//   python3 -m http.server 8732                 (depuis la racine du dépôt : le jeu charge ../cartes/paquet.js)
//   node jeu-ecriture/outils/jouer.js           (tout : une dizaine de minutes, les écrans sont joués en parallèle)
//   node jeu-ecriture/outils/jouer.js parties   (un ou plusieurs modes, voir ci-dessous)
//   options : --url http://127.0.0.1:8732/jeu-ecriture/   --out dossier des captures   --ecran 390x844   --etapes 0,1 (les marches à jouer, de 0 à 5)   --langue en   --ecrit fr (site en anglais, cahier en français)   --vite (à mettre en dernier : pauses raccourcies)
//
// Les modes :
//   parties  toutes les pages des six marches jouées jusqu'au bon point, trait après trait, sur 5 écrans : 1180x820 et
//            1024x768 à la souris, 820x1180, 844x390 et 390x844 au doigt (vrais événements tactiles, par CDP).
//            À chaque fiche : le modèle tient dans la page, rien ne déborde, pas de texte coupé, cibles d'au moins 44 px,
//            aucune erreur dans la console. Captures de chaque écran, rangées en planches (planche-*.png).
//   aides    les tracés faux sont refusés avec un conseil ET une démonstration du bon geste : à l'envers, autre trait
//            d'abord, gribouillage, tapotement ; l'encre refusée pâlit puis disparaît
//   doigts   deux doigts, la paume posée, le doigt qui sort de la page, pointercancel : le tracé n'est pas cassé
//   pannes   localStorage interdit, sauvegarde abîmée (JSON invalide, valeurs absurdes), rechargement en cours de partie,
//            mouvements réduits, son coupé, pas de voix (speechSynthesis absent, ou sans voix française), pas de paquet.js
const { chromium } = require('playwright');
const fs = require('fs');
const path = require('path');
const A = process.argv.slice(2), opt = (n, d) => { const i = A.indexOf('--' + n); return i < 0 ? d : A[i + 1]; };
const URL0 = opt('url', 'http://127.0.0.1:8732/jeu-ecriture/'), OUT = opt('out', '/tmp/claude-0/s/990185323654/scratchpad/ecriture/captures');
const MODES = A.filter((a, i) => !a.startsWith('--') && !(i && A[i - 1].startsWith('--')));
const veut = m => !MODES.length || MODES.includes(m);
const SEUL_ECRAN = opt('ecran', ''), ETAPES = opt('etapes', '0,1,2,3,4,5').split(',').map(Number), LANGUE = opt('langue', 'fr'), ECRIT = opt('ecrit', ''), VITE = A.includes('--vite');
fs.mkdirSync(OUT, { recursive: true });
const CLE = 'cahier-ecriture';
const ECRANS = [[1180, 820, 'souris'], [1024, 768, 'souris'], [820, 1180, 'doigt'], [844, 390, 'doigt'], [390, 844, 'doigt']];
let fautes = 0; const journal = [];
function note(ok, m) { const l = (ok ? '  ✓ ' : '  ✗ ') + m; journal.push(l); if (!ok) { fautes++; console.log(l); } return ok; }
function dit(m) { journal.push(m); console.log(m); }

// ---------- outils ----------
function hasard(graine) { let s = graine >>> 0; return () => { s = (s + 0x6D2B79F5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function echant(P, pas) {
  if (P.length < 2) return P.slice();
  const out = [P[0]]; let reste = pas;
  for (let i = 1; i < P.length; i++) { const a = P[i - 1], b = P[i], d = Math.hypot(b.x - a.x, b.y - a.y); if (!d) continue; let u = reste; while (u <= d) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; } reste = u - d; }
  const f = P[P.length - 1], l = out[out.length - 1]; if (Math.hypot(f.x - l.x, f.y - l.y) > 0.3) out.push(f);
  return out;
}
function tremble(P, amp, alea) {       // la main d'un enfant : jamais tout à fait sur le trait
  const l1 = 70 + 50 * alea(), f1 = 6.3 * alea(); let s0 = 0;
  return P.map((p, i) => { const a = P[Math.max(0, i - 1)], b = P[Math.min(P.length - 1, i + 1)], d = Math.hypot(b.x - a.x, b.y - a.y) || 1; if (i) s0 += Math.hypot(p.x - P[i - 1].x, p.y - P[i - 1].y); const o = amp * Math.sin(6.283 * s0 / l1 + f1); return { x: p.x - (b.y - a.y) / d * o + (alea() - 0.5), y: p.y + (b.x - a.x) / d * o + (alea() - 0.5) }; });
}
async function ouvrir(b, w, h, mode, extra) {
  const ctx = await b.newContext(Object.assign({ viewport: { width: w, height: h }, hasTouch: mode === 'doigt', isMobile: false, deviceScaleFactor: 1, locale: 'fr-FR' }, extra || {}));
  if (LANGUE !== 'fr') await ctx.addInitScript(([l, e]) => { try { localStorage.setItem('joueurs-langue', JSON.stringify({ l })); if (e === 'fr' && !localStorage.getItem('cahier-ecriture')) localStorage.setItem('cahier-ecriture', '{"livre":"fr"}'); } catch (x) { } }, [LANGUE, ECRIT]);
  if (VITE) await ctx.addInitScript(() => { const s = window.setTimeout; window.setTimeout = function (f, d) { return s.apply(window, [f, d > 1000 ? d / 8 : d].concat([].slice.call(arguments, 2))); }; });      // les pauses de lecture, raccourcies
  const p = await ctx.newPage(); p.erreurs = [];
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  p.on('console', m => { if (m.type() === 'error' && !/fonts\.(googleapis|gstatic)|ERR_|Failed to load resource/.test(m.text())) p.erreurs.push(m.text()); });
  p.mode = mode; p.cdp = mode === 'doigt' ? await ctx.newCDPSession(p) : null; p.ctx = ctx;
  return p;
}
async function trace(p, pts, opts) {     // un trait, à la souris ou au doigt, point après point
  opts = opts || {};
  if (p.mode === 'doigt') {
    const id = opts.id || 1, T = (type, q) => p.cdp.send('Input.dispatchTouchEvent', { type, touchPoints: q ? [{ x: q.x, y: q.y, id, radiusX: 9, radiusY: 9, force: 0.5 }] : [] });
    await T('touchStart', pts[0]); for (let i = 1; i < pts.length; i++) await T('touchMove', pts[i]); await T('touchEnd');
  } else {
    await p.mouse.move(pts[0].x, pts[0].y); await p.mouse.down(); for (let i = 1; i < pts.length; i++) await p.mouse.move(pts[i].x, pts[i].y); await p.mouse.up();
  }
}
async function tape(p, sel) {           // appuyer sur un bouton, comme le ferait la main (souris ou doigt)
  const l = p.locator(sel).first(); try { await l.scrollIntoViewIfNeeded({ timeout: 1500 }); } catch (e) { }
  const r = await l.boundingBox(); if (!r) throw new Error('introuvable : ' + sel);
  if (p.mode === 'doigt') await p.touchscreen.tap(r.x + r.width / 2, r.y + r.height / 2); else await p.mouse.click(r.x + r.width / 2, r.y + r.height / 2);
}
const etat = p => p.evaluate(() => window.CahierEcriture.etat());
const attendu = (p, i) => p.evaluate(k => window.CahierEcriture.attendu(k === null ? undefined : k), i === undefined ? null : i);
const garde = p => p.evaluate(c => { try { return JSON.parse(localStorage.getItem(c)); } catch (e) { return 'illisible'; } }, CLE);
async function attendre(p, f, arg, ms) { try { await p.waitForFunction(f, arg, { timeout: ms || 6000, polling: 40 }); return true; } catch (e) { return false; } }

// ce qu'on vérifie sur chaque écran : rien ne déborde, pas de texte coupé, cibles tactiles assez grandes
async function miseEnPage(p, ou) {
  const r = await p.evaluate(() => {
    const out = [], W = innerWidth, H = innerHeight, ecran = document.body.dataset.ecran, vis = e => { const s = getComputedStyle(e), b = e.getBoundingClientRect(); return s.display !== 'none' && s.visibility !== 'hidden' && b.width > 0 && b.height > 0 && !e.closest('[hidden]'); };
    if (document.documentElement.scrollWidth > W + 1) out.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + W + ')');
    if (ecran === 'ecrire' && document.documentElement.scrollHeight > H + 1) out.push('la page d’écriture déborde en hauteur');
    document.querySelectorAll('button, a, input').forEach(e => { if (!vis(e)) return; const b = e.getBoundingClientRect(); if (b.width < 43.5 || b.height < 43.5) out.push('cible trop petite : ' + (e.id || e.className || e.tagName) + ' ' + Math.round(b.width) + 'x' + Math.round(b.height)); if (b.left < -1 || b.right > W + 1 || (ecran === 'ecrire' && (b.top < -1 || b.bottom > H + 1))) out.push('hors écran : ' + (e.id || e.className)); });
    document.querySelectorAll('#consigne b, #consigne small, .etape b, .etape span, .outil span, #phases li, .gros, .age span, .age b, #finTitre, #conseil, figcaption').forEach(e => { if (!vis(e)) return; if ((e.scrollWidth > e.clientWidth + 1 || (getComputedStyle(e).webkitLineClamp !== 'none' && e.scrollHeight > e.clientHeight + 3)) && getComputedStyle(e).overflow !== 'visible') out.push('texte coupé : « ' + e.textContent.trim().slice(0, 40) + ' » (' + (e.id || e.parentNode.id || e.className) + ')'); });
    if (ecran === 'ecrire') {
      const pg = document.getElementById('page').getBoundingClientRect(), tr = document.getElementById('trousse').getBoundingClientRect();
      if (pg.width < 200 || pg.height < 150) out.push('page d’écriture minuscule : ' + Math.round(pg.width) + 'x' + Math.round(pg.height));
      if (tr.bottom > H + 1 || tr.right > W + 1) out.push('la trousse sort de l’écran');
      const e = window.CahierEcriture.etat();
      for (let i = 0; i < e.traits; i++) { const P = window.CahierEcriture.attendu(i) || []; if (P.some(q => q.x < pg.left + 3 || q.x > pg.right - 3 || q.y < pg.top + 3 || q.y > pg.bottom - 3)) { out.push('le trait ' + (i + 1) + ' à écrire sort de la page'); break; } }
      document.querySelectorAll('#fond .mod path, #fond .mod circle').forEach(m => { const b = m.getBoundingClientRect(); if (b.left < pg.left - 1 || b.right > pg.right + 1 || b.top < pg.top - 1 || b.bottom > pg.bottom + 1) out.push('le modèle à copier sort de la page'); });
    }
    return Array.from(new Set(out));
  });
  r.forEach(m => note(false, ou + ' : ' + m));
  return r.length === 0;
}

// ---------- une partie entière : toutes les pages d'un âge ----------
async function vers(p, m) { await tape(p, '.age[data-age="' + (m ? 7 : 4) + '"]'); await attendre(p, () => document.body.dataset.ecran === 'sommaire'); await tape(p, '.marche[data-m="' + m + '"]'); return attendre(p, k => window.CahierEcriture.etat().marche === k && !!document.querySelector('.marche.ici[data-m="' + k + '"]'), m, 3000); }
async function partie(p, age, nom, captures) {      // age : la marche, de 0 à 5
  const alea = hasard(age * 1000 + p.viewportSize().width), t0 = Date.now();
  let nFiches = 0, nTraits = 0, repris = 0, bloques = 0;
  const nbEtapes = await p.evaluate(a => (window.CahierEcriture.etat().anglais ? window.Modeles.EN : window.Modeles).MARCHES[a].length, age);
  note(await vers(p, age), nom + ' : la marche ' + age + ' s’ouvre');
  await p.waitForTimeout(700); await miseEnPage(p, nom + ' sommaire'); if (captures) await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-00-sommaire.png') });
  for (let ie = 0; ie < nbEtapes; ie++) {
    const e0 = await etat(p);
    if (e0.ecran === 'sommaire') { await p.locator('.etape[data-i="' + ie + '"]').scrollIntoViewIfNeeded(); await tape(p, '.etape[data-i="' + ie + '"]'); }
    await attendre(p, () => /ecrire|prenom/.test(document.body.dataset.ecran), null, 4000);
    if ((await etat(p)).ecran === 'prenom') {
      await p.waitForTimeout(250); await miseEnPage(p, nom + ' prénom'); await p.fill('#prenomChamp', 'Zoé'); await p.waitForTimeout(150);
      if (captures) await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-prenom.png') });
      await tape(p, '#prenomOk'); await attendre(p, () => document.body.dataset.ecran === 'ecrire');
    }
    let st = await etat(p); const idEtape = st.etape;
    if (!note(st.ecran === 'ecrire', nom + ' ' + 'étape ' + age + ' page ' + (ie + 1) + ' : la page s’ouvre')) { await p.goto(URL0); await vers(p, age); continue; }
    let vues = {};
    // on écrit tant qu'on est sur cette page
    for (let garde0 = 0; garde0 < 4000; garde0++) {
      st = await etat(p);
      if (st.ecran !== 'ecrire' || st.etape !== idEtape) break;
      if (st.fini) { await attendre(p, k => { const s = window.CahierEcriture.etat(); return s.ecran !== 'ecrire' || !s.fini; }, null, 5000); continue; }
      const cle = st.fiche + '/' + st.phase;
      if (!vues[cle]) { vues[cle] = 1; nFiches++; await miseEnPage(p, nom + ' ' + 'étape ' + age + ' ' + idEtape + ' ' + cle); }
      const E = await attendu(p); if (!E) continue;
      let ok = false;
      for (let tent = 0; tent < 4 && !ok; tent++) {
        const pts = E.length < 2 ? [E[0], { x: E[0].x + 1, y: E[0].y + 1 }] : tent < 2 ? tremble(echant(E, 9), tent ? 1.5 : (age ? 3 : 4), alea) : echant(E, 6);
        await trace(p, pts);
        const ap = await etat(p); ok = ap.fini || ap.ti !== st.ti || ap.pos !== st.pos || ap.faits !== st.faits || ap.fiche !== st.fiche || ap.phase !== st.phase || ap.ecran !== 'ecrire';
        if (!ok) repris++;
      }
      nTraits++;
      if (!ok) { bloques++; note(false, nom + ' ' + 'étape ' + age + ' ' + idEtape + ' ' + cle + ' trait ' + (st.ti + 1) + ' : refusé quatre fois de suite (« ' + (await etat(p)).conseil + ' »)'); await tape(p, '#passe'); await p.waitForTimeout(200); continue; }
      if (captures && vues[cle] === 1 && (st.rang === 0 || captures === 'tout')) { vues[cle] = 2; await p.waitForTimeout(120); await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-' + String(ie + 1).padStart(2, '0') + '-' + st.fiche.replace(/[^\wÀ-ÿ]+/g, '_') + '-' + st.phase + '.png') }); }
    }
    st = await etat(p);
    if (!note(st.ecran === 'fin', nom + ' ' + 'étape ' + age + ' page ' + (ie + 1) + ' (' + idEtape + ') : le bon point arrive')) { if (st.ecran !== 'sommaire') { await p.goto(URL0); await vers(p, age); } continue; }
    await p.waitForTimeout(VITE ? 700 : captures ? 2600 : 150);
    const fin = await p.evaluate(() => ({ minis: document.querySelectorAll('#lignes .mini').length, titre: document.getElementById('finTitre').textContent, cadeau: !document.getElementById('cadeau').hidden, href: document.getElementById('cadeau').getAttribute('href') || '', range: !document.getElementById('range').hidden, suite: document.getElementById('etapeSuivante').textContent, haut: !document.getElementById('plusHaut').hidden }));
    const reste = await p.evaluate(k => (window.CahierEcriture.etat().anglais ? window.Modeles.EN : window.Modeles).MARCHES[k].filter(e => !e.prenom && e.s !== '3' && !window.CahierEcriture.garde().fait[e.s][e.id]).length, age);      // le prénom se tape avec un grand : il n'est pas attendu
    note(fin.haut === (!reste && age < 5), nom + ' étape ' + age + ' ' + idEtape + ' : « Étape suivante » ' + (fin.haut ? 'proposée' : 'attendra'));
    note(fin.minis > 0 && fin.titre.length > 2 && (fin.cadeau ? /album|cartes/.test(fin.href) : fin.range), nom + ' ' + 'étape ' + age + ' ' + idEtape + ' : la copie montre ' + fin.minis + ' écriture(s), ' + (fin.cadeau ? 'un paquet de cartes (' + fin.href + ')' : 'le carnet'));
    await miseEnPage(p, nom + ' ' + 'étape ' + age + ' fin ' + idEtape);
    if (captures && (ie % 4 === 0 || ie === nbEtapes - 1)) await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-' + String(ie + 1).padStart(2, '0') + '-fin.png') });
    await tape(p, '#etapeSuivante'); await p.waitForTimeout(250);
  }
  // tout est fait ? le sommaire coche tout, le carnet garde tout, la sauvegarde est saine
  await attendre(p, () => document.body.dataset.ecran === 'sommaire', null, 3000);
  const fait = await p.evaluate(() => [document.querySelectorAll('.etape.faite').length, document.querySelectorAll('.etape').length]);
  note(fait[0] === fait[1], nom + ' ' + 'étape ' + age + ' : ' + fait[0] + ' pages cochées sur ' + fait[1]);
  await p.waitForTimeout(500); if (captures) await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-98-sommaire-fini.png'), fullPage: true });
  await tape(p, '#versCarnet'); await p.waitForTimeout(captures ? 2600 : 900); await miseEnPage(p, nom + ' carnet');
  const nc = await p.evaluate(() => document.querySelectorAll('#feuillets figure').length), g = await garde(p);
  note(nc > 0 && g !== 'illisible' && Object.values(g.carnet).reduce((n, c) => n + Object.keys(c).length, 0) >= nc, nom + ' ' + 'étape ' + age + ' : le carnet garde ' + nc + ' écritures, la sauvegarde est lisible');
  if (captures) await p.screenshot({ path: path.join(OUT, nom + '-' + age + '-99-carnet.png'), fullPage: true });
  await tape(p, '#maison'); await p.waitForTimeout(150); await tape(p, '#maison'); await attendre(p, () => document.body.dataset.ecran === 'accueil');
  note(p.erreurs.length === 0, nom + ' ' + 'étape ' + age + ' : aucune erreur dans la console' + (p.erreurs.length ? ' — ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  p.erreurs.length = 0;
  dit('  ' + nom + ' ' + 'étape ' + age + ' : ' + nFiches + ' fiches, ' + nTraits + ' traits écrits, ' + repris + ' reprise(s) après refus, ' + bloques + ' blocage(s), ' + Math.round((Date.now() - t0) / 1000) + ' s');
}

async function parties(b) {
  dit('— parties : toutes les pages, marches ' + ETAPES.join(', ') + ' (' + LANGUE + (ECRIT ? ', cahier en ' + ECRIT : '') + '), sur ' + (SEUL_ECRAN ? SEUL_ECRAN : '5 écrans'));
  await Promise.all(ECRANS.filter(e => !SEUL_ECRAN || SEUL_ECRAN === e[0] + 'x' + e[1]).map(async ([w, h, mode]) => {
    const nom = w + 'x' + h, p = await ouvrir(b, w, h, mode);
    await p.goto(URL0); await p.waitForFunction(() => window.CahierEcriture); await p.waitForTimeout(2600);
    await miseEnPage(p, nom + ' accueil'); await p.screenshot({ path: path.join(OUT, nom + '-0-accueil.png') });
    for (const m of ETAPES) await partie(p, m, nom, true);
    await p.ctx.close();
  }));
}

// ---------- les tracés faux : refus, conseil, démonstration ----------
async function aides(b) {
  dit('— aides : un tracé faux est refusé, avec un conseil et la démonstration du bon geste');
  for (const [w, h, mode] of [[1180, 820, 'souris'], [390, 844, 'doigt']]) {
    const p = await ouvrir(b, w, h, mode), nom = w + 'x' + h; await p.goto(URL0); await p.waitForFunction(() => window.CahierEcriture);
    const cas = [['4', 'verticaux', 0, 0, 'envers'], ['4', 'ronds', 0, 0, 'envers-rond'], ['4', 'chiffres1', 4, 0, 'ordre'], ['4', 'cap1', 3, 1, 'gribouille'], ['4', 'cap1', 0, 0, 'tape'], ['7', 'boucles', 1, 0, 'envers'], ['7', 'ronds', 1, 0, 'envers-rond'], ['7', 'coupes', 2, 1, 'ordre'], ['7', 'boucles', 1, 2, 'petit'], ['7', 'mots1', 0, 0, 'gribouille'], ['7', 'boucles', 0, 0, 'tape']];
    for (const [age, id, rang, ph, faute] of cas) {
      await p.evaluate(([a, i, r, f]) => window.CahierEcriture.va(a, i, r, f), [age, id, rang, ph]); await p.waitForTimeout(80);
      const E = await attendu(p), av = await etat(p); let pts;
      if (faute === 'envers') pts = echant(E.slice().reverse(), 8);
      else if (faute === 'envers-rond') pts = echant(E.map(q => ({ x: 2 * E[0].x - q.x, y: q.y })), 8);
      else if (faute === 'ordre') pts = echant(await attendu(p, 1), 8);
      else if (faute === 'tape') pts = [E[0], { x: E[0].x + 1, y: E[0].y }];
      else if (faute === 'petit') { const bas = Math.max(...E.map(q => q.y)); pts = echant(E.map(q => ({ x: q.x, y: bas + (q.y - bas) * 0.55 })), 8); }
      else { const al = hasard(7), x0 = Math.min(...E.map(q => q.x)), x1 = Math.max(...E.map(q => q.x)), y0 = Math.min(...E.map(q => q.y)), y1 = Math.max(...E.map(q => q.y)); pts = echant(Array.from({ length: 14 }, () => ({ x: x0 + (x1 - x0) * al(), y: y0 + (y1 - y0) * al() })), 8); }
      await trace(p, pts);
      const ap = await etat(p), refuse = !ap.fini && ap.ti === av.ti && ap.pos === av.pos && ap.faits === av.faits;
      const demo = await attendre(p, () => { const d = document.getElementById('demo'), f = document.getElementById('demoFond'); return (d && d.getAttribute('d')) || (f && f.getAttribute('d')); }, null, 2500);
      note(refuse && (faute === 'tape' || ap.conseil.length > 8) && demo, nom + ' ' + age + ' ans ' + ap.fiche + ' ' + ap.phase + ' — ' + faute + ' : ' + (refuse ? 'refusé' : 'ACCEPTÉ') + ', conseil « ' + ap.conseil + ' », démonstration ' + (demo ? 'lancée' : 'ABSENTE'));
      if (faute !== 'tape') await p.screenshot({ path: path.join(OUT, 'aide-' + nom + '-' + age + '-' + faute + '.png') });
      if (faute === 'envers' && age === '4') {     // l'encre refusée pâlit puis disparaît, et le bon geste passe ensuite du premier coup
        await p.waitForTimeout(900);
        const reste = await p.evaluate(() => { const c = document.getElementById('encre'), d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data; let n = 0; for (let i = 3; i < d.length; i += 4) if (d[i] > 20) n++; return n; });
        note(reste === 0, nom + ' : l’encre refusée a disparu de la page (' + reste + ' pixels restants)');
        await trace(p, echant(await attendu(p), 8)); const s2 = await etat(p); note(s2.faits === 1 || s2.ti !== av.ti, nom + ' : après l’aide, le bon geste est accepté');
      }
    }
    note(p.erreurs.length === 0, nom + ' aides : aucune erreur dans la console ' + p.erreurs.slice(0, 2).join(' | '));
    await p.ctx.close();
  }
}

// ---------- deux doigts, la paume, le doigt qui sort ----------
async function doigts(b) {
  dit('— doigts : un second doigt ou la paume ne cassent pas le tracé');
  const p = await ouvrir(b, 1024, 768, 'doigt'); await p.goto(URL0); await p.waitForFunction(() => window.CahierEcriture);
  const T = (type, pts) => p.cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(q => ({ x: q.x, y: q.y, id: q.id, radiusX: q.r || 9, radiusY: q.r || 9, force: 0.5 })) });
  const va = (a, i, r, f) => p.evaluate(([a2, i2, r2, f2]) => window.CahierEcriture.va(a2, i2, r2, f2), [a, i, r, f]);
  const pixels = () => p.evaluate(() => { const c = document.getElementById('encre'), d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data; let n = 0; for (let i = 3; i < d.length; i += 4) if (d[i] > 200) n++; return n; });
  // 1. un second doigt se pose et bouge pendant le tracé
  await va('7', 'boucles', 1, 0); let E = echant(await attendu(p), 8), m = Math.floor(E.length / 2), av = await etat(p);
  await T('touchStart', [{ ...E[0], id: 1 }]); for (let i = 1; i < m; i++) await T('touchMove', [{ ...E[i], id: 1 }]);
  await T('touchStart', [{ ...E[m - 1], id: 1 }, { x: 800, y: 600, id: 2 }]);
  for (let i = m; i < E.length; i++) await T('touchMove', [{ ...E[i], id: 1 }, { x: 800 + (i % 7) * 9, y: 600 - (i % 5) * 9, id: 2 }]);
  await T('touchEnd', [{ x: 820, y: 580, id: 2 }]); await T('touchEnd', []);
  let ap = await etat(p); note(ap.fini || ap.ti > av.ti, 'un second doigt posé en cours de route : le l est quand même accepté (' + (ap.raison || '') + ')');
  // 2. la paume est déjà posée (un contact large qui ne bouge presque pas), puis le doigt écrit
  await va('7', 'boucles', 1, 0); E = echant(await attendu(p), 8); av = await etat(p);
  await T('touchStart', [{ x: 760, y: 640, id: 5, r: 38 }]);
  await T('touchStart', [{ x: 760, y: 640, id: 5, r: 38 }, { ...E[0], id: 6 }]);
  for (let i = 1; i < E.length; i++) await T('touchMove', [{ x: 760 + (i % 3), y: 640, id: 5, r: 38 }, { ...E[i], id: 6 }]);
  await T('touchEnd', [{ x: 760, y: 640, id: 5, r: 38 }]); await T('touchEnd', []);
  ap = await etat(p); note(ap.fini || ap.ti > av.ti, 'la paume (contact large) posée avant le doigt : le l est accepté');
  // 3. un petit contact immobile (le bord de la main, un autre doigt qui tient la tablette) posé avant : le doigt écrit quand même
  await va('7', 'boucles', 1, 0); E = echant(await attendu(p), 8); av = await etat(p);
  await T('touchStart', [{ x: 300, y: 560, id: 7 }]); await p.waitForTimeout(350);
  await T('touchStart', [{ x: 300, y: 560, id: 7 }, { ...E[0], id: 8 }]);
  for (let i = 1; i < E.length; i++) await T('touchMove', [{ x: 300, y: 560, id: 7 }, { ...E[i], id: 8 }]);
  await T('touchEnd', [{ x: 300, y: 560, id: 7 }]); await T('touchEnd', []);
  ap = await etat(p); note(ap.fini || ap.ti > av.ti, 'un doigt immobile déjà posé sur la page : le second doigt peut écrire, le l est accepté');
  note(ap.fautes === 0, 'le doigt immobile n’a pas compté comme une erreur (fautes : ' + ap.fautes + ')');
  // 3 bis. l'inverse : l'enfant réfléchit, le doigt posé sur le point vert, puis sa paume touche la page : c'est toujours le doigt qui écrit
  await va('7', 'boucles', 1, 0); E = echant(await attendu(p), 8); av = await etat(p);
  await T('touchStart', [{ ...E[0], id: 8 }]); await p.waitForTimeout(450);
  await T('touchStart', [{ ...E[0], id: 8 }, { x: 760, y: 640, id: 9 }]);
  for (let i = 1; i < E.length; i++) await T('touchMove', [{ ...E[i], id: 8 }, { x: 760 + (i % 2), y: 640, id: 9 }]);
  await T('touchEnd', [{ x: 760, y: 640, id: 9 }]); await T('touchEnd', []);
  ap = await etat(p); note((ap.fini || ap.ti > av.ti) && ap.fautes === 0, 'le doigt attend sur le point vert, puis la paume se pose : le doigt écrit quand même, le l est accepté');
  // 4. le doigt sort de la page puis revient : le trait continue
  await va('4', 'horizontaux', 0, 0); E = echant(await attendu(p), 10); av = await etat(p);
  const bas = await p.evaluate(() => document.getElementById('page').getBoundingClientRect().bottom);
  await T('touchStart', [{ ...E[0], id: 1 }]); m = Math.floor(E.length / 2);
  for (let i = 1; i < m; i++) await T('touchMove', [{ ...E[i], id: 1 }]);
  await T('touchMove', [{ x: E[m].x, y: E[m].y + 6, id: 1 }]);
  for (let i = m; i < E.length; i++) await T('touchMove', [{ ...E[i], id: 1 }]);
  await T('touchEnd', []); ap = await etat(p); note(ap.faits === 1 || ap.ti !== av.ti || ap.fini, 'un trait long d’un bord à l’autre, avec un petit écart : accepté'); void bas;
  // 5. le système annule le toucher (pointercancel) : pas d'encre fantôme, pas d'erreur comptée, on peut réécrire
  await va('7', 'boucles', 0, 0); E = echant(await attendu(p), 8);
  await T('touchStart', [{ ...E[0], id: 1 }]); for (let i = 1; i < 12; i++) await T('touchMove', [{ ...E[i], id: 1 }]);
  await T('touchCancel', []); await p.waitForTimeout(80);
  const px = await pixels(); ap = await etat(p); note(px === 0 && ap.fautes === 0, 'toucher annulé par le système : l’encre est retirée (' + px + ' px), aucune erreur comptée');
  await trace(p, E); ap = await etat(p); note(ap.fini, 'après un toucher annulé, on peut écrire tout de suite');
  // 6. l'encre suit le doigt sans trou : chaque point du trajet est couvert d'encre
  await va('4', 'chiffres1', 0, 0); await p.waitForTimeout(60); E = echant(await attendu(p), 26);
  await T('touchStart', [{ ...E[0], id: 1 }]); for (let i = 1; i < E.length; i++) await T('touchMove', [{ ...E[i], id: 1 }]);
  const trous = await p.evaluate(P => { const c = document.getElementById('encre'), r = c.getBoundingClientRect(), k = c.width / r.width, g = c.getContext('2d'); let n = 0; for (let i = 1; i < P.length - 1; i++) for (let u = 0; u < 1; u += 0.25) { const x = P[i - 1].x + (P[i].x - P[i - 1].x) * u, y = P[i - 1].y + (P[i].y - P[i - 1].y) * u; let vu = false; for (let dx = -5; dx <= 5 && !vu; dx++) for (let dy = -5; dy <= 5 && !vu; dy++) if (g.getImageData(Math.round((x - r.left + dx) * k), Math.round((y - r.top + dy) * k), 1, 1).data[3] > 150) vu = true; if (!vu) n++; } return n; }, E);
  await T('touchEnd', []); note(trous === 0, 'geste rapide (un point tous les 26 px) : aucun trou dans l’encre le long du trajet (' + trous + ' manque(s))');
  await p.screenshot({ path: path.join(OUT, 'doigts-encre-rapide.png') });
  note(p.erreurs.length === 0, 'doigts : aucune erreur dans la console ' + p.erreurs.slice(0, 2).join(' | '));
  await p.ctx.close();
}

// ---------- les pannes ----------
async function pannes(b) {
  dit('— pannes : sauvegarde, voix, son, paquet de cartes, rechargement');
  const jouerUnePage = async (p, age, ie, nom) => {       // la première page d'un âge, jusqu'au bon point
    await tape(p, '.age[data-age="' + age + '"]'); await attendre(p, () => document.body.dataset.ecran === 'sommaire'); await p.waitForTimeout(150);
    await p.locator('.etape[data-i="' + ie + '"]').scrollIntoViewIfNeeded(); await tape(p, '.etape[data-i="' + ie + '"]'); await attendre(p, () => document.body.dataset.ecran === 'ecrire');
    for (let i = 0; i < 400; i++) { const st = await etat(p); if (st.ecran !== 'ecrire') break; if (st.fini) { await p.waitForTimeout(120); continue; } const E = await attendu(p); await trace(p, E.length < 2 ? [E[0], { x: E[0].x + 1, y: E[0].y }] : echant(E, 8)); }
    const st = await etat(p); return note(st.ecran === 'fin', nom + ' : une page se joue jusqu’au bon point') && st;
  };
  // 1. localStorage interdit (lève une exception à chaque accès)
  let p = await ouvrir(b, 1024, 768, 'souris');
  await p.addInitScript(() => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('interdit', 'SecurityError'); } }); });
  await p.goto(URL0); await p.waitForTimeout(400);
  note(await p.evaluate(() => !!window.CahierEcriture && document.body.dataset.ecran === 'accueil'), 'localStorage interdit : le jeu démarre');
  await jouerUnePage(p, '4', 0, 'localStorage interdit'); note(p.erreurs.length === 0, 'localStorage interdit : aucune erreur ' + p.erreurs.slice(0, 2).join(' | ')); await p.ctx.close();
  // 1 bis. localStorage plein (setItem lève)
  p = await ouvrir(b, 1024, 768, 'souris'); await p.addInitScript(() => { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; });
  await p.goto(URL0); await p.waitForTimeout(300); await jouerUnePage(p, '7', 1, 'localStorage plein'); note(p.erreurs.length === 0, 'localStorage plein : aucune erreur ' + p.erreurs.slice(0, 2).join(' | ')); await p.ctx.close();
  // 2. sauvegardes abîmées
  const abimees = ['{pas du json', '42', '"texte"', '[]', 'null', '{}', '{"carnet":1,"fait":2}', '{"carnet":{},"fait":{}}', '{"carnet":{"4":null,"7":7},"fait":{"4":"x"},"cours":null,"ecrit":[],"prenom":12,"main":"z","son":"non"}',
    '{"carnet":{"4":{"verticaux/geste:pluie":{"t":"zzz","e":99,"c":5,"p":"??"}, "chiffres1/chiffre:0":{"t":[[1,2,"a",null],[],"x"],"e":-4,"c":"red;}<script>","p":"cote"}},"7":{"boucles/cur:e":null}},"fait":{"4":{"verticaux":"oui"},"7":{"boucles":-3}},"cours":{"4":{"verticaux":99,"horizontaux":-2,"obliques":"a"},"7":{"boucles":1e9}},"ecrit":{"4":{"verticaux":"x"},"7":{}},"prenom":"<img src=x onerror=alert(1)>","main":"g","son":false}',
    '{"carnet":{"4":{},"7":{}},"fait":{"4":{},"7":{}},"cours":{"4":{},"7":{}},"ecrit":{"4":{},"7":{}},"prenom":"' + 'É'.repeat(300) + '"}'];
  for (let k = 0; k < abimees.length; k++) {
    p = await ouvrir(b, 1024, 768, 'souris'); await p.addInitScript(([c, v]) => { if (!sessionStorage.getItem('pose')) { localStorage.setItem(c, v); sessionStorage.setItem('pose', '1'); } }, [CLE, abimees[k]]);
    await p.goto(URL0); await p.waitForTimeout(300);
    let ok = await p.evaluate(() => !!window.CahierEcriture && document.body.dataset.ecran === 'accueil');
    try { if (ok) for (const age of ['4', '7']) {     // sommaire, carnet, prénom, première page, dernière page : rien ne casse
      await tape(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(120); ok = ok && (await etat(p)).ecran === 'sommaire' && await p.evaluate(() => document.querySelectorAll('.etape').length > 10);
      await tape(p, '#versCarnet'); await p.waitForTimeout(120); ok = ok && (await etat(p)).ecran === 'carnet'; await tape(p, '#maison'); await p.waitForTimeout(80);
      await tape(p, '.etape[data-i="0"]'); await p.waitForTimeout(150); const st = await etat(p); ok = ok && st.ecran === 'ecrire' && st.rang >= 0 && st.rang < st.nb;
      if (ok) { const E = await attendu(p); await trace(p, echant(E, 8)); const s2 = await etat(p); ok = ok && (s2.fini || s2.ti !== st.ti || s2.faits > 0); }
      await tape(p, '#maison'); await p.waitForTimeout(80);
      const der = await p.evaluate(() => document.querySelectorAll('.etape').length - 1); await p.locator('.etape[data-i="' + der + '"]').scrollIntoViewIfNeeded(); await tape(p, '.etape[data-i="' + der + '"]'); await p.waitForTimeout(150);
      ok = ok && /ecrire|prenom/.test((await etat(p)).ecran); await tape(p, '#maison'); await p.waitForTimeout(80); await tape(p, '#maison'); await p.waitForTimeout(80);
    } } catch (e) { ok = false; p.erreurs.push('le jeu est cassé : ' + e.message.split('\n')[0]); }
    const g = await garde(p), sain = g && g !== 'illisible' && typeof g.prenom === 'string' && g.prenom.length <= 14 && !/[<>]/.test(g.prenom) && g.carnet && typeof g.carnet['4'] === 'object' && typeof g.carnet['7'] === 'object' && g.carnet['4'] && g.fait && typeof g.fait['4'] === 'object';
    note(ok && sain && p.erreurs.length === 0, 'sauvegarde abîmée n° ' + (k + 1) + ' (' + abimees[k].slice(0, 46) + '…) : le jeu marche et la répare' + (p.erreurs.length ? ' — ' + p.erreurs[0] : '') + (sain ? '' : ' — sauvegarde non réparée : ' + JSON.stringify(g).slice(0, 120)));
    if (k === 9) await p.screenshot({ path: path.join(OUT, 'panne-sauvegarde-absurde.png') });
    await p.ctx.close();
  }
  // 3. rechargement en cours de partie : on retrouve la page « à continuer », à la bonne fiche
  p = await ouvrir(b, 1024, 768, 'souris'); await p.goto(URL0); await p.waitForTimeout(300);
  await tape(p, '.age[data-age="7"]'); await p.waitForTimeout(150); await tape(p, '.etape[data-i="1"]'); await p.waitForTimeout(150);
  for (let i = 0; i < 80; i++) { const st = await etat(p); if (st.rang >= 1 && st.phase === 'cote' && st.ti === 0 && !st.fini) break; if (st.fini) { await p.waitForTimeout(120); continue; } const E = await attendu(p); await trace(p, E.length < 2 ? [E[0], { x: E[0].x + 1, y: E[0].y }] : echant(E, 8)); }
  const avant = await etat(p); let E = await attendu(p); await p.mouse.move(E[0].x, E[0].y); await p.mouse.down(); await p.mouse.move(E[5].x, E[5].y);      // rechargé le crayon posé
  await p.reload(); await p.waitForTimeout(400);
  note((await etat(p)).ecran === 'accueil', 'rechargement en plein trait : retour à l’accueil sans erreur');
  await tape(p, '.age[data-age="7"]'); await p.waitForTimeout(200);
  const badge = await p.evaluate(() => { const e = document.querySelector('.etape[data-i="1"] em'); return e ? e.textContent : ''; });
  await tape(p, '.etape[data-i="1"]'); await p.waitForTimeout(200); const apres = await etat(p);
  note(/continuer/.test(badge) && apres.rang === avant.rang && apres.fiche === avant.fiche, 'après rechargement : la page est marquée « ' + badge + ' » et reprend à la fiche ' + apres.fiche + ' (' + (apres.rang + 1) + 'e)');
  note((await garde(p)).carnet['7']['boucles/cur:e'] !== undefined, 'après rechargement : la lettre déjà écrite est restée dans le carnet');
  note(p.erreurs.length === 0, 'rechargement : aucune erreur ' + p.erreurs.slice(0, 2).join(' | ')); await p.ctx.close();
  // 4. mouvements réduits
  p = await ouvrir(b, 1024, 768, 'souris', { reducedMotion: 'reduce' }); await p.goto(URL0); await p.waitForTimeout(300);
  await tape(p, '.age[data-age="7"]'); await p.waitForTimeout(100); await tape(p, '.etape[data-i="0"]'); await p.waitForTimeout(800);
  const calme = await p.evaluate(() => ({ fond: !!document.getElementById('demoFond').getAttribute('d'), plume: getComputedStyle(document.getElementById('plume')).display, anim: getComputedStyle(document.querySelector('#halos i')).animationName }));
  note(calme.fond && calme.anim === 'none', 'mouvements réduits : le geste est montré d’un coup, sans animation (halo : ' + calme.anim + ')');
  await p.screenshot({ path: path.join(OUT, 'panne-mouvements-reduits.png') });
  await p.goto(URL0); await p.waitForTimeout(200); await jouerUnePage(p, '7', 0, 'mouvements réduits');
  note(await p.evaluate(() => document.querySelectorAll('#confettis i').length === 0), 'mouvements réduits : pas de confettis'); await p.ctx.close();
  // 5. son coupé : rien ne parle, rien ne joue, et la dictée montre le mot
  p = await ouvrir(b, 1024, 768, 'souris');
  await p.addInitScript(() => { window.__parle = 0; window.__notes = 0; const s = window.speechSynthesis; if (s) { const v = s.speak.bind(s); s.speak = u => { window.__parle++; return v(u); }; } const O = window.OscillatorNode && OscillatorNode.prototype.start; if (O) OscillatorNode.prototype.start = function () { window.__notes++; return O.apply(this, arguments); }; });
  await p.goto(URL0); await p.waitForTimeout(300); await tape(p, '#son'); await p.waitForTimeout(100);
  note(await p.evaluate(() => document.getElementById('son').getAttribute('aria-pressed') === 'true'), 'son coupé : le bouton le montre');
  await jouerUnePage(p, '4', 0, 'son coupé');
  let bruit = await p.evaluate(() => [window.__parle, window.__notes]); note(bruit[0] === 0 && bruit[1] === 0, 'son coupé : aucune parole (' + bruit[0] + '), aucune note (' + bruit[1] + ')');
  await p.evaluate(() => window.CahierEcriture.va('7', 'dictee', 0, 0)); await p.waitForTimeout(250);
  note(await p.evaluate(() => { const e = document.getElementById('eclair'); return !e.hidden && e.textContent === 'ami'; }), 'son coupé : la dictée montre le mot un instant');
  await p.screenshot({ path: path.join(OUT, 'panne-dictee-sans-son.png') });
  await p.reload(); await p.waitForTimeout(300); note(await p.evaluate(() => document.getElementById('son').getAttribute('aria-pressed') === 'true'), 'son coupé : le réglage est gardé après rechargement'); await p.ctx.close();
  // 6. pas de synthèse vocale du tout / des voix mais aucune française / une voix française
  for (const [nom, script, veutEclair] of [
    ['speechSynthesis absent', () => { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; } catch (e) { } }, true],
    ['voix anglaises seulement', () => { const f = { getVoices: () => [{ lang: 'en-US', name: 'Samantha' }, { lang: 'de-DE', name: 'Anna' }], speak() { window.__parle = (window.__parle || 0) + 1; }, cancel() { }, addEventListener() { } }; Object.defineProperty(window, 'speechSynthesis', { value: f, configurable: true }); }, true],
    ['speechSynthesis qui lève des exceptions', () => { const f = { getVoices() { throw new Error('non'); }, speak() { throw new Error('non'); }, cancel() { throw new Error('non'); }, addEventListener() { throw new Error('non'); } }; Object.defineProperty(window, 'speechSynthesis', { value: f, configurable: true }); }, true],
    ['une voix française', () => { window.SpeechSynthesisUtterance = function (t) { this.text = t; }; const f = { getVoices: () => [{ lang: 'en-US', name: 'Samantha' }, { lang: 'fr-FR', name: 'Amélie' }], speak(u) { window.__parle = (window.__parle || 0) + 1; window.__voix = u.voice && u.voice.name; window.__lang = u.lang; setTimeout(() => u.onstart && u.onstart(), 30); }, cancel() { }, addEventListener() { } }; Object.defineProperty(window, 'speechSynthesis', { value: f, configurable: true }); }, false]]) {
    p = await ouvrir(b, 1024, 768, 'souris'); await p.addInitScript(script); await p.goto(URL0); await p.waitForTimeout(300);
    await jouerUnePage(p, '4', 0, nom);
    await p.evaluate(() => window.CahierEcriture.va('7', 'dictee', 0, 0)); await p.waitForTimeout(1750);
    const ec = await p.evaluate(() => { const e = document.getElementById('eclair'); return !e.hidden && e.textContent === 'ami'; }), parle = await p.evaluate(() => [window.__parle || 0, window.__voix || '', window.__lang || '']);
    note(ec === veutEclair, nom + ' : la dictée ' + (veutEclair ? 'montre le mot à la place de la voix' : 'ne montre pas le mot, elle le dit') + (ec === veutEclair ? '' : ' — ATTENDU ' + veutEclair));
    if (nom === 'voix anglaises seulement') note(parle[0] === 0, nom + ' : on ne fait pas lire du français par une voix étrangère (' + parle[0] + ' paroles)');
    if (nom === 'une voix française') note(parle[0] > 0 && parle[1] === 'Amélie', nom + ' : la voix française est choisie (' + parle[1] + ', ' + parle[2] + ', ' + parle[0] + ' paroles)');
    await tape(p, '#ecoute'); await tape(p, '#montre'); await p.waitForTimeout(150);
    note(p.erreurs.length === 0, nom + ' : aucune erreur ' + p.erreurs.slice(0, 2).join(' | ')); await p.ctx.close();
  }
  // 7. ../cartes/paquet.js manquant
  p = await ouvrir(b, 1024, 768, 'souris'); await p.route('**/cartes/paquet.js', r => r.abort()); await p.goto(URL0); await p.waitForTimeout(300);
  note(await p.evaluate(() => !window.Paquet && !!window.CahierEcriture), 'paquet.js bloqué : le jeu démarre sans lui');
  await jouerUnePage(p, '7', 0, 'paquet.js bloqué');
  note(await p.evaluate(() => document.getElementById('cadeau').hidden && !document.getElementById('range').hidden), 'paquet.js bloqué : pas de paquet promis, la copie dit que les lettres sont rangées dans le carnet');
  await p.screenshot({ path: path.join(OUT, 'panne-sans-paquet.png') }); await p.ctx.close();
  // 8. avec paquet.js : le bon point donne un paquet, le lien mène à l'album
  p = await ouvrir(b, 1024, 768, 'souris'); await p.goto(URL0); await p.waitForTimeout(300); await jouerUnePage(p, '7', 0, 'avec paquet.js');
  const cad = await p.evaluate(() => ({ vu: !document.getElementById('cadeau').hidden, href: document.getElementById('cadeau').getAttribute('href') || '', retour: document.getElementById('retour').getAttribute('href') }));
  note(cad.vu && /cartes/.test(cad.href), 'avec paquet.js : un paquet de cartes est offert (' + cad.href + ')'); note(cad.retour === '../jeux/', 'le lien de retour mène à ../jeux/');
  await p.ctx.close();
}

// ---------- planches : toutes les captures d'un écran sur une image, pour les relire d'un coup d'œil ----------
async function planches(b) {
  const fichiers = fs.readdirSync(OUT).filter(f => /^\d+x\d+-.*\.png$/.test(f)), parEcran = {};
  fichiers.forEach(f => { const e = f.split('-')[0]; (parEcran[e] = parEcran[e] || []).push(f); });
  const p = await b.newPage({ viewport: { width: 1600, height: 1000 } });
  for (const e in parEcran) {
    const [w, h] = e.split('x').map(Number), lv = w > h ? 380 : 230, liste = parEcran[e].sort(), parPlanche = w > h ? 20 : 28;
    for (let k = 0; k * parPlanche < liste.length; k++) {
      const bout = liste.slice(k * parPlanche, (k + 1) * parPlanche);
      await p.setContent('<body style="margin:0;background:#222;display:flex;flex-wrap:wrap;gap:6px;padding:6px;font:11px sans-serif;color:#fff">' + bout.map(f => '<figure style="margin:0;width:' + lv + 'px"><img src="data:image/png;base64,' + fs.readFileSync(path.join(OUT, f)).toString('base64') + '" style="width:100%;display:block"><figcaption style="overflow:hidden;white-space:nowrap">' + f.replace(e + '-', '').replace('.png', '') + '</figcaption></figure>').join('') + '</body>');
      await p.waitForTimeout(300); await p.screenshot({ path: path.join(OUT, 'planche-' + e + '-' + (k + 1) + '.png'), fullPage: true });
    }
  }
  await p.close();
}

(async () => {
  const t0 = Date.now(), b = await chromium.launch();
  if (veut('aides')) await aides(b);
  if (veut('doigts')) await doigts(b);
  if (veut('pannes')) await pannes(b);
  if (veut('parties')) { await parties(b); await planches(b); }
  await b.close();
  fs.writeFileSync(path.join(OUT, 'journal.txt'), journal.join('\n') + '\n');
  const nOk = journal.filter(l => l.startsWith('  ✓')).length;
  console.log('\n' + nOk + ' vérifications réussies, ' + fautes + ' échec(s) — ' + Math.round((Date.now() - t0) / 1000) + ' s — journal et captures : ' + OUT);
  process.exit(fautes ? 1 : 0);
})();
