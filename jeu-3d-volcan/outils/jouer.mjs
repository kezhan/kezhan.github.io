// Joue vraiment à « Le volcan et le cœur de la Terre » dans Chromium (WebGL logiciel) et affiche OK / ÉCHEC :
// les neuf missions des deux âges jusqu'à l'écran de fin, en partant de la liste des missions, avec une erreur avant
// chaque réussite (l'aide doit s'afficher), à la souris et au doigt, sur cinq tailles d'écran ; puis les cas limites
// (deux doigts, rechargement, sauvegarde abîmée, localStorage interdit, paquet.js absent, pas de voix, son coupé,
// pas de WebGL, contexte WebGL perdu, modèle manquant, mouvement réduit, onglet caché, rien d'externe…).
//
//   1. servir la racine du site :   python3 -m http.server 8765
//   2. lancer :                     node jeu-3d-volcan/outils/jouer.mjs [mode] [dossier_captures] [adresse]
//        mode     : tout (défaut) | limites | perf | <LxH> [âge] [missions, ex. 2,3,4]   (ex. : 390x844 7 2,3,4,7,8)
//        dossier  : où écrire les captures (par défaut : captures-volcan, dans le dossier courant)
//        adresse  : http://localhost:8765/jeu-3d-volcan/ par défaut
//   Il faut Playwright (rien n'est installé par ce script). Le rendu logiciel est lent : compter 10 à 20 minutes par
//   taille d'écran et par âge ; « Q=mini node … » force la qualité la plus légère et va plus vite.
import { createRequire } from 'module';
import fs from 'fs';
const { chromium } = createRequire(import.meta.url)('playwright');
const { MISSIONS } = await import('../donnees.js');

const args = process.argv.slice(2);
const MODE = args[0] || 'tout';
const tailleSeule = /^\d+x\d+$/.test(MODE);
const AGES = tailleSeule && args[1] && /^[47]$/.test(args[1]) ? [+args[1]] : [4, 7];
const SEULES = tailleSeule && args[2] && /^[\d,]+$/.test(args[2]) ? args[2].split(',').map(Number) : null;
const reste = args.filter((a, i) => i > 0 && !/^[47]$/.test(a) && !/^[\d,]+$/.test(a));
const OUT = reste[0] || 'captures-volcan', URL0 = reste[1] || 'http://localhost:8765/jeu-3d-volcan/';
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
let fautes = 0, faits = 0; const echecs = [];
const note = (ok, m) => { faits++; if (!ok) { fautes++; echecs.push(m); } if (!ok || !note.court) console.log((ok ? 'OK    ' : 'ÉCHEC ') + m); return ok; };
const titre = t => console.log('\n— ' + t + ' —');
const ECRANS = {
  '1180x820': { viewport: { width: 1180, height: 820 } },
  '1024x768': { viewport: { width: 1024, height: 768 }, hasTouch: true },
  '820x1180': { viewport: { width: 820, height: 1180 }, hasTouch: true },
  '844x390': { viewport: { width: 844, height: 390 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 },
  '390x844': { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }
};
const dort = ms => new Promise(r => setTimeout(r, ms));

/* ------------------------------------------------------------------ ouvrir une page */
async function ouvrir(b, opts = {}, o = {}) {
  const c = await b.newContext(opts);
  if (o.sansPaquet) await c.route(/cartes\/paquet\.js/, r => r.abort());
  if (o.sans) await c.route(o.sans, r => r.abort());
  if (o.init) await c.addInitScript(o.init);
  const p = await c.newPage(); p.setDefaultTimeout(90000); p.erreurs = []; p.tactile = !!opts.hasTouch; p.requetes = []; p.octets = 0; p.cdp = p.tactile ? await c.newCDPSession(p) : null;
  const attendues = o.attendues || /^$/;
  p.on('console', m => { if (m.type() === 'error' && !attendues.test(m.text())) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push(e.message));
  p.on('request', r => p.requetes.push(r.url()));
  p.on('response', async r => { try { p.octets += (await r.body()).length; } catch (e) { /* redirection */ } });
  const t0 = Date.now();
  let q = o.q || ''; if (process.env.Q && !/[?&]q=/.test(q)) q += (q ? '&' : '?') + 'q=' + process.env.Q;      // Q=mini node jouer.mjs … : rendu allégé, essais plus rapides
  await p.goto(URL0 + q);
  if (!o.sansAttente) { await p.waitForFunction(() => window.__jeu, null, { timeout: 180000 }); p.tCharge = Date.now() - t0; }
  return p;
}
const sansErreur = (p, quoi) => note(p.erreurs.length === 0, quoi + ' : aucune erreur dans la console' + (p.erreurs.length ? ' → ' + [...new Set(p.erreurs)].slice(0, 3).join(' | ') : ''));
const etat = p => p.evaluate(() => ({ ...__jeu.etat, texte: document.getElementById('texte').textContent, voile: document.getElementById('voile').classList.contains('vu') }));
const vu = (p, sel) => p.evaluate(s => { const e = document.querySelector(s); return !!e && !e.hidden && e.getClientRects().length > 0; }, sel);

/* ------------------------------------------------------------------ les gestes : souris, ou vrais doigts (CDP) */
const doigt = (p, type, pts) => p.cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y], id) => ({ x, y, id })) });
async function touche(p, x, y) { if (p.tactile) await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); }
async function glisse(p, x0, y0, x1, y1, n = 12) {
  if (p.tactile) { await doigt(p, 'touchStart', [[x0, y0]]); for (let i = 1; i <= n; i++) { await doigt(p, 'touchMove', [[x0 + (x1 - x0) * i / n, y0 + (y1 - y0) * i / n]]); await dort(16); } await doigt(p, 'touchEnd', []); }
  else { await p.mouse.move(x0, y0); await p.mouse.down(); for (let i = 1; i <= n; i++) { await p.mouse.move(x0 + (x1 - x0) * i / n, y0 + (y1 - y0) * i / n); await dort(16); } await p.mouse.up(); }
}
async function appuie(p, sel) { if (p.tactile) await p.tap(sel, { force: true }); else await p.click(sel, { force: true }); }
async function centre(p, sel) { return p.evaluate(s => { const r = document.querySelector(s).getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }, sel); }
// garder le doigt sur un bouton jusqu'à ce que « fini » soit vrai
async function maintiens(p, sel, fini, max = 20000) {
  const [x, y] = await centre(p, sel);
  if (p.tactile) await doigt(p, 'touchStart', [[x, y]]); else { await p.mouse.move(x, y); await p.mouse.down(); }
  const t0 = Date.now(); while (Date.now() - t0 < max && !(await fini())) await dort(120);
  if (p.tactile) await doigt(p, 'touchEnd', []); else await p.mouse.up();
}

/* ------------------------------------------------------------------ chercher dans la scène */
// Les points de l'écran (grille de « pas » px) où le doigt touche un des noms voulus, sans rien de l'interface par-dessus.
// inverse : les points où l'on touche autre chose (pour faire une erreur). Rend le point le plus central et la surface.
function cherche(p, noms, inverse = false, pas = 0) {
  return p.evaluate(({ noms, inverse, pas }) => {
    pas = pas || Math.max(14, Math.round(Math.max(innerWidth, innerHeight) / 52));
    const M = __jeu.M, toile = document.getElementById('toile'), pts = [], libres = [];
    M.sous(0, 0);                                            // met les grosses cibles invisibles à la bonne taille
    for (let y = 6; y < innerHeight - 4; y += pas) for (let x = 6; x < innerWidth - 4; x += pas) {
      if (document.elementFromPoint(x, y) !== toile) continue;
      libres.push([x, y, M.sousPoint(x, y).noms]);
    }
    // Un rayon par point d'abord (ce qui est exactement dessous) ; puis, autour des bons points seulement, le vrai toucher
    // du jeu (M.sous), qui tolère la largeur d'un doigt. Pour une erreur, on se tient à l'écart de cette marge.
    const bon = q => q[2].some(a => noms.includes(a)), justes = libres.filter(bon);
    const pres = q => justes.some(j => Math.abs(j[0] - q[0]) <= 2 * pas && Math.abs(j[1] - q[1]) <= 2 * pas);
    for (const q of libres) {
      if (inverse) { if (q[2].length && !bon(q) && !pres(q)) pts.push([q[0], q[1], q[2][0]]); continue; }
      if (bon(q)) pts.push([q[0], q[1], q[2][0]]);
      else if (pres(q)) { const n = M.sous(q[0], q[1]).noms; if (n.some(a => noms.includes(a))) pts.push([q[0], q[1], n[0]]); }
    }
    if (!pts.length) return null;
    // le point le plus « à l'intérieur » : celui qui a le plus de voisins
    const cle = new Set(pts.map(q => q[0] + ',' + q[1])); let mieux = pts[0], score = -1;
    for (const q of pts) { let s = 0; for (let r = 1; r <= 4; r++) for (const [dx, dy] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) if (cle.has((q[0] + dx * r * pas) + ',' + (q[1] + dy * r * pas))) s++; if (s > score) { score = s; mieux = q; } }
    return { x: mieux[0], y: mieux[1], nom: mieux[2], n: pts.length, aire: pts.length * pas * pas };
  }, { noms, inverse, pas });
}
// attendre que la caméra ne bouge plus (elle tourne toute seule pour montrer ce qu'on cherche)
async function posee(p, ms = 6000) {
  const vue = () => p.evaluate(() => { const c = __jeu.M.cam(); return [c.x, c.y, c.z].map(v => v.toFixed(2)).join(); });
  for (let t0 = Date.now(), a = await vue(); Date.now() - t0 < ms;) { await dort(350); const b = await vue(); if (a === b) return; a = b; }
}
async function attendsCible(p, noms, ms = 12000) { const t0 = Date.now(); for (;;) { await posee(p); const c = await cherche(p, noms); if (c || Date.now() - t0 > ms) return c; await dort(400); } }

/* ------------------------------------------------------------------ ce qu'on vérifie à chaque pas */
// tout ce qui est affiché tient dans l'écran, les boutons font au moins 44 px, rien ne se chevauche
function mesure(p) {
  return p.evaluate(() => {
    const W = innerWidth, H = innerHeight, defauts = [];
    const vus = [...document.querySelectorAll('#haut a, #haut button, #num, #consigne, #aide, #points, #outils > *, #choix > *, #suite, #fin > *, #fin button, #fin a, .carte, .age, #changerAge')]
      .filter(e => !e.hidden && e.getClientRects().length && getComputedStyle(e).visibility !== 'hidden' && !e.closest('[hidden]'));
    for (const e of vus) {
      const r = e.getBoundingClientRect(), nom = e.id ? '#' + e.id : '.' + (e.className.baseVal ?? e.className).toString().split(' ')[0] + ' « ' + (e.textContent || '').trim().slice(0, 24) + ' »';
      const defile = e.closest('#plan');     // la liste des missions peut défiler
      if (r.left < -1 || r.right > W + 1 || (!defile && (r.top < -1 || r.bottom > H + 1))) defauts.push(`${nom} sort de l'écran (${Math.round(r.left)},${Math.round(r.top)} → ${Math.round(r.right)},${Math.round(r.bottom)} sur ${W}x${H})`);
      if (e.matches('a, button') && !e.classList.contains('geste') && Math.min(r.width, r.height) < 43.5) defauts.push(`${nom} est trop petit pour le doigt (${Math.round(r.width)}x${Math.round(r.height)})`);
    }
    const boite = s => { const e = document.querySelector(s); return e && !e.hidden && e.getClientRects().length ? e.getBoundingClientRect() : null; };
    const croise = (a, b) => a && b && a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2;
    const bas = ['#outils', '#choix', '#suite', '#points'].map(boite), hauts = ['#consigne', '#aide'].map(boite), barre = [...document.querySelectorAll('#haut a, #haut button, #num')].filter(e => !e.hidden).map(e => e.getBoundingClientRect());
    for (const h of hauts) for (const b of bas) if (croise(h, b)) defauts.push('la consigne ou l\'aide recouvre les boutons du bas');
    if (croise(hauts[0], hauts[1])) defauts.push('l\'aide recouvre la consigne');
    for (const h of hauts) for (const b of barre) if (croise(h, b)) defauts.push('la consigne ou l\'aide passe sous la barre du haut');
    // la part de l'écran laissée à la scène (ni consigne ni boutons)
    const pris = [...hauts, ...bas].filter(Boolean).reduce((s, r) => s + r.width * r.height, 0);
    // le repère (le rond qui montre un endroit) ne doit pas être sous l'interface ni hors de l'écran
    const rep = document.getElementById('repere');
    if (!rep.hidden) { const m = /translate\(([-\d.]+)px, ([-\d.]+)px\)/.exec(rep.style.transform); if (m) { const x = +m[1], y = +m[2]; if (x < 20 || y < 20 || x > W - 20 || y > H - 20) defauts.push(`le repère est hors de l'écran (${x | 0},${y | 0})`); else if (document.elementFromPoint(x, y) !== document.getElementById('toile')) defauts.push(`le repère est caché par l'interface (${x | 0},${y | 0})`); } }
    return { defauts, libre: 1 - pris / (W * H) };
  });
}
// la scène est-elle vraiment dessinée ? on compte les nuances d'une capture
async function nuances(p) {
  const buf = await p.screenshot({ type: 'jpeg', quality: 50 });
  return p.evaluate(async src => { const i = new Image(); i.src = src; await i.decode(); const c = document.createElement('canvas'); c.width = 80; c.height = 50; const g = c.getContext('2d'); g.drawImage(i, 0, 0, 80, 50); const d = g.getImageData(0, 0, 80, 50).data, s = new Set(); for (let k = 0; k < d.length; k += 4) s.add((d[k] >> 4) + ',' + (d[k + 1] >> 4) + ',' + (d[k + 2] >> 4)); return s.size; }, 'data:image/jpeg;base64,' + buf.toString('base64'));
}

/* ------------------------------------------------------------------ jouer un pas */
const plat = t => (t || '').replace(/\s+/g, ' ').trim();
async function attendsPas(p, i, n, ou) {
  await p.waitForFunction(({ i, n }) => { const e = __jeu.etat; return e.ecran === 'jeu' && e.i === i && e.pas === n && document.getElementById('texte').textContent && !document.getElementById('voile').classList.contains('vu'); }, { i, n }, { timeout: 60000 })
    .catch(() => note(false, `${ou} : le pas ${n + 1} n'arrive pas`));
}
// après la réussite : « Continuer » (à 4 ans, ça continue aussi tout seul) jusqu'au pas suivant ou à l'écran de fin
async function continuer(p, i, n, ou, ms = 45000) {
  const t0 = Date.now();
  for (;;) {
    const e = await etat(p);
    if (e.ecran === 'fin' || e.i !== i || e.pas > n) return true;
    if (await vu(p, '#suite')) { try { await appuie(p, '#suite'); } catch (x) { /* déjà parti */ } }
    if (Date.now() - t0 > ms) { note(false, `${ou} : bloqué après la réussite (texte : « ${e.texte.slice(0, 50)} »)`); return false; }
    await dort(250);
  }
}
const aideVue = async (p, ou, attendu) => {
  const t = await p.evaluate(() => { const a = document.getElementById('aide'); return a.hidden ? '' : a.textContent; });
  note(!!t && (!attendu || attendu.some(a => plat(t).startsWith(plat(a)))), `${ou} : une erreur affiche l'aide qui explique` + (t ? '' : ' (rien ne s\'affiche)') + (t && attendu && !attendu.some(a => plat(t).startsWith(plat(a))) ? ` (« ${t.slice(0, 60)} »)` : ''));
};
const faits4 = (p) => p.evaluate(() => document.querySelectorAll('#points i.fait').length);

const JOUE = {
  async dis() {},
  async touche(p, pas, ou) {
    const faux = await cherche(p, pas.bon, true);
    if (faux) { await touche(p, faux.x, faux.y); await dort(250); await aideVue(p, ou, [...Object.values(pas.aides || {}), pas.aide]); }
    else note(false, `${ou} : rien d'autre à toucher pour se tromper`);
    const c = await attendsCible(p, pas.bon);
    if (!note(!!c, `${ou} : « ${pas.bon[0]} » est visible et touchable` + (c ? '' : ' (introuvable à l\'écran)'))) return;
    note(c.aire >= 44 * 44, `${ou} : « ${pas.bon[0]} » offre au moins 44x44 px au doigt (${c.aire} px²)`);
    await touche(p, c.x, c.y);
  },
  async choix(p, pas, ou) {
    const bonne = pas.options.find(o => o.ok), fausse = pas.options.find(o => !o.ok);
    const clique = async l => { const b = p.locator('#choix .rep', { hasText: l }).filter({ hasText: new RegExp('^\\s*' + l.replace(/[.*+?^${}()|[\]\\]/g, '\\$&') + '\\s*$') }); if (p.tactile) await b.first().tap(); else await b.first().click(); };
    await clique(fausse.l); await dort(200); await aideVue(p, ou, [fausse.aide]);
    const m = await mesure(p); for (const d of m.defauts) note(false, `${ou} (avec l'aide) : ${d}`);
    await clique(bonne.l);
  },
  async ordre(p, pas, ou) {
    const dernier = await attendsCible(p, [pas.suite[pas.suite.length - 1]]);
    if (dernier) { await touche(p, dernier.x, dernier.y); await dort(250); await aideVue(p, ou, [pas.aide]); }
    for (const nom of pas.suite) {
      const c = await attendsCible(p, [nom]);
      if (!note(!!c, `${ou} : « ${nom} » est visible et touchable`)) return;
      note(c.aire >= 44 * 44, `${ou} : « ${nom} » offre au moins 44x44 px au doigt (${c.aire} px²)`);
      await touche(p, c.x, c.y); await dort(300);
    }
  },
  async action(p, pas, ou, ctx) { await ACTION[pas.a](p, pas, ou, ctx); }
};
const ACTION = {
  async tourner(p, pas, ou) {
    const { w, h } = await p.evaluate(() => ({ w: innerWidth, h: innerHeight }));
    for (let k = 0; k < 4 && (await p.evaluate(() => __jeu.M.tour)) < 1.2; k++) await glisse(p, w * .25, h * .55, w * .75, h * .55);
    note((await p.evaluate(() => __jeu.M.tour)) >= 1.2, `${ou} : glisser le doigt fait tourner l'île`);
  },
  async couper(p) { await p.waitForSelector('.outil'); await appuie(p, '.outil'); },
  async pomper(p, pas, ou) {
    await p.waitForSelector('.outil');
    for (let k = 0; k < 14 && await vu(p, '.outil'); k++) { try { await appuie(p, '.outil'); } catch (e) { break; } await dort(140); }
    note(!(await vu(p, '.outil')), `${ou} : appuyer plusieurs fois fait monter le magma jusqu'en haut`);
  },
  async pression(p, pas, ou) { await p.waitForSelector('.outil'); await maintiens(p, '.outil', async () => !(await vu(p, '.outil'))); note(!(await vu(p, '.outil')), `${ou} : garder le doigt remplit la jauge`); },
  async seisme(p, pas, ou) { await ACTION.pression(p, pas, ou); },
  async deuxLaves(p, pas, ou) {
    for (const k of [0, 1]) {
      await appuie(p, `#outils .outil:nth-child(${k + 1})`);
      await dort(2600); await p.screenshot({ path: `${OUT}/${ou.replace(/[^\w]+/g, '-')}-${k ? 'explosive' : 'effusive'}.jpg`, type: 'jpeg', quality: 70 });
      const m = await mesure(p); for (const d of m.defauts) note(false, `${ou} (${k ? 'pâteuse' : 'fluide'}) : ${d}`);
      await p.waitForFunction(k => { const b = document.querySelectorAll('#outils .outil')[k]; return b && b.classList.contains('vu') && !b.disabled; }, k, { timeout: 20000 }).catch(() => note(false, `${ou} : le bouton ${k + 1} ne revient pas`));
    }
  },
  async plaques(p, pas, ou) {
    for (const k of [0, 1, 2]) {
      await appuie(p, `#outils .outil:nth-child(${k + 1})`); await dort(3300);
      await p.screenshot({ path: `${OUT}/${ou.replace(/[^\w]+/g, '-')}-plaques${k}.jpg`, type: 'jpeg', quality: 70 });
      const m = await mesure(p); for (const d of m.defauts) note(false, `${ou} (mouvement ${k + 1}) : ${d}`);
    }
  },
  async animaux(p, pas, ou) {
    const b = await cherche(p, ['bateau']);
    if (b) { await touche(p, b.x, b.y); await dort(250); await aideVue(p, ou); }
    const m = await cherche(p, ['mer', 'volcan', 'verdure']);
    if (m) { await touche(p, m.x, m.y); await dort(250); await aideVue(p, ou); }
    const { w, h } = await p.evaluate(() => ({ w: innerWidth, h: innerHeight }));
    const noms = ['tortue', 'crabe', 'oiseau', 'chevre', 'lezard']; let tours = 0;
    for (let garde = 0; garde < 30; garde++) {
      const reste = await p.evaluate(noms => noms.filter(n => !__jeu.M.E.sauves.includes(n)), noms);
      if (!reste.length) break;
      let fait = false;
      for (const nom of reste) {
        const c = await cherche(p, [nom]);
        if (!c) continue;
        note(c.aire >= 44 * 44, `${ou} : « ${nom} » offre au moins 44x44 px au doigt (${c.aire} px²)`);
        const avant = reste.length; await touche(p, c.x, c.y);
        await p.waitForFunction(n => __jeu.M.E.sauves.length > 5 - n, avant, { timeout: 8000 }).catch(() => {});
        await dort(1900); fait = true; break;
      }
      if (!fait) { tours++; await glisse(p, w * .3, h * .5, w * .3 + Math.min(180, w * .4), h * .5); await dort(300); }
    }
    const sauves = await p.evaluate(() => __jeu.M.E.sauves.length);
    note(sauves === 5, `${ou} : les cinq animaux se trouvent en tournant l'île (${sauves}/5, ${tours} glissers)`);
  },
  async grandir(p, pas, ou) {
    const mer = await cherche(p, ['mer']);
    if (mer) { await touche(p, mer.x, mer.y); await dort(250); await aideVue(p, ou); }
    for (let k = 0; k < 3; k++) {
      const c = await attendsCible(p, ['volcan', 'cratere', 'lave', 'cone']);
      if (!note(!!c, `${ou} : le volcan est touchable (coulée ${k + 1})`)) return;
      await touche(p, c.x, c.y);
      await p.waitForFunction(k => document.querySelectorAll('#points i.fait').length > k || __jeu.etat.ecran !== 'jeu', k, { timeout: 30000 }).catch(() => note(false, `${ou} : la coulée ${k + 1} ne finit pas`));
      if (k === 1) { await p.screenshot({ path: `${OUT}/${ou.replace(/[^\w]+/g, '-')}-delta.jpg`, type: 'jpeg', quality: 70 }); const m = await mesure(p); for (const d of m.defauts) note(false, `${ou} (coulée) : ${d}`); }
      await dort(300);
    }
  },
  async flotter(p, pas, ou) {
    for (const nom of ['basalte', 'ponce', 'obsidienne']) {
      const c = await attendsCible(p, [nom]);
      if (!note(!!c, `${ou} : « ${nom} » est visible et touchable`)) return;
      note(c.aire >= 44 * 44, `${ou} : « ${nom} » offre au moins 44x44 px au doigt (${c.aire} px²)`);
      const n = await faits4(p); await touche(p, c.x, c.y);
      await p.waitForFunction(n => document.querySelectorAll('#points i.fait').length > n || document.getElementById('points').hidden, n, { timeout: 20000 }).catch(() => note(false, `${ou} : ${nom} ne plonge pas`));
    }
  },
  async ouvrirTerre(p, pas, ou) {
    const c = await attendsCible(p, ['croute']);
    if (!note(!!c, `${ou} : la Terre est touchable`)) return;
    await touche(p, c.x, c.y);
  }
};

/* ------------------------------------------------------------------ jouer une mission, un âge, une taille */
async function joueMission(p, age, i, ou0) {
  const mission = MISSIONS[age][i];
  for (let n = 0; n < mission.pas.length; n++) {
    const pas = mission.pas[n], ou = `${ou0} m${i + 1} pas ${n + 1} (${pas.t}${pas.a ? ' ' + pas.a : ''})`;
    await attendsPas(p, i, n, ou);
    await dort(pas.scene || n === 0 ? 1500 : 350);          // la caméra finit de se placer
    const e = await etat(p);
    note(plat(e.texte).startsWith(plat(pas.txt).slice(0, 30)), `${ou} : la consigne s'affiche`);
    const m = await mesure(p); for (const d of m.defauts) note(false, `${ou} : ${d}`);
    note(m.libre > .45, `${ou} : la scène garde au moins 45 % de l'écran (${Math.round(m.libre * 100)} %)`);
    if (pas.montre) note(await vu(p, '#repere'), `${ou} : le repère montre « ${pas.montre} »`);
    await p.screenshot({ path: `${OUT}/${ou0.replace(/[^\w]+/g, '-')}-m${i + 1}-p${n + 1}.jpg`, type: 'jpeg', quality: 70 });
    await JOUE[pas.t](p, pas, ou);
    await dort(200);
    if (pas.t !== 'dis') { const m2 = await mesure(p); for (const d of m2.defauts) note(false, `${ou} (après la réponse) : ${d}`); }
    if (!(await continuer(p, i, n, ou))) return false;
  }
  await p.waitForFunction(() => __jeu.etat.ecran === 'fin', null, { timeout: 30000 }).catch(() => {});
  const fin = await p.evaluate(() => ({ ecran: __jeu.etat.ecran, sur: document.getElementById('finSur').textContent, paquet: !document.getElementById('paquet').hidden, href: document.getElementById('paquet').getAttribute('href') || '' }));
  note(fin.ecran === 'fin', `${ou0} m${i + 1} « ${mission.titre} » : jouée jusqu'à l'écran de fin`);
  const m = await mesure(p); for (const d of m.defauts) note(false, `${ou0} m${i + 1} (écran de fin) : ${d}`);
  return fin;
}

async function parcours(b, nom, age, seules) {
  const ou0 = `${nom} ${age} ans`;
  titre(ou0);
  const p = await ouvrir(b, ECRANS[nom], seules ? { q: '?tout' } : {});
  note((await nuances(p)) > 40, `${ou0} : l'accueil montre l'île en 3D`);
  let m = await mesure(p); for (const d of m.defauts) note(false, `${ou0} (accueil) : ${d}`);
  await p.screenshot({ path: `${OUT}/${nom}-accueil.jpg`, type: 'jpeg', quality: 70 });
  await appuie(p, `.age[data-age="${age}"]`);
  await p.waitForFunction(() => __jeu.etat.ecran === 'plan');
  m = await mesure(p); for (const d of m.defauts) note(false, `${ou0} (liste des missions) : ${d}`);
  await p.screenshot({ path: `${OUT}/${nom}-a${age}-plan.jpg`, type: 'jpeg', quality: 70 });
  const liste = seules ? seules.map(x => x - 1) : MISSIONS[age].map((x, i) => i);
  for (const i of liste) {
    // depuis la liste (la carte doit être ouverte) ou, une fois sur deux, par « Mission suivante »
    const e = await etat(p);
    if (e.ecran === 'fin' && i % 2 === 1 && !seules && await vu(p, '#finSuite')) await appuie(p, '#finSuite');
    else {
      if (e.ecran !== 'plan') { await appuie(p, e.ecran === 'fin' ? '#finPlan' : '#versPlan'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu')); }
      const ouverte = await p.evaluate(i => !document.querySelector(`.carte[data-i="${i}"]`).disabled, i);
      if (!note(ouverte, `${ou0} m${i + 1} : la carte est ouverte dans la liste`)) break;
      await p.evaluate(i => document.querySelector(`.carte[data-i="${i}"]`).scrollIntoView({ block: 'center' }), i);
      await appuie(p, `.carte[data-i="${i}"]`);
    }
    const fin = await joueMission(p, age, i, ou0);
    if (!fin) { await p.screenshot({ path: `${OUT}/${nom}-a${age}-m${i + 1}-BLOQUE.jpg`, type: 'jpeg', quality: 70 }); await p.goto(URL0 + '?tout'); await p.waitForFunction(() => window.__jeu); await appuie(p, `.age[data-age="${age}"]`); await p.waitForFunction(() => __jeu.etat.ecran === 'plan'); continue; }
    if (!seules && i % 3 === 2) note(fin.paquet && /cartes\/index\.html\?age=/.test(fin.href), `${ou0} m${i + 1} : l'étape finie donne un paquet de cartes (${fin.sur})`);
    if (!seules && i % 3 !== 2) note(!fin.paquet, `${ou0} m${i + 1} : pas de paquet avant la fin de l'étape`);
    await p.screenshot({ path: `${OUT}/${nom}-a${age}-m${i + 1}-fin.jpg`, type: 'jpeg', quality: 70 });
  }
  if (!seules) {
    const s = await p.evaluate(() => JSON.parse(localStorage.getItem('jeu-3d-volcan') || '{}'));
    note(Array.isArray(s[age]) && s[age].length === MISSIONS[age].length, `${ou0} : les ${MISSIONS[age].length} missions sont notées dans la sauvegarde (${JSON.stringify(s[age])})`);
    note((await p.evaluate(() => document.getElementById('finTitre').textContent)) === 'Tu as tout réussi !', `${ou0} : l'écran final dit « Tu as tout réussi ! »`);
  }
  note((await p.evaluate(() => __jeu.M.perdu || 0)) === 0, `${ou0} : le contexte WebGL n'a pas été perdu`);
  const dehors = p.requetes.filter(u => !u.startsWith(new URL(URL0).origin) && !/^(data|blob):/.test(u));
  note(dehors.length === 0, `${ou0} : rien n'est chargé depuis un autre serveur` + (dehors.length ? ' → ' + dehors.slice(0, 2).join(', ') : ''));
  sansErreur(p, ou0);
  await p.context().close();
}

/* ------------------------------------------------------------------ les cas limites */
async function limites(b) {
  const E = ECRANS['1024x768'];
  let p;
  titre('sans WebGL');
  p = await ouvrir(b, E, { q: '?sansgl=1', sansAttente: true }); await dort(800);
  note(await vu(p, '#sansgl') && await vu(p, '#sansgl a.gros') && await vu(p, '#retour'), 'sans WebGL : un message gentil et le chemin du retour');
  let m = await mesure(p); for (const d of m.defauts) note(false, 'sans WebGL : ' + d);
  sansErreur(p, 'sans WebGL'); await p.context().close();

  titre('modèle manquant');
  p = await ouvrir(b, E, { sans: /modeles\/terre\.suite\.glb\.gz/, sansAttente: true, attendues: /Failed to load|ERR_FAILED|fetch|terre\.glb/i }); await dort(6000);
  note(/n’a pas pu se charger/.test(await p.evaluate(() => document.getElementById('chargeTxt').textContent)) && await vu(p, '#retour'), 'modèle manquant : le jeu le dit et laisse le retour');
  note(await vu(p, '#recharger'), 'modèle manquant : un bouton pour réessayer');
  await p.context().close();

  titre('contexte WebGL perdu puis rendu');
  p = await ouvrir(b, E, { q: '?age=4&m=1' }); await attendsPas(p, 0, 0, 'perte'); await dort(1500);
  const avant = await nuances(p);
  await p.evaluate(() => { const gl = document.getElementById('toile').getContext('webgl2'); window.__ext = gl.getExtension('WEBGL_lose_context'); window.__ext.loseContext(); });
  await dort(900);
  note(await vu(p, '#perdu'), 'contexte perdu : le jeu le dit (« L’image revient… »)');
  await p.evaluate(() => window.__ext.restoreContext()); await dort(3500);
  const apres = await nuances(p);
  note(!(await vu(p, '#perdu')) && apres > avant * .6, `contexte rendu : la scène est redessinée (${avant} → ${apres} nuances)`);
  await ACTION.tourner(p, {}, 'après la perte du contexte'); await continuer(p, 0, 0, 'après la perte');
  await attendsPas(p, 0, 1, 'après la perte'); await JOUE.touche(p, MISSIONS[4][0].pas[1], 'après la perte du contexte, m1 pas 2');
  sansErreur(p, 'contexte perdu'); await p.context().close();

  titre('localStorage interdit, sans paquet.js, sans voix');
  p = await ouvrir(b, E, { q: '?tout', sansPaquet: true, attendues: /Failed to load|ERR_FAILED/, init: () => { const non = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; Storage.prototype.removeItem = non; try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { get() { return undefined; } }); } catch (e) {} window.SpeechSynthesisUtterance = undefined; } });
  await appuie(p, '.age[data-age="4"]'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan');
  for (const i of [0, 1, 2]) { if ((await etat(p)).ecran === 'fin') await appuie(p, '#finPlan'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu')); await appuie(p, `.carte[data-i="${i}"]`); note.court = true; const f = await joueMission(p, 4, i, 'sans stockage'); note.court = false; if (i === 2) note(f && !f.paquet, 'sans stockage ni paquet.js : l\'étape se finit, sans annoncer de paquet'); }
  sansErreur(p, 'sans stockage, sans paquet.js, sans voix'); await p.context().close();

  titre('sauvegardes abîmées');
  for (const s of ['{{{', 'null', '[1,2]', '{"4":"oui","7":{"a":1}}', '{"4":[99,-1,"a",1.5,0,0,0],"7":[0]}', '42', '"x"']) {
    p = await ouvrir(b, E, { init: `try { localStorage.setItem('jeu-3d-volcan', ${JSON.stringify(s)}); } catch (e) {}` });
    await appuie(p, '.age[data-age="4"]'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan', null, { timeout: 8000 }).catch(() => {});
    const e = await p.evaluate(() => ({ ecran: __jeu.etat.ecran, cartes: document.querySelectorAll('.carte').length, ouvertes: document.querySelectorAll('.carte:not(:disabled)').length }));
    note(e.ecran === 'plan' && e.cartes === 9 && e.ouvertes >= 1 && !p.erreurs.length, `sauvegarde ${s} : la liste s'affiche (${e.cartes} cartes, ${e.ouvertes} ouvertes)` + (p.erreurs[0] ? ' → ' + p.erreurs[0] : ''));
    await p.context().close();
  }

  titre('rechargement en cours de partie');
  p = await ouvrir(b, E, {});
  await appuie(p, '.age[data-age="7"]'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan'); await appuie(p, '.carte[data-i="0"]');
  await attendsPas(p, 0, 0, 'rechargement'); await ACTION.couper(p); await dort(600);
  await p.reload(); await p.waitForFunction(() => window.__jeu, null, { timeout: 120000 }); await dort(1500); await p.waitForFunction(() => __jeu.etat.ecran !== 'charge', null, { timeout: 60000 });
  let e = await etat(p);
  note(e.age === 7 && e.ecran === 'jeu' && e.i === 0 && e.pas === 0, `rechargé en pleine mission : on reprend la mission au début, au même âge (${e.ecran}, âge ${e.age}, mission ${e.i + 1})`);
  await appuie(p, '#versPlan'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan'); await p.reload(); await p.waitForFunction(() => window.__jeu); await dort(800); await p.waitForFunction(() => __jeu.etat.ecran !== 'charge', null, { timeout: 60000 });
  e = await etat(p); note(e.ecran === 'plan' && e.age === 7, 'rechargé sur la liste : on retrouve la liste du même âge');
  await appuie(p, '#changerAge'); await dort(500); await p.reload(); await p.waitForFunction(() => window.__jeu); await dort(800); await p.waitForFunction(() => __jeu.etat.ecran !== 'charge', null, { timeout: 60000 });
  e = await etat(p); note(e.ecran === 'accueil', 'rechargé à l\'accueil : on reste à l\'accueil');
  note((await p.getAttribute('#retour', 'href')) === '../jeux/', 'le lien de retour mène à ../jeux/');
  sansErreur(p, 'rechargements'); await p.context().close();

  titre('deux doigts, gestes parasites');
  p = await ouvrir(b, E, { q: '?age=4&m=1' }); await attendsPas(p, 0, 0, 'deux doigts'); await dort(1200);
  const dz0 = await p.evaluate(() => __jeu.M.C.dz);
  await doigt(p, 'touchStart', [[400, 400], [600, 400]]);
  for (let k = 1; k <= 10; k++) { await doigt(p, 'touchMove', [[400 - 15 * k, 400], [600 + 15 * k, 400]]); await dort(20); }
  const dz1 = await p.evaluate(() => __jeu.M.C.dz);
  await doigt(p, 'touchMove', [[100, 300], [900, 500]]); await doigt(p, 'touchEnd', []); await dort(300);
  for (let k = 0; k < 3; k++) { await doigt(p, 'touchStart', [[300, 400], [700, 420]]); for (let j = 1; j <= 8; j++) { await doigt(p, 'touchMove', [[300 + 22 * j, 400], [700 - 22 * j, 420]]); await dort(16); } await doigt(p, 'touchEnd', []); }
  const c = await p.evaluate(() => ({ dz: __jeu.M.C.dz, el: __jeu.M.C.el, y: __jeu.M.cam().y, d: __jeu.M.cam().d }));
  note(dz1 < dz0 && c.dz >= .55 && c.dz <= 1.36, `deux doigts : on zoome (${dz0.toFixed(2)} → ${dz1.toFixed(2)}), sans dépasser les bornes (${c.dz.toFixed(2)})`);
  for (let k = 0; k < 6; k++) await glisse(p, 500, 300, 520, 700, 6);
  for (let k = 0; k < 6; k++) await glisse(p, 500, 700, 520, 100, 6);
  const c2 = await p.evaluate(() => __jeu.M.cam());
  note(c2.y > .5 && c2.el <= 1.16, `la caméra ne passe jamais sous la mer ni à la verticale (hauteur ${c2.y.toFixed(1)}, angle ${c2.el.toFixed(2)})`);
  await doigt(p, 'touchStart', [[500, 400]]); await doigt(p, 'touchCancel', []); await dort(200);
  await ACTION.tourner(p, {}, 'après les gestes à deux doigts'); await continuer(p, 0, 0, 'deux doigts'); await attendsPas(p, 0, 1, 'deux doigts');
  await JOUE.touche(p, MISSIONS[4][0].pas[1], 'après les deux doigts, m1 pas 2');
  // boutons martelés : la liste, le retour à la liste en pleine animation, relancer
  await appuie(p, '#versPlan'); await appuie(p, '#versPlan').catch(() => {}); await p.waitForFunction(() => __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu'));
  await p.evaluate(() => { const c = document.querySelector('.carte[data-i="0"]'); c.click(); c.click(); c.click(); }); await dort(2500);
  e = await etat(p); note(e.ecran === 'jeu' && e.i === 0 && e.pas === 0, 'carte martelée : une seule mission démarre');
  sansErreur(p, 'gestes'); await p.context().close();

  titre('quitter en pleine animation');
  p = await ouvrir(b, E, { q: '?age=4&m=3&tout' }); await attendsPas(p, 2, 0, 'quitter'); await ACTION.pomper(p, {}, 'quitter');
  await dort(900); await appuie(p, '#versPlan'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu')); await dort(4000);
  e = await p.evaluate(() => ({ ecran: __jeu.etat.ecran, coupe: __jeu.M.E.coupe, eruption: __jeu.M.E.eruption, flux: __jeu.M.E.flux.filter(Boolean).length, fond: __jeu.Son.fond ? __jeu.Son.fond.gain.value : 0 }));
  note(e.ecran === 'plan' && !e.coupe && e.eruption === 'repos' && e.flux === 0, `quitter pendant l'éruption : la liste retrouve une île calme et entière (${JSON.stringify(e)})`);
  await appuie(p, '.carte[data-i="7"]'); await attendsPas(p, 7, 0, 'quitter'); await dort(1200);
  note(!!(await cherche(p, ['ponce'])), 'puis une autre mission démarre normalement');
  sansErreur(p, 'quitter en pleine animation'); await p.context().close();

  titre('mouvement réduit, son coupé');
  p = await ouvrir(b, { ...E, reducedMotion: 'reduce' }, { q: '?tout' });
  await appuie(p, '.age[data-age="7"]'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan');
  await appuie(p, '#son'); note((await p.getAttribute('#son', 'aria-pressed')) === 'false', 'le bouton du son se coupe');
  for (const i of [2, 7, 8]) { if ((await etat(p)).ecran === 'fin') await appuie(p, '#finPlan'); await p.waitForFunction(() => __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu')); await appuie(p, `.carte[data-i="${i}"]`); note.court = true; await joueMission(p, 7, i, 'mouvement réduit, son coupé'); note.court = false; }
  note((await p.evaluate(() => __jeu.Son.fond ? __jeu.Son.fond.gain.value : 0)) < .01, 'son coupé : le grondement reste muet');
  sansErreur(p, 'mouvement réduit, son coupé'); await p.context().close();

  titre('onglet caché');
  p = await ouvrir(b, E, { q: '?age=4&m=1' }); await attendsPas(p, 0, 0, 'onglet'); await dort(1000);
  const cache = v => p.evaluate(v => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => v }); Object.defineProperty(document, 'visibilityState', { configurable: true, get: () => v ? 'hidden' : 'visible' }); document.dispatchEvent(new Event('visibilitychange')); }, v);
  await cache(true); await dort(300); const i0 = await p.evaluate(() => __jeu.M.infos().images); await dort(1500); const i1 = await p.evaluate(() => __jeu.M.infos().images);
  note(i1 === i0, `onglet caché : plus aucune image n'est calculée (${i1 - i0} en 1,5 s)`);
  await cache(false); await dort(1500); const i2 = await p.evaluate(() => __jeu.M.infos().images);
  note(i2 > i1, `onglet revenu : le rendu reprend (${i2 - i1} images en 1,5 s)`);
  sansErreur(p, 'onglet caché'); await p.context().close();

  titre('clavier');
  p = await ouvrir(b, ECRANS['1180x820'], { q: '?age=7&m=2' }); await attendsPas(p, 1, 0, 'clavier'); await dort(800);
  await p.focus('.outil'); for (let k = 0; k < 12 && await vu(p, '.outil'); k++) { await p.keyboard.press('Enter'); await dort(120); }
  note(!(await vu(p, '.outil')), 'au clavier : la touche Entrée remplit la jauge du bouton à maintenir');
  await p.context().close();
}

/* ------------------------------------------------------------------ fluidité */
async function perf(b) {
  titre('fluidité (rendu logiciel : les images par seconde ne valent que pour comparer)');
  const p = await ouvrir(b, ECRANS['1180x820'], { q: '?age=7&q=haut' });
  console.log(`      chargement : ${(p.octets / 1024).toFixed(0)} ko en ${p.requetes.length} requêtes, prêt en ${p.tCharge} ms`);
  const ILE = { vue: 'ile', coupe: false, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false };
  for (const [nom, s] of [['île', ILE], ['coupe', { ...ILE, coupe: true }], ['éruption', { ...ILE, eruption: 'effusive', coulees: 3 }], ['animaux', { ...ILE, animaux: true }], ['roches', { vue: 'roches' }], ['Terre', { vue: 'terre', ouvert: true }], ['plaques', { vue: 'plaques', plaques: 'repos' }]]) {
    await p.evaluate(async s => { __jeu.M.auto(0); await __jeu.M.regle(s); }, s); await dort(3000);
    const a = await p.evaluate(() => __jeu.M.infos()); await dort(2000);
    const c = await p.evaluate(() => ({ ...__jeu.M.infos(), ips: __jeu.M.ips }));
    console.log(`      ${nom.padEnd(9)} ${String(c.appels).padStart(3)} appels de dessin, ${String(c.triangles).padStart(6)} triangles, ${c.images - a.images} images en 2 s`);
    if (nom === 'roches' || nom === 'plaques') note(c.images - a.images <= 2, `${nom} : rien ne bouge, rien n'est redessiné (${c.images - a.images} images en 2 s)`);
  }
  // qualité adaptative : un appareil lent passe tout seul en qualité basse
  const q = await ouvrir(b, ECRANS['1180x820'], { q: '?age=7' }); await q.waitForFunction(() => __jeu.M.qualite !== 'haut', null, { timeout: 40000 }).catch(() => {});
  console.log('      qualité choisie toute seule ici (rendu logiciel, donc lent) : ' + await q.evaluate(() => __jeu.M.qualite));
  note((await q.evaluate(() => __jeu.M.qualite)) !== 'haut', 'appareil lent : le jeu allège tout seul la qualité');
  await q.context().close(); await p.context().close();
}

/* ------------------------------------------------------------------ */
const b = await chromium.launch({ args: ARGS });
try {
  if (tailleSeule) for (const age of AGES) await parcours(b, MODE, age, SEULES);
  else {
    if (MODE === 'tout') for (const nom of Object.keys(ECRANS)) for (const age of [4, 7]) await parcours(b, nom, age, null);
    if (MODE === 'tout' || MODE === 'limites') await limites(b);
    if (MODE === 'tout' || MODE === 'perf') await perf(b);
  }
} finally { await b.close(); }
console.log(`\n${faits - fautes} vérifications réussies sur ${faits}` + (fautes ? `, ${fautes} ÉCHEC(S) :\n  - ` + echecs.join('\n  - ') : '. Tout est bon.'));
process.exit(fautes ? 1 : 0);
