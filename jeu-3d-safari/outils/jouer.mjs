// Rejoue vraiment « Le grand safari » dans Chromium (WebGL logiciel) et affiche OK / ÉCHEC.
//
//   1. servir la racine du site :   python3 -m http.server 8766
//   2. lancer :                     node jeu-3d-safari/outils/jouer.mjs [adresse] [dossier_captures] [parties] [tailles]
//      adresse par défaut   http://localhost:8766/jeu-3d-safari/
//      captures par défaut  /tmp/safari-captures
//      parties (toutes par défaut) : parcours,grosplans,limites,perf (et « captures », à la demande)      (ex. « node … jouer.mjs '' '' limites,perf »)
//      tailles (toutes par défaut) : 1180x820,820x1180,1024x768,844x390,390x844
//
// parcours : les 8 missions des deux âges, en entier, à chaque taille d'écran, en partant d'une sauvegarde vide et en
//   enchaînant par « Mission suivante » (une erreur puis la bonne réponse à chaque étape ; au doigt sur les téléphones et la
//   tablette debout, à la souris ailleurs). À chaque étape : l'animal à toucher est-il à l'écran, assez grand, ni sous un
//   bouton ni derrière un arbre ? les boutons font-ils 44 px ? rien ne dépasse-t-il de l'écran ? une erreur donne-t-elle une aide ?
//   La première taille est jouée à la vraie vitesse ; les autres avec ?vite (la jeep fait chaque trajet en une seconde).
// limites : pas de WebGL, contexte WebGL perdu puis rendu, modèle manquant, sauvegarde abîmée, localStorage interdit ou plein,
//   rechargement en cours de partie, mouvement réduit, son coupé, paquet.js manquant, deux doigts, touches répétées,
//   retour au plan en pleine réponse, onglet caché, écran qui tourne, aucune requête hors du site.
// grosplans : les 16 animaux en gros plan à chaque taille : entiers, entre la consigne et les réponses, sans arbre devant.
// perf : triangles, appels de dessin et images par seconde dans chaque milieu, poids du dossier.
// Playwright doit être installé (npm i playwright, ou global). Le jeu accepte ?q=0…3 (qualité fixe) et ?vite.
import { createRequire } from 'module';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire(process.env.NODE_GLOBAL || '/opt/node22/lib/node_modules/')('playwright')); }
const { ANIMAUX, A, MISSIONS, ALBUM } = await import('../donnees.js');

const URL0 = process.argv[2] || 'http://localhost:8766/jeu-3d-safari/';
const OUT = process.argv[3] || '/tmp/safari-captures';
const PARTIES = (process.argv[4] || 'parcours,grosplans,limites,perf').split(',');
const TAILLES = (process.argv[5] || '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist', '--autoplay-policy=no-user-gesture-required'];
let fautes = 0, bons = 0;
const journal = [];
const ok = (c, m) => { const l = (c ? 'OK    ' : 'ÉCHEC ') + m; console.log(l); journal.push(l); c ? bons++ : fautes++; return c; };
const note = m => { console.log('      ' + m); journal.push('      ' + m); };
const dors = ms => new Promise(r => setTimeout(r, ms));

// ------------------------------------------------------------------ outils
async function ouvrir(b, opts = {}, q = '', prepare) {
  const c = await b.newContext({ viewport: { width: 1180, height: 820 }, ...opts });
  if (prepare) await prepare(c);
  const p = await c.newPage(); p.erreurs = []; p.dehors = []; p.tactile = !!opts.hasTouch;
  p.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  p.on('request', r => { const u = r.url(); if (!u.startsWith(new URL(URL0).origin) && !/^(data|blob):/.test(u)) p.dehors.push(u); });
  p.on('response', r => { if (r.status() >= 400 && !/favicon/.test(r.url())) p.erreurs.push(r.status() + ' ' + r.url()); });
  await p.goto(URL0 + q);
  return p;
}
const pret = p => p.waitForFunction(() => window.__safari && __safari.M.pret && document.body.dataset.ecran !== 'charge', null, { timeout: 120000 });
const etat = p => p.evaluate(() => ({ ...__safari.etat, lieu: __safari.M.lieuIci, enRoute: __safari.M.enRoute, ecran: document.body.dataset.ecran }));
// un vrai clic (ou un vrai doigt) au milieu du bouton, après avoir vérifié qu'il est visible, actif et que rien ne le recouvre
async function clic(p, sel) {
  await p.waitForSelector(sel, { state: 'visible', timeout: 15000 });
  const c = await p.evaluate(sel => { const e = document.querySelector(sel); e.scrollIntoView({ block: 'nearest' }); const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, d = document.elementFromPoint(x, y);
    return { x, y, ok: !!d && (d === e || e.contains(d)), off: !!e.disabled, dessus: d ? (d.id || d.tagName) : 'rien' }; }, sel);
  if (!c.ok) throw new Error(`${sel} est recouvert par ${c.dessus}`);
  if (c.off) throw new Error(`${sel} est désactivé`);
  if (p.tactile) await p.touchscreen.tap(c.x, c.y); else await p.mouse.click(c.x, c.y);
}
const touche = async (p, x, y) => { if (p.tactile) await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); };
const attend = (p, f, arg, ms = 30000) => p.waitForFunction(f, arg, { timeout: ms, polling: 100 });
const arret = p => attend(p, () => !__safari.M.enRoute);

// Ce qu'on voit de l'interface : cibles trop petites, éléments hors de l'écran, texte coupé, bulles qui se chevauchent.
async function interface_(p, ou) {
  const pb = await p.evaluate(() => {
    const L = [], W = innerWidth, H = innerHeight;
    const vu = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden') return false; const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; };
    const nom = e => e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + (e.className || '') + ' « ' + (e.textContent || '').trim().slice(0, 24) + ' »';
    const dansDefilant = e => { const b = e.closest('#albumBoite, #plan'); return b && b.scrollHeight > b.clientHeight + 2; };
    for (const e of document.querySelectorAll('button, a')) {
      if (!vu(e)) continue; const r = e.getBoundingClientRect();
      if (r.width < 43.5 || r.height < 43.5) L.push(`cible trop petite ${nom(e)} ${Math.round(r.width)}×${Math.round(r.height)}`);
      if (!dansDefilant(e) && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) L.push(`hors écran ${nom(e)} [${Math.round(r.left)},${Math.round(r.top)},${Math.round(r.right)},${Math.round(r.bottom)}]`);
    }
    for (const e of document.querySelectorAll('#consigne, #aide, #num, #photo, #ordre, #milieux, #albumBoite, h1, h2, .histoire, .sur, #chargeTxt')) {
      if (!vu(e)) continue; const r = e.getBoundingClientRect();
      if (e.id !== 'photo' && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) && !dansDefilant(e)) L.push(`hors écran ${nom(e)} [${Math.round(r.left)},${Math.round(r.top)},${Math.round(r.right)},${Math.round(r.bottom)}]`);
    }
    for (const e of document.querySelectorAll('#texte, #aide, #choix button, .case, .tuile, .mission span, #num, .page span, #milieux span')) {
      if (!vu(e)) continue;
      if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflow !== 'visible') L.push(`texte coupé ${nom(e)}`);
      else if (e.scrollWidth > e.clientWidth + 6) L.push(`texte qui déborde ${nom(e)}`);
    }
    const R = id => { const e = document.getElementById(id); return e && vu(e) ? e.getBoundingClientRect() : null; };
    const croise = (a, b) => a && b && a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2;
    const haut = [['consigne', R('consigne')], ['aide', document.getElementById('aide').className === 'info' ? null : R('aide')]], bas = [['choix', R('choix')], ['ordre', R('ordre')], ['suite', R('suite')], ['milieux', R('milieux')]];
    for (const [a, ra] of haut) for (const [b, rb] of bas) if (croise(ra, rb)) L.push(`#${a} et #${b} se chevauchent`);
    if (croise(R('consigne'), R('haut'))) L.push('#consigne passe sous la barre du haut');
    return L;
  });
  for (const m of pb) ok(false, `${ou} : ${m}`);
  return pb.length;
}

// Où est l'animal, et peut-on le toucher ? (à l'écran, assez grand, ni sous un bouton, ni derrière le décor)
const voir = (p, id) => p.evaluate(id => {
  const s = __safari, e = s.ou(id), b = s.M.betes[id];
  const el = document.elementFromPoint(e.x, e.y);
  const cam = s.M.cam.position;
  return { x: e.x, y: e.y, r: e.r, devant: e.devant, visible: b.g.visible, dessus: el ? (el.id || el.tagName) : 'hors écran', masque: s.masque(id),
    dans: e.x > 6 && e.y > 6 && e.x < innerWidth - 6 && e.y < innerHeight - 6, solCam: cam.y - s.Monde.hauteur(cam.x, cam.z) };
}, id);
/** Attend que l'appareil ait fini de s'approcher (au plus 25 s) : on juge le gros plan tel que l'enfant le voit, pas le trajet, long quand la machine est lente. */
async function pose(p, id) { let a = await voir(p, id); for (let i = 0; i < 50; i++) { await dors(500); const b = await voir(p, id); if (Math.hypot(a.x - b.x, a.y - b.y) + Math.abs(a.r - b.r) < 1.5) return; a = b; } }
const stats = {};      // par taille et par animal : le plus petit rayon vu à l'écran
async function toucheAnimal(p, id, ou, doitMarcher = true) {
  let pb = '';
  for (let essai = 0; essai < 8; essai++) {
    let v = await voir(p, id);
    for (let k = 0; k < 20; k++) {                         // l'appareil finit son mouvement (retour d'un gros plan, arrivée) : on attend que l'image se pose
      await dors(250); const w = await voir(p, id);
      const bouge = Math.hypot(w.x - v.x, w.y - v.y); v = w;
      if (bouge < Math.max(3, v.r * .12)) break;
    }
    const k = ou.split(' ')[0] + ' ' + id; stats[k] = Math.min(stats[k] || 999, v.r);
    pb = !v.visible || !v.devant ? 'pas dans le champ' : !v.dans ? `hors de l'écran (${Math.round(v.x)}, ${Math.round(v.y)})` : v.dessus !== 'toile' ? `sous #${v.dessus}` : v.masque ? `caché par ${v.masque}` : '';
    if (v.solCam < .9) ok(false, `${ou} : l'appareil est à ${v.solCam.toFixed(2)} m du sol`);
    if (!pb) { await touche(p, v.x, v.y); return v; }
    await dors(700);
  }
  if (doitMarcher) ok(false, `${ou} : impossible de toucher ${id} — ${pb}`);
  return null;
}
async function allerA(p, k, ou) {
  const e = await etat(p);
  if (e.lieu === k && !e.enRoute) return;
  await arret(p);
  const sel = `#milieux button[data-k="${k}"]`;
  if (!await p.isVisible(sel)) { ok(false, `${ou} : pas de bouton pour aller dans le milieu ${k}`); return; }
  await clic(p, sel);
  await attend(p, k => __safari.M.lieuIci === k && !__safari.M.enRoute, k, 120000);
  await dors(350);
}

// ------------------------------------------------------------------ une étape, une mission
async function joueEtape(p, age, m, i, ou, avecErreur) {
  const e = MISSIONS[age][m].etapes[i];
  await attend(p, ([m, i]) => __safari.etat.mission === m && __safari.etat.etape === i && __safari.etat.attend && !__safari.M.enRoute, [m, i], 120000);      // sans carte graphique le jeu tourne au ralenti (0,05 s au plus par image) : la jeep met plus d'une minute à faire le tour
  await dors(250);
  await interface_(p, ou);
  if (e.t === 'photo') {
    const bonsIds = ANIMAUX.filter(a => e.bon(a.id)).map(a => a.id);
    const ici = (await etat(p)).lieu;
    if (avecErreur) {                                     // d'abord un animal qui n'est pas le bon : une aide doit l'expliquer
      const faux = ANIMAUX.find(a => a.milieu === ici && !e.bon(a.id));
      if (faux) {
        const v = await toucheAnimal(p, faux.id, ou, false);
        if (v) {
          await dors(350);
          const a = await p.evaluate(() => ({ vu: !document.getElementById('aide').hidden, cl: document.getElementById('aide').className, t: document.getElementById('aide').textContent, attend: __safari.etat.attend }));
          ok(a.vu && a.cl === 'aide' && a.t.length > 15 && a.attend === 'photo', `${ou} : toucher ${faux.id} (faux) explique — « ${a.t.slice(0, 70)} »`);
          await interface_(p, ou + ' (aide)');
          await dors(300);
        }
      }
    }
    const cible = bonsIds.find(id => A[id].milieu === (e.lieu ?? ici)) || bonsIds[0];
    await allerA(p, A[cible].milieu, ou);
    await dors(400);
    const v = await toucheAnimal(p, cible, ou);
    if (v) {
      const fini = await attend(p, () => !__safari.etat.attend, null, 4000).then(() => true, () => false);
      ok(fini, `${ou} : photo de ${cible} (rayon ${Math.round(v.r)} px)`);
      if (!fini) { await p.screenshot({ path: `${OUT}/echec-${ou.replace(/[^\w]+/g, '-')}.jpg`, type: 'jpeg', quality: 70 }); return false; }
    } else { await p.screenshot({ path: `${OUT}/echec-${ou.replace(/[^\w]+/g, '-')}.jpg`, type: 'jpeg', quality: 70 }); return false; }
  } else if (e.t === 'choix') {
    if (e.vedette) {                                      // le gros plan : la vedette est-elle bien dans la zone libre ?
      await dors(1800); await pose(p, e.vedette);
      const v = await voir(p, e.vedette);
      ok(v.visible && v.dans && v.dessus === 'toile' && !v.masque && v.solCam > .9, `${ou} : gros plan sur ${e.vedette} visible (rayon ${Math.round(v.r)} px${v.dessus !== 'toile' ? ', sous #' + v.dessus : ''}${v.masque ? ', caché par ' + v.masque : ''}${v.dans ? '' : ', hors écran'})`);
    }
    const bon = e.options.findIndex(o => o.ok);
    if (avecErreur) {
      const faux = e.options.findIndex(o => !o.ok);
      await clic(p, `#choix button[data-i="${faux}"]`);
      await dors(250);
      const a = await p.evaluate(f => ({ vu: !document.getElementById('aide').hidden, t: document.getElementById('aide').textContent, off: document.querySelector(`#choix button[data-i="${f}"]`).disabled, attend: __safari.etat.attend }), faux);
      ok(a.vu && a.t.length > 15 && a.off && a.attend === 'choix', `${ou} : mauvaise réponse expliquée — « ${a.t.slice(0, 70)} »`);
      await interface_(p, ou + ' (aide)');
    }
    await clic(p, `#choix button[data-i="${bon}"]`);
  } else if (e.t === 'ordre') {
    const n = e.chaine.length;
    if (avecErreur) {
      for (let k = n - 1; k >= 0; k--) { await clic(p, `#tuiles button[data-i="${k}"]`); await dors(120); }
      await attend(p, () => !document.getElementById('aide').hidden, null, 5000).catch(() => {});
      const a = await p.evaluate(() => ({ vu: !document.getElementById('aide').hidden, t: document.getElementById('aide').textContent, attend: __safari.etat.attend }));
      ok(a.vu && a.t.length > 15 && a.attend === 'ordre', `${ou} : chaîne à l'envers expliquée — « ${a.t.slice(0, 70)} »`);
      await interface_(p, ou + ' (aide)');
      await dors(1100);
    }
    for (let k = 0; k < n; k++) { const sel = `#tuiles button[data-i="${k}"]`; if (await p.isEnabled(sel)) { await clic(p, sel); await dors(120); } }
  }
  await attend(p, () => !document.getElementById('suite').hidden, null, 8000).catch(() => {});
  const b = await p.evaluate(() => ({ suite: !document.getElementById('suite').hidden, bravo: document.getElementById('consigne').className, t: document.getElementById('texte').textContent }));
  if (!ok(b.suite && b.bravo === 'bravo' && b.t === e.apres, `${ou} : réussie, le fait à retenir s'affiche — « ${b.t.slice(0, 60)} »`)) return false;
  await interface_(p, ou + ' (bravo)');
  await clic(p, '#suite');
  return true;
}
async function joueMission(p, age, m, ou, avecErreur = true) {
  const L = MISSIONS[age][m].etapes;
  for (let i = 0; i < L.length; i++) {
    const o = `${ou} ${age} ans M${m + 1}.${i + 1} (${L[i].t})`;
    let bien = false;
    try { bien = await joueEtape(p, age, m, i, o, avecErreur); } catch (err) { ok(false, `${o} : bloquée — ${String(err.message).split('\n')[0]}`); await p.screenshot({ path: `${OUT}/bloque-${o.replace(/[^\w]+/g, '-')}.jpg`, type: 'jpeg', quality: 70 }).catch(() => {}); }
    if (!bien) return false;
  }
  await attend(p, () => document.body.dataset.ecran === 'fin', null, 20000);
  await dors(200);
  return true;
}

// ------------------------------------------------------------------ parcours : tout le jeu, à une taille d'écran
async function parcours(b, [w, h], vraiTemps) {
  const T = `${w}x${h}`, tactile = w < 900;
  for (const age of [4, 7]) {
    const p = await ouvrir(b, { viewport: { width: w, height: h }, hasTouch: tactile, isMobile: tactile && Math.min(w, h) < 500 }, 'index.html?q=2' + (vraiTemps ? '' : '&vite'));
    try {
      await pret(p);
      ok((await etat(p)).ecran === 'accueil', `${T} : l'accueil s'ouvre`);
      await interface_(p, `${T} accueil`);
      await p.screenshot({ path: `${OUT}/${T}-accueil.jpg`, type: 'jpeg', quality: 70 });
      await clic(p, `.age[data-age="${age}"]`);
      await attend(p, () => document.body.dataset.ecran === 'plan');
      await interface_(p, `${T} ${age} ans plan`);
      const fermees = await p.$$eval('.mission', L => L.map(b => b.disabled));
      ok(fermees.length > 1 && fermees.every(x => !x), `${T} ${age} ans : au départ, toutes les missions sont ouvertes (O1)`);
      await clic(p, '.mission:nth-child(1)');
      for (let m = 0; m < MISSIONS[age].length; m++) {
        const t0 = Date.now();
        const bien = await joueMission(p, age, m, T);
        if (!bien) { ok(false, `${T} ${age} ans mission ${m + 1} : pas finie`); await p.goto(URL0 + `index.html?q=2&vite&tout&age=${age}&m=${m + 2}`); await pret(p); if (m === MISSIONS[age].length - 1) break; continue; }
        const f = await p.evaluate(() => ({ s: JSON.parse(localStorage.getItem('safari-3d') || '{}'), titre: document.getElementById('finTitre').textContent, txt: document.getElementById('finTxt').textContent, paquet: !document.getElementById('paquet').hidden && document.getElementById('paquet').getAttribute('href'), cartes: localStorage.getItem('cartes-album-' + __safari.etat.age) }));
        ok(f.s[age] && f.s[age].faites.includes(m), `${T} ${age} ans mission ${m + 1} finie en ${Math.round((Date.now() - t0) / 1000)} s et gardée — ${f.txt.slice(0, 60)}`);
        ok(f.paquet && /cartes\/index\.html\?age=/.test(f.paquet) && f.cartes && JSON.parse(f.cartes).recus[`safari-3d-${age}-mission-${m + 1}`] === 1, `${T} ${age} ans mission ${m + 1} : un paquet de cartes est donné (${f.paquet})`);
        await interface_(p, `${T} ${age} ans fin M${m + 1}`);
        if (m === 0 || m === 7) await p.screenshot({ path: `${OUT}/${T}-${age}ans-fin${m + 1}.jpg`, type: 'jpeg', quality: 70 });
        await clic(p, '#finSuite');
        await dors(300);
      }
      await attend(p, () => document.body.dataset.ecran === 'plan', null, 10000).catch(() => {});
      const faites = await p.$$eval('.mission.faite', L => L.length);
      ok(faites === 8, `${T} ${age} ans : les 8 missions sont marquées réussies (${faites})`);
      // l'album : toutes les pages se voient, une fiche s'ouvre
      await clic(p, '#ouvreAlbum'); await dors(300);
      const al = await p.evaluate(() => ({ n: document.querySelectorAll('.page:not(.vide)').length, compte: document.getElementById('albumCompte').textContent }));
      ok(al.n >= 10, `${T} ${age} ans : l'album compte ${al.compte}`);
      await interface_(p, `${T} ${age} ans album`);
      await clic(p, '.page:not(.vide)'); await dors(400);
      ok(await p.isVisible('#fiche') && (await p.textContent('#ficheFaits')).length > 30, `${T} ${age} ans : une fiche de l'album s'ouvre`);
      await interface_(p, `${T} ${age} ans fiche`);
      await p.screenshot({ path: `${OUT}/${T}-${age}ans-album.jpg`, type: 'jpeg', quality: 70 });
      await p.evaluate(() => document.getElementById('fermeAlbum').scrollIntoView()); await clic(p, '#fermeAlbum');
      ok(p.erreurs.length === 0, `${T} ${age} ans : aucune erreur dans la console${p.erreurs.length ? ' — ' + p.erreurs.slice(0, 3).join(' | ') : ''}`);
      ok(p.dehors.length === 0, `${T} ${age} ans : aucune requête hors du site${p.dehors.length ? ' — ' + [...new Set(p.dehors)].slice(0, 3).join(' | ') : ''}`);
    } catch (err) { ok(false, `${T} ${age} ans : parcours interrompu — ${String(err.message).split('\n')[0]}`); await p.screenshot({ path: `${OUT}/interrompu-${T}-${age}.jpg`, type: 'jpeg', quality: 70 }).catch(() => {}); }
    await p.context().close();
  }
}
// une capture de chaque milieu et de chaque sorte d'étape, à cette taille
async function captures(b, [w, h]) {
  const T = `${w}x${h}`;
  const p = await ouvrir(b, { viewport: { width: w, height: h } }, 'index.html?q=0&vite&tout&age=7&m=1');
  await pret(p);
  for (const [age, m, i, nom] of [[4, 1, 0, 'savane'], [4, 6, 0, 'jungle'], [4, 7, 0, 'banquise'], [4, 7, 3, 'desert'], [4, 3, 2, 'choix-images'], [4, 5, 1, 'chaud-froid'], [7, 2, 2, 'choix-textes'], [7, 4, 1, 'chaine'], [7, 6, 0, 'empreinte']]) {
    await p.goto(URL0 + `index.html?q=0&vite&tout&age=${age}&m=${m}`); await pret(p);
    await p.evaluate(i => { __safari.etat.etape = i - 1; }, i);
    if (i) { await p.evaluate(() => { const s = __safari; s.etat.etape++; }); await p.evaluate(() => document.getElementById('versPlan').click()); await p.goto(URL0 + `index.html?q=0&vite&tout&age=${age}&m=${m}`); await pret(p); for (let k = 0; k < i; k++) { await joueEtape(p, age, m - 1, k, 'capture', false).catch(() => {}); } }
    const e = MISSIONS[age][m - 1].etapes[i];
    if (e.t === 'photo') { const id = ANIMAUX.find(a => e.bon(a.id)).id; await attend(p, ([m, i]) => __safari.etat.mission === m && __safari.etat.etape === i && __safari.etat.attend, [m - 1, i]); await allerA(p, A[id].milieu, 'capture'); }
    else await attend(p, ([m, i]) => __safari.etat.mission === m && __safari.etat.etape === i && __safari.etat.attend && !__safari.M.enRoute, [m - 1, i]);
    await dors(2600);
    await p.screenshot({ path: `${OUT}/${T}-${nom}.jpg`, type: 'jpeg', quality: 78 });
  }
  await p.context().close();
}

// ------------------------------------------------------------------ les cas limites
async function limites(b) {
  let p;
  // --- pas de WebGL (le paramètre d'essai, puis un navigateur qui refuse vraiment le contexte)
  p = await ouvrir(b, {}, 'index.html?sansgl=1'); await dors(600);
  ok(await p.isVisible('#sansgl') && (await p.getAttribute('#sansgl a', 'href')) === '../jeux/' && !await p.isVisible('#charge'), 'sans WebGL (?sansgl=1) : un message et le chemin du retour');
  await interface_(p, 'sans WebGL'); await p.context().close();
  p = await ouvrir(b, {}, 'index.html', c => c.addInitScript(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); }; }));
  await dors(800);
  ok(await p.isVisible('#sansgl') && p.erreurs.length === 0, 'WebGL refusé par le navigateur : le même message, aucune erreur' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.screenshot({ path: `${OUT}/limite-sansgl.jpg`, type: 'jpeg', quality: 70 }); await p.context().close();

  // --- le lien retour et l'appel au paquet de cartes n'ont pas bougé
  p = await ouvrir(b, {}, 'index.html?age=4&q=2&vite'); await pret(p);
  ok((await p.getAttribute('#retour', 'href')) === '../jeux/', 'le lien retour mène à ../jeux/');
  ok(await p.evaluate(() => !!document.querySelector('script[src="../cartes/paquet.js"]') && !!window.Paquet), '../cartes/paquet.js est chargé');
  ok(await p.evaluate(() => document.fonts.ready.then(() => document.fonts.check('700 16px "Baloo 2"') && [...document.fonts].some(f => f.family.replace(/"/g, '') === 'Baloo 2' && f.status === 'loaded'))), 'la police Baloo 2 vient du dossier du jeu');
  ok(p.dehors.length === 0, 'aucune requête hors du site' + (p.dehors.length ? ' — ' + p.dehors[0] : ''));

  // --- deux doigts, touches répétées
  await clic(p, '.mission:nth-child(1)'); await attend(p, () => __safari.etat.attend === 'photo'); await dors(500);
  let v = await voir(p, 'lion');
  await p.evaluate(({ x, y }) => { const t = document.getElementById('toile'), ev = (n, id, x, y) => t.dispatchEvent(new PointerEvent(n, { pointerId: id, clientX: x, clientY: y, bubbles: true, pointerType: 'touch', isPrimary: id === 1 }));
    ev('pointerdown', 1, x, y); ev('pointerdown', 2, x + 120, y + 40); ev('pointermove', 2, x + 160, y + 60); ev('pointerup', 2, x + 160, y + 60); ev('pointerup', 1, x, y); }, v);
  await dors(400);
  ok((await etat(p)).attend === 'photo' && await p.isHidden('#photo'), 'deux doigts posés : pas de photo, la vue ne saute pas');
  v = await voir(p, 'lion'); await p.mouse.click(v.x, v.y); await p.mouse.click(v.x, v.y); await p.mouse.click(v.x, v.y);
  await attend(p, () => !document.getElementById('suite').hidden);
  { const r = await p.evaluate(() => { const r = document.getElementById('suite').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }); await p.mouse.click(r.x, r.y, { clickCount: 3, delay: 30 }); }
  await dors(600);
  ok((await etat(p)).etape === 1, 'trois touches sur l’animal puis trois sur « Continuer » : on avance d’une seule étape');
  // --- toucher pendant que la jeep roule, puis glisser le doigt : rien ne casse, la vue reste bornée
  await p.goto(URL0 + 'index.html?age=4&q=2&m=1'); await pret(p); await attend(p, () => __safari.etat.attend === 'photo');
  await clic(p, '#milieux button[data-k="2"]'); await dors(500);
  for (let i = 0; i < 6; i++) await p.mouse.click(300 + i * 90, 380);
  ok((await etat(p)).enRoute && await p.isHidden('#photo'), 'toucher le paysage pendant le trajet ne prend pas de photo');
  await arret(p).catch(() => {}); await attend(p, () => !__safari.M.enRoute, null, 40000);
  await p.mouse.move(600, 400); await p.mouse.down(); await p.mouse.move(100, 100, { steps: 6 }); await p.mouse.move(1100, 700, { steps: 6 }); await p.mouse.move(-400, 2000, { steps: 4 }); await p.mouse.up(); await dors(700);
  const cam = await p.evaluate(() => { const c = __safari.M.cam; return { y: c.position.y - __safari.Monde.hauteur(c.position.x, c.position.z), d: c.getWorldDirection(new __safari.Monde.THREE.Vector3()).y }; });
  ok(cam.y > .9 && cam.d > -.75 && cam.d < .35, `glisser le doigt très loin : le regard reste borné (appareil à ${cam.y.toFixed(1)} m du sol, inclinaison ${cam.d.toFixed(2)})`);
  // --- revenir au plan juste après une bonne réponse, puis rejouer : pas d'exception à retardement
  await p.goto(URL0 + 'index.html?age=7&q=2&vite&tout&m=4'); await pret(p); await attend(p, () => __safari.etat.attend === 'ordre');
  for (const k of [0, 1, 2]) await clic(p, `#tuiles button[data-i="${k}"]`);
  await clic(p, '#versPlan'); await dors(1500);
  ok((await etat(p)).ecran === 'plan' && p.erreurs.length === 0, 'retour au plan en pleine réponse : aucune erreur à retardement' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.goto(URL0 + 'index.html?age=4&q=2&vite&tout&m=5'); await pret(p); await attend(p, () => __safari.etat.attend === 'choix');
  await clic(p, '#choix button[data-i="0"]'); await clic(p, '#versPlan'); await dors(1000);
  await clic(p, '.mission:nth-child(1)'); await dors(1200);
  ok((await etat(p)).mission === 0 && (await etat(p)).attend === 'photo' && p.erreurs.length === 0, 'retour au plan puis autre mission pendant le trajet : la nouvelle mission démarre bien');

  // --- onglet caché : la boucle et le son s'arrêtent, puis reprennent
  const cache = oui => p.evaluate(oui => { Object.defineProperty(document, 'hidden', { value: oui, configurable: true }); Object.defineProperty(document, 'visibilityState', { value: oui ? 'hidden' : 'visible', configurable: true }); document.dispatchEvent(new Event('visibilitychange')); }, oui);
  const image = () => p.evaluate(() => __safari.M.rendu.info.render.frame);
  await cache(true); await dors(300); const i0 = await image(); await dors(900); const i1 = await image();
  await cache(false); await dors(900); const i2 = await image();
  ok(i1 === i0 && i2 > i1, `onglet caché : la boucle s'arrête (${i1 - i0} image) puis reprend (${i2 - i1} images)`);
  // --- derrière un menu, une image sur deux
  await p.goto(URL0 + 'index.html?age=4&q=2'); await pret(p); await attend(p, () => __safari.M.complet); await dors(500);      // les portraits de l'album se dessinent pendant le chargement : ils ne comptent pas
  const mes = () => p.evaluate(() => new Promise(fin => { const f0 = __safari.M.rendu.info.render.frame; let n = 0; const t = () => { if (++n < 40) requestAnimationFrame(t); else fin((__safari.M.rendu.info.render.frame - f0) / n); }; requestAnimationFrame(t); }));
  const partPlan = await mes(); await clic(p, '.mission:nth-child(1)'); await dors(600); const partJeu = await mes();
  ok(partPlan < .6 && partJeu > .9, `derrière le plan des missions, une image sur deux est rendue (${Math.round(partPlan * 100)} % des battements de l'écran, contre ${Math.round(partJeu * 100)} % en jeu)`);

  // --- l'écran tourne en pleine mission
  await attend(p, () => __safari.etat.attend === 'photo');
  for (const [w, h] of [[820, 1180], [390, 844], [844, 390], [1180, 820]]) {
    await p.setViewportSize({ width: w, height: h }); await dors(1500);
    const v = await voir(p, 'lion');
    ok(v.dans && v.dessus === 'toile' && !v.masque, `l'écran passe à ${w}×${h} en pleine mission : le lion reste visible et touchable (rayon ${Math.round(v.r)} px)`);
    await interface_(p, `rotation ${w}x${h}`);
  }
  await p.context().close();

  // --- contexte WebGL perdu, puis rendu
  p = await ouvrir(b, {}, 'index.html?age=4&q=0&vite&m=1'); await pret(p); await attend(p, () => __safari.etat.attend === 'photo'); await dors(800);
  await p.evaluate(() => { window.__ext = __safari.M.rendu.getContext().getExtension('WEBGL_lose_context'); __ext.loseContext(); });
  await dors(700);
  const f0 = await p.evaluate(() => __safari.M.rendu.info.render.frame); await dors(500);
  ok(await p.isVisible('#perte') && await p.evaluate(() => __safari.M.perdu) && f0 === await p.evaluate(() => __safari.M.rendu.info.render.frame), 'contexte WebGL perdu : un message, la boucle s’arrête');
  await p.screenshot({ path: `${OUT}/limite-contexte-perdu.jpg`, type: 'jpeg', quality: 70 });
  await p.evaluate(() => __ext.restoreContext()); await dors(2500);
  const ap = await p.evaluate(() => ({ perdu: __safari.M.perdu, calls: __safari.infos().calls, tri: __safari.infos().triangles }));
  ok(await p.isHidden('#perte') && !ap.perdu && ap.calls > 10 && ap.tri > 10000, `contexte WebGL rendu : le jeu reprend (${ap.calls} appels de dessin, ${ap.tri} triangles)`);
  v = await toucheAnimal(p, 'lion', 'après le retour du contexte');
  ok(v && await attend(p, () => !__safari.etat.attend, null, 4000).then(() => true, () => false) && p.erreurs.length === 0, 'après le retour du contexte, la photo du lion marche, sans erreur' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.screenshot({ path: `${OUT}/limite-contexte-rendu.jpg`, type: 'jpeg', quality: 70 });
  await p.evaluate(() => __ext.loseContext()); await dors(4600);
  ok(await p.isVisible('#recharge'), 'contexte perdu pour de bon : au bout de 4 s, un bouton « Recharger la page »');
  await interface_(p, 'contexte perdu'); await p.context().close();

  // --- un modèle manque (réseau coupé pendant le chargement)
  p = await ouvrir(b, {}, 'index.html?age=4', c => c.route('**/modeles/zebre.entree.glb.gz', r => r.abort()));
  await attend(p, () => !document.getElementById('reessaie').hidden, null, 60000).catch(() => {});
  ok(await p.isVisible('#reessaie') && await p.isVisible('#chargeRetour') && /pas pu se charger/.test(await p.textContent('#chargeTxt')), 'modèle manquant : un message, « Réessayer » et le retour aux jeux');
  await interface_(p, 'modèle manquant'); await p.screenshot({ path: `${OUT}/limite-modele-manquant.jpg`, type: 'jpeg', quality: 70 }); await p.context().close();

  // --- paquet.js manquant : le jeu marche, pas de paquet annoncé
  p = await ouvrir(b, {}, 'index.html?age=4&q=2&vite&m=1', c => c.route('**/cartes/paquet.js', r => r.abort())); await pret(p);
  p.erreurs.length = 0;
  ok(await joueMission(p, 4, 0, 'sans paquet.js', false) && await p.isHidden('#paquet') && !/paquet/.test(await p.textContent('#finTxt')) && p.erreurs.length === 0, 'paquet.js manquant : la mission se finit, aucun paquet annoncé, aucune erreur' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.context().close();

  // --- sauvegardes abîmées
  for (const brut of ['pas du json {', 'null', '[]', '5', '"texte"', '{"4":null,"7":7}', '{"4":{"faites":"x","album":7},"age":"quatre"}', '{"4":{"faites":[99,-1,"a",0,0,1.5],"album":["dragon","lion",null]},"age":4,"muet":"oui"}']) {
    p = await ouvrir(b, {}, 'index.html?q=2&vite', c => c.addInitScript(v => { if (!sessionStorage.getItem('fait')) { localStorage.setItem('safari-3d', v); sessionStorage.setItem('fait', '1'); } }, brut));
    await pret(p).catch(() => {});
    let bien = p.erreurs.length === 0;
    try {
      if ((await etat(p)).ecran === 'accueil') await clic(p, '.age[data-age="4"]');
      await attend(p, () => document.body.dataset.ecran === 'plan', null, 5000);
      await clic(p, '.mission:nth-child(1)'); bien = bien && await joueEtape(p, 4, 0, 0, `sauvegarde ${brut.slice(0, 14)}`, false);
      const s = await p.evaluate(() => JSON.parse(localStorage.getItem('safari-3d')));
      bien = bien && s && s[4] && Array.isArray(s[4].album) && s[4].album.includes('lion');
    } catch (err) { bien = false; note(String(err.message).split('\n')[0]); }
    ok(bien && p.erreurs.length === 0, `sauvegarde abîmée ${brut} : le jeu démarre, on joue, la sauvegarde est réparée` + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
    await p.context().close();
  }

  // --- localStorage interdit, puis plein : la partie continue en mémoire, la mission 2 s'ouvre
  for (const [nom, script] of [['interdit', () => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('refusé', 'SecurityError'); } }); }],
    ['plein', () => { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; }]]) {
    p = await ouvrir(b, {}, 'index.html?q=2&vite', c => c.addInitScript(script)); await pret(p);
    await clic(p, '.age[data-age="4"]'); await attend(p, () => document.body.dataset.ecran === 'plan'); await clic(p, '.mission:nth-child(1)');
    const fini = await joueMission(p, 4, 0, `localStorage ${nom}`, false);
    await clic(p, '#finPlan'); await dors(300);
    const L = await p.$$eval('.mission', L => L.map(b => [b.disabled, b.classList.contains('faite')]));
    ok(fini && L[0][1] && !L[1][0] && !L[2][0] && (await p.textContent('#compte')) === '3' && p.erreurs.length === 0, `localStorage ${nom} : la mission 1 est comptée, les autres restent ouvertes, l'album garde ses 3 photos` + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
    await p.context().close();
  }

  // --- rechargement en cours de partie ; son coupé gardé
  p = await ouvrir(b, {}, 'index.html?q=2&vite'); await pret(p);
  await clic(p, '.age[data-age="7"]'); await attend(p, () => document.body.dataset.ecran === 'plan'); await clic(p, '.mission:nth-child(1)');
  await joueMission(p, 7, 0, 'avant rechargement', false); await clic(p, '#finSuite');
  await joueEtape(p, 7, 1, 0, 'avant rechargement', false);
  await clic(p, '#son');
  ok(await p.evaluate(() => !__safari.son.actif && !speechSynthesis.speaking && document.getElementById('son').getAttribute('aria-pressed') === 'false'), 'son coupé : plus de voix ni de sons, le bouton le montre');
  await joueEtape(p, 7, 1, 1, 'son coupé', true);
  await p.reload(); await pret(p);
  const r = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, age: __safari.etat.age, faites: [...document.querySelectorAll('.mission.faite')].length, ouverte: !document.querySelectorAll('.mission')[1].disabled, compte: document.getElementById('compte').textContent, muet: !__safari.son.actif }));
  ok(r.ecran === 'plan' && r.age === 7 && r.faites === 1 && r.ouverte && +r.compte >= 2 && r.muet, `rechargement en pleine mission 2 : on retrouve le plan des 7 ans, la mission 1 réussie, ${r.compte} photos, le son toujours coupé`);
  await clic(p, '.mission:nth-child(2)'); ok(await joueEtape(p, 7, 1, 0, 'après rechargement', false), 'après rechargement, la mission 2 se rejoue');
  await clic(p, '#versPlan'); await clic(p, '#changerAge'); ok((await etat(p)).ecran === 'accueil', '« Changer d’âge » ramène à l’accueil');
  ok(p.erreurs.length === 0, 'rechargement : aucune erreur' + (p.erreurs.length ? ' — ' + p.erreurs[0] : '')); await p.context().close();

  // --- mouvement réduit : trajets courts, pas de neige, pas d'animation d'interface qui dure
  p = await ouvrir(b, { reducedMotion: 'reduce' }, 'index.html?age=4&q=2&m=7'); await pret(p); await attend(p, () => __safari.etat.attend === 'photo');
  await p.evaluate(() => { let n = 0; const f = () => { if (__safari.M.enRoute) window.__images = ++n; requestAnimationFrame(f); }; window.__images = 0; f(); });      // le jeu avance de 0,05 s au plus par image : un trajet d'une seconde tient en une vingtaine d'images quand la machine est lente
  const t0 = Date.now(); await clic(p, '#milieux button[data-k="2"]'); await attend(p, () => __safari.M.lieuIci === 2 && !__safari.M.enRoute, null, 20000);
  const duree = (Date.now() - t0) / 1000, images = await p.evaluate(() => __images);
  const anim = await p.evaluate(() => [...document.querySelectorAll('#jeu *, #haut *')].filter(e => { const s = getComputedStyle(e); return s.animationName !== 'none' && parseFloat(s.animationDuration) > .05; }).length);
  ok((duree < 6 || images <= 30) && anim === 0, `mouvement réduit : la jeep arrive en ${duree.toFixed(1)} s (${images} images) sans long travelling, aucune animation d'interface qui dure`);
  ok(await joueEtape(p, 4, 6, 0, 'mouvement réduit', true), 'mouvement réduit : la mission se joue'); await p.context().close();

  // --- sans voix ni son du tout (navigateur sans speechSynthesis ni AudioContext)
  p = await ouvrir(b, {}, 'index.html?age=4&q=2&vite&m=2', c => c.addInitScript(() => { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = undefined; window.webkitAudioContext = undefined; }));
  await pret(p);
  ok(await joueMission(p, 4, 1, 'sans voix ni son', true) && p.erreurs.length === 0, 'navigateur sans voix ni son : « Qui fait ce cri ? » se joue quand même avec les indices écrits' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.context().close();
}

// ------------------------------------------------------------------ les gros plans : les 16 animaux, à chaque taille d'écran
async function grosPlans(b) {
  for (const [w, h] of TAILLES) {
    const p = await ouvrir(b, { viewport: { width: w, height: h } }, 'index.html?age=7&q=2&vite&tout&m=3'); await pret(p);
    await attend(p, () => __safari.etat.attend === 'choix' && !__safari.M.enRoute); await dors(500);
    const pb = [];
    for (const a of ANIMAUX) {
      await p.evaluate(id => { const s = __safari; s.Monde.zoomSur(null); s.Monde.allerA(s.A[id].milieu, true); s.Monde.zoomSur(id); }, a.id);
      let v = await voir(p, a.id);
      for (let k = 0; k < 30; k++) { await dors(250); const u = await voir(p, a.id); const d = Math.hypot(u.x - v.x, u.y - v.y); v = u; if (d < 2) break; }
      const z = await p.evaluate(() => { const R = id => { const e = document.getElementById(id); return e.hidden ? null : e.getBoundingClientRect(); }; const c = R('consigne'), x = R('choix'); return { haut: c ? c.bottom : 0, bas: x ? x.top : innerHeight }; });
      const dedans = v.y - v.r * .5 > z.haut - 4 && v.y + v.r * .5 < z.bas + 4 && v.x - v.r * .6 > 0 && v.x + v.r * .6 < w;
      if (!v.devant || v.masque || !dedans || v.solCam < .9 || v.r < 34) pb.push(`${a.id} (rayon ${Math.round(v.r)} px${v.masque ? ', caché par ' + v.masque : ''}${dedans ? '' : `, en (${Math.round(v.x)}, ${Math.round(v.y)}) hors de la zone libre ${Math.round(z.haut)}–${Math.round(z.bas)}`})`);
    }
    ok(!pb.length, `${w}x${h} : les 16 gros plans montrent l'animal en entier, dans la zone libre, sans rien devant${pb.length ? ' — ' + pb.join(' ; ') : ''}`);
    await p.screenshot({ path: `${OUT}/${w}x${h}-gros-plan.jpg`, type: 'jpeg', quality: 70 });
    await p.context().close();
  }
}

// ------------------------------------------------------------------ les chiffres
async function perf(b) {
  const p = await ouvrir(b, {}, 'index.html?age=7&q=0&vite&tout&m=1'); await pret(p);
  const L = [];
  for (let k = 0; k < 4; k++) {
    await p.evaluate(k => __safari.Monde.allerA(k, true), k); await dors(3200);
    const i = await p.evaluate(() => ({ calls: __safari.infos().calls, tri: __safari.infos().triangles, ips: __safari.M.ips, geo: __safari.M.rendu.info.memory.geometries, tex: __safari.M.rendu.info.memory.textures }));
    L.push(i); note(`milieu ${k} : ${i.calls} appels de dessin, ${i.tri} triangles (ombres comprises), ${i.ips} images/s avec le WebGL logiciel`);
  }
  ok(L.every(i => i.calls <= 60 && i.tri <= 200000), `au plus ${Math.max(...L.map(i => i.calls))} appels de dessin et ${Math.max(...L.map(i => i.tri))} triangles par image`);
  await p.goto(URL0 + 'index.html?age=7&vite&tout&m=1'); await pret(p); await dors(9000);
  const n = await p.evaluate(() => ({ niv: __safari.M.niveau, ips: __safari.M.ips }));
  note(`qualité adaptative : sur cette machine sans carte graphique, le jeu est descendu au niveau ${n.niv} (${n.ips} images/s)`);
  await p.context().close();
  const ici = path.join(path.dirname(fileURLToPath(import.meta.url)), '..');
  const poids = d => fs.readdirSync(d, { withFileTypes: true }).reduce((s, f) => s + (f.isDirectory() ? poids(path.join(d, f.name)) : fs.statSync(path.join(d, f.name)).size), 0);
  const tout = poids(ici), jeu = tout - poids(path.join(ici, 'outils'));
  ok(tout < 5e6, `le dossier pèse ${(tout / 1e6).toFixed(2)} Mo (${(jeu / 1e6).toFixed(2)} Mo chargés par le jeu, dont ${(poids(path.join(ici, 'modeles')) / 1e6).toFixed(2)} Mo de modèles)`);
}

// ------------------------------------------------------------------ tout lancer
const t0 = Date.now();
const b = await chromium.launch({ args: ARGS });
if (PARTIES.includes('parcours')) {
  let premier = true;
  for (const T of TAILLES) { await parcours(b, T, premier); premier = false; }
  const parAnimal = {};
  for (const [k, r] of Object.entries(stats)) { const [T, id] = k.split(' '); (parAnimal[T] = parAnimal[T] || []).push([id, r]); }
  for (const [T, L] of Object.entries(parAnimal)) {
    L.sort((a, b) => a[1] - b[1]);
    note(`${T} : plus petites cibles 3D (rayon en px, la zone sensible ajoute 24 px à 7 ans et 44 px à 4 ans) — ${L.slice(0, 4).map(([id, r]) => `${id} ${Math.round(r)}`).join(', ')}`);
    ok(L[0][1] + 24 >= 30, `${T} : aucun animal à toucher n'est trop petit (le plus petit : ${L[0][0]}, zone sensible de ${Math.round(L[0][1] + 24)} px de rayon à 7 ans)`);
  }
}
if (PARTIES.includes('captures')) for (const T of TAILLES) await captures(b, T);
if (PARTIES.includes('grosplans')) await grosPlans(b);
if (PARTIES.includes('limites')) await limites(b);
if (PARTIES.includes('perf')) await perf(b);
await b.close();
console.log(`\n${bons} vérifications réussies, ${fautes} échec(s), en ${Math.round((Date.now() - t0) / 1000)} s. Captures : ${OUT}`);
fs.writeFileSync(path.join(OUT, 'journal.txt'), journal.join('\n') + `\n${bons} OK, ${fautes} échec(s)\n`);
process.exit(fautes ? 1 : 0);
