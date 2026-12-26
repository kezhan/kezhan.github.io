// Mission fusée — l'essai complet : joue vraiment les huit missions d'un âge, de l'accueil jusqu'à la dernière,
// avec une erreur volontaire à chaque sorte d'étape, et vérifie qu'il n'y a ni erreur console, ni débordement.
//   python3 -m http.server 8765   (à la racine du site)
//   node jeu-3d-fusee/outils/essai.js <âge 4|7|9> [largeur] [hauteur] [dossier des captures] [vite] [tactile 0|1]
// Avec tactile = 1, tout se joue au doigt : de vrais touchers (touchstart/touchend, donc de vrais pointer events),
// les boutons de pilotage tenus appuyés (plusieurs doigts à la fois), les curseurs et la capsule glissés au doigt.
// FUSEE_URL change l'adresse, FUSEE_MISSIONS=5,8 ne joue que ces missions (les autres sont ouvertes par ?tout).
const { chromium } = require('playwright');
const fs = require('fs');
const [, , AGE = '4', W = '1180', H = '820', DOS = '', VITE = '2.5', TACTILE = '0'] = process.argv;
const SEULES = (process.env.FUSEE_MISSIONS || '').split(',').filter(Boolean).map(Number);
const URL = (process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/') + `?q=${process.env.FUSEE_Q || 0}&vite=${VITE}` + (SEULES.length ? '&tout' : '') + (process.env.FUSEE_PLUS || '');
const DOIGT = TACTILE === '1', PORTE = AGE === '9' ? '7' : AGE;
// série difficile : les bons réglages des curseurs, par étape [valeur, tolérance]
const REGLAGES = { ronde: [7.7, .05], relais: [9.1, .05], fuite: [11, .1], fixe: [36, 0], monter: [1.5, .05], arrondir: [1.2, .05], dosage: [140, 10], viser: [40, 3] };
const pause = ms => new Promise(r => setTimeout(r, ms));
const soucis = [], notes = [];
const souci = t => { soucis.push(t); console.log('  !! ' + t); };

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const ctx = await nav.newContext({ viewport: { width: +W, height: +H }, hasTouch: TACTILE === '1', reducedMotion: process.env.FUSEE_CALME ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  const cdp = await ctx.newCDPSession(p);
  // les doigts posés sur l'écran : { id: { x, y } } ; chaque changement part comme un vrai événement tactile
  const doigts = new Map();
  const points = () => [...doigts].map(([id, d]) => ({ x: Math.round(d.x), y: Math.round(d.y), id }));
  const pose = async (id, x, y) => { doigts.set(id, { x, y }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: points() }); };
  const bouge = async (id, x, y) => { doigts.set(id, { x, y }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: points() }); };
  const leve = async id => { const d = doigts.get(id); if (!d) return; doigts.delete(id); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: Math.round(d.x), y: Math.round(d.y), id }] }); };   // le point levé, pas ceux qui restent
  const glisse = async (x0, y0, x1, y1, pas = 10, tenir = 0) => { await pose(9, x0, y0); for (let i = 1; i <= pas; i++) { await bouge(9, x0 + (x1 - x0) * i / pas, y0 + (y1 - y0) * i / pas); await pause(30); } if (tenir) await pause(tenir); await leve(9); };
  p.on('console', m => { const t = m.text(); if ((m.type() === 'error' || m.type() === 'warning') && !/ReadPixels|GPU stall/i.test(t)) souci('console ' + m.type() + ' : ' + t); });
  p.on('pageerror', e => souci('erreur de page : ' + e.message + '\n' + e.stack));
  p.on('crash', () => souci('LA PAGE A PLANTÉ'));
  nav.on('disconnected', () => console.log('  (navigateur fermé : ' + new Date().toISOString() + ')'));
  p.on('requestfailed', r => souci('requête ratée : ' + r.url()));
  p.on('request', r => { const u = r.url(); if (!/^http:\/\/localhost|^data:|^blob:|fonts\.(googleapis|gstatic)\.com/.test(u)) souci('requête externe : ' + u); });
  // la série difficile s'ouvre par la seconde porte, avec un joueur d'un bon niveau
  if (AGE === '9') await p.addInitScript(() => { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] })); });
  await p.goto(URL);
  await p.waitForFunction(() => window.__jeu && document.body.dataset.ecran === 'accueil', null, { timeout: 60000 });
  // on compte les paquets de cartes donnés
  await p.evaluate(() => { window.__dons = []; if (window.Paquet) { const d = window.Paquet.donner.bind(window.Paquet); window.Paquet.donner = (a, r) => { window.__dons.push(a + ':' + r); return d(a, r); }; } });
  let nCap = 0;
  const capture = async nom => { if (!DOS) return; fs.mkdirSync(DOS, { recursive: true }); await p.screenshot({ path: `${DOS}/${String(++nCap).padStart(3, '0')}-${nom}.png` }); };
  /** Rien ne dépasse de l'écran : ni la page, ni un bouton visible. */
  const cadre = async ou => {
    const r = await p.evaluate(() => {
      const mal = [], d = document.documentElement;
      if (d.scrollWidth > innerWidth + 1 || d.scrollHeight > innerHeight + 1) mal.push(`page ${d.scrollWidth}x${d.scrollHeight}`);
      for (const e of document.querySelectorAll('button, a, #consigne, #aide, #tableau, #viseur, #glisse, .carte')) {
        if (!e.offsetParent && getComputedStyle(e).position !== 'fixed') continue;
        const b = e.getBoundingClientRect(); if (!b.width || getComputedStyle(e).visibility === 'hidden') continue;
        if (b.left < -1 || b.top < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1) mal.push(`${e.id || e.className || e.tagName} [${Math.round(b.left)},${Math.round(b.top)},${Math.round(b.right)},${Math.round(b.bottom)}]`);
      }
      // au doigt, aucune cible plus petite que 44 px, et le texte d'un bouton ne déborde pas de son bouton
      for (const e of document.querySelectorAll('button, a')) {
        if (!e.offsetParent && getComputedStyle(e).position !== 'fixed') continue;
        const b = e.getBoundingClientRect(); if (!b.width || e.disabled) continue;
        if (Math.min(b.width, b.height) < 43.5) mal.push(`cible trop petite : ${e.id || e.className || e.tagName} ${Math.round(b.width)}×${Math.round(b.height)}`);
        if (!e.classList.contains('faite') && (e.scrollWidth > e.clientWidth + 2 || e.scrollHeight > e.clientHeight + 2)) mal.push(`texte coupé : ${e.id || e.className} « ${e.textContent.trim().slice(0, 30)} »`);
      }
      for (const e of document.querySelectorAll('#consigne, #aide')) { if (e.hidden || !e.offsetParent) continue; const b = e.getBoundingClientRect(); if (b.height > innerHeight * .34) mal.push(`${e.id} trop haute : ${Math.round(b.height)} px sur ${innerHeight}`); }
      // la consigne, l'aide, le tableau de bord et le viseur ne se recouvrent pas ; les boutons du bas non plus
      const boites = ['consigne', 'aide', 'tableau', 'viseur', 'glisse', 'choix', 'pave', 'manette', 'suite'].map(id => document.getElementById(id)).filter(e => e && !e.hidden && e.offsetParent).map(e => ({ id: e.id, b: e.id === 'manette' ? null : e.getBoundingClientRect() }));
      for (const e of document.querySelectorAll('#manette .touche')) boites.push({ id: 'touche ' + e.dataset.k, b: e.getBoundingClientRect() });
      for (let i = 0; i < boites.length; i++) for (let j = i + 1; j < boites.length; j++) { const a = boites[i], c = boites[j]; if (!a.b || !c.b || !a.b.width || !c.b.width || (a.id.startsWith('touche') && c.id.startsWith('touche'))) continue; if (a.b.left < c.b.right - 3 && a.b.right > c.b.left + 3 && a.b.top < c.b.bottom - 3 && a.b.bottom > c.b.top + 3) mal.push(`${a.id} et ${c.id} se recouvrent`); }
      // la consigne ne passe pas sous la barre du haut
      const c = document.getElementById('consigne');
      if (c && !c.hidden && c.offsetParent) { const cb = c.getBoundingClientRect(); for (const e of document.querySelectorAll('#haut > :not(.pousse)')) { if (e.hidden) continue; const b = e.getBoundingClientRect(); if (b.width && cb.left < b.right - 2 && cb.right > b.left + 2 && cb.top < b.bottom - 2 && cb.bottom > b.top + 2) mal.push('consigne sous ' + (e.id || e.tagName)); } }
      return mal;
    });
    if (r.length) souci(`débordement (${ou}) : ` + r.join(' ; '));
  };
  const touche = async (x, y) => { if (TACTILE === '1') await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); };
  /** Un vrai clic (ou un vrai toucher) au milieu de l'élément, là où il est à l'écran ; il doit être celui du dessus. */
  const clic = async sel => {
    const b = await p.evaluate(s => { const e = document.querySelector(s); if (!e) return null; const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, h = document.elementFromPoint(x, y); return { x, y, dessus: !!h && (h === e || e.contains(h)) }; }, sel);
    if (!b) return souci('introuvable : ' + sel);
    if (!b.dessus) souci('recouvert par autre chose : ' + sel);
    await touche(b.x, b.y);
  };
  /** Règle le curseur : au doigt (on glisse le bouton du curseur jusqu'à la valeur), sinon directement. */
  const regle = async (val, tol = 0) => {
    if (!DOIGT) { await p.evaluate(v => { const c = document.getElementById('curseur'); c.value = v; c.dispatchEvent(new Event('input')); }, val); return; }
    for (let essai = 0, dec = 0; essai < (AGE === '9' ? 1 : 6); essai++) {
      const c = await p.evaluate(() => { const c = document.getElementById('curseur'), r = c.getBoundingClientRect(); return { l: r.left, w: r.width, y: r.top + r.height / 2, min: +c.min, max: +c.max, v: +c.value }; });
      if (Math.abs(c.v - val) <= tol) return;
      const T = 20, x = v => c.l + T / 2 + (v - c.min) / (c.max - c.min) * (c.w - T);
      await glisse(x(c.v), c.y, x(val) + dec, c.y, 8);
      await pause(150);
      const v2 = await p.evaluate(() => +document.getElementById('curseur').value);
      dec += (val - v2) / (c.max - c.min) * (c.w - T) * .8;
    }
    // les derniers crans avec les boutons − et +
    for (let k = 0; k < 12 && await vu('#plus'); k++) { const x = await p.evaluate(() => +document.getElementById('curseur').value); if (Math.abs(x - val) <= tol) return; await clic(x < val ? '#plus' : '#moins'); await pause(80); }
    const v = await p.evaluate(() => +document.getElementById('curseur').value);
    if (Math.abs(v - val) > tol) souci(`curseur : impossible d'atteindre ${val} au doigt (reste à ${v})`);
  };
  const vu = sel => p.evaluate(s => { const e = document.querySelector(s); return !!e && !e.hidden && !!e.offsetParent && !e.closest('[hidden]'); }, sel);
  const etat = () => p.evaluate(() => ({ ecran: __jeu.ecran, etape: __jeu.etat.etape, attente: __jeu.etat.attente, erreurs: __jeu.etat.erreurs, aide: !document.getElementById('aide').hidden && !document.getElementById('aide').classList.contains('bien'), aideTxt: document.getElementById('aide').textContent, txt: document.getElementById('texte').textContent }));
  let aides = 0;
  const aideVue = async (quoi, conseil = false) => { await pause(250); const e = await etat(); if (conseil) e.aide = await vu('#aide'); if (e.aide) aides++; if (!e.aide) souci(`pas d'aide après l'erreur volontaire (${quoi})`); else notes.push(`  erreur « ${quoi} » → aide : ${e.aideTxt}`); await capture('aide-' + quoi.replace(/[^a-z0-9]+/gi, '-')); await cadre('aide ' + quoi); };

  await capture('accueil'); await cadre('accueil');
  await clic(`.age[data-age="${PORTE}"]`);
  await p.waitForFunction(() => __jeu.ecran === 'plan');
  await pause(600); await capture('plan'); await cadre('plan');
  const verrou = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.disabled));

  const liste = SEULES.length ? SEULES : AGE === '9' ? [1, 2, 3, 4, 5, 6] : [1, 2, 3, 4, 5, 6, 7, 8];
  if (!SEULES.length && verrou.join() !== liste.map(m => m > 1).join()) souci('plan : au départ, seule la mission 1 devrait être ouverte : ' + verrou);
  let rang = 0;
  for (const m of liste) {
    const t0 = Date.now(); aides = 0; rang++;
    if (SEULES.length) { if (await p.evaluate(() => __jeu.ecran) !== 'plan') { await clic('#finPlan'); await p.waitForFunction(() => __jeu.ecran === 'plan'); await pause(400); } await clic(`#missions li:nth-child(${m}) .mission`); }
    else if (m === 1) await clic('.mission:not([disabled])');
    await p.waitForFunction(n => __jeu.ecran === 'jeu' && __jeu.mission === n - 1, m, { timeout: 20000 });
    console.log(`— ${AGE} ans, mission ${m}`);
    const fautes = new Set(); let etapeVue = '', dernier = Date.now(), tenues = new Set(), consignes = new Set();
    const NOMS = { ArrowUp: 'haut', ArrowDown: 'bas', ArrowLeft: 'gauche', ArrowRight: 'droite', ' ': 'feu', a: 'avance', f: 'frein' };
    const IDS = Object.values(NOMS);
    /** Tient une touche : au clavier, ou un doigt posé sur le bouton de l'écran (et qui y reste). */
    const tiens = async (k, v) => {
      if (!!v === tenues.has(k)) return;
      if (!DOIGT) { if (v) await p.keyboard.down(k); else await p.keyboard.up(k); }
      else if (v) {
        const b = await p.evaluate(n => { const e = document.querySelector(`#manette [data-k="${n}"]`); if (!e) return null; const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, h = document.elementFromPoint(x, y); return { x, y, w: r.width, h: r.height, dessus: h === e }; }, NOMS[k]);
        if (!b) return;
        if (!b.dessus) souci('bouton de pilotage recouvert : ' + NOMS[k]);
        if (Math.min(b.w, b.h) < 44 && faute('petit-' + k)) souci(`bouton de pilotage trop petit pour un doigt : ${NOMS[k]} ${Math.round(b.w)}×${Math.round(b.h)} px`);
        await pose(IDS.indexOf(NOMS[k]) + 1, b.x, b.y);
      } else await leve(IDS.indexOf(NOMS[k]) + 1);
      if (v) tenues.add(k); else tenues.delete(k);
      if (DOIGT) { const t = await p.evaluate(n => __jeu.tenu[n], NOMS[k]); if (!!t !== !!v && !(await p.evaluate(() => document.getElementById('manette').hidden))) souci(`doigt ${v ? 'posé sur' : 'levé de'} « ${NOMS[k]} » mais le jeu dit ${t}`); }
    };
    const faute = k => { if (fautes.has(k)) return false; fautes.add(k); return true; };
    while (true) {
      const e = await etat();
      if (e.ecran === 'fin') break;
      if (e.ecran !== 'jeu') { souci('écran inattendu : ' + e.ecran); break; }
      if (Date.now() - t0 > 600000) { souci(`mission ${m} : bloquée à l'étape « ${e.etape} » (${e.attente})`); await capture('bloque'); break; }
      if (e.txt && !consignes.has(e.txt)) { consignes.add(e.txt); notes.push(`  consigne : ${e.txt}`); }
      if (e.etape !== etapeVue) { etapeVue = e.etape; await pause(e.etape === 'soleil' ? 3200 : 700); await capture(`m${m}-${e.etape || 'debut'}`); await cadre(`m${m} ${e.etape}`); }
      // ---- des réponses à choisir
      if (await vu('#choix .option')) {
        if (await vu('#choix .option[data-ok="1"]:not(.oui)')) {
          if (faute('choix') && await vu('#choix .option[data-ok="0"]:not(.non)')) { await clic('#choix .option[data-ok="0"]:not(.non)'); await aideVue('mauvaise réponse'); await pause(300); }
          await capture(`m${m}-choix`); await cadre(`m${m} choix`);
          await clic('#choix .option[data-ok="1"]');
        }
        await pause(400); continue;
      }
      // ---- le pavé du compte à rebours
      if (e.attente === 'pave') {
        const n = +e.etape.split('-')[1];
        if (n === 10 && faute('pave10')) { await clic('.chiffre[data-n="3"]'); await aideVue('compte : 3 au lieu de 10'); }
        if (n === 6 && faute('pave6')) { await clic('.chiffre[data-n="2"]'); await aideVue('compte : 2 au lieu de 6'); }
        await clic(`.chiffre[data-n="${n}"]`); await p.waitForFunction(k => __jeu.etat.etape !== 'compte-' + k, n, { timeout: 8000 }).catch(() => {}); continue;
      }
      // ---- des curseurs
      if (e.etape === 'panneaux' && await vu('#suite')) {
        if (faute('panneaux')) { await clic('#suite'); await aideVue('panneaux de travers'); await pause(400); continue; }
        await regle(48, 8); await pause(500); await capture(`m${m}-panneaux-bons`); await clic('#suite'); await pause(500); continue;
      }
      if (e.etape === 'distance' && await vu('#suite')) {
        if (faute('distance')) { await clic('#suite'); await aideVue('Lune trop près'); await pause(400); continue; }
        await regle(30, 2); await pause(1500); await capture(`m${m}-distance-30`); await clic('#suite'); await pause(500); continue;
      }
      if (await vu('#bAllumer')) {
        if (faute('poussee')) { await clic('#bAllumer'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 20000 }).catch(() => {}); await aideVue('poussée trop faible'); continue; }
        if (faute('poussee2')) { await regle(250, 0); await clic('#bAllumer'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 20000 }).catch(() => {}); await aideVue('moteurs à fond sans appoint'); continue; }
        await clic('#bAppoint'); await pause(400); await capture(`m${m}-pret`); await clic('#bAllumer'); await pause(800); continue;
      }
      if (await vu('#bLacher')) {
        if (e.etape === 'coiffe') { await clic('#bLacher'); await pause(500); continue; }
        if (faute('lacher')) { await clic('#bLacher'); await aideVue('lâché trop tôt'); }
        if (await p.evaluate(() => __jeu.etat.res <= .08)) { await clic('#bLacher'); await pause(400); } else await pause(150);
        continue;
      }
      if (REGLAGES[e.etape] && await vu('#suite') && await vu('#glisse')) {
        await pause(300);
        if (faute('regle-' + e.etape)) { await clic('#suite'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 40000 }).catch(() => {}); await aideVue('mauvais réglage : ' + e.etape); await capture(`m${m}-${e.etape}-erreur`); await p.waitForFunction(() => !document.getElementById('glisse').hidden && !document.getElementById('suite').hidden, null, { timeout: 40000 }).catch(() => {}); continue; }
        await regle(...REGLAGES[e.etape]); await pause(600); await capture(`m${m}-${e.etape}-regle`); await cadre(`m${m} ${e.etape} réglé`); await clic('#suite'); await pause(1500); await capture(`m${m}-${e.etape}-vol`);
        await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 40000 }).catch(() => {}); if (await p.evaluate(() => document.getElementById('aide').classList.contains('bien')) === false) souci('le bon réglage est refusé : ' + e.etape);
        await pause(300); await capture(`m${m}-${e.etape}-reussi`); await cadre(`m${m} ${e.etape} réussi`);
        await p.waitForFunction(x => __jeu.etat.etape !== x || __jeu.ecran === 'fin', e.etape, { timeout: 40000 }).catch(() => souci('l’étape ne se termine pas : ' + e.etape)); continue;      // sinon on reprendrait l'ancien réglage à l'étape suivante
      }
      if (await vu('#mFreiner')) {
        for (const id of ['mAccelerer', 'mAttendre']) if (faute(id)) { await clic('#' + id); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 40000 }).catch(() => {}); await aideVue(id); await capture(`m${m}-${id}`); await p.waitForFunction(() => document.getElementById('mFreiner') && !document.getElementById('manette').hidden, null, { timeout: 40000 }).catch(() => {}); }
        await clic('#mFreiner'); await pause(1500); continue;
      }
      if (await vu('#v28000')) {
        if (faute('v10000')) { await clic('#v10000'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 30000 }).catch(() => {}); await aideVue('10 000 km/h'); await pause(1500); continue; }
        if (faute('v20000')) { await clic('#v20000'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 30000 }).catch(() => {}); await aideVue('20 000 km/h'); await pause(1500); continue; }
        await clic('#v28000'); await pause(3000); await capture(`m${m}-orbite`); continue;
      }
      // ---- des choses à toucher dans la scène
      if (e.attente === 'cible') {
        const c = await p.evaluate(() => __jeu.cibles());
        const bon = c.find(x => x.bon && x.ou), mauvais = c.find(x => !x.bon && x.ou);
        if (mauvais && faute('cible-' + (e.etape === 'etoile' ? 'etoile' : 'x'))) { await touche(mauvais.ou.x, mauvais.ou.y); await aideVue(`touché ${mauvais.nom} au lieu de ${e.etape}`); await pause(300); continue; }
        if (e.etape === 'terre' && faute('vide')) { await touche(+W * .24, +H * .5); await aideVue('touché le ciel vide'); continue; }
        if (bon) { await touche(bon.ou.x, bon.ou.y); await pause(500); } else await pause(300);
        continue;
      }
      // ---- 4 ans : glisser la capsule devant le rond vert
      if (e.etape === 'glisser') {
        const g = await p.evaluate(() => { const c = __jeu.etat.capsule(), a = __jeu.projette(6.2 + c.d + 1.2, c.e.y, c.e.z), b = __jeu.projette(6.2 + c.d, 0, 0); return { a, b, ecart: Math.hypot(c.e.y, c.e.z) }; });
        if (g.ecart > 1) {
          if (faute('glisse')) { if (DOIGT) await glisse(g.a.x, g.a.y, g.a.x - 60, g.a.y - 120, 6); else { await p.mouse.move(g.a.x, g.a.y); await p.mouse.down(); await p.mouse.move(g.a.x - 60, g.a.y - 120, { steps: 6 }); await p.mouse.up(); } await pause(600); await capture(`m${m}-glisse-ailleurs`); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 40000 }).catch(() => {}); await aideVue('capsule laissée à côté', true); continue; }
          if (DOIGT) { await pose(9, g.a.x, g.a.y); for (let i = 1; i <= 12; i++) { await bouge(9, g.a.x + (g.b.x - g.a.x) * i / 12, g.a.y + (g.b.y - g.a.y) * i / 12); await pause(30); } await pause(1600); await capture(`m${m}-glisse-en-face`); await leve(9); }
          else { await p.mouse.move(g.a.x, g.a.y); await p.mouse.down(); await p.mouse.move(g.b.x, g.b.y, { steps: 12 }); await pause(1600); await capture(`m${m}-glisse-en-face`); await p.mouse.up(); }
        }
        await pause(300); continue;
      }
      // ---- 7 ans : piloter la capsule jusqu'au port, au clavier
      if (e.etape === 'piloter') {
        const c = await p.evaluate(() => { const c = __jeu.etat.capsule(); return { y: c.e.y, z: c.e.z, d: c.d, vd: c.vd, vy: c.vl.y, vz: c.vl.z }; });
        if (!fautes.has('amarrage')) {                       // erreur volontaire : foncer sans s'aligner
          await tiens('a', c.vd < 1.4);
          if (e.aide) { fautes.add('amarrage'); await tiens('a', false); await aideVue('amarrage de travers'); await pause(2500); }
          await pause(80); continue;
        }
        // Par petites poussées dont la durée est choisie ici : le temps de réponse de la machine d'essai ne fausse
        // plus le pilotage. Les boutons de deux axes sont tenus ensemble, puis relâchés chacun à son heure.
        const ecart = Math.hypot(c.y, c.z), veut = (pos, v) => Math.max(-.7, Math.min(.7, -pos * .45)) - v;
        const vVoulue = ecart < .4 ? (c.d > 6 ? 1.3 : .5) : (c.d > 8 ? .4 : 0);
        const coups = [[veut(c.y, c.vy), .8, 'ArrowUp', 'ArrowDown'], [veut(c.z, c.vz), .8, 'ArrowLeft', 'ArrowRight'], [vVoulue - c.vd, .55, 'a', 'f']]
          .filter(([err]) => Math.abs(err) > .07).map(([err, acc, plus, moins]) => ({ k: err > 0 ? plus : moins, ms: Math.min(700, Math.abs(err) / acc * 1000) })).sort((x, y) => x.ms - y.ms);
        for (const c of coups) await tiens(c.k, true);
        let passe = 0; for (const c of coups) { await pause(Math.max(0, c.ms - passe)); passe = Math.max(passe, c.ms); await tiens(c.k, false); }
        if (c.d < 3 && faute('cap-amarrage')) await capture(`m${m}-approche`);
        await pause(50); continue;
      }
      // ---- l'alunissage
      if (e.etape === 'descente') {
        const s = await p.evaluate(() => { const s = __jeu.etat.module(), a = document.querySelector('#l-alt output'); return { x: s.x, y: s.y, vx: s.vx, vy: s.vy, carb: s.carb, h: a ? parseFloat(a.textContent.replace(',', '.')) : s.y }; });
        if (!fautes.has('alunir')) { if (e.aide) { fautes.add('alunir'); await aideVue('alunissage trop rapide'); await pause(3000); } await pause(100); continue; }   // erreur volontaire : ne pas freiner
        if (AGE === '4') { await tiens(' ', s.y < 30); }
        else {
          const vx = Math.max(-3, Math.min(3, -s.x * .22));
          await tiens('ArrowRight', s.vx < vx - .25); await tiens('ArrowLeft', s.vx > vx + .25);
          const vMax = Math.max(1.1, Math.sqrt(2 * 1.7 * Math.max(0, s.h - 1)));
          await tiens(' ', -s.vy > vMax);
          if (s.h < 12 && faute('cap-alunir')) await capture(`m${m}-approche`);
        }
        await pause(40); continue;
      }
      for (const k of [...tenues]) await tiens(k, false);
      if (e.attente === 'suite' && await vu('#suite')) { await clic('#suite'); await pause(300); continue; }
      await pause(200);
    }
    for (const k of [...tenues]) await tiens(k, false);
    await pause(900); await capture(`m${m}-fin`); await cadre(`m${m} fin`);
    const f = await p.evaluate(() => ({ sauve: localStorage.getItem('mission-fusee'), dons: window.__dons.slice(), paquet: !document.getElementById('paquet').hidden, titre: document.getElementById('finTitre').textContent, txt: document.getElementById('finTxt').textContent, erreurs: __jeu.etat.erreurs, ips: __jeu.E.ips, q: __jeu.E.qualite }));
    console.log(`   réussie en ${Math.round((Date.now() - t0) / 1000)} s — erreurs expliquées : ${f.erreurs} — ${f.titre} ${f.txt} — ${f.ips} images/s, qualité ${f.q}`);
    if (!aides) souci(`mission ${m} : aucune erreur volontaire n'a été jouée`);
    if (!(JSON.parse(f.sauve || '{}')[AGE] || []).includes(m - 1)) souci(`mission ${m} : progression non gardée (${f.sauve})`);
    if (f.dons.length !== rang || f.dons[rang - 1] !== `${PORTE}:mission-fusee-${AGE}-${m}`) souci(`mission ${m} : paquets donnés = ${f.dons}`);
    if (SEULES.length) continue;
    if (m < liste.length) await clic('#finSuite'); else { await clic('#finSuite'); await p.waitForFunction(() => __jeu.ecran === 'plan'); await pause(500); await capture('plan-fini'); await cadre('plan fini'); }
  }
  // la progression survit au rechargement, et rejouer une mission ne redonne pas de paquet
  await p.reload(); await p.waitForFunction(() => window.__jeu && document.body.dataset.ecran === 'accueil', null, { timeout: 60000 });
  await clic(`.age[data-age="${PORTE}"]`); await p.waitForFunction(() => __jeu.ecran === 'plan');
  // la série 7 finie ouvre la suivante ; après les erreurs volontaires, la série 9 a pu redescendre : on revient à celle de l'essai
  if (await p.evaluate(() => document.body.dataset.serie) !== AGE) { await pause(500); await clic(AGE === '9' ? '#plusDifficile' : '#plusFacile'); await pause(700); }
  const apres = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.classList.contains('faite') && !b.disabled));
  if (SEULES.length ? liste.some(m => !apres[m - 1]) : apres.some(x => !x)) souci('après rechargement, des missions ne sont plus marquées réussies : ' + apres);
  console.log(notes.join('\n'));
  console.log(soucis.length ? `\n${soucis.length} SOUCI(S)` : `\nTOUT VA BIEN : ${liste.length} missions jouées jusqu’au bout${DOIGT ? ', au doigt' : ''}, aucune erreur console, aucun débordement.`);
  await nav.close();
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
