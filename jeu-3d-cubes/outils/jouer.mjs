// Joue vraiment au jeu dans Chromium (WebGL logiciel) et dit OK (✓) ou ÉCHEC (✗) pour chaque point vérifié.
//
// Pour le lancer : un serveur sert la RACINE du site (le jeu charge ../cartes/paquet.js), puis
//   python3 -m http.server 8803            (depuis la racine du dépôt)
//   node jeu-3d-cubes/outils/jouer.mjs http://localhost:8803/jeu-3d-cubes/ /tmp/captures [mode]
// Sans mode, tout est joué (un quart d'heure environ sans carte graphique). Les modes, un par un :
//   souris   les 10 défis des 4 ans en entier à la souris, la fin, le paquet de cartes, le chantier libre
//   doigt    les 10 défis des 7 ans en entier au doigt, les gestes (glisser, geste vif, gomme)
//   enfant   jouer comme un enfant : appuis répétés très vite, deux doigts, doigt qui glisse hors du plateau, retour à
//            l'accueil en plein défi, rechargement en cours de partie, tous les cubes à compter sont touchables
//   voix     à 4 ans on ne lit pas : consigne, erreurs, bravo et accueil sont dits, et peuvent se réécouter
//   pannes   localStorage interdit, sauvegarde abîmée, pas de voix ni de son, pas de ../cartes/paquet.js, pas de WebGL,
//            carte graphique qui perd sa mémoire (WEBGL_lose_context) puis la retrouve
//   pages    la mise en page des 20 défis (début, erreur, réussite), de l'accueil, de la fin et du chantier libre sur
//            5 écrans : 1180x820, 1024x768, 820x1180, 390x844, 844x390 — cibles tactiles d'au moins 44 px, rien de coupé,
//            rien qui se chevauche, aucune case du plateau sous un bouton, aucune erreur dans la console
//   ecrans   quelques défis joués pour de bon sur 6 écrans, mouvements réduits
//   perf     appels de dessin et triangles (plafonds), dessin à la demande, réglage automatique de la qualité
// Les captures d'écran vont dans le dossier donné ; `pages` y range aussi des planches (planche-*.png) faciles à relire.
import { createRequire } from 'module';
import fs from 'fs';
const { chromium } = createRequire('/usr/lib/node_modules/')('playwright');
const URL0 = process.argv[2] || 'http://localhost:8765/jeu-3d-cubes/', OUT = process.argv[3] || 'captures';
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
let fautes = 0; const note = (ok, m) => { console.log((ok ? '  ✓ ' : '  ✗ ') + m); if (!ok) fautes++; };
const D = await import('../defis.js');

async function ouvrir(b, opts, q = '') {
  const c = await b.newContext(opts), p = await c.newPage(); p.erreurs = [];
  p.on('console', m => { if (m.type() === 'error') p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push(e.message));
  await p.goto(URL0 + q); await p.waitForFunction(() => window.__cubes && window.__cubes.monde.decorCharge !== undefined, null, { timeout: 30000 });
  await p.waitForTimeout(700); p.tactile = !!opts.hasTouch; return p;
}
const taper = async (p, c) => { if (p.tactile) await p.touchscreen.tap(c.x, c.y); else await p.mouse.click(c.x, c.y); };
const poser = async (p, x, z) => { await taper(p, await p.evaluate(([x, z]) => __cubes.monde.ecranCase(x, z), [x, z])); await p.waitForTimeout(p.calme ? 120 : 420); };
const etat = p => p.evaluate(() => { const e = __cubes.etat(); return { rang: e.rang, gagne: e.gagne, essais: e.essais, occupe: e.occupe, type: e.defi && e.defi.type, h: __cubes.monde.hauteurs(), aide: document.querySelector('#aide').textContent, faits: e.garde.faits }; });
/* attend que la caméra ait fini de se placer */
const posee = p => p.waitForFunction(() => { const v = __cubes.monde.vue; return Math.abs(v.dist - v.distC) < 0.05 && Math.abs(v.az - v.azC) < 0.004 && Math.abs(v.el - v.elC) < 0.004 && v.cible.distanceTo(v.cibleC) < 0.02; }, null, { timeout: 15000 });
const clic = async (p, sel) => { if (p.tactile) await p.tap(sel, { force: true }); else await p.click(sel, { force: true }); };   // « force » : le bouton Suivant bat, Playwright attendrait qu'il s'arrête
/* la scène est-elle vraiment dessinée ? on compte les couleurs différentes de la capture du canvas */
async function dessine(p, nom) {
  const buf = await p.locator('#monde').screenshot({ path: `${OUT}/${nom}.png` });
  const n = await p.evaluate(async src => { const i = new Image(); i.src = src; await i.decode(); const c = document.createElement('canvas'); c.width = 160; c.height = 100; const g = c.getContext('2d'); g.drawImage(i, 0, 0, 160, 100); const d = g.getImageData(0, 0, 160, 100).data, s = new Set(); for (let k = 0; k < d.length; k += 4) s.add((d[k] >> 3) + ',' + (d[k + 1] >> 3) + ',' + (d[k + 2] >> 3)); return s.size; }, 'data:image/png;base64,' + buf.toString('base64'));
  return n;
}
async function construire(p, plan, dx = 0, dz = 0) { const h = D.lire(plan); for (let z = 0; z < h.length; z++) for (let x = 0; x < h[0].length; x++) for (let y = 0; y < h[z][x]; y++) await poser(p, x + dx, z + dz); }
async function attendreSuivant(p) { await p.waitForSelector('#suivant:not([hidden])', { timeout: 15000 }); await p.waitForTimeout(p.calme ? 200 : 1900); }

/* joue un défi : une erreur d'abord si `erreur`, puis la réussite */
async function jouer(p, age, i, erreur, capture) {
  const d = D.DEFIS[age][i], bon = D.reponse(d), nom = `${p.prefixe || ''}${age}ans-${String(i + 1).padStart(2, '0')}-${d.type}`;
  await p.waitForTimeout(p.calme ? 400 : 900); await posee(p);
  let e = await etat(p); if (e.rang !== i || e.type !== d.type) { note(false, `${nom} : mauvais défi à l'écran (${e.rang} ${e.type})`); return; }
  if (capture) await p.screenshot({ path: `${OUT}/${nom}.png` });
  if (d.type === 'copie' || d.type === 'vues' || d.type === 'miroir') {
    const dx = d.type === 'miroir' ? D.plateau(d).libreDepuis : 0, plan = d.type === 'miroir' ? d.plan.map(r => r.split('').reverse().join('')) : d.plan;
    if (erreur) {
      await poser(p, dx + (d.type === 'copie' ? 2 : 0), 2); await poser(p, dx + (d.type === 'copie' ? 2 : 0), 2); await clic(p, '#verifier'); await p.waitForTimeout(500); e = await etat(p);
      const diff = await p.evaluate(() => ({ cubes: __cubes.monde.scene.children[7] ? 0 : 0, marques: document.querySelectorAll('.vue .manque, .vue .trop').length }));
      note(!e.gagne && e.essais === 1 && /manque|trop|Presque|Pas encore|nombre de cubes/.test(e.aide), `${nom} : erreur montrée sans punition (« ${e.aide.slice(0, 60)}… »${d.type === 'vues' ? ', ' + diff.marques + ' cases marquées' : ''})`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      await clic(p, '#annuler'); await p.waitForTimeout(250); await clic(p, '#annuler'); await p.waitForTimeout(250);
      e = await etat(p); note(D.total(e.h) === (d.type === 'miroir' ? D.total(D.lire(d.plan)) : 0), `${nom} : annuler retire les cubes`);
    }
    await construire(p, plan, dx, 0);
    if (!(age === 4 && d.type === 'copie')) await clic(p, '#verifier'); else await p.waitForTimeout(700);
  } else if (d.type === 'compte' || d.type === 'caches' || d.type === 'ombre') {
    if (d.type === 'compte') { const c = await p.evaluate(() => __cubes.monde.ecranCube(__cubes.monde.cubes()[0])); await taper(p, c); await p.waitForTimeout(300); note(await p.evaluate(() => __cubes.monde.cubes().some(c => c.userData.marque)), `${nom} : toucher un cube le numérote`); }
    if (erreur) {
      await clic(p, `.rep[data-k="${(bon + 1) % d.choix.length}"]`); await p.waitForTimeout(d.type === 'caches' ? 1500 : 900); e = await etat(p);
      note(!e.gagne && e.essais === 1, `${nom} : mauvaise réponse, on peut rejouer (« ${e.aide.slice(0, 60)}… »)`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      if (d.type === 'caches') await p.waitForFunction(() => !__cubes.etat().occupe, null, { timeout: 9000 });
    }
    await clic(p, `.rep[data-k="${bon}"]`);
  } else if (d.type === 'solide' || d.type === 'objet' || d.type === 'patron') {
    const n = (d.choix || d.patrons).length;
    if (erreur) {
      await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), (bon + 1) % n)); await p.waitForFunction(() => __cubes.etat().essais === 1, null, { timeout: 15000 }).catch(() => {}); await p.waitForTimeout(500); e = await etat(p);
      note(!e.gagne && e.essais === 1, `${nom} : mauvais choix, on peut rejouer (« ${e.aide.slice(0, 60)}… »)`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      await p.waitForFunction(() => !__cubes.etat().occupe, null, { timeout: 12000 }); await p.waitForTimeout(300);
    }
    await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), bon));
    if (d.type === 'patron') {
      await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 30000 });
      const pos = await p.evaluate(k => __cubes.monde.etatPatron(k), bon), cles = new Set(pos.monde.map(v => v.map(c => Math.round(c * 20)).join(',')));
      note(pos.plie === 1 && cles.size === 6, `${nom} : le patron plié a bien 6 faces à 6 endroits différents`);
    }
  }
  await p.waitForTimeout(600); e = await etat(p);
  note(e.gagne && e.faits[age].includes(d.id), `${nom} : réussi${erreur ? ' après une erreur' : ''}`);
  await attendreSuivant(p);
  if (capture) await p.screenshot({ path: `${OUT}/${nom}-reussi.png` });
  await clic(p, '#suivant');
}

const b = await chromium.launch({ args: ARGS });
const mode = process.argv[4] || 'tout';

if (mode === 'tout' || mode === 'souris') {
  console.log('\n— 4 ans, tablette 1180 x 820, à la souris —');
  const p = await ouvrir(b, { viewport: { width: 1180, height: 820 } });
  note((await dessine(p, 'titre-1180')) > 60, 'la scène de l’accueil est dessinée (pas un écran noir)');
  await p.screenshot({ path: `${OUT}/accueil-1180.png` });
  await p.click('.age[data-age="4"]');
  for (let i = 0; i < 10; i++) await jouer(p, 4, i, [0, 1, 2, 4].includes(i), true);
  await p.waitForTimeout(1500);
  const fin = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, lien: document.querySelector('#paquet').getAttribute('href'), album: localStorage.getItem('cartes-album-4') }));
  note(fin.ecran === 'fin' && fin.paquet && /cartes\/index\.html\?age=4/.test(fin.lien || ''), `série finie : paquet de cartes donné (${fin.lien}) — album : ${fin.album}`);
  await p.screenshot({ path: `${OUT}/fin-4ans.png` });
  await p.reload(); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined); await p.click('.age[data-age="4"]'); await p.waitForTimeout(600);
  const fin2 = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, album: JSON.parse(localStorage.getItem('cartes-album-4')).paquets }));
  note(fin2.ecran === 'fin' && !fin2.paquet && fin2.album === 1, 'revenir sur la série finie ne redonne pas de paquet (1 seul dans l’album)');
  // chantier libre gardé
  await p.click('#changer'); await p.click('#libre'); await p.waitForTimeout(900); await posee(p);
  await poser(p, 2, 2); await poser(p, 2, 2); await poser(p, 3, 2); await p.click('#palette button[data-c="2"]'); await poser(p, 3, 3);
  // clic droit : retire ; gomme : retire
  await p.mouse.click(...Object.values(await p.evaluate(() => __cubes.monde.ecranCase(3, 3))), { button: 'right' }); await p.waitForTimeout(300);
  let e = await etat(p); note(D.total(e.h) === 3, 'chantier libre : 3 cubes posés, le clic droit en retire un');
  await p.screenshot({ path: `${OUT}/libre.png` });
  await p.reload(); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined); await p.click('#libre'); await p.waitForTimeout(800); await posee(p);
  e = await etat(p); note(D.total(e.h) === 3 && e.h[2][2] === 2, 'chantier libre : la construction est retrouvée après rechargement');
  // glisser à côté du plateau fait tourner la vue ; un geste sur le plateau garde le fantôme
  const az0 = await p.evaluate(() => __cubes.monde.vue.azC); await p.mouse.move(60, 300); await p.mouse.down(); await p.mouse.move(260, 300, { steps: 6 }); await p.mouse.up(); await posee(p);
  note(Math.abs(await p.evaluate(() => __cubes.monde.vue.azC) - az0) > 1, 'glisser à côté du plateau fait tourner la vue');
  await p.keyboard.press('ArrowRight'); await p.waitForTimeout(300); await posee(p); await poser(p, 0, 0); e = await etat(p); note(e.h[0][0] === 1, 'après rotation, le cube tombe encore sur la case visée');
  // onglet caché : la boucle s'arrête
  const n0 = await p.evaluate(() => { Object.defineProperty(document, 'hidden', { value: true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); return __cubes.monde.images; });
  await p.waitForTimeout(700); const n1 = await p.evaluate(() => __cubes.monde.images);
  const n2 = await p.evaluate(async () => { Object.defineProperty(document, 'hidden', { value: false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); await new Promise(r => setTimeout(r, 500)); return __cubes.monde.images; });
  note(n1 - n0 <= 1 && n2 > n1, `onglet caché : le dessin s’arrête (${n1 - n0} image), puis reprend (${n2 - n1} images)`);
  note(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.context().close();
}
if (mode === 'tout' || mode === 'doigt') {
  console.log('\n— 7 ans, tablette 1024 x 600, au doigt —');
  const p = await ouvrir(b, { viewport: { width: 1024, height: 600 }, hasTouch: true, isMobile: true });
  await p.tap('.age[data-age="7"]');
  for (let i = 0; i < 10; i++) await jouer(p, 7, i, [0, 1, 2, 3, 5].includes(i), true);
  await p.waitForTimeout(1500);
  const fin = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, lien: document.querySelector('#paquet').getAttribute('href') }));
  note(fin.ecran === 'fin' && fin.paquet && /age=7/.test(fin.lien || ''), `série des 7 ans finie : paquet donné (${fin.lien})`);
  await p.screenshot({ path: `${OUT}/fin-7ans.png` });
  // au doigt : glisser lentement sur le plateau déplace le fantôme, on lâche pour poser ; un geste vif tourne
  await p.tap('#changer'); await p.tap('#libre'); await p.waitForTimeout(900); await posee(p);
  const a = await p.evaluate(() => __cubes.monde.ecranCase(1, 4)), c2 = await p.evaluate(() => __cubes.monde.ecranCase(4, 4));
  const cdp = await p.context().newCDPSession(p), touche = (type, x, y) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x, y }] });
  await touche('touchStart', a.x, a.y); await p.waitForTimeout(250); for (let k = 1; k <= 8; k++) { await touche('touchMove', a.x + (c2.x - a.x) * k / 8, a.y + (c2.y - a.y) * k / 8); await p.waitForTimeout(40); }
  await p.waitForTimeout(100); await p.screenshot({ path: `${OUT}/doigt-fantome.png` }); await touche('touchEnd'); await p.waitForTimeout(500);
  let e = await etat(p); note(e.h[4][4] === 1 && e.h[4][1] === 0, 'au doigt : on glisse le fantôme, le cube tombe là où on lâche');
  const az0 = await p.evaluate(() => __cubes.monde.vue.azC);
  // le geste vif : des événements de pointeur envoyés d'un coup dans la page (par le protocole, les allers-retours sont trop lents pour un « geste vif »)
  await p.evaluate(([x, y]) => { const c = document.querySelector('#monde'), ev = (t, dx) => c.dispatchEvent(new PointerEvent(t, { pointerId: 77, pointerType: 'touch', clientX: x + dx, clientY: y, bubbles: true, isPrimary: true })); ev('pointerdown', 0); for (let k = 1; k <= 4; k++) ev('pointermove', 40 * k); ev('pointerup', 160); }, [a.x, a.y]); await posee(p);
  e = await etat(p); note(Math.abs(await p.evaluate(() => __cubes.monde.vue.azC) - az0) > 0.5 && D.total(e.h) === 1, 'au doigt : un geste vif fait tourner le plateau sans poser de cube');
  await p.tap('#gomme'); await poser(p, 4, 4); e = await etat(p); note(D.total(e.h) === 0, 'la gomme enlève le cube touché');
  note(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.context().close();
}
/* ───────── la mise en page : rien de coupé, rien qui se chevauche, des cibles d'au moins 44 px ───────── */
async function miseEnPage(p, nom, capture = true) {
  const r = await p.evaluate(() => {
    const m = __cubes.monde, W = innerWidth, H = innerHeight, out = [];
    const vis = n => { const q = n.getBoundingClientRect(), s = getComputedStyle(n); return q.width > 0 && q.height > 0 && s.visibility !== 'hidden' && !n.closest('[hidden]'); };
    const touchable = n => { for (let e = n; e && e !== document.body; e = e.parentElement) if (getComputedStyle(e).pointerEvents === 'none' && e !== document.querySelector('main') && e.id !== 'progres') return false; return getComputedStyle(n).pointerEvents !== 'none'; };
    const nomme = n => (n.id ? '#' + n.id : (typeof n.className === 'string' && n.className ? '.' + n.className.split(' ')[0] : n.tagName.toLowerCase())) + (n.dataset.k !== undefined ? '[' + n.dataset.k + ']' : '') + (n.dataset.rang !== undefined ? '[défi ' + (+n.dataset.rang + 1) + ']' : '') + (n.dataset.c !== undefined ? '[couleur ' + n.dataset.c + ']' : '');
    document.querySelectorAll('button, a').forEach(n => {
      if (!vis(n)) return; const q = n.getBoundingClientRect();
      if (touchable(n) && !n.disabled && (q.width < 43.5 || q.height < 43.5)) out.push(`cible trop petite ${nomme(n)} ${Math.round(q.width)}x${Math.round(q.height)}`);
      if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push(`hors de l’écran ${nomme(n)}`);
    });
    // un bloc dont le contenu dépasse est un texte ou un dessin coupé (6 px de tolérance : l'interligne serré de la police)
    document.querySelectorAll('#panneau, #consigne, #contenu, #aide, .voile, #num, .rep, .vue, .age, .grand, .choix a, .choix button, .picto').forEach(n => { if (vis(n) && (n.scrollHeight > n.clientHeight + 6 || n.scrollWidth > n.clientWidth + 2)) out.push(`contenu coupé ${nomme(n)} ${n.scrollWidth}x${n.scrollHeight} dans ${n.clientWidth}x${n.clientHeight}`); });
    document.querySelectorAll('#contenu svg, #contenu .rep, #contenu .vue, .entete, #consigne, #aide, .actions').forEach(n => { if (!vis(n)) return; const q = n.getBoundingClientRect(), c = n.closest('#panneau').getBoundingClientRect(); if (q.left < c.left - 1 || q.right > c.right + 1 || q.top < c.top - 1 || q.bottom > c.bottom + 1) out.push(`sort du panneau ${nomme(n)}`); });
    const endormi = !document.querySelector('#endormi').hidden;      // ce voile-là recouvre tout exprès : on ne relit que lui
    const blocs = [...document.querySelectorAll(endormi ? '#endormi, #endormi > *' : '#barre > *, #progres li, #outils button, #palette, #panneau, .voile, #consigne, #contenu, #aide, .actions, .entete')].filter(vis).map(n => ({ n, q: n.getBoundingClientRect() }));
    for (let i = 0; i < blocs.length; i++) for (let j = i + 1; j < blocs.length; j++) { const a = blocs[i], c = blocs[j]; if (a.n.contains(c.n) || c.n.contains(a.n)) continue; const ox = Math.min(a.q.right, c.q.right) - Math.max(a.q.left, c.q.left), oy = Math.min(a.q.bottom, c.q.bottom) - Math.max(a.q.top, c.q.top); if (ox > 1.5 && oy > 1.5) out.push(`chevauchement ${nomme(a.n)} / ${nomme(c.n)} (${Math.round(ox)}x${Math.round(oy)})`); }
    // chaque case du plateau, et chaque objet à toucher, doit être sous le doigt : pas sous un bouton ni sous le panneau
    if (document.body.dataset.ecran === 'jeu' && !endormi) {
      const sous = e => { const el = document.elementFromPoint(e.x, e.y); return el && el.id === 'monde' ? null : (el ? nomme(el) : 'hors écran'); }, gene = [];
      if (document.body.dataset.outils === 'chantier') { const hh = m.hauteurs(), d = __cubes.etat().defi, x0 = d && d.type === 'miroir' ? hh[0].length / 2 : 0; for (let z = 0; z < hh.length; z++) for (let x = x0; x < hh[0].length; x++) { const s = sous(m.ecranCase(x, z)); if (s) gene.push(`case ${x},${z} sous ${s}`); } }
      m.choses().forEach((g, i) => { if (g.userData.choix === undefined) return; const s = sous(m.ecranChoix(i)); if (s) gene.push(`choix ${i + 1} sous ${s}`); });
      m.cubes().forEach((c, i) => { if (!c.userData.touchable) return; const s = sous(m.ecranCube(c)); if (s) gene.push(`cube ${i + 1} sous ${s}`); });
      if (gene.length) out.push('à toucher mais caché : ' + gene.slice(0, 6).join(', '));
    }
    return out;
  });
  if (capture) await p.screenshot({ path: `${OUT}/${nom}.png` });
  return r.map(x => nom + ' : ' + x);
}
const GARDE = (faits4 = [], faits7 = []) => JSON.stringify({ son: true, faits: { 4: faits4, 7: faits7 }, series: { 4: 0, 7: 0 }, libre: null });
const pret = p => p.waitForFunction(() => window.__cubes && window.__cubes.monde.decorCharge !== undefined, null, { timeout: 60000 });
const ECRANS5 = [['1180x820', 1180, 820], ['1024x768', 1024, 768], ['820x1180', 820, 1180], ['390x844', 390, 844], ['844x390', 844, 390]];

if (mode === 'tout' || mode === 'pages') {
  console.log('\n— mise en page : les 20 défis, l’accueil, la fin et le chantier libre sur 5 écrans —');
  for (const [t, w, h] of ECRANS5.filter(e => !process.argv[5] || process.argv[5].split(',').includes(e[0]))) {
    const p = await ouvrir(b, { viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' }); p.calme = true; const soucis = [], planches = {};
    const vu = async (nom, planche) => { soucis.push(...await miseEnPage(p, `page-${t}-${nom}`)); (planches[planche] = planches[planche] || []).push(`page-${t}-${nom}.png`); };
    await p.waitForTimeout(500); await vu('accueil', 'divers');
    for (const age of [4, 7]) for (let i = 0; i < 10; i++) {
      const d = D.DEFIS[age][i], nom = `${age}ans-${String(i + 1).padStart(2, '0')}-${d.type}`, bon = D.reponse(d), n = (d.choix || d.patrons || []).length, pl = D.plateau(d);
      await p.evaluate(([a, k]) => __cubes.aller(a, k), [age, i]); await p.waitForTimeout(500); await posee(p); await vu(nom + '-1', age + 'ans-debut');
      if (['copie', 'vues', 'miroir'].includes(d.type)) {
        await p.evaluate(x => { const m = __cubes.monde; [2, 2, 2, 0].forEach(z => m.poser(x, z, { sansAnim: true })); }, pl.W - 1); await clic(p, '#verifier'); if (d.type !== 'vues') { await p.waitForTimeout(350); await vu(nom + '-2-erreur-a', age + 'ans-erreur'); await clic(p, '#verifier'); } await p.waitForTimeout(350); await vu(nom + '-2-erreur', age + 'ans-erreur');
        await p.evaluate(x => { const m = __cubes.monde; [2, 2, 2, 0].forEach(z => m.retirer(x, z, { sansAnim: true, muet: true })); }, pl.W - 1);
        const dx = d.type === 'miroir' ? pl.libreDepuis : 0, plan = D.lire(d.type === 'miroir' ? d.plan.map(r => r.split('').reverse().join('')) : d.plan);
        await p.evaluate(([plan, dx]) => plan.forEach((r, z) => r.forEach((k, x) => { for (let y = 0; y < k; y++) __cubes.monde.poser(x + dx, z, { sansAnim: true }); })), [plan, dx]); await clic(p, '#verifier');
      } else if (['compte', 'caches', 'ombre'].includes(d.type)) {
        await clic(p, `.rep[data-k="${(bon + 1) % n}"]`); await p.waitForTimeout(1300); await vu(nom + '-2-erreur', age + 'ans-erreur'); await clic(p, `.rep[data-k="${bon}"]`);
      } else {
        await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), (bon + 1) % n)); await p.waitForFunction(() => __cubes.etat().essais === 1, null, { timeout: 20000 }).catch(() => soucis.push(nom + ' : le mauvais choix n’a pas été pris en compte'));
        await p.waitForTimeout(250); await vu(nom + '-2-erreur', age + 'ans-erreur'); await p.waitForFunction(() => !__cubes.etat().occupe, null, { timeout: 15000 }); await p.waitForTimeout(200);
        await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), bon));
      }
      await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 30000 }).catch(() => soucis.push(nom + ' : défi non réussi'));
      await p.waitForSelector('#suivant:not([hidden])', { timeout: 15000 }).catch(() => soucis.push(nom + ' : pas de bouton Suivant')); await p.waitForTimeout(700); await vu(nom + '-3-reussi', age + 'ans-reussi');
      if (i === 9) { await clic(p, '#suivant'); await p.waitForTimeout(900); await vu(`${age}ans-fin`, 'divers'); }
    }
    await clic(p, '#changer'); await clic(p, '#libre'); await p.waitForTimeout(600); await posee(p); await vu('libre-vide', 'divers');
    await p.evaluate(() => { for (let z = 0; z < 6; z++) for (let x = 0; x < 6; x++) for (let y = 0; y < ((x * 7 + z * 3) % 7); y++) __cubes.monde.poser(x, z, { coul: (x + z + y) % 6, sansAnim: true }); }); await p.waitForTimeout(600); await vu('libre-plein', 'divers');
    await p.evaluate(() => { document.querySelector('#endormi').hidden = false; }); await p.waitForTimeout(200); await vu('endormi', 'divers'); await p.evaluate(() => { document.querySelector('#endormi').hidden = true; });
    note(soucis.length === 0, `${t} : 64 écrans relus, rien de coupé, rien qui se chevauche, cibles ≥ 44 px, plateau jamais sous un bouton` + (soucis.length ? ` — ${soucis.length} souci(s) :\n      ` + soucis.slice(0, 25).join('\n      ') : ''));
    note(p.erreurs.length === 0, `${t} : aucune erreur dans la console sur les 20 défis` + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
    // des planches de vignettes, pour relire d'un coup d'œil
    for (const [nom, liste] of Object.entries(planches)) {
      const col = w > h ? (liste.length > 6 ? 4 : 3) : (w < 500 ? 7 : 5), ech = Math.min(1, (w > h ? 2400 : 2200) / (col * w));
      await p.setViewportSize({ width: Math.ceil(col * w * ech), height: Math.ceil(Math.ceil(liste.length / col) * h * ech) });
      await p.setContent(`<body style="margin:0;display:flex;flex-wrap:wrap;background:#222">${liste.map(f => `<img src="data:image/png;base64,${fs.readFileSync(`${OUT}/${f}`).toString('base64')}" style="width:${Math.floor(w * ech)}px;height:${Math.floor(h * ech)}px">`).join('')}</body>`);
      await p.waitForTimeout(300); await p.screenshot({ path: `${OUT}/planche-${t}-${nom}.png` });
    }
    await p.context().close();
  }
}

if (mode === 'tout' || mode === 'enfant') {
  console.log('\n— jouer comme un enfant : appuis répétés, deux doigts, doigt qui glisse, retour à l’accueil, rechargement —');
  const p = await ouvrir(b, { viewport: { width: 1024, height: 768 }, hasTouch: true }); p.prefixe = 'enfant-';
  const doigts = (x, y, suite) => p.evaluate(([x, y, suite]) => { const c = document.querySelector('#monde'); suite.forEach(([t, id, dx, dy]) => c.dispatchEvent(new PointerEvent(t, { pointerId: id, pointerType: 'touch', clientX: x + dx, clientY: y + dy, bubbles: true, isPrimary: id === 1 }))); }, [x, y, suite]);
  await p.tap('.age[data-age="4"]'); await p.waitForTimeout(900); await posee(p);
  // 1. douze appuis très rapides sur la même case
  let c; for (let k = 0; k < 12; k++) { c = await p.evaluate(() => __cubes.monde.ecranCase(2, 0)); await p.touchscreen.tap(c.x, c.y); } await p.waitForTimeout(900);
  let e = await etat(p); note(e.h[0][2] === 3 && D.total(e.h) === 3 && /assez haute/.test(e.aide), `12 appuis très rapides sur le haut d’une tour : elle s’arrête à 3 cubes et le dit (« ${e.aide} »)`);
  for (let k = 0; k < 8; k++) await p.evaluate(() => document.querySelector('#annuler').click()); await p.waitForTimeout(500); e = await etat(p); note(D.total(e.h) === 0, '8 appuis sur « annuler » d’affilée : plateau vide, sans erreur');
  // 2. deux doigts : on tourne, on ne pose rien
  c = await p.evaluate(() => __cubes.monde.ecranCase(1, 1)); await doigts(c.x, c.y, [['pointerdown', 1, 0, 0], ['pointerdown', 2, 60, 10], ['pointermove', 1, 8, 0], ['pointermove', 2, 70, 12], ['pointerup', 2, 70, 12], ['pointerup', 1, 8, 0]]); await p.waitForTimeout(600);
  e = await etat(p); note(D.total(e.h) === 0, 'deux doigts posés sur le plateau : aucun cube ne tombe');
  // 3. le doigt glisse lentement hors du plateau, jusque sur le panneau : rien n'est posé
  c = await p.evaluate(() => __cubes.monde.ecranCase(2, 2)); await doigts(c.x, c.y, [['pointerdown', 1, 0, 0]]); await p.waitForTimeout(320);
  for (let k = 1; k <= 6; k++) { await doigts(c.x, c.y, [['pointermove', 1, k * 90, k * 40]]); await p.waitForTimeout(40); } await doigts(c.x, c.y, [['pointerup', 1, 540, 240]]); await p.waitForTimeout(600);
  e = await etat(p); note(D.total(e.h) === 0, 'le doigt glisse hors du plateau puis se lève : aucun cube posé');
  // 4. retour à l'accueil en plein défi, puis on revient : même défi, plateau vide
  await poser(p, 0, 0); await p.tap('#maison'); await p.waitForTimeout(500); note(await p.evaluate(() => document.body.dataset.ecran === 'titre' && !document.querySelector('#accueil').hidden && document.querySelector('#panneau').hidden), 'retour à l’accueil en plein défi : l’accueil revient');
  await p.tap('.age[data-age="4"]'); await p.waitForTimeout(800); await posee(p); e = await etat(p); note(e.rang === 0 && D.total(e.h) === 0 && !e.gagne, 'on revient : le même défi recommence, plateau vide');
  // 5. rechargement en cours de défi : rien n'est cassé, on reprend au même défi
  await poser(p, 0, 0); await p.reload(); await pret(p); await p.waitForTimeout(500); await p.tap('.age[data-age="4"]'); await p.waitForTimeout(800); await posee(p); e = await etat(p);
  note(e.rang === 0 && D.total(e.h) === 0 && p.erreurs.length === 0, 'rechargement en plein défi : on reprend au même défi, sans erreur');
  // 6. réussir, puis revenir à l'accueil AVANT que le bâtiment soit posé : il est quand même dans la ville
  await poser(p, 0, 1); await poser(p, 1, 1); await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 8000 }).catch(() => {}); await p.tap('#maison'); await p.waitForTimeout(2600);
  note(await p.evaluate(() => __cubes.monde.nbBatiments() === 1 && __cubes.etat().garde.faits[4].length === 1 && document.body.dataset.ecran === 'titre'), 'réussite puis accueil tout de suite : le bâtiment est dans la ville, le défi est compté');
  // 7. compter : chaque cube se touche depuis la vue de départ (aucun n'est caché), deux appuis rapides ne le décalent pas
  for (const i of [1, 5]) {
    await p.evaluate(k => __cubes.aller(4, k), i); await p.waitForTimeout(900); await posee(p);
    // pour chaque cube, on cherche un point de l'écran où c'est bien lui qu'on voit (le milieu d'une de ses faces), puis on appuie
    const nb = await p.evaluate(() => __cubes.monde.cubes().length);
    for (let k = 0; k < nb; k++) {
      const pts = await p.evaluate(k => { const m = __cubes.monde, c = m.cubes()[k], q = c.position; return [[0, 0.5, 0], [0, 0, 0.5], [0.5, 0, 0], [-0.5, 0, 0], [0, 0, -0.5]].map(d => m.ecran(q.x + d[0], q.y + d[1], q.z + d[2])); }, k);
      for (const q of pts) { if (await p.evaluate(k => __cubes.monde.cubes()[k].userData.marque, k)) break; await p.touchscreen.tap(q.x, q.y); if (k === 0) { await p.touchscreen.tap(q.x, q.y); await p.touchscreen.tap(q.x, q.y); } await p.waitForTimeout(120); }
    } await p.waitForTimeout(700);
    const r = await p.evaluate(() => __cubes.monde.cubes().map(c => ({ n: c.userData.marque ? c.userData.numero : 0, dy: Math.abs(c.position.y - (c.userData.y + 0.5)) })));
    note(r.every(x => x.n > 0) && new Set(r.map(x => x.n)).size === r.length && r.every(x => x.dy < 0.001), `4 ans, défi ${i + 1} : les ${r.length} cubes se touchent et se numérotent sans tourner le plateau (${r.map(x => x.n).join(', ')}), aucun ne reste décalé`);
  }
  // 8. Suivant appuyé deux fois : un seul défi d'avance
  await clic(p, `.rep[data-k="${D.reponse(D.DEFIS[4][5])}"]`); await p.waitForSelector('#suivant:not([hidden])', { timeout: 15000 }); await p.evaluate(() => { const s = document.querySelector('#suivant'); s.click(); s.click(); s.click(); }); await p.waitForTimeout(600);
  e = await etat(p); note(e.rang === 6, `trois appuis d’un coup sur « Suivant » : un seul défi d’avance (défi ${e.rang + 1})`);
  // 9. solides : le même mauvais objet touché 5 fois très vite revient exactement à sa place
  await p.evaluate(() => __cubes.aller(4, 2)); await p.waitForTimeout(1300); await posee(p); const faux = (D.reponse(D.DEFIS[4][2]) + 1) % 3, pf = await p.evaluate(k => __cubes.monde.ecranChoix(k), faux);
  const avant = await p.evaluate(k => __cubes.monde.choses()[k].position.toArray(), faux); for (let k = 0; k < 5; k++) { await p.touchscreen.tap(pf.x, pf.y); await p.waitForTimeout(90); } await p.waitForTimeout(3200);
  const apres = await p.evaluate(k => ({ pos: __cubes.monde.choses()[k].position.toArray(), rot: __cubes.monde.choses()[k].rotation.z, enfants: __cubes.monde.choses()[k].children.length }), faux);
  e = await etat(p); note(avant.every((v, k) => Math.abs(v - apres.pos[k]) < 1e-6) && Math.abs(apres.rot) < 1e-6 && apres.enfants === 1 && !e.gagne, `5 appuis rapides sur un mauvais solide : il revient à sa place (${e.essais} essais comptés, pas de punition)`);
  // 10. après la réussite : on peut encore tourner autour, mais plus rien toucher
  await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), D.reponse(D.DEFIS[4][2]))); await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 8000 }); const az = await p.evaluate(() => __cubes.monde.vue.azC);
  await doigts(300, 400, [['pointerdown', 1, 0, 0], ['pointermove', 1, 60, 0], ['pointermove', 1, 140, 0], ['pointerup', 1, 140, 0]]); await p.waitForTimeout(300);
  note(Math.abs(await p.evaluate(() => __cubes.monde.vue.azC) - az) > 0.5, 'défi réussi : glisser le doigt fait encore tourner la vue');
  // 11. 7 ans, cubes cachés : mauvaise réponse, puis la bonne tout de suite (pendant que les cubes sont écartés) : acceptée
  await p.tap('#maison'); await p.tap('.age[data-age="7"]'); await p.evaluate(() => __cubes.aller(7, 1)); await p.waitForTimeout(900); const d2 = D.DEFIS[7][1], b2 = D.reponse(d2);
  await clic(p, `.rep[data-k="${(b2 + 1) % 4}"]`); await p.waitForTimeout(700); await clic(p, `.rep[data-k="${b2}"]`); await p.waitForTimeout(500); e = await etat(p);
  note(e.gagne && e.essais === 1, 'cubes cachés : la bonne réponse donnée pendant que les cubes sont écartés est acceptée');
  // 12. patrons : appuis répétés pendant le pliage, sur les deux patrons
  await p.evaluate(() => __cubes.aller(7, 3)); await p.waitForTimeout(1300); await posee(p); const d4 = D.DEFIS[7][3], b4 = D.reponse(d4), q0 = await p.evaluate(k => __cubes.monde.ecranChoix(k), 1 - b4), q1 = await p.evaluate(k => __cubes.monde.ecranChoix(k), b4);
  for (let k = 0; k < 4; k++) { await p.touchscreen.tap(q0.x, q0.y); await p.touchscreen.tap(q1.x, q1.y); await p.waitForTimeout(120); }
  await p.waitForFunction(() => __cubes.etat().essais === 1 && !__cubes.etat().occupe, null, { timeout: 20000 }).catch(() => {}); e = await etat(p); const plis = await p.evaluate(() => [0, 1].map(k => __cubes.monde.etatPatron(k).plie));
  note(e.essais === 1 && !e.gagne && plis.every(v => v === 0), `patrons : 8 appuis pendant le pliage, un seul essai compté, les deux patrons sont de nouveau à plat (${plis.join(', ')})`);
  await p.touchscreen.tap(q1.x, q1.y); await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 20000 }).catch(() => {}); e = await etat(p); note(e.gagne, 'patrons : le bon patron est ensuite accepté');
  // 13. la grue ne se met jamais entre l'œil et le plateau
  await p.evaluate(() => __cubes.aller(7, 0)); await p.waitForTimeout(900); const vues = []; for (let k = 0; k < 8; k++) { await p.evaluate(() => document.querySelector('#droite').click()); await p.waitForTimeout(250); await posee(p); await p.waitForTimeout(500); vues.push(await p.evaluate(() => __cubes.monde.grueVisible())); if (k === 3) await p.screenshot({ path: `${OUT}/enfant-derriere-la-grue.png` }); }
  note(vues[3] === false && vues[7] === true && vues[0] === true, `on fait le tour du plateau (8 appuis sur « tourner ») : la grue s’efface quand la vue passe derrière elle, puis revient (${vues.map(v => (v ? 'là' : 'effacée')).join(', ')})`);
  for (let k = 0; k < 9; k++) await p.evaluate(() => document.querySelector('#gauche').click()); await p.waitForTimeout(300); await posee(p); await poser(p, 2, 0); e = await etat(p); note(e.h[0][2] === 1 && D.total(e.h) === 1, '9 appuis d’affilée sur « tourner » : le cube tombe encore sur la case visée');
  note(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.context().close();
}

if (mode === 'tout' || mode === 'voix') {      // à 4 ans on ne lit pas : tout ce qui sert à jouer est dit, et peut se réécouter
  console.log('\nLa voix');
  const c = await b.newContext({ viewport: { width: 1180, height: 820 } }), p = await c.newPage(); p.erreurs = []; p.on('pageerror', e => p.erreurs.push(e.message));
  await p.addInitScript(() => { window.__dit = []; Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { cancel() { __dit.push('—'); }, speak(u) { __dit.push(u.text); }, getVoices() { return []; } } }); });
  await p.goto(URL0); await p.waitForFunction(() => window.__cubes && window.__cubes.monde.decorCharge !== undefined, null, { timeout: 30000 }); await p.waitForTimeout(500);
  const dits = async (ms = 150) => { await p.waitForTimeout(ms); return p.evaluate(() => { const d = __dit; __dit = []; return d; }); }, contient = (l, r) => l.some(t => r.test(t));
  await dits(); await p.click('#reecouter'); note(contient(await dits(), /quatre ans.*deux cubes/), 'accueil : le bouton dit quelle image toucher');
  await p.click('.age[data-age="4"]'); note(contient(await dits(), /même chose sur ton plateau/), 'la consigne est dite');
  note(await p.evaluate(() => getComputedStyle(document.querySelector('#reecouter')).display === 'none' && !!document.querySelector('#redire').offsetWidth), 'pendant un défi, un seul bouton pour réécouter');
  await poser(p, 0, 0); await clic(p, '#verifier'); note(contient(await dits(), /Le modèle a deux cubes, et toi un cube. Ajoutes-en/), 'première erreur : ce qui ne va pas, sans la réponse');
  await clic(p, '#verifier'); note(contient(await dits(), /verts manquent.*croix/), 'deuxième erreur : la différence est montrée et dite');
  await p.click('#redire'); { const d = await dits(); note(contient(d, /même chose.*verts manquent/), 'réécouter redit la consigne, puis l’aide'); }
  await poser(p, 1, 0); { const d = await dits(1500); note(contient(d, /Touche la flèche pour continuer/) && d[d.length - 1] !== '—', 'le bravo dit quel bouton toucher et n’est pas coupé (« ' + d[d.length - 1] + ' »)'); }
  await p.click('#maison'); { const d = await dits(); note(d.includes('—') && contient(d, /quatre ans/), 'retour à l’accueil : la voix se tait, puis dit l’accueil'); }
  await p.click('#son'); { const d = await dits(); note(d.includes('—') && d.length === 1, 'couper le son fait taire la voix'); }
  await p.click('.age[data-age="7"]'); note(!(await dits()).some(t => t !== '—'), 'son coupé : plus un mot'); note(p.erreurs.length === 0, 'aucune erreur' + (p.erreurs[0] || '')); await c.close();
}
if (mode === 'tout' || mode === 'pannes') {
  console.log('\n— pannes : localStorage interdit, sauvegarde abîmée, pas de voix, pas de cartes, pas de WebGL, mémoire graphique perdue —');
  const neuf = async (init, routes) => { const c = await b.newContext({ viewport: { width: 1180, height: 820 }, reducedMotion: 'reduce' }); if (init) await c.addInitScript(init); if (routes) await routes(c); const p = await c.newPage(); p.erreurs = []; p.calme = true; p.on('console', m => { if (m.type() === 'error') p.erreurs.push(m.text()); }); p.on('pageerror', x => p.erreurs.push(x.message)); return p; };
  // localStorage qui lève une exception à chaque accès
  let p = await neuf(() => { Object.defineProperty(window, 'localStorage', { configurable: true, get() { throw new DOMException('The operation is insecure.', 'SecurityError'); } }); });
  await p.goto(URL0); await pret(p); await p.waitForTimeout(400); await p.click('.age[data-age="4"]'); await jouer(p, 4, 0, true, false); await jouer(p, 4, 1, false, false);
  await p.evaluate(() => { const g = __cubes.etat().garde; g.faits[4] = ['a1', 'a2', 'a3', 'a4', 'a5', 'a6', 'a7', 'a8', 'a9']; __cubes.aller(4, 9); }); await jouer(p, 4, 9, false, false); await p.waitForTimeout(900);
  note(await p.evaluate(() => document.body.dataset.ecran === 'fin' && document.querySelector('#paquet').hidden) && p.erreurs.length === 0, 'localStorage interdit (exception) : on joue, on finit la série, pas de paquet annoncé, aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.click('#changer'); await p.click('#libre'); await p.waitForTimeout(500); await posee(p); await poser(p, 1, 1); await p.click('#son'); await p.click('#son');
  note((await etat(p)).h[1][1] === 1 && p.erreurs.length === 0, 'localStorage interdit : chantier libre et bouton du son sans erreur'); await p.context().close();
  // sauvegardes abîmées
  for (const [quoi, brut] of [['du texte coupé', '{"son":tr'], ['un objet vide', '{}'], ['des listes fausses', '{"son":"oui","faits":{"4":"a1","7":[1,null,"b1","zz","b1"]},"series":{"4":-3,"7":"x"},"libre":[[[9,"a",2,2,2,2,2,2,2]],"x",[[1]],0,0,0,[[1]]]}'], ['null', 'null']]) {
    p = await neuf(); await p.goto(URL0); await p.evaluate(v => localStorage.setItem('cubes-architecte-v1', v), brut); await p.reload(); await pret(p); await p.waitForTimeout(300);
    const g = await p.evaluate(() => __cubes.etat().garde); await p.click('#libre'); await p.waitForTimeout(400); await poser(p, 5, 5); await p.click('#maison'); await p.click('.age[data-age="7"]'); await p.waitForTimeout(400);
    const e = await etat(p); note(p.erreurs.length === 0 && Array.isArray(g.faits[4]) && Array.isArray(g.faits[7]) && g.faits[7].every(x => /^b\d+$/.test(x)) && e.type, `sauvegarde abîmée (${quoi}) : le jeu s’ouvre et se joue (défis gardés : ${JSON.stringify(g.faits)})` + (p.erreurs.length ? ' : ' + p.erreurs[0] : '')); await p.context().close();
  }
  // une vraie sauvegarde d'avant ces corrections est reprise telle quelle
  p = await neuf(); await p.goto(URL0); await p.evaluate(() => localStorage.setItem('cubes-architecte-v1', JSON.stringify({ son: false, faits: { 4: ['a1', 'a2', 'a3'], 7: ['b2', 'b1'] }, series: { 4: 1, 7: 0 }, libre: [[[0, 1], [], [], [], [], []], [[], [], [], [], [], []], [[], [], [2], [], [], []], [[], [], [], [], [], []], [[], [], [], [], [], []], [[], [], [], [], [], [5]]] }))); await p.reload(); await pret(p); await p.waitForTimeout(300);
  let g = await p.evaluate(() => ({ g: __cubes.etat().garde, bat: __cubes.monde.nbBatiments(), son: document.querySelector('#son').getAttribute('aria-pressed'), pts: document.querySelectorAll('.avance .fait').length })); await p.click('.age[data-age="4"]'); await p.waitForTimeout(400); let e = await etat(p); await p.click('#maison'); await p.click('#libre'); await p.waitForTimeout(400); const hl = (await etat(p)).h;
  note(g.g.son === false && g.son === 'true' && g.g.faits[4].join() === 'a1,a2,a3' && g.g.faits[7].join() === 'b1,b2' && g.g.series[4] === 1 && g.bat === 5 && g.pts === 5 && e.rang === 3 && hl[0][0] === 2 && hl[2][2] === 1 && hl[5][5] === 1 && D.total(hl) === 4, 'une sauvegarde existante (même clé, même format) est reprise : son coupé, 5 défis faits, 5 bâtiments, série, chantier libre, reprise au défi 4');
  await poser(p, 0, 0); note(JSON.stringify(Object.keys(await p.evaluate(() => JSON.parse(localStorage.getItem('cubes-architecte-v1')))).sort()) === '["faits","libre","series","son"]', 'la sauvegarde réécrite garde les mêmes champs (son, faits, series, libre)'); await p.context().close();
  // ni voix ni son
  p = await neuf(() => { Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: undefined }); window.SpeechSynthesisUtterance = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined; });
  await p.goto(URL0); await pret(p); await p.click('.age[data-age="4"]'); await jouer(p, 4, 0, false, false); await jouer(p, 4, 1, true, false); await p.click('#redire'); await p.click('#son'); await p.click('#son'); await p.click('#maison');
  note(p.erreurs.length === 0, 'sans speechSynthesis ni AudioContext : les défis se jouent, « réécouter » et « son » ne cassent rien' + (p.erreurs.length ? ' : ' + p.erreurs[0] : '')); await p.context().close();
  // une voix qui lève une exception
  p = await neuf(() => { Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { cancel() { throw new Error('voix en panne'); }, speak() { throw new Error('voix en panne'); }, getVoices() { throw new Error('voix en panne'); } } }); });
  await p.goto(URL0); await pret(p); await p.click('.age[data-age="7"]'); await jouer(p, 7, 0, true, false); await p.click('#maison'); await p.waitForTimeout(300);
  note(p.erreurs.length === 0, 'une voix qui lève des exceptions : aucune erreur ne remonte' + (p.erreurs.length ? ' : ' + p.erreurs[0] : '')); await p.context().close();
  // sans ../cartes/paquet.js : le jeu marche, pas de paquet annoncé
  p = await neuf(null, c => c.route('**/cartes/paquet.js', r => r.abort())); p.erreurs = []; p.removeAllListeners('console');
  await p.goto(URL0); await pret(p); await p.evaluate(g => localStorage.setItem('cubes-architecte-v1', g), GARDE(['a1', 'a2', 'a3', 'a4', 'a5', 'a6', 'a7', 'a8', 'a9']));
  await p.reload(); await pret(p); await p.waitForTimeout(500); await p.screenshot({ path: `${OUT}/ville-9-batiments.png` });
  await p.click('.age[data-age="4"]'); await jouer(p, 4, 9, false, false); await p.waitForTimeout(900);
  note(await p.evaluate(() => document.body.dataset.ecran === 'fin' && document.querySelector('#paquet').hidden && !window.Paquet) && p.erreurs.length === 0, 'sans ../cartes/paquet.js (route bloquée) : la série se termine quand même, sans paquet ni erreur');
  note(await p.evaluate(() => !!document.querySelector('#final a[href="../jeux/"]') && !!document.querySelector('#retour[href="../jeux/"]')), 'les liens de retour vers ../jeux/ sont là (barre et écran de fin)'); await p.context().close();
  // sans WebGL
  p = await neuf(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); }; });
  await p.goto(URL0); await p.waitForTimeout(800);
  note(await p.evaluate(() => !document.querySelector('#sanswebgl').hidden && document.querySelector('#accueil').hidden && !!document.querySelector('#sanswebgl a[href="../jeux/"]')) && p.erreurs.length === 0, 'sans WebGL : message gentil, lien retour vers ../jeux/, aucune erreur');
  await p.screenshot({ path: `${OUT}/sans-webgl.png` }); await p.context().close();
  // la carte graphique perd sa mémoire en plein défi, puis la retrouve
  p = await neuf(); p.calme = true; p.removeAllListeners('console'); p.on('console', m => { if (m.type() === 'error' && !/CONTEXT_LOST|context lost/i.test(m.text())) p.erreurs.push(m.text()); });
  await p.goto(URL0); await pret(p); await p.click('.age[data-age="7"]'); await p.waitForTimeout(600); await posee(p); await poser(p, 0, 1);      // les cases du fond d'abord : devant, un cube cacherait la case de derrière
  const n0 = await dessine(p, 'perte-avant');
  await p.evaluate(() => { window.__perte = __cubes.monde.rendu.getContext().getExtension('WEBGL_lose_context'); __perte.loseContext(); }); await p.waitForTimeout(600);
  const tot = await p.evaluate(() => ({ perdu: __cubes.monde.perdu, msg: !document.querySelector('#endormi').hidden })); await p.waitForTimeout(2800);
  const tard = await p.evaluate(() => ({ msg: !document.querySelector('#endormi').hidden, bouton: !!document.querySelector('#reveiller'), retour: !!document.querySelector('#endormi a[href="../jeux/"]') })); await p.screenshot({ path: `${OUT}/perte-message.png` });
  note(tot.perdu && !tot.msg && tard.msg && tard.bouton && tard.retour, 'mémoire graphique perdue (WEBGL_lose_context) : pas de message pour une coupure brève, puis « Le chantier s’est endormi » avec un bouton pour le réveiller et le lien retour');
  await p.evaluate(() => __perte.restoreContext()); await p.waitForTimeout(1500); const n1 = await dessine(p, 'perte-apres');
  const ret = await p.evaluate(() => ({ perdu: __cubes.monde.perdu, msg: !document.querySelector('#endormi').hidden, h: __cubes.monde.hauteurs()[1][0] }));
  note(!ret.perdu && !ret.msg && ret.h === 1 && n1 > 60 && n1 > n0 * 0.7, `mémoire graphique retrouvée : le message s’efface, la scène est redessinée (${n1} couleurs contre ${n0} avant), le cube posé est toujours là`);
  await poser(p, 0, 1); await poser(p, 0, 2); await poser(p, 1, 2); await clic(p, '#verifier'); await p.waitForTimeout(900); const ef = await etat(p); note(ef.gagne && p.erreurs.length === 0, 'après la panne, le défi se termine normalement, sans erreur' + (ef.gagne ? '' : ' — pas gagné : ' + JSON.stringify(ef.h) + ' « ' + ef.aide + ' »') + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  // et si la mémoire ne revient pas : le bouton recharge la page, la progression est là
  await p.evaluate(() => __perte.loseContext()); await p.waitForTimeout(3200); await p.click('#reveiller'); await pret(p); await p.waitForTimeout(400);
  note(await p.evaluate(() => document.body.dataset.ecran === 'titre' && __cubes.etat().garde.faits[7].includes('b1') && !__cubes.monde.perdu), '« Réveiller le chantier » recharge le jeu : le défi réussi est toujours compté'); await p.context().close();
}

if (mode === 'tout' || mode === 'ecrans') {
  console.log('\n— quelques défis joués pour de bon sur 6 écrans —');
  for (const [nom, o] of [['tablette-1180x820', { viewport: { width: 1180, height: 820 }, hasTouch: true }], ['tablette-1024x768', { viewport: { width: 1024, height: 768 }, hasTouch: true }], ['tablette-debout-820x1180', { viewport: { width: 820, height: 1180 }, hasTouch: true }],
    ['telephone-390x844', { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }], ['telephone-couche-844x390', { viewport: { width: 844, height: 390 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }], ['ordinateur-1600x900', { viewport: { width: 1600, height: 900 } }]]) {
    const p = await ouvrir(b, o); p.prefixe = nom + '-'; note((await dessine(p, 'scene-' + nom)) > 60, `${nom} : la scène est dessinée`); await p.screenshot({ path: `${OUT}/${nom}-accueil.png` });
    await clic(p, '.age[data-age="4"]'); await jouer(p, 4, 0, false, true); await jouer(p, 4, 1, false, true);
    await clic(p, '#maison'); await clic(p, '.age[data-age="7"]'); await jouer(p, 7, 0, true, true); await p.waitForTimeout(1200);
    const soucis = await miseEnPage(p, nom + '-7ans-02', false);
    note(soucis.length === 0, `${nom} : rien ne dépasse, rien ne se chevauche` + (soucis.length ? ' : ' + soucis.join(' ; ') : ''));
    note(p.erreurs.length === 0, `${nom} : aucune erreur dans la console` + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 2).join(' | ') : ''));
    await p.context().close();
  }
  console.log('\n— mouvements réduits —');
  const p = await ouvrir(b, { viewport: { width: 1180, height: 820 }, reducedMotion: 'reduce' }); p.calme = true; p.prefixe = 'calme-';
  const az = await p.evaluate(() => __cubes.monde.vue.azC); await p.waitForTimeout(800);
  note(await p.evaluate(a => __cubes.monde.calme && __cubes.monde.vue.azC === a, az), 'prefers-reduced-motion : la caméra de l’accueil ne tourne pas toute seule');
  await p.click('.age[data-age="7"]'); await jouer(p, 7, 0, false, false); await jouer(p, 7, 1, true, false); await jouer(p, 7, 2, false, false); await jouer(p, 7, 3, true, false);
  note(p.erreurs.length === 0, 'mouvements réduits : aucune erreur'); await p.context().close();
}
if (mode === 'tout' || mode === 'perf' || mode === 'ips') {
  console.log('\n— performance (WebGL logiciel SwiftShader : les images par seconde ne sont PAS celles d’une tablette ; les appels de dessin et les triangles, si) —');
  // `rendu.info` d'une image au repos (sans la passe d'ombres, qui n'est refaite que si quelque chose a bougé) et d'une image avec ombres
  const compte = p => p.evaluate(async () => {
    const m = __cubes.monde, r = m.rendu, o = r.render.bind(r); let repos = null, ombres = null, n = 0; const t0 = performance.now();
    r.render = (a, c) => { const avecOmbres = r.shadowMap.needsUpdate && r.shadowMap.enabled; o(a, c); n++; const i = { appels: r.info.render.calls, triangles: r.info.render.triangles }; if (avecOmbres) ombres = ombres && ombres.appels > i.appels ? ombres : i; else repos = i; };
    await new Promise(q => setTimeout(q, 2500)); r.render = o;
    return { repos, ombres, ips: +(n / ((performance.now() - t0) / 1000)).toFixed(1), geometries: r.info.memory.geometries, textures: r.info.memory.textures, cran: m.etage || 0 };
  });
  const p = await ouvrir(b, { viewport: { width: 1180, height: 820 } }, '?qualite=haute'); const mesures = {};
  await p.waitForTimeout(1500); mesures['accueil, ville vide'] = await compte(p);
  await p.click('.age[data-age="4"]'); await p.waitForTimeout(2500); mesures['défi « recopier » (3 x 3)'] = await compte(p);
  await p.evaluate(() => __cubes.aller(7, 9)); await p.waitForTimeout(2500); mesures['défi « vues » (4 x 4, personnages)'] = await compte(p);
  await p.click('#maison'); await p.click('#libre'); await p.waitForTimeout(1200);
  await p.evaluate(() => { for (let z = 0; z < 6; z++) for (let x = 0; x < 6; x++) for (let y = 0; y < 4; y++) __cubes.monde.poser(x, z, { coul: (x + z + y) % 6, sansAnim: true }); }); await p.waitForTimeout(600); mesures['chantier libre, 144 cubes'] = await compte(p);
  await p.evaluate(g => localStorage.setItem('cubes-architecte-v1', g), GARDE(D.DEFIS[4].map(d => d.id), D.DEFIS[7].map(d => d.id).slice(0, 9))); await p.reload(); await pret(p); await p.waitForTimeout(2500); mesures['accueil, ville de 19 bâtiments'] = await compte(p);
  for (const [nom, m] of Object.entries(mesures)) console.log(`  ${nom.padEnd(36)} au repos : ${String(m.repos ? m.repos.appels : '?').padStart(3)} appels, ${String(m.repos ? m.repos.triangles : '?').padStart(6)} triangles ; avec les ombres : ${m.ombres ? m.ombres.appels + ' appels, ' + m.ombres.triangles + ' triangles' : 'pas refaites pendant la mesure'} ; ${m.geometries} géométries, ${m.textures} textures ; ${m.ips} images/s ici`);
  const pire = Math.max(...Object.values(mesures).map(m => (m.repos ? m.repos.appels : 999)));
  note(pire <= 60, `au repos, jamais plus de 60 appels de dessin par image (le pire : ${pire} ; avant les corrections : 393 avec 144 cubes, 341 avec la ville)`);
  note(mesures['chantier libre, 144 cubes'].repos.triangles <= 100000, `144 cubes : ${mesures['chantier libre, 144 cubes'].repos.triangles} triangles par image au repos (avant : 244 936 avec les ombres à chaque image)`);
  // la ville reconstruite dix fois ne fait pas grossir la mémoire graphique
  const g0 = await p.evaluate(() => __cubes.monde.rendu.info.memory.geometries); for (let k = 0; k < 10; k++) { await p.click('.age[data-age="7"]'); await p.waitForTimeout(150); await p.click('#maison'); await p.waitForTimeout(150); } await p.waitForTimeout(800);
  const g1 = await p.evaluate(() => __cubes.monde.rendu.info.memory.geometries); note(g1 <= g0 + 2, `dix allers-retours accueil ↔ défi : pas de fuite de géométries (${g0} → ${g1})`);
  await p.context().close();

  // dessin à la demande et réglage de la qualité, avec une horloge d'images fabriquée (un « écran » à 60, 30 ou 12 images par seconde)
  const horloge = pas => `(() => { let t = 0; const file = []; window.__tics = 0; window.requestAnimationFrame = f => { file.push(f); return file.length; }; setInterval(() => { const l = file.splice(0); if (!l.length) return; t += ${pas}; window.__tics++; l.forEach(f => f(t)); }, 1); })();`;
  const avecHorloge = async (pas, opts = {}) => { const c = await b.newContext(Object.assign({ viewport: { width: 480, height: 360 } }, opts)); await c.addInitScript(horloge(pas)); const q = await c.newPage(); q.erreurs = []; q.on('pageerror', x => q.erreurs.push(x.message)); await q.goto(URL0); await pret(q); return q; };
  const part = async (q, tics = 60) => { const a = await q.evaluate(() => ({ t: __tics, i: __cubes.monde.images })); await q.waitForFunction(([t0, n]) => __tics >= t0 + n, [a.t, tics], { timeout: 120000 }); const z = await q.evaluate(() => ({ t: __tics, i: __cubes.monde.images })); return (z.i - a.i) / (z.t - a.t); };
  // attendre que tout soit retombé : plus aucune image dessinée pendant 30 tics de l'horloge (ou 20 s au plus)
  const calmee = q => q.evaluate(() => new Promise(fini => { let i = __cubes.monde.images, t = __tics; const t0 = Date.now(), iv = setInterval(() => { const m = __cubes.monde; if (m.images !== i) { i = m.images; t = __tics; } else if (__tics - t >= 30 || Date.now() - t0 > 20000) { clearInterval(iv); fini(); } }, 20); }));
  let q = await avecHorloge(1000 / 60); await q.evaluate(() => __cubes.monde.regler(0)); await q.waitForTimeout(500);
  const pTitre = await part(q); await q.click('.age[data-age="4"]'); await q.waitForFunction(() => { const v = __cubes.monde.vue; return Math.abs(v.dist - v.distC) < 0.002 && Math.abs(v.az - v.azC) < 0.0002; }, null, { timeout: 60000 }); await q.waitForTimeout(1500);
  const pRepos = await part(q), c0 = await q.evaluate(() => __cubes.monde.ecranCase(1, 1)); await q.mouse.move(c0.x, c0.y); await q.waitForTimeout(300); const pVise = await part(q, 30);
  note(pTitre > 0.95 && pRepos > 0.4 && pRepos < 0.6 && pVise > 0.9, `dessin à la demande : accueil ${Math.round(pTitre * 100)} % des images, défi au repos ${Math.round(pRepos * 100)} % (le décor seul : 30 images par seconde sur un écran à 60), dès qu’on vise une case ${Math.round(pVise * 100)} %`);
  await q.mouse.move(2, 200); await q.evaluate(() => __cubes.monde.regler(3)); await q.waitForTimeout(300); await calmee(q); const pLent = await part(q, 40);
  note(pLent === 0, `appareil lent (cran 3) : pendant un défi, plus aucune image n’est redessinée tant que l’enfant ne fait rien (${Math.round(pLent * 100)} %)`);
  const i0 = await q.evaluate(() => __cubes.monde.images); await q.mouse.click(c0.x, c0.y); await q.waitForTimeout(1200); const r1 = await q.evaluate(() => ({ i: __cubes.monde.images, h: __cubes.monde.hauteurs()[1][1] }));
  note(r1.i > i0 + 5 && r1.h === 1, `… et le dessin repart au premier geste (${r1.i - i0} images pour un cube posé)`); await q.context().close();
  q = await avecHorloge(1000 / 60, { reducedMotion: 'reduce' }); await q.waitForTimeout(300); await calmee(q); const pCalme = await part(q, 40); note(pCalme === 0, `mouvements réduits : à l’accueil, rien ne bouge, rien n’est redessiné (${Math.round(pCalme * 100)} %)`); await q.context().close();
  for (const [pas, quoi, attendu] of [[1000 / 60, 'un appareil rapide (60 images/s)', e => e.cran === 0 && !e.bride], [1000 / 30, 'un écran bridé à 30 images/s (économie d’énergie) : baisser la qualité n’y change rien, on la remet', e => e.cran === 0 && e.bride === true], [83, 'un appareil lent (12 images/s)', e => e.cran === 4 && !e.bride && e.ombres === false && e.ratio === 1]]) {
    q = await avecHorloge(pas, { deviceScaleFactor: 2 }); await q.waitForFunction(n => __tics >= n, Math.round(16000 / pas), { timeout: 240000 });
    const e = await q.evaluate(() => ({ cran: __cubes.monde.etage || 0, bride: __cubes.monde.bride, ombres: __cubes.monde.rendu.shadowMap.enabled, ratio: __cubes.monde.rendu.getPixelRatio() }));
    note(attendu(e) && q.erreurs.length === 0, `qualité automatique, ${quoi} → cran ${e.cran} sur 4, ${e.ratio} pixel(s) par point, ombres ${e.ombres ? 'gardées' : 'retirées'}`); await q.context().close();
  }
  // le poids
  const c = await b.newContext({ viewport: { width: 1180, height: 820 } }), pp = await c.newPage(); let octets = 0; const dehors = []; pp.on('response', async r => { try { const u = new URL(r.url()); if (u.host !== new URL(URL0).host) dehors.push(u.host); else octets += (await r.body()).length; } catch (x) { /* redirection */ } });
  const t0 = Date.now(); await pp.goto(URL0); await pret(pp); const t1 = Date.now() - t0; await pp.waitForTimeout(800);
  console.log(`  poids servi par le site : ${(octets / 1024).toFixed(0)} Ko non compressés ; décor prêt en ${t1} ms ici ; hôtes extérieurs appelés : ${[...new Set(dehors)].join(', ') || 'aucun'}`); await c.close();
}
await b.close();
console.log(fautes ? `\n${fautes} ÉCHEC(S)` : '\nTout est passé.'); process.exit(fautes ? 1 : 0);
