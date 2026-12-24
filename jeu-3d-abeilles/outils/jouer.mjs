// Joue vraiment tout le jeu dans Chromium (Playwright) : chaque mission des deux âges, avec de vraies touches
// sur la toile, une erreur volontaire par mission quand c'est possible, et aucune erreur de console tolérée.
//
//   node outils/jouer.mjs                 # les deux âges, tablette 1180x820
//   node outils/jouer.mjs 7 390 844       # un âge, une taille (ici un téléphone)
//   CAPTURES=/tmp/captures node outils/jouer.mjs 4      # garde une image par mission
//
// Le rendu logiciel (SwiftShader) est lent : le jeu est accéléré par __ruche.vite(), ce qui ne change pas les règles.
import { createRequire } from 'module';
import http from 'http';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/opt/node22/lib/node_modules/')('playwright')); }

const racine = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary', '.jpg': 'image/jpeg', '.png': 'image/png'};
const srv = http.createServer((q, r) => {
  let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
  fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, {'content-type': types[path.extname(f)] || 'text/plain'}); r.end(d); } });
}).listen(0);
await new Promise(r => srv.on('listening', r));
const base = `http://localhost:${srv.address().port}/jeu-3d-abeilles/`;

const ages = process.argv[2] ? [+process.argv[2]] : [4, 7];
const W = +(process.argv[3] || 1180), H = +(process.argv[4] || 820);
const captures = process.env.CAPTURES || '';
const DEBUT = +(process.env.DEBUT || 1), FIN = +(process.env.FIN || 99);     // pour ne rejouer que quelques missions (essais)
if (captures) fs.mkdirSync(captures, {recursive: true});
const soucis = [];
const note = (...a) => console.log(...a);
const verifie = (ok, quoi) => { if (!ok) { soucis.push(quoi); note('   ✗', quoi); } };

const nav = await chromium.launch({args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist']});
const ctx = await nav.newContext({viewport: {width: W, height: H}, hasTouch: true, isMobile: W < 700, reducedMotion: process.env.CALME ? 'reduce' : 'no-preference'});
const p = await ctx.newPage();
const SANS_PAQUET = !!process.env.SANS_PAQUET;      // le jeu doit marcher même si ../cartes/paquet.js n'existe pas
if (SANS_PAQUET) await p.route('**/cartes/paquet.js', r => r.fulfill({status: 404, body: ''}));
p.on('console', m => { if (SANS_PAQUET && /404|Failed to load resource/.test(m.text())) return; if (m.type() === 'error' || (m.type() === 'warning' && !/ReadPixels|GPU stall/.test(m.text()))) { soucis.push('console ' + m.type() + ' : ' + m.text()); note('   ✗ console', m.text()); } });
p.on('pageerror', e => { soucis.push('erreur de page : ' + e.message); note('   ✗ page', e.message); });
await p.route('**fonts.g*/**', r => r.fulfill({status: 200, contentType: 'text/css', body: ''}));   // pas de réseau ici

const etat = () => p.evaluate(() => window.__ruche.etat());
const attendre = (f, arg, ms = 90000) => p.waitForFunction(f, arg, {timeout: ms});
const image = async nom => { if (captures) await p.screenshot({path: path.join(captures, nom + '.png')}); };
const aide = () => p.evaluate(() => { const a = document.getElementById('aide'); return a.hidden ? '' : a.textContent.replace(/\u00a0/g, ' '); });
const pasDeDebordement = async ou => verifie(await p.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1), 'débordement horizontal (' + ou + ')');

/* toucher un point du monde : s'il est hors de l'écran ou sous l'interface, on s'en approche d'abord au clavier */
async function toucher(trouve, arg) {
  for (let essai = 0; essai < 40; essai++) {
    const c = await p.evaluate(([src, a]) => {
      const m = window.__ruche.monde; let q = (new Function('m', 'a', 'return (' + src + ')(m, a)'))(m, a);
      if (!q || (Array.isArray(q) && !q.length)) return null;
      const ab = m.abeille.pos;
      // la place libre : ni sous la carte de mission, ni sous les boutons
      const carte = document.getElementById('mission').getBoundingClientRect(), choix = document.getElementById('dChoix'), bas = choix.hidden ? innerHeight - 24 : choix.getBoundingClientRect().top - 10;
      const estLibre = s => s.x > 24 && s.x < innerWidth - 24 && s.y > carte.bottom + 16 && s.y < bas && !(s.x < 110 && s.y > innerHeight - 110);
      // plusieurs candidats (les abeilles du rayon) : on prend le premier qu'un doigt peut atteindre
      if (Array.isArray(q)) q = q.find(c => estLibre(m.ecran(c))) || q[0];
      const s = m.ecran(q); let libre = estLibre(s);
      // une autre fleur, plus près de nous, peut cacher celle qu'on vise : le jeu choisirait celle de devant
      if (libre && m.lieu === 'pre') { const v = m.viser(s.x, s.y); libre = v.type !== 'sol' && Math.hypot(v.pos.x - q.x, v.pos.z - q.z) < 0.6; }
      return {x: s.x, y: s.y, libre, dx: q.x - ab.x, dz: q.z - ab.z, ax: ab.x, az: ab.z, lieu: m.lieu};
    }, [trouve.toString(), arg]);
    if (!c) return false;
    if (c.libre) { await p.touchscreen.tap(c.x, c.y); return true; }
    if (c.lieu !== 'pre') { await p.mouse.click(Math.min(W - 30, Math.max(30, c.x)), Math.min(H - 30, Math.max(150, c.y))); return true; }
    // la cible est hors de l'écran ou cachée : comme un enfant, on touche l'herbe pour s'en approcher.
    // On vise un point un peu devant la cible (vers nous) pour qu'elle arrive au milieu de l'écran.
    const sol = await p.evaluate(([qx, qz, essai]) => {
      const m = window.__ruche.monde, carte = document.getElementById('mission').getBoundingClientRect();
      const bx = qx + (essai > 6 ? (essai % 4 < 2 ? 2.5 : -2.5) : 0), bz = qz + (essai > 12 ? 1.5 : 3.5);
      let mieux = null;
      for (let i = 0; i <= 14; i++) for (let j = 0; j <= 10; j++) {
        const x = 40 + (innerWidth - 80) * i / 14, y = carte.bottom + 24 + (innerHeight - 40 - carte.bottom - 24) * j / 10;
        if (x < 120 && y > innerHeight - 120) continue;
        const v = m.viser(x, y); if (v.type !== 'sol') continue;
        const d = Math.hypot(v.pos.x - bx, v.pos.z - bz); if (!mieux || d < mieux.d) mieux = {x, y, d};
      }
      return mieux;
    }, [c.dx + c.ax, c.dz + c.az, essai]);
    if (process.env.BAVARD) console.log('     …', essai, JSON.stringify(c), JSON.stringify(sol));
    if (sol) await p.touchscreen.tap(sol.x, sol.y); else { await p.keyboard.down('ArrowDown'); await p.waitForTimeout(300); await p.keyboard.up('ArrowDown'); }
    await p.waitForTimeout(250);
    await attendre(() => { const a = window.__ruche.monde.abeille; return !a.but; }, null, 20000).catch(() => {});
  }
  verifie(false, 'cible jamais atteinte : ' + trouve.toString().slice(0, 80));
  return false;
}
// une bête qui vole bouge entre le calcul et le doigt : comme un enfant, on réessaie jusqu'à y arriver
async function toucherJusqua(trouve, arg, fini, v) {
  for (let k = 0; k < 8; k++) {
    await toucher(trouve, arg);
    if (await attendre(fini, v, 25000).then(() => true, () => false)) return;
    await repos();
  }
  await attendre(fini, v);
}
const repos = () => attendre(() => { const m = window.__ruche.monde, a = m.abeille, e = window.__ruche.etat(); return e.bloque || m.lieu !== 'pre' || (a.action <= 0 && !a.but); }, null, 60000).catch(() => {});
const fleur = (m, a) => { const f = m.fleurs.filter(f => a.especes.includes(f.espece) && f.butinee <= 0 && !f.pollinisee && f.pousse >= 1 && !(a.sauf || []).includes(m.fleurs.indexOf(f))).sort((x, y) => x.coeur.distanceTo(m.abeille.pos) - y.coeur.distanceTo(m.abeille.pos))[0]; return f ? {x: f.coeur.x, y: f.coeur.y, z: f.coeur.z, i: m.fleurs.indexOf(f)} : null; };
const laRuche = () => ({x: 0, y: 3.2, z: -6});
const bete = (m, id) => { const b = m.betes.find(b => b.id === id); return {x: b.pos.x, y: b.pos.y, z: b.pos.z}; };
const trou = m => m.trous.filter(t => !t.plante).map(t => ({x: t.pos.x, y: t.pos.y + 0.3, z: t.pos.z}));
const habitant = (m, role) => m.habitants.filter(h => h.role === role && h.mode !== 'cour').map(h => ({x: h.x, y: h.y, z: 0.6}));
const alveole = (m, a) => { const c = m.cellules.filter(c => a.etats.includes(c.etat) && Math.abs(c.c - m.C0) <= (a.dc || 3) && Math.abs(c.r - m.R0) <= (a.dr === undefined ? 1 : a.dr) && !c.nourrie && (a.lancees || !c.lance))[a.k || 0]; return c ? {x: c.x, y: c.y, z: 0.1} : null; };

async function quiz(avecErreur) {
  await attendre(() => !document.getElementById('quiz').hidden);
  await p.waitForTimeout(500); await image('quiz-' + Date.now() % 100000); await pasDeDebordement('quiz');
  if (avecErreur) {
    await p.locator('#qChoix button:not([data-ok])').first().click();
    const t = await p.locator('#qAide').textContent(); verifie(t.length > 20 && !(await p.locator('#qAide').evaluate(x => x.classList.contains('bien'))), 'quiz : une erreur doit donner une explication');
    note('     erreur au quiz →', t);
  }
  await p.locator('#qChoix button[data-ok]').click();
  await p.locator('#qSuite').click();
}
async function finDeMission(age, k, attendu) {
  await attendre(() => !document.getElementById('bravo').hidden, null, 120000);
  await p.waitForTimeout(700);
  const fait = (await p.locator('#bFait').textContent()).replace(/\u00a0/g, ' ');      // à l'écran, des espaces insécables
  verifie(fait === attendu.fait, 'le fait affiché n’est pas celui de la mission ' + attendu.id);
  await image(`${age}ans-${W}-m${k + 1}-bravo`); await pasDeDebordement('bravo');
  note(`   ✓ mission ${k + 1} (${attendu.id}) → « ${fait} »`);
  await p.locator('#bSuite').click();
}

/* ce que fait un enfant, mission par mission */
const JOUER = {
  async butiner(m, age) {
    if (age === 4 && m.n > 1) {     // une erreur exprès : une fleur d'une autre couleur
      await toucher(fleur, {especes: ['marguerite', 'bleuet', 'pissenlit', 'lavande', 'coquelicot'].filter(x => !m.especes.includes(x)).slice(0, 5)});
      await attendre(() => window.__ruche.etat().erreurs > 0); const t = await aide(); verifie(/Cherche une fleur/.test(t), 'butiner à 4 ans : pas d’explication après une mauvaise fleur'); note('     erreur exprès →', t); await repos();
    }
    if (age === 7) {
      await toucher(fleur, {especes: ['coquelicot']});
      await attendre(() => window.__ruche.etat().erreurs > 0); const t = await aide(); verifie(/pas de nectar/.test(t), 'nectar : le coquelicot doit être expliqué'); note('     erreur exprès →', t); await repos();
    }
    for (let i = 0; i < m.n; i++) { await toucherJusqua(fleur, {especes: m.especes}, n => window.__ruche.etat().e.n > n, i); await repos(); if (i === 0) await image(`${age}ans-${W}-${m.id}-butine`); }
    if (m.retour) { await p.waitForTimeout(1500); await toucher(laRuche); }
  },
  async ruche() { await toucher(laRuche); },
  async betes(m, age) {
    if (m.demandes) {
      await toucherJusqua(bete, 'coccinelle', () => window.__ruche.etat().erreurs > 0); note('     erreur exprès →', await aide());
      for (const d of m.demandes) { const avant = (await etat()).e.n; await toucherJusqua(bete, d.id, n => window.__ruche.etat().e.n > n, avant); await p.waitForTimeout(1300); }
    } else {
      for (const id of ['araignee', 'escargot']) { const avant = (await etat()).erreurs; await toucherJusqua(bete, id, n => window.__ruche.etat().erreurs > n, avant); const t = await aide(); verifie(/pas un insecte/.test(t), 'insectes : l’intrus doit être expliqué'); note('     erreur exprès →', t); }
      for (const id of m.bons) { const avant = (await etat()).e.n; await toucherJusqua(bete, id, n => window.__ruche.etat().e.n > n, avant); await image(`${age}ans-${W}-insecte-${id}`); }
    }
  },
  async polliniser(m) {
    for (let i = 0; i < m.n; i++) {
      const esp = ['lavande', 'pissenlit', 'bleuet'][i];
      await toucherJusqua(fleur, {especes: [esp]}, () => !!window.__ruche.etat().e.porte); await repos();
      if (i === 0) { await toucherJusqua(fleur, {especes: ['marguerite', 'bleuet']}, () => window.__ruche.etat().erreurs > 0); const t = await aide(); verifie(/ne sert qu/.test(t), 'pollinisation : pas d’explication'); note('     erreur exprès →', t); await repos(); }
      const porte = await p.evaluate(() => window.__ruche.etat().e.porte);      // sur un petit écran le doigt a pu prendre une fleur voisine
      const src = await p.evaluate(() => window.__ruche.monde.fleurs.indexOf(window.__ruche.etat().e.source));
      await toucherJusqua(fleur, {especes: [porte], sauf: [src]}, n => window.__ruche.etat().e.n > n, i); await repos();
    }
    await image('7ans-' + W + '-pollinisee');
    await quiz(true);
  },
  async planter(m) { for (let i = 0; i < m.n; i++) { await toucherJusqua(trou, undefined, n => window.__ruche.etat().e.n > n, i); } await image('semis-' + W); },
  async proteger(m) { for (const _ of m.questions) await quiz(true); await p.waitForTimeout(800); await JOUER.planter(m); },
  async roles(m) {
    const autre = m.demandes[0].role === 'reine' ? 'ouvriere' : 'reine';
    await p.waitForTimeout(1200); await toucherJusqua(habitant, autre, () => window.__ruche.etat().erreurs > 0); note('     erreur exprès →', await aide());
    for (const d of m.demandes) { const avant = (await etat()).e.n; await attendre(() => !window.__ruche.etat().bloque); await toucherJusqua(habitant, d.role, n => window.__ruche.etat().e.n > n, avant); }
  },
  async remplir(m) {
    await p.waitForTimeout(1000); await toucher(alveole, {etats: ['miel', 'ferme'], dc: 5, dr: 3}); await p.waitForTimeout(300); note('     toucher une alvéole pleine →', await aide());
    for (let i = 0; i < m.n; i++) { await toucher(alveole, {etats: ['vide']}); await attendre(n => window.__ruche.etat().e.n > n, i); await p.waitForTimeout(250); }
  },
  async nourrir(m) {
    await p.waitForTimeout(1000); await toucher(alveole, {etats: ['couvain']}); await p.waitForTimeout(300); note('     toucher une alvéole fermée →', await aide());
    for (let i = 0; i < m.n; i++) { await toucher(alveole, {etats: ['larve']}); await attendre(n => window.__ruche.etat().e.n > n, i); await p.waitForTimeout(250); }
  },
  async cotes() {
    await p.waitForTimeout(1500);
    for (let k = 0; k < 6; k++) { await toucher((m, k) => { const c = m.cellule(m.C0, m.R0), a = k * Math.PI / 3; return {x: c.x + Math.cos(a) * 0.87, y: c.y + Math.sin(a) * 0.87, z: 0}; }, k); await attendre(n => window.__ruche.etat().e.n > n, k); await p.waitForTimeout(200); }
    await image('7ans-' + W + '-cotes');
    await quiz(true);
  },
  async cycle(m) {
    await p.waitForTimeout(1200);
    await toucher(alveole, {etats: ['nymphe'], dr: 0}); await attendre(() => window.__ruche.etat().erreurs > 0); note('     erreur exprès →', await aide());
    for (let i = 0; i < 4; i++) { await toucher(alveole, {etats: [m.etapes[i].etat], dr: 0}); await attendre(n => window.__ruche.etat().e.n > n, i); await p.waitForTimeout(300); }
    await image('7ans-' + W + '-cycle');
  },
  async miel() {
    await p.waitForTimeout(1200);
    await toucher(alveole, {etats: ['ferme', 'miel'], dc: 4, dr: 2}); await p.waitForTimeout(300); note('     toucher une autre alvéole →', await aide());
    for (let i = 0; i < 3; i++) { await toucher(alveole, {etats: ['nectar'], dr: 0}); await p.waitForTimeout(400); }
    await p.waitForTimeout(600); await image('7ans-' + W + '-ventile');
    await attendre(() => window.__ruche.etat().e.etape === 'fermer');
    await p.waitForTimeout(1500);
    for (let i = 0; i < 3; i++) { await toucher(alveole, {etats: ['nectar', 'miel'], dr: 0, k: 0, lancees: true}); await attendre(n => window.__ruche.etat().e.n2 > n, i); await p.waitForTimeout(300); }
    await quiz(true);
  },
  async danse(m) {
    for (let k = 0; k < m.manches.length; k++) {
      await attendre(() => !document.getElementById('dChoix').hidden && !window.__ruche.etat().bloque);
      await p.waitForTimeout(600); await image(`7ans-${W}-danse-${k}`); await pasDeDebordement('danse');
      if (k === 0) { await p.locator(`#dBoutons button[data-angle="270"]`).click(); await attendre(() => window.__ruche.etat().erreurs > 0); const t = await aide(); verifie(/vers le soleil/.test(t), 'danse : pas d’explication'); note('     erreur exprès →', t); await p.waitForTimeout(400); await image(`7ans-${W}-danse-aide`); }
      await p.locator(`#dBoutons button[data-angle="${m.manches[k].angle}"]`).click();
      await attendre(n => window.__ruche.etat().e.n > n, k);
    }
  }
};

try {
for (const age of ages) {
  note(`\n=== ${age} ans, ${W}×${H} ===`);
  await p.goto(base + 'index.html' + (DEBUT > 1 ? '?tout' : ''));
  await attendre(() => window.__ruche, null, 60000);
  await p.evaluate(() => { localStorage.removeItem('jeu-3d-abeilles'); localStorage.removeItem('cartes-album-4'); localStorage.removeItem('cartes-album-7'); });
  await p.reload(); await attendre(() => window.__ruche, null, 60000);
  await p.waitForTimeout(800); await image(`accueil-${W}`); await pasDeDebordement('accueil');
  const missions = await p.evaluate(async a => (await import('./donnees.js')).MISSIONS[a].map(m => JSON.parse(JSON.stringify(m))), age);
  await p.locator(`.age[data-age="${age}"]`).click();
  await attendre(() => window.__ruche.etat().ecran === 'rayon');
  await p.evaluate(() => window.__ruche.vite(8));
  await p.waitForTimeout(600); await image(`${age}ans-${W}-rayon-debut`); await pasDeDebordement('rayon');
  if (DEBUT === 1) verifie(await p.locator('.alv.fermee').count() === missions.length - 1, 'au début, seule la première mission doit être ouverte');
  await p.locator('.alv').nth(DEBUT - 1).click({force: true});
  for (let k = DEBUT - 1; k < Math.min(FIN, missions.length); k++) {
    const m = missions[k];
    await attendre(([id]) => { const e = window.__ruche.etat(); return e.ecran === 'jeu' && e.id === id && !e.bloque || (e.id === id && document.getElementById('quiz').hidden === false); }, [m.id]);
    await p.waitForTimeout(900);
    note(` mission ${k + 1} : ${m.id} (${m.type})`);
    await image(`${age}ans-${W}-m${k + 1}-debut`); await pasDeDebordement('mission ' + m.id);
    verifie(await p.evaluate(() => document.getElementById('mTexte').textContent.length > 5), 'consigne vide');
    await JOUER[m.type](m, age);
    await finDeMission(age, k, m);
  }
  if (DEBUT > 1 || FIN < missions.length) continue;
  await attendre(() => window.__ruche.etat().ecran === 'final');
  await p.waitForTimeout(800); await image(`${age}ans-${W}-final`); await pasDeDebordement('final');
  const garde = await p.evaluate(a => ({jeu: JSON.parse(localStorage.getItem('jeu-3d-abeilles')), album: JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}')}), age);
  verifie(Object.keys(garde.jeu.fait[age]).length === missions.length, 'progression non gardée');
  if (SANS_PAQUET) { verifie(garde.album.paquets === undefined, 'sans paquet.js, aucun paquet ne peut être donné'); note('   ✓ tout se joue sans paquet.js'); continue; }
  verifie(garde.album.paquets === missions.length, 'paquets de cartes : ' + garde.album.paquets + ' au lieu de ' + missions.length);
  note(`   progression gardée : ${Object.keys(garde.jeu.fait[age]).length} missions ; paquets reçus : ${garde.album.paquets}`);
  // rejouer une mission ne redonne pas de paquet, et la progression survit au rechargement
  await p.reload(); await attendre(() => window.__ruche, null, 60000);
  await p.locator(`.age[data-age="${age}"]`).click();
  await attendre(() => window.__ruche.etat().ecran === 'rayon');
  verifie(await p.locator('.alv.faite').count() === missions.length, 'après rechargement, toutes les alvéoles doivent être pleines');
  await p.waitForTimeout(500); await image(`${age}ans-${W}-rayon-fin`);
  await p.evaluate(() => window.__ruche.vite(8));
  await p.locator('.alv').nth(2).click({force: true});
  await attendre(() => { const e = window.__ruche.etat(); return e.ecran === 'jeu' && !e.bloque; });
  await JOUER[missions[2].type](missions[2], age === 4 ? 0 : 7.5);
  await attendre(() => !document.getElementById('bravo').hidden, null, 120000);
  verifie(await p.locator('#bPaquet').isHidden(), 'rejouer une mission ne doit pas redonner de paquet');
  verifie((await p.evaluate(a => JSON.parse(localStorage.getItem('cartes-album-' + a)).paquets, age)) === missions.length, 'un paquet a été redonné');
  note('   ✓ rejouer la mission 3 ne redonne pas de paquet');
  const fin = await etat(); note(`   images par seconde : ${fin.ips.toFixed(1)} (rendu logiciel), qualité tombée au palier ${fin.niveau}`);
}
} catch (err) {
  // quelque chose n'est jamais arrivé : on dit où en était le jeu, et on garde une image
  soucis.push('arrêt : ' + err.message.split('\n')[0]);
  note((err.stack || '').split('\n').filter(l => /jouer\.mjs/.test(l)).join('\n'));
  note(JSON.stringify(await p.evaluate(() => { const r = window.__ruche, a = r.monde.abeille; const et = JSON.parse(JSON.stringify(r.etat(), (k, v) => v && typeof v === 'object' && (v.isObject3D || v.parent || v.objet || v.modele) ? '[objet]' : v)); return {etat: et, abeille: {pos: a.pos, mode: a.mode, action: a.action, but: a.but && {pos: a.but.pos, type: a.but.cible && a.but.cible.type}}, aide: document.getElementById('aide').textContent}; })).slice(0, 900));
  if (captures) await p.screenshot({path: path.join(captures, 'arret.png')});
}
await nav.close(); srv.close();
note(soucis.length ? `\n${soucis.length} souci(s) :\n - ` + soucis.join('\n - ') : '\nTout est passé, aucune erreur de console.');
process.exit(soucis.length ? 1 : 0);
