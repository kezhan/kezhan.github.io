// Joue tous les chantiers dans un vrai navigateur : node outils/jouer.js [--captures dossier] [--taille 1180x820] [--voix oui] [--url http://…/jeu-ponts/]
// Il faut Playwright (npm i playwright, ou celui de la machine). Sans --url, la page est ouverte depuis le disque.
// 1) un joueur appliqué, aux deux âges, du premier chantier à l'inauguration puis au chantier libre, à chaque taille d'écran ;
// 2) un enfant pressé (toutes les erreurs, touches en rafale, objets lâchés n'importe où, retour à la carte et rechargement en plein chantier) ;
// 3) un appareil pauvre (mémoire interdite ou pleine, pas de voix ni de son, pas de paquet de cartes).
// À chaque écran : pas d'erreur JavaScript, aucun bouton hors de l'écran ou de moins de 44 px, pas de texte coupé,
// et chaque objet à attraper dans le dessin (planche, bloc, animal, poids, boulon) est visible, assez gros, et pas caché sous un bouton.
// Les solutions jouées sont celles de chantiers.js, que node verifier.js contrôle sans navigateur.
'use strict';
const path = require('path'), fs = require('fs');
const { chromium } = require('playwright');
const arg = n => { const i = process.argv.indexOf('--' + n); return i > 0 ? process.argv[i + 1] : ''; };
const URL0 = arg('url') || 'file://' + path.resolve(__dirname, '..', 'index.html');
const CAPT = arg('captures'), TAILLES = (arg('taille') || '1180x820,1024x768,820x1180,390x844,844x390').split(',').map(t => t.split('x').map(Number));
const CLE = 'ponts-progres';
let soucis = 0, controles = 0, nCapt = 0, CAPT_ON = true;
const note = (ok, quoi) => { controles++; if (!ok) { soucis++; console.log('  SOUCI ' + quoi); } };

// Dans la page : les boutons et les textes, puis les objets du dessin.
const AUDIT = () => {
  const W = innerWidth, H = innerHeight, pb = [], cv = document.getElementById('scene');
  const vu = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e), r = e.getBoundingClientRect(); return s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && r.width > 0 && r.height > 0; };
  const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.getAttribute('class') || '')) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 26) + ' »';
  document.querySelectorAll('button, a[href]').forEach(e => {
    if (!vu(e)) return; const r = e.getBoundingClientRect();
    if (!e.disabled && (r.width < 43.5 || r.height < 43.5)) pb.push('cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' : ' + nom(e));
    if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) { const p = e.closest('.panneau, .carton'); if (!(p && /auto|scroll/.test(getComputedStyle(p).overflowY))) pb.push('hors écran : ' + nom(e)); }
  });
  document.querySelectorAll('p, h1, h2, b, span, #num, button').forEach(e => {
    if (!vu(e)) return; const s = getComputedStyle(e), r = e.getBoundingClientRect();
    if (s.overflowX !== 'visible' && e.scrollWidth > e.clientWidth + 2) pb.push('texte coupé : ' + nom(e));
    if (s.overflowY !== 'visible' && s.overflowY !== 'auto' && e.scrollHeight > e.clientHeight + 2) pb.push('texte coupé en hauteur : ' + nom(e));
    if (!e.children.length && e.textContent.trim() && (r.left < -1 || r.right > W + 1 || r.top < -1 || r.bottom > H + 1) && !e.closest('.panneau, .carton')) pb.push('texte hors écran : ' + nom(e));
  });
  const boites = [...document.querySelectorAll('#barre > *, #actions > *, #tourne')].filter(vu).map(e => e.getBoundingClientRect());
  for (let i = 0; i < boites.length; i++) for (let j = i + 1; j < boites.length; j++) { const a = boites[i], b = boites[j]; if (a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2) pb.push('deux éléments de la barre se chevauchent'); }
  if (document.documentElement.scrollWidth > W + 1) pb.push('la page déborde en largeur');
  // les objets du dessin
  const e = window.__ponts.etat(), J = window.__ponts.jeu();
  if (e.ecran === 'jeu' && J && !J.demo) {
    const X = x => e.vue.ox + x * e.vue.s, Y = y => e.vue.oy + y * e.vue.s, objets = [];
    (J.planches || []).forEach(p => { if (p.etat === 'barge') objets.push(['planche', p.bx + p.l / 2, p.by + 8, p.l + 24, Math.min(2 * Math.max(21, 23 / e.vue.s), J.planches.some(q => q !== p && q.by !== p.by) ? 58 : 999)]); });
    (J.blocs || []).forEach(b => { if (b.etat === 'barge') { const voisin = Math.min(...J.blocs.filter(q => q !== b && q.etat === 'barge').map(q => Math.abs(q.bx - b.bx)).concat(999)); objets.push(['bloc', b.bx, b.by - b.h / 2, Math.min(Math.max(b.l + 16, 44 / e.vue.s), voisin), Math.max(b.h + 26, 44 / e.vue.s)]); } });
    (J.choix || []).forEach(a => { if (a.etat === 'barge') objets.push(['animal', a.bx, a.by - 30, 90, 90]); });
    if (J.niv.cables && J.niv.budget && !J.essai) objets.push(['choix poutre', 520, e.etabli, 160, 60], ['choix câble', 680, e.etabli, 160, 60]);
    (J.poids || []).forEach(q => { if (q.etat === 'barge') objets.push(['poids', q.x, q.y + 20, 76, 68]); });
    if (J.poids) for (let d = 1; d <= J.niv.bras; d++) { const a = J.vers(d * J.U, 7); objets.push(['cheville', a[0], a[1], J.U, 120]); }
    if (J.g) window.Physique.points(J.niv).forEach(q => objets.push(['boulon', J.g.x(q.c), J.g.y(q.r), 80, 80]));
    objets.forEach(o => {
      const x = X(o[1]), y = Y(o[2]), l = o[3] * e.vue.s, h = o[4] * e.vue.s;
      if (x < 8 || x > W - 8 || y < 8 || y > H - 8) pb.push(o[0] + ' hors de l’écran (' + Math.round(x) + ',' + Math.round(y) + ')');
      else if (document.elementFromPoint(x, y) !== cv) pb.push(o[0] + ' caché sous ' + nom(document.elementFromPoint(x, y)));
      // sur un téléphone couché, on tolère 29 px ; debout, le jeu demande de tourner l'écran : la taille n'y est pas contrôlée
      const mini = W < 620 && H > W ? 0 : Math.min(W, H) < 500 ? 29 : 43.5;
      if (Math.min(l, h) < mini) pb.push(o[0] + ' : zone sensible de ' + Math.round(l) + '×' + Math.round(h));
    });
  }
  return [...new Set(pb)];
};

async function ouvrir(nav, taille, prep, sansPaquet) {
  const ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: taille[0] < 900, locale: 'fr-FR' });
  if (prep) await ctx.addInitScript(prep);
  const page = await ctx.newPage(); page.fautes = []; page.taille = taille;
  if (sansPaquet) await page.route('**/cartes/paquet.js', r => r.abort());
  const clic = page.click.bind(page); page.click = (s, o) => clic(s, Object.assign({ force: true }, o));   // les boutons qui battent ne sont jamais « stables »
  page.on('pageerror', e => page.fautes.push(String(e)));
  page.on('console', m => { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load/.test(m.text())) page.fautes.push(m.text()); });
  await page.goto(URL0); await page.waitForSelector('.age');
  return page;
}
async function voir(page, nomEcran, capture) {
  const taille = page.taille; await page.waitForTimeout(250);
  const pb = await page.evaluate(AUDIT);
  note(!pb.length, taille.join('×') + ' ' + nomEcran + ' : ' + pb.join(' ; '));
  note(!page.fautes.length, nomEcran + ' : erreur JavaScript ' + page.fautes.join(' | ')); page.fautes = [];
  if (CAPT && CAPT_ON && capture !== false) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: path.join(CAPT, taille.join('x') + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
}
const etat = page => page.evaluate(() => window.__ponts.etat());
const attendre = (page, f, a, ms) => page.waitForFunction(f, a, { timeout: ms || 45000, polling: 100 });
// un point du chantier → un point de l'écran
const ecranDe = (page, x, y) => page.evaluate(([x, y]) => { const v = window.__ponts.etat().vue; return [v.ox + x * v.s, v.oy + y * v.s]; }, [x, y]);
async function toucher(page, x, y) { const p = await ecranDe(page, x, y); await page.mouse.move(p[0], p[1]); await page.mouse.down(); await page.mouse.up(); }
async function glisser(page, x1, y1, x2, y2) { const a = await ecranDe(page, x1, y1), b = await ecranDe(page, x2, y2); await page.mouse.move(a[0], a[1]); await page.mouse.down(); await page.mouse.move((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, { steps: 4 }); await page.mouse.move(b[0], b[1], { steps: 4 }); await page.mouse.up(); }
const J = (page, f, a) => page.evaluate(new Function('a', 'var J = window.__ponts.jeu(), P = window.Physique, CH = window.Chantiers; return (' + f + ')(a);'), a);
const phaseJeu = page => attendre(page, () => { const e = window.__ponts.etat(); return e.phase === 'jeu' && !e.essai; });

// Les erreurs d'un chantier : chacune doit être comptée, et le jeu doit revenir prêt à rejouer.
async function seTromper(page, type, nom) {
  const avant = (await etat(page)).erreurs;
  if (type === 'planche') {
    const fausses = await J(page, '() => J.planches.filter(p => P.jugerPlanche(J.niv, p.l) !== "bonne").map(p => [p.bx + p.l / 2, p.by + 8, P.jugerPlanche(J.niv, p.l)])');
    for (const f of fausses.slice(0, 2)) { await toucher(page, f[0], f[1]); await page.waitForTimeout(600); await voir(page, nom + '-planche-' + f[2], f === fausses[0]); await attendre(page, n => window.__ponts.etat().phase === 'jeu' && window.__ponts.etat().erreurs > n, (await etat(page)).erreurs); }
  } else if (type === 'pile') {
    // le plus petit bloc posé tout au bord du socle, puis un large par-dessus : la pile bascule
    const b = await J(page, '() => { var t = J.blocs.slice().sort((a, b) => a.l - b.l), base = J.sc.rochers[0]; return { petit: [t[0].bx, t[0].by - t[0].h / 2, t[0].l], gros: [t[t.length - 1].bx, t[t.length - 1].by - t[t.length - 1].h / 2], base: [base.x, base.y, base.l], memes: t[0].l === t[t.length - 1].l }; }');
    const bord = b.base[0] + b.base[2] / 2 + b.petit[2] / 2 - 14;
    await glisser(page, b.petit[0], b.petit[1], bord, b.base[1] - 60); await page.waitForTimeout(900);
    if ((await etat(page)).erreurs === avant) { await glisser(page, b.gros[0], b.gros[1], bord + (b.memes ? b.petit[2] / 2 - 10 : 30), b.base[1] - 120); await page.waitForTimeout(900); }
    await voir(page, nom + '-pile-tombe', true);
    await attendre(page, n => window.__ponts.etat().erreurs > n && window.__ponts.jeu().blocs.every(q => q.etat === 'barge' || q.etat === 'pile') && !window.__ponts.jeu().groupes.length, avant);
    const reste = await J(page, '() => J.pile.length'); for (let k = 0; k < reste; k++) { const h = await J(page, '() => { var b = J.pile[J.pile.length - 1]; return [b.x, b.y - b.h / 2]; }'); await toucher(page, h[0], h[1]); await page.waitForTimeout(700); }
  } else if (type === 'bascule') {
    // les plus lourds d'abord, jusqu'à ce que l'équilibre ne soit plus possible ; puis on fait redescendre tout le monde
    const lourds = await J(page, '() => J.choix.slice().sort((x, y) => CH.POIDS[y.type] - CH.POIDS[x.type]).map(a => [a.bx, a.by - 20, a.i])'), assis = [];
    for (const f of lourds) { if ((await etat(page)).erreurs > avant) break; await toucher(page, f[0], f[1]); await attendre(page, i => window.__ponts.jeu().choix[i].etat === 'assis', f[2]); assis.push(f[2]); await page.waitForTimeout(300); }
    await page.waitForTimeout(700); await voir(page, nom + '-bascule-penche', true);
    for (const i of assis) { const a = await J(page, 'i => { var a = J.choix[i]; return [a.x, a.y - 30]; }', i); await toucher(page, a[0], a[1]); await attendre(page, i => window.__ponts.jeu().choix[i].etat === 'barge', i); }
  } else if (type === 'balance' || type === 'pont') {
    await page.click('#tester'); await attendre(page, n => window.__ponts.etat().erreurs > n && !window.__ponts.etat().essai && window.__ponts.etat().phase !== 'essai' && window.__ponts.etat().phase !== 'retour', avant);
    const msg = await page.evaluate(() => document.getElementById('texte').textContent), consigne = await J(page, '() => J.niv.consigne');
    note(msg && msg !== consigne, nom + ' : l’échec est expliqué (« ' + msg + ' »)'); await voir(page, nom + '-' + type + '-echec', true);
    await page.click('#indice'); await page.waitForTimeout(300); await voir(page, nom + '-' + type + '-indice', true);
  }
  note((await etat(page)).erreurs > avant, nom + ' : l’erreur est comptée');
}

// Un chantier, joué juste avec la solution de chantiers.js.
async function resoudre(page, type) {
  if (type === 'planche') { const b = await J(page, '() => { var p = J.planches.filter(p => P.jugerPlanche(J.niv, p.l) === "bonne")[0]; return [p.bx + p.l / 2, p.by + 8]; }'); await phaseJeu(page); await toucher(page, b[0], b[1]); }
  else if (type === 'pile') {
    const ordre = await J(page, '() => J.niv.ordre');
    for (const i of ordre) { await phaseJeu(page); const b = await J(page, 'i => { var b = J.blocs[i]; return [b.bx, b.by - b.h / 2]; }', i); await attendre(page, i => window.__ponts.jeu().blocs[i].etat === 'barge', i); await toucher(page, b[0], b[1]); await attendre(page, i => window.__ponts.jeu().blocs[i].etat === 'pile', i); }
  } else if (type === 'bascule') {
    const sol = await J(page, '() => J.niv.solution.map(i => [J.choix[i].bx, J.choix[i].by - 20])');
    for (const s of sol) { await toucher(page, s[0], s[1]); await page.waitForTimeout(250); }
  } else if (type === 'balance') {
    const n = await J(page, '() => J.poids.length');
    for (let i = 0; i < n; i++) { const g = await J(page, 'i => { var q = J.poids[i], a = J.vers(J.niv.solution[i] * J.U, 7); return [q.x, q.y + 12, a[0], a[1] + 18]; }', i); await glisser(page, g[0], g[1], g[2], g[3]); await page.waitForTimeout(200); }
    note(await J(page, '() => J.poids.every((q, i) => q.d === J.niv.solution[i])'), 'balance : chaque poids est accroché où on l’a lâché');
    await page.click('#tester');
  } else if (type === 'pont') {
    const sol = await J(page, '() => J.niv.solution.map(p => [J.g.x(p[0]), J.g.y(p[1]), J.g.x(p[2]), J.g.y(p[3]), p[4] ? 1 : 0])');
    for (const p of sol) {
      if (await J(page, '() => J.cable') !== p[4]) { await toucher(page, p[4] ? 680 : 520, (await etat(page)).etabli); note(await J(page, '() => J.cable') === p[4], 'pont : on change de matière en touchant l’établi'); } await glisser(page, p[0], p[1], p[2], p[3]); await page.waitForTimeout(80); }
    note(await J(page, '() => J.poutres.length === J.niv.solution.length'), 'pont : ' + sol.length + ' poutres posées en glissant d’un boulon à l’autre');
    await page.click('#tester');
  }
}

// La question d'après (poids mystère, tirée ou poussée) : une erreur expliquée, puis la bonne réponse.
async function repondre(page, nom, capt) {
  await attendre(page, () => window.__ponts.etat().phase === 'question', null, 90000); await page.waitForTimeout(400);
  if (capt) await voir(page, nom + '-question');
  const q = await J(page, '() => ({ bonne: J.question.bonne, n: J.question.choix.length })'), faux = q.bonne ? 0 : 1;
  await page.click('#reponses button:nth-child(' + (faux + 1) + ')'); await page.waitForTimeout(300);
  note((await etat(page)).phase === 'question' && await page.locator('#reponses button:disabled').count() === 1, nom + ' : la mauvaise réponse est expliquée, on peut rejouer');
  if (capt) await voir(page, nom + '-question-faux');
  await page.click('#reponses button:nth-child(' + (q.bonne + 1) + ')');
}

async function partie(page, age, fautes, capt) {
  await page.click('.age[data-age="' + (age === '4' ? '4' : '7') + '"]'); await page.waitForSelector('#carte:not([hidden])');
  if (age === '9') { if (!await page.locator('#plusDifficile').isVisible()) { note(false, 'le bouton plus difficile manque'); return; } await page.click('#plusDifficile'); }
  if (capt) await voir(page, age + 'ans-carte');
  const n = await page.evaluate(a => window.Chantiers[a].length, age);
  await page.click('#pierres button.ici, #pierres li:first-child button');
  for (let i = 0; i < n; i++) {
    await attendre(page, i => window.__ponts.etat().index === i && window.__ponts.etat().ecran === 'jeu', i);
    const type = await J(page, '() => J.niv.type'), nom = age + 'ans-' + (i + 1) + '-' + type;
    await page.waitForTimeout(capt ? 700 : 200); if (capt) await voir(page, nom);
    if (fautes) await seTromper(page, type, nom);
    await resoudre(page, type);
    if (capt && (type === 'pont' || type === 'balance')) { await page.waitForTimeout(1800); await voir(page, nom + '-essai'); }
    if (await J(page, '() => !!(J.niv.mystere || J.niv.demande)')) await repondre(page, nom, capt);
    await attendre(page, () => window.__ponts.etat().gagne, null, 90000);
    await attendre(page, () => /bravo|final/.test(window.__ponts.etat().ecran));
    if (capt) { await page.waitForTimeout(700); await voir(page, nom + '-bravo'); }
    if (i < n - 1) { note(await page.locator('#suivant').isVisible(), nom + ' : bouton « suivant »'); await page.click('#suivant'); }
  }
  note((await etat(page)).ecran === 'final', age + ' ans : l’inauguration après le dernier chantier');
  if (page.sansPaquet !== 'libre') note(await page.locator('#paquet').isVisible() === !page.sansPaquet, age + ' ans : paquet de cartes ' + (page.sansPaquet ? 'non annoncé' : 'offert'));
  const faits = await page.evaluate(([c, a]) => { try { return JSON.parse(localStorage.getItem(c))[a].faits.length; } catch (e) { return -1; } }, [CLE, age]);
  if (!page.sansMemoire) note(faits === n, age + ' ans : les ' + n + ' chantiers sont gardés en mémoire (' + faits + ')');
}

// Le chantier libre : la tour de blocs (4 ans), le pont modèle sous des véhicules de plus en plus lourds (7 ans).
async function libre(page, age, capt) {
  await page.click('#finLibre'); await attendre(page, () => window.__ponts.etat().index === 'libre' && window.__ponts.etat().ecran === 'jeu');
  await page.waitForTimeout(500); if (capt) await voir(page, age + 'ans-libre');
  if (age === '4') {
    const n = await J(page, '() => J.blocs.length');
    for (let i = 0; i < n; i++) { await phaseJeu(page); const b = await J(page, 'i => { var b = J.blocs[i]; return [b.bx, b.by - b.h / 2]; }', i); await toucher(page, b[0], b[1]); await attendre(page, i => window.__ponts.jeu().blocs[i].etat === 'pile', i); }
    if (capt) await voir(page, '4ans-libre-tour');
    await attendre(page, () => window.__ponts.etat().ecran === 'bravo'); if (capt) await voir(page, '4ans-libre-bravo');
  } else {
    await resoudre(page, 'pont'); if (capt) { await page.waitForTimeout(2500); await voir(page, '7ans-libre-essai'); }
    await attendre(page, () => window.__ponts.etat().ecran === 'bravo', null, 150000); if (capt) { await page.waitForTimeout(500); await voir(page, '7ans-libre-bravo'); }
    const t = await page.evaluate(() => document.getElementById('bravoTitre').textContent); note(/véhicules sont passés|Incassable/.test(t), '7 ans, chantier libre : « ' + t + ' »');
  }
  await page.click('#maison'); await page.waitForSelector('#carte:not([hidden])'); await page.click('#changer'); await page.waitForSelector('#accueil:not([hidden])');
}

// L'enfant pressé.
async function enfant(nav) {
  const taille = [1024, 768]; let page = await ouvrir(nav, taille); CAPT_ON = !!arg('enfant');
  await partie(page, '4', true, true);   // toutes les erreurs, à chaque chantier
  await page.click('#finCarte'); await page.waitForSelector('#carte:not([hidden])'); await page.click('#changer');
  await partie(page, '7', true, true);
  await page.context().close();
  // touches en rafale sur la barge, objets lâchés dans le vide, bouton « suivant » en rafale
  page = await ouvrir(nav, taille); await page.click('.age[data-age="4"]'); await page.click('#pierres button.ici');
  await page.waitForTimeout(400);
  const pl = await J(page, '() => J.planches.map(p => [p.bx + p.l / 2, p.by + 8])');
  for (let t = 0; t < 4; t++) for (const p of pl) await toucher(page, p[0], p[1]);
  note(await J(page, '() => J.planches.filter(p => p.etat !== "barge" && p.etat !== "rentre").length') <= 1, 'planches en rafale : une seule part à la fois');
  await attendre(page, () => window.__ponts.etat().gagne || window.__ponts.etat().phase === 'jeu');
  if (!(await etat(page)).gagne) { await glisser(page, pl[0][0], pl[0][1], 600, 660); await page.waitForTimeout(700); note((await etat(page)).phase === 'jeu', 'planche lâchée dans l’eau : elle revient sur la barge, rien n’est compté'); await resoudre(page, 'planche'); }
  await attendre(page, () => window.__ponts.etat().ecran === 'bravo');
  for (let t = 0; t < 5; t++) await page.click('#suivant', { timeout: 400 }).catch(() => {});
  await page.waitForTimeout(400); note((await etat(page)).index === 1 && (await etat(page)).ecran === 'jeu', '« suivant » en rafale : un seul chantier d’avance');
  // retour à la carte en plein chantier, puis rechargement en plein chantier
  await page.click('#maison'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(2500);
  note(await page.locator('#pierres button.fait').count() === 1 && await page.locator('#pierres button:disabled').count() === 0, 'retour à la carte : 1 chantier fait, tous ouverts');
  await page.click('#pierres button.ici'); await page.waitForTimeout(500); await page.reload(); await page.waitForSelector('.age');
  await page.click('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
  note(await page.locator('#pierres button.fait').count() === 1, 'rechargement en plein chantier : la progression est gardée');
  await voir(page, 'enfant-rafales', false); await page.context().close();
  // 7 ans : plus de poutres que permis, poutre reprise, « tester » en rafale, retour à la carte pendant l'essai
  page = await ouvrir(nav, taille); await page.click('.age[data-age="7"]'); await page.click('#pierres button.ici'); await page.waitForTimeout(400);
  const pts = await J(page, '() => P.points(J.niv).map(q => [J.g.x(q.c), J.g.y(q.r), q.c, q.r])');
  for (const a of pts) for (const b of pts) if (a !== b && Math.abs(a[2] - b[2]) <= 1 && Math.abs(a[3] - b[3]) <= 1 && a[2] * 10 + a[3] < b[2] * 10 + b[3]) await glisser(page, a[0], a[1], b[0], b[1]);
  note(await J(page, '() => J.poutres.length <= J.niv.budget'), 'pas plus de poutres que le budget, même en tirant partout');
  for (let t = 0; t < 5; t++) await page.click('#tester', { timeout: 300 }).catch(() => {});
  await page.waitForTimeout(600); await page.click('#maison'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(4000);
  note((await etat(page)).ecran === 'carte', 'retour à la carte pendant un essai : pas de « bravo » qui surgit'); await voir(page, 'enfant-7ans', false);
  await page.context().close();
  // anciennes sauvegardes : abîmée, d'une autre forme, avec des valeurs fausses, et une vraie partie en cours
  for (const [nom, v, faits] of [['abîmée', '{"4":', 0], ['tableau', '[1,2]', 0], ['mauvais types', '{"son":"non","4":{"faits":"tout"},"7":{"faits":[1,"x",99,-1,1],"record":"beaucoup"}}', 0], ['sans 7 ans', '{"4":{"faits":[0,1,2]}}', 3], ['partie en cours', '{"son":false,"4":{"faits":[0,1]},"7":{"faits":[0],"record":3}}', 2]]) {
    page = await ouvrir(nav, taille, 'try { if (!sessionStorage.getItem("pose")) { localStorage.setItem("' + CLE + '", ' + JSON.stringify(v) + '); sessionStorage.setItem("pose", "1"); } } catch (e) {}');
    await page.click('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
    note(await page.locator('#pierres button.fait').count() === faits, 'sauvegarde ' + nom + ' : le jeu démarre, ' + faits + ' chantier(s) gardé(s)');
    await page.click('#changer'); await page.click('.age[data-age="7"]'); await page.click('#pierres button.ici'); await page.waitForTimeout(300);
    await voir(page, 'sauvegarde-' + nom, false); await page.context().close();
  }
  CAPT_ON = true; console.log('l’enfant pressé : fait');
}

// L'appareil pauvre.
async function pauvre(nav) {
  const taille = [1024, 768]; CAPT_ON = false;
  const cas = [
    ['mémoire interdite', 'Object.defineProperty(window, "localStorage", { get() { throw new Error("interdit"); } });', 'libre', true],
    ['mémoire pleine', 'Storage.prototype.setItem = function () { throw new DOMException("plein", "QuotaExceededError"); };', 'libre', true],
    ['ni voix ni son', 'delete window.speechSynthesis; try { delete Window.prototype.speechSynthesis; } catch (e) {} window.SpeechSynthesisUtterance = undefined; window.AudioContext = undefined; window.webkitAudioContext = undefined;', false, false],
    ['sans paquet de cartes', '', true, false]
  ];
  for (const [nom, prep, paquet, sansMemoire] of cas) {
    const page = await ouvrir(nav, taille, prep || undefined, paquet === true); page.sansPaquet = paquet; page.sansMemoire = sansMemoire;
    await partie(page, '4', false, false); await page.click('#finCarte'); await page.waitForSelector('#carte:not([hidden])'); await page.click('#changer'); await partie(page, '7', false, false);
    await voir(page, 'pauvre-' + nom, false); note(true, nom + ' : les deux parties vont au bout'); await page.context().close();
  }
  CAPT_ON = true; console.log('l’appareil pauvre : fait');
}

// À 4 ans on ne lit pas : chaque écran parle, se réécoute avec #redire, et se tait quand on coupe le son.
async function voix(nav) {
  const page = await ouvrir(nav, [1024, 768], 'window.__dit = []; Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices() { return []; }, cancel() { window.__dit.push("[stop]"); }, speak(u) { window.__dit.push(u.text); } } });');
  const entendre = async (re, quoi) => {
    const ok = await page.waitForFunction(s => window.__dit.some(t => new RegExp(s).test(t)), re.source, { timeout: 15000 }).then(() => true, () => false);
    note(ok, 'voix, ' + quoi + ' : ' + (await page.evaluate(() => window.__dit.slice(-3).join(' / ')))); await page.evaluate(() => { window.__dit = []; });
  };
  const redire = async (re, quoi) => { await page.click('#redire'); await entendre(re, quoi + ' se réécoute'); };
  await page.click('.age[data-age="4"]'); await entendre(/caillou rouge|red stone/, 'la carte'); await redire(/caillou rouge|red stone/, 'la carte'); await voir(page, 'voix-carte');
  await page.click('#pierres button.ici'); await entendre(/Touche une planche|Touch a plank/, 'la consigne'); await redire(/Touche une planche|Touch a plank/, 'la consigne');
  await seTromper(page, 'planche', 'voix'); await entendre(/Trop (longue|courte)|Too (long|short)/, 'l’erreur');
  await resoudre(page, 'planche'); await entendre(/(Bravo.*bouton vert|Well done.*green button)/, 'le bravo'); await redire(/bouton vert|green button/, 'le bravo'); await voir(page, 'voix-bravo');
  await page.click('#son'); note(await page.evaluate(() => window.__dit.indexOf('[stop]') >= 0), 'voix : couper le son la fait taire');
  await page.evaluate(() => { window.__dit = []; }); await page.click('#suivant'); await page.waitForTimeout(1200);
  note(await page.evaluate(() => window.__dit.every(t => t === '[stop]')), 'voix : son coupé, rien n’est dit');
  await page.click('#maison'); await page.click('#changer'); await page.click('.age[data-age="7"]'); await page.waitForTimeout(300);
  note(await page.locator('#redire').isHidden(), 'à 7 ans, on lit : pas de bouton réécouter');
  await page.context().close(); console.log('la voix : fait');
}

(async () => {
  const nav = await chromium.launch();
  if (arg('voix')) { await voix(nav); console.log(controles + ' contrôles, ' + soucis + ' souci(s)'); await nav.close(); process.exit(soucis ? 1 : 0); }
  if (arg('seule9')) {      // seulement la série difficile, avec toutes les erreurs
    for (const taille of TAILLES) {
      const page = await ouvrir(nav, taille, 'try { localStorage.setItem("' + CLE + '", ' + JSON.stringify('{"7":{"faits":[0,1,2,3,4,5,6,7,8,9]}}') + '); } catch (e) {}');
      await partie(page, '9', true, true); await voir(page, '9ans-inauguration'); console.log(taille.join('×') + ' : série difficile'); await page.context().close();
    }
    console.log(controles + ' contrôles, ' + soucis + ' souci(s)'); await nav.close(); process.exit(soucis ? 1 : 0);
  }
  for (const taille of TAILLES) {
    const page = await ouvrir(nav, taille);
    await voir(page, 'accueil');
    for (const age of ['4', '7']) { await partie(page, age, false, true); await voir(page, age + 'ans-inauguration'); await libre(page, age, true); }
    if (!arg('sans9')) { await partie(page, '9', arg('fautes9') === 'oui', true); await voir(page, '9ans-inauguration'); }
    const album = await page.evaluate(() => [localStorage.getItem('cartes-album-4'), localStorage.getItem('cartes-album-7')]);
    note(/"paquets":1/.test(album[0]) && /"paquets":[12]/.test(album[1]), 'un paquet par âge dans l’album : ' + album.join(' '));
    console.log(taille.join('×') + ' : deux parties complètes et les deux chantiers libres');
    await page.context().close();
  }
  if (!arg('taille') || arg('enfant')) { await voix(nav); await enfant(nav); await pauvre(nav); }
  console.log(controles + ' contrôles, ' + soucis + ' souci(s)');
  await nav.close(); process.exit(soucis ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
