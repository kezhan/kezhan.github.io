// node jeu-route/outils/jouer.js [adresse] [dossier-captures] [tailles] [rythme]
//   adresse  : http://localhost:8765/jeu-route/ par défaut (le site servi depuis sa racine : python3 -m http.server 8765)
//   captures : dossier où poser une image de chaque écran ('' ou - : pas d'images)
//   tailles  : tablette,tablette-debout,tablette-1024,telephone-couche,telephone (toutes par défaut), « - » : aucune (seulement les essais spéciaux)
//   rythme   : le temps du quartier accéléré (4 par défaut ; 1 = la vraie vitesse, bien plus long)
// Joue vraiment le jeu dans Chromium (Playwright), par des clics ou des touchers : les 8 missions des 4 ans et les 10 des 7 ans
// jusqu'au bout, à cinq tailles d'écran. Sur la tablette, chaque mission est jouée deux fois : une fois en se trompant partout
// (chaque erreur doit ouvrir une aide qui explique, les étoiles doivent baisser, trop d'erreurs = mission à refaire), puis sans
// faute (trois étoiles, paquet de cartes). Ailleurs : une erreur par mission. À chaque écran : rien hors de l'écran, rien de
// caché, pas de cible de moins de 44 px, pas de texte coupé, pas de panneau à faire défiler.
// Puis les essais spéciaux : robot qui tape au hasard, double toucher, deux doigts, sauvegarde abîmée, localStorage interdit,
// rechargement et retour en pleine mission, son coupé, voix absente ou sans voix française, paquet.js manquant, mouvement réduit,
// tirages différents d'une partie à l'autre. Code de sortie 1 au moindre souci.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-route/';
const CAP = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '';
const CHOIX = process.argv[4] || '';
const RYTHME = +(process.argv[5] || 4);
const soucis = [];
const dit = (ok, t) => { if (!ok) soucis.push(t); console.log((ok ? '  ok    ' : '  ECHEC ') + t); };
const souci = t => { soucis.push(t); console.log('  ECHEC ' + t); };
const pause = ms => new Promise(r => setTimeout(r, ms));
const TAILLES = [{ nom: 'tablette', w: 1180, h: 820 }, { nom: 'tablette-debout', w: 820, h: 1180 }, { nom: 'tablette-1024', w: 1024, h: 768 },
  { nom: 'telephone-couche', w: 844, h: 390, tactile: true }, { nom: 'telephone', w: 390, h: 844, tactile: true }];
const IDS = { 4: ['trottoir', 'bonhomme', 'gdg', 'voiture', 'bruits', 'ballon', 'boulangerie', 'ami'], 7: ['plan', 'sansfeu', 'garees', 'formes', 'panneaux', 'equipement', 'velo', 'angles', 'nuit', 'urgence'] };
// la règle des étoiles, redite ici pour la vérifier : 0 faute = 3, puis 2, puis 1 ; au-delà de la tolérance, la mission est à refaire
const TOL = { formes: 3, panneaux: 4, urgence: 3 };
function etoilesAttendues(age, id, fautes) { const tol = TOL[id] || (age === '4' ? 3 : 2); return fautes === 0 ? 3 : fautes <= Math.ceil(tol / 2) ? 2 : fautes <= tol ? 1 : 0; }
const vus = {};
// les libellés du jeu portent des espaces insécables avant ? ! : ;
const typo = s => s.replace(/ ([?!:;])/g, '\u00a0$1');

async function ouvrir(nav, t, opts = {}) {
  const ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, hasTouch: !!t.tactile, isMobile: !!t.tactile, deviceScaleFactor: t.tactile ? 2 : 1, reducedMotion: opts.calme ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.erreurs = []; p.tactile = !!t.tactile; p.taille = t; p.rythme = opts.rythme || RYTHME;
  p.on('console', m => { if (m.type() === 'error' && !(opts.sansPaquet && /paquet\.js|Failed to load resource/.test(m.text() + m.location().url))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  if (opts.sansPaquet) await p.route('**/cartes/paquet.js', r => r.abort());
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));       // pas de réseau extérieur pendant l'essai
  // le nom français de chaque bouton, gardé à part : le même robot joue ainsi quand l'écran est traduit (joueurs/langues.js)
  await p.addInitScript(() => document.addEventListener('DOMContentLoaded', () => { const E = Element.prototype, f = E.setAttribute; E.setAttribute = function (n, v) { if (n === 'aria-label') f.call(this, 'data-dit', v); return f.apply(this, arguments); }; }));
  if (opts.avant) await p.addInitScript(opts.avant);
  if (opts.depuis) await p.goto(opts.depuis);
  await p.goto(ADR); await p.waitForSelector('.age');
  await regler(p);
  return p;
}
const regler = p => p.evaluate(r => { if (window.Jeu && Jeu.rythme) Jeu.rythme(r); }, p.rythme);
async function cap(p, nom) { if (CAP) await p.screenshot({ path: CAP + '/' + nom + '.png' }); }
// toucher un élément : un vrai clic (ou un vrai toucher) ; s'il est caché par autre chose, c'est un souci
async function toucher(p, sel, quoi) {
  const l = typeof sel === 'string' ? p.locator(sel).first() : sel;
  try {
    await l.waitFor({ state: 'visible', timeout: 90000 });
    if (sel === '#suivant' || sel === '#refaire') await pause(460);      // le jeu ignore un toucher parti trop tôt (double toucher)
    // (les boutons qui « respirent » ne sont jamais immobiles : on vise leur centre nous-mêmes, après avoir vérifié que rien ne les couvre)
    const c = await l.evaluate(e => { e.scrollIntoView({ block: 'nearest' }); const q = e.getBoundingClientRect(), x = q.left + q.width / 2, y = q.top + q.height / 2, d = document.elementFromPoint(x, y); return { x, y, ok: !!d && (d === e || e.contains(d)), par: d ? (d.id || d.className.baseVal || d.className || d.tagName) + '' : 'rien (hors écran)' }; });
    if (!c.ok) souci((quoi || sel) + ' : caché par ' + c.par);
    if (!c.ok) await l.dispatchEvent('click'); else if (p.tactile) await p.touchscreen.tap(c.x, c.y); else await p.mouse.click(c.x, c.y);
  } catch (e) { souci((quoi || sel) + ' : impossible à toucher (' + String(e.message).split('\n')[0].slice(0, 90) + ')'); }
}
// deux touchers très rapprochés au même endroit (le double toucher d'un petit doigt)
async function double(p, sel) {
  const l = p.locator(sel).first(); await l.waitFor({ state: 'visible', timeout: 30000 });
  const c = await l.evaluate(e => { const q = e.getBoundingClientRect(); return { x: q.left + q.width / 2, y: q.top + q.height / 2 }; });
  await p.mouse.click(c.x, c.y); await pause(70); await p.mouse.click(c.x, c.y);
}
const actif = (p, sel) => p.waitForFunction(s => { const e = document.querySelector(s); return e && !e.closest('[hidden]') && e.getBoundingClientRect().width > 0; }, sel, { timeout: 90000 });

// mesures d'un écran : rien ne dépasse, rien n'est caché, rien n'est trop petit, rien n'est coupé
async function mesurer(p, ou) {
  const r = await p.evaluate(() => {
    const W = innerWidth, H = innerHeight, out = [], de = document.documentElement;
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) out.push('la page défile');
    const vis = el => { if (el.closest('[hidden]')) return false; const q = el.getBoundingClientRect(), s = getComputedStyle(el); return q.width > 0 && q.height > 0 && s.visibility !== 'hidden'; };
    const nom = b => (b.id || b.getAttribute('aria-label') || b.dataset.k || b.dataset.c || b.className.baseVal || b.className || b.tagName) + '';
    ['scene', 'accueil', 'carte', 'bravo'].forEach(id => { const s = document.getElementById(id); if (vis(s) && s.scrollHeight > s.clientHeight + 2) out.push('#' + id + ' à faire défiler (' + s.scrollHeight + ' > ' + s.clientHeight + ')'); if (vis(s)) { const q = s.getBoundingClientRect(); if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push('#' + id + ' dépasse de l’écran'); } });
    const voile = vis(document.getElementById('voile'));
    document.querySelectorAll('button, a, .zone').forEach(b => {
      if (!vis(b)) return; const q = b.getBoundingClientRect();
      if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) { out.push('hors écran : ' + nom(b)); return; }
      if (b.disabled) return;
      if (Math.min(q.width, q.height) < 43.5) out.push('cible de ' + Math.round(Math.min(q.width, q.height)) + ' px : ' + nom(b));
      if (voile && !b.closest('#voile')) return;
      const e = document.elementFromPoint(q.left + q.width / 2, q.top + q.height / 2);
      if (e && e !== b && !b.contains(e)) out.push(nom(b) + ' caché par ' + (e.id || e.className || e.tagName));
    });
    document.querySelectorAll('.act .mot, .carte, .mission b, #texte, .fait, #agentTexte, #bravoTexte, .numeros span, .age .quoi').forEach(e => { if (vis(e) && e.scrollWidth > e.clientWidth + 2) out.push('texte coupé : ' + e.textContent.slice(0, 30)); });
    const boite = s => { const e = typeof s === 'string' ? document.querySelector(s) : s; return e && vis(e) ? e.getBoundingClientRect() : null; };
    const croise = (a, b) => a && b && a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2;
    const haut = ['#retour', '#maison', '#num', '#redire', '#son'].map(boite), co = boite('#consigne'), hud = boite('#hud'), sc = boite('#scene');
    if (haut.some(b => croise(b, co))) out.push('la consigne recouvre la barre');
    if (croise(hud, co)) out.push('la consigne recouvre le feu ou le panneau');
    if (croise(sc, co)) out.push('la scène recouvre la consigne');
    if (co && (co.left < -1 || co.right > W + 1)) out.push('consigne hors écran');
    document.querySelectorAll('#actions .act, .regard').forEach(a => { const q = boite(a); if (croise(q, co)) out.push('la consigne recouvre un bouton'); if (croise(q, sc)) out.push('un bouton d’action recouvre la scène'); if (croise(q, hud)) out.push('un bouton recouvre le feu'); });
    if (voile) { const a = boite('#agent'); if (a && (a.left < -1 || a.top < -1 || a.right > W + 1 || a.bottom > H + 1)) out.push('l’aide dépasse de l’écran'); }
    return [...new Set(out)];
  });
  r.forEach(x => souci(ou + ' : ' + x));
  return r;
}
// la première fois qu'on voit un écran à une taille : on le mesure et on le prend en image
async function voir(p, J, etape, toujours) {
  const cle = p.taille.nom + '-' + J.age + '-' + (J.i + 1) + '-' + etape;
  if (vus[cle] && !toujours) return; vus[cle] = 1;
  await pause(Math.max(260, 700 / p.rythme)); await mesurer(p, cle); await cap(p, cle);
}

/* ───── les gestes d'un joueur ───── */
// après une erreur : l'agente doit expliquer (une vraie phrase), puis on continue
async function aide(p, J, quoi) {
  J.fautes++;
  try { await p.waitForSelector('#voile:not([hidden]) #agent.stop', { timeout: 5000 }); } catch (e) { souci(J.ou + ' : pas d’aide après l’erreur « ' + quoi + ' »'); return; }
  const txt = (await p.textContent('#agentTexte')).trim();
  if (txt.length < 30 || /essaie encore\s*[.!]?$/i.test(txt) && txt.length < 45) souci(J.ou + ' : aide trop courte après « ' + quoi + ' » : ' + txt);
  J.aides.push(txt);
  await voir(p, J, 'aide-' + quoi.replace(/[^a-zA-Z0-9À-ÿ]+/g, '_').slice(0, 24));
  await pause(450 / p.rythme + 30); await toucher(p, '#agentOk'); await p.waitForSelector('#voile', { state: 'hidden' });
}
async function info(p, J) { await p.waitForSelector('#voile:not([hidden]) #agent.info', { timeout: 90000 }); await voir(p, J, 'info' + (J.infos = (J.infos || 0) + 1)); await pause(450 / p.rythme + 30); await toucher(p, '#agentOk'); await p.waitForSelector('#voile', { state: 'hidden' }); }
const garde = p => pause(420 / p.rythme + 40);      // le jeu ignore les touchers juste après l'apparition d'une question (double toucher)
async function cibles(p, J, bon, mauvais) {
  bon = typo(bon); await actif(p, '.cible[data-dit="' + bon + '"]'); await p.waitForFunction(() => !Monde.enMouvement()); await voir(p, J, 'cibles-' + (J.nc = (J.nc || 0) + 1)); await garde(p);
  for (const m of (mauvais || []).map(typo)) if (J.erreur()) { await toucher(p, '.cible[data-dit="' + m + '"]'); await aide(p, J, m); await garde(p); }
  await toucher(p, '.cible[data-dit="' + bon + '"]');
}
async function choix(p, J, bon, mauvais) {
  bon = typo(bon); await actif(p, '#actions .act[data-dit="' + bon + '"]'); await voir(p, J, 'choix-' + (J.nq = (J.nq || 0) + 1)); await garde(p);
  for (const m of (mauvais || []).map(typo)) if (J.erreur()) { await toucher(p, '#actions .act[data-dit="' + m + '"]'); await aide(p, J, m); await garde(p); }
  await toucher(p, '#actions .act[data-dit="' + bon + '"]');
}
async function regards(p, J) {
  await actif(p, '#regG'); await voir(p, J, 'regards'); await garde(p);
  if (J.erreur()) { await toucher(p, '#regD'); J.fautes++; await pause(200); const t = await p.evaluate(() => document.getElementById('texte').textContent); if (!/gauche/.test(t)) souci(J.ou + ' : regarder d’abord à droite n’est pas expliqué (' + t + ')'); await garde(p); }
  await toucher(p, '#regG'); await p.waitForFunction(() => document.querySelectorAll('.pas-regard i.fait').length === 1);
  await toucher(p, '#regD'); await p.waitForFunction(() => document.querySelectorAll('.pas-regard i.fait').length === 2);
  await voir(p, J, 'regards-2');
  await toucher(p, '#regG');
}
// traverser au feu : z = [i, j, côté] du passage ; se tromper = appuyer quand le bonhomme est rouge
async function feu(p, J, z) {
  await actif(p, '#actions .act[data-dit="Traverser"]'); await voir(p, J, 'feu'); await garde(p);
  const attendre = vert => p.waitForFunction(a => { const z = Monde.C[a[0]][a[1]].zeb[a[2]], v = Monde.bonhomme(z), r = Monde.reste(z.car); return a[3] ? v && r > 3.4 : !v && r > 1.2 && z.car.etat !== (z.sens === 'ns' ? 'v' : 'h'); }, z.concat([vert]), { polling: 'raf', timeout: 90000 });
  if (J.erreur()) { await attendre(false); await toucher(p, '#actions .act[data-dit="Traverser"]'); await aide(p, J, 'bonhomme rouge'); await garde(p); }
  for (let k = 0; k < 4; k++) {
    await attendre(true); await toucher(p, '#actions .act[data-dit="Traverser"]');
    const rate = await Promise.race([p.waitForSelector('#voile:not([hidden])', { timeout: 1500 }).then(() => true, () => false), p.waitForFunction(() => !document.querySelector('#actions .act[data-dit="Traverser"]'), null, { timeout: 1500 }).then(() => false, () => false)]);
    if (!rate) return; J.fautes++; J.rates++; await toucher(p, '#agentOk'); await garde(p);
  }
}
// traverser sans feu : z = 'ecole' ou 'sacha' ; se tromper = appuyer quand une voiture roule vers le passage
async function sansFeu(p, J, z) {
  await actif(p, '#actions .act[data-dit="Traverser"]'); await voir(p, J, 'sansfeu'); await garde(p);
  if (J.erreur()) { const danger = await p.waitForFunction(k => !Monde.zebraDegage(Monde.Z[k], 130), z, { polling: 'raf', timeout: 15000 }).then(() => true, () => false);
    if (danger) { await toucher(p, '#actions .act[data-dit="Traverser"]'); const vu = await p.waitForSelector('#voile:not([hidden])', { timeout: 1500 }).then(() => true, () => false); if (vu) { await aide(p, J, 'une voiture arrive'); await garde(p); } } }
  for (let k = 0; k < 4; k++) {
    await p.waitForFunction(k => Monde.zebraDegage(Monde.Z[k], 300), z, { polling: 'raf', timeout: 90000 }); await toucher(p, '#actions .act[data-dit="Traverser"]');
    const rate = await p.waitForSelector('#voile:not([hidden])', { timeout: 900 }).then(() => true, () => false);
    if (!rate) return; J.fautes++; J.rates++; await toucher(p, '#agentOk'); await garde(p);
  }
}
async function zone(p, J, bon, mauvais) {
  await actif(p, '#scene [data-k="' + bon + '"]'); await voir(p, J, 'zones-' + bon); await garde(p);
  for (const m of mauvais) if (J.erreur()) { await toucher(p, '#scene [data-k="' + m + '"]'); await aide(p, J, m); await garde(p); }
  await toucher(p, '#scene [data-k="' + bon + '"]');
}
async function glisser(p, de, vers) {
  if (p.tactile) { const c = await p.context().newCDPSession(p), pt = (q) => [{ x: Math.round(q.x), y: Math.round(q.y) }];
    await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(de) });
    for (let k = 1; k <= 8; k++) { await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt({ x: de.x + (vers.x - de.x) * k / 8, y: de.y + (vers.y - de.y) * k / 8 }) }); await pause(16); }
    await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await c.detach();
  } else { await p.mouse.move(de.x, de.y); await p.mouse.down(); await p.mouse.move(vers.x, vers.y, { steps: 8 }); await p.mouse.up(); }
}
const panneauMontre = p => p.evaluate(() => { const s = document.querySelector('#scene .grosPanneau svg'), t = document.createElement('div'); return Object.keys(Dessins.P).find(k => { t.innerHTML = Dessins.panneau(k); return t.firstChild.innerHTML === s.innerHTML; }); });
const pipFait = (p, n) => p.waitForFunction(k => document.querySelectorAll('#scene .pips i.on').length === k && document.querySelector('#scene .pips i.la'), n, { timeout: 90000 }).catch(() => {});
async function numero(p, J, n) { for (const c of String(n)) await toucher(p, '#scene .clavier [data-c="' + c + '"]'); await toucher(p, '#scene .clavier [data-c="ok"]'); }

/* ───── les dix-huit missions, telles qu'un enfant les joue ───── */
const BRUITS = { 'Vroum': 'voiture', 'Brrrr': 'bus', 'Dring': 'velo', 'Pin-pon': 'pompiers', 'Vrrrr': 'moto', 'Bip': 'benne' };
const FAMILLE = { sensInterdit: 'interdiction', interditTous: 'interdiction', trente: 'interdiction', interditPietons: 'interdiction', interditVelos: 'interdiction', dangerEnfants: 'danger', dangerPassage: 'danger', dangerFeux: 'danger', dangerVelos: 'danger', dangerAutre: 'danger',
  pisteObligatoire: 'obligation', cheminPietons: 'obligation', toutDroit: 'obligation', aDroite: 'obligation', passage: 'indication', parking: 'indication', sensUnique: 'indication', pisteConseillee: 'indication', arretBus: 'indication' };
const MISSIONS = {
  trottoir: async (p, J) => {
    await cibles(p, J, 'Papa');
    await cibles(p, J, 'Le trottoir', ['La route']);
    await choix(p, J, 'Près des maisons', ['Près de la route']);
    await actif(p, '#actions .act.rouge'); await garde(p); await toucher(p, '#actions .act.rouge'); await voir(p, J, 'stop');
  },
  bonhomme: async (p, J) => { await choix(p, J, 'Le bonhomme vert', ['Le bonhomme rouge']); await feu(p, J, [1, 1, 'S']); },
  gdg: async (p, J) => { await cibles(p, J, 'Le passage piéton', ['La route, sans passage']); await regards(p, J); await sansFeu(p, J, 'ecole'); },
  voiture: async (p, J) => {
    await zone(p, J, 'rehausseur', ['volant', 'avant']);
    await actif(p, '#ceinture'); await pause(300); await voir(p, J, 'ceinture');
    const b = await p.locator('#ceinture').boundingBox(), pt = (x, y) => ({ x: b.x + x / 300 * b.width, y: b.y + y / 300 * b.height });
    await glisser(p, pt(84, 150), pt(223, 237));
    await zone(p, J, 'trottoir', ['route']);
  },
  bruits: async (p, J) => {
    const faits = [];
    for (let t = 0; t < 5; t++) {
      await pipFait(p, t); await actif(p, '#scene .rangee .carte:not(.attente)');
      const ono = (await p.evaluate(() => document.querySelector('#scene .fait').textContent)).trim(), bon = BRUITS[Object.keys(BRUITS).find(k => ono.indexOf(k) === 0)];
      if (!bon) { souci(J.ou + ' : bruit inconnu « ' + ono + ' »'); return; }
      if (!(await p.locator('#scene .rangee .carte[data-k="' + bon + '"]').count())) { souci(J.ou + ' : le véhicule du bruit n’est pas proposé'); return; }
      faits.push(bon); if (!t) await voir(p, J, 'bruit'); await garde(p);
      if (J.erreur()) { await toucher(p, '#scene .rangee .carte:not([data-k="' + bon + '"]):not(.pris)'); await aide(p, J, 'mauvais véhicule'); await garde(p); }
      await toucher(p, '#scene .rangee .carte[data-k="' + bon + '"]');
    }
    J.tirage = faits.join(',');
  },
  ballon: async (p, J) => { await cibles(p, J, 'La pelouse du parc', ['Le trottoir', 'La route']); await choix(p, J, 'S’arrêter et appeler Papa', ['Courir le chercher']); },
  boulangerie: async (p, J) => { await cibles(p, J, 'Papa'); await choix(p, J, 'On s’arrête', ['On passe vite devant']); await feu(p, J, [1, 0, 'E']); },
  ami: async (p, J) => { await cibles(p, J, 'Papa'); await cibles(p, J, 'Le passage piéton', ['La route, sans passage']); await regards(p, J); await sansFeu(p, J, 'sacha'); },

  plan: async (p, J) => { await choix(p, J, 'Chemin B', ['Chemin A', 'Chemin C']); await info(p, J); await choix(p, J, 'Chemin A', ['Chemin B', 'Chemin C']); await info(p, J); },
  sansfeu: async (p, J) => {
    await adulte(p, J, 'en sortant du gymnase'); await choix(p, J, 'Oui, en choisissant bien l’endroit', ['Non, c’est toujours interdit']);
    await cibles(p, J, 'Là où la vue est dégagée', ['Entre deux véhicules garés', 'Juste devant la dernière voiture garée']);
    await regards(p, J); await adulte(p, J, 'au bord du trottoir');
    await choix(p, J, 'Tout droit, en marchant', ['En biais, c’est plus court', 'En courant très vite']);
    await actif(p, '#actions .act[data-dit="Je traverse"]'); await voir(p, J, 'traverse'); await garde(p);
    const libre = (marge) => p.waitForFunction(m => { let d = 0; Monde.vehs.forEach(v => { const c = Math.cos(v.a); if (Math.abs(v.y - 980) > 34) return; if (c > .7) { const q = 2230 - (v.x + v.L / 2); if (q > -50 - m && q < Math.max(70, v.v * 2.5) + 30 + m) d = 1; } else if (c < -.7) { const q = (v.x - v.L / 2) - 2230; if (q > -50 - m && q < Math.max(70, v.v * 3.4) + 30 + m) d = 1; } }); return m < 0 ? d : !d; }, marge, { polling: 'raf', timeout: 60000 });
    if (J.erreur()) { const danger = await libre(-1).then(() => true, () => false); if (danger) { await toucher(p, '#actions .act[data-dit="Je traverse"]'); if (await p.waitForSelector('#voile:not([hidden])', { timeout: 1500 }).then(() => true, () => false)) { await aide(p, J, 'un véhicule arrive'); await garde(p); } } }
    for (let k = 0; k < 4; k++) { await libre(160); await toucher(p, '#actions .act[data-dit="Je traverse"]'); if (!(await p.waitForSelector('#voile:not([hidden])', { timeout: 900 }).then(() => true, () => false))) break; J.fautes++; J.rates++; await toucher(p, '#agentOk'); await garde(p); }
    await p.waitForFunction(() => Monde.acteurs.some(a => a.manteau === '#f5b93a' && a.y < 985), null, { timeout: 30000 }); await adulte(p, J, 'pendant la traversée');
  },
  garees: async (p, J) => {
    await adulte(p, J, 'entre les voitures');
    await choix(p, J, 'Non, il ne le voit pas', ['Oui, il le voit']); await info(p, J);
    await choix(p, J, 'Non', ['Oui']);
    await choix(p, J, 'Aller là où rien ne cache la route', ['Traverser très vite', 'Passer derrière la camionnette']);
    await cibles(p, J, 'Au ras des véhicules garés', ['Entre les véhicules, sur le trottoir', 'Sur la voie']); await info(p, J);
  },
  formes: async (p, J) => {
    const faits = [];
    for (let t = 0; t < 8; t++) {
      await pipFait(p, t); await actif(p, '#scene .familles .carte'); const id = await panneauMontre(p), f = FAMILLE[id]; faits.push(id);
      if (!f) { souci(J.ou + ' : panneau sans famille : ' + id); return; }
      if (!t) await voir(p, J, 'formes'); await garde(p);
      if (J.erreur()) { await toucher(p, '#scene .familles .carte:not([data-k="' + f + '"])'); await aide(p, J, 'mauvaise famille'); await garde(p); }
      await toucher(p, '#scene .familles .carte[data-k="' + f + '"]');
      if (!t) { await p.waitForFunction(() => document.querySelector('#scene .fait').textContent.length > 10); await voir(p, J, 'formes-fait'); }
    }
    J.tirage = faits.join(',');
    await actif(p, '#actions .act[data-dit="J’ai compris"]'); await voir(p, J, 'stop-cedez'); await garde(p); await toucher(p, '#actions .act[data-dit="J’ai compris"]');
  },
  panneaux: async (p, J) => {
    const faits = [];
    for (let t = 0; t < 12; t++) {
      await pipFait(p, t); await actif(p, '#scene .reponses .carte'); const id = await panneauMontre(p); faits.push(id);
      if (!(await p.locator('#scene .reponses .carte[data-k="' + id + '"]').count())) { souci(J.ou + ' : la bonne réponse n’est pas proposée pour ' + id); return; }
      if (!t) await voir(p, J, 'panneau'); await garde(p);
      if (J.erreur()) { await toucher(p, '#scene .reponses .carte:not([data-k="' + id + '"])'); await aide(p, J, 'mauvais sens'); await garde(p); }
      await toucher(p, '#scene .reponses .carte[data-k="' + id + '"]');
    }
    J.tirage = faits.join(',');
    if (new Set(faits).size !== 12) souci(J.ou + ' : un panneau est posé deux fois');
  },
  equipement: async (p, J) => {
    await actif(p, '#scene .objets .carte'); await voir(p, J, 'objets'); await garde(p);
    J.tirage = await p.evaluate(() => [...document.querySelectorAll('#scene .objets .carte')].map(c => c.dataset.k).join(','));
    for (const m of ['ecouteurs', 'telephone', 'tongs']) if (J.erreur()) { await toucher(p, '#scene .carte[data-k="' + m + '"]'); await aide(p, J, m); await garde(p); }
    for (const k of ['casque', 'sonnette', 'feuAvant', 'feuArriere', 'freins', 'catadioptres', 'gilet']) { await toucher(p, '#scene .carte[data-k="' + k + '"]'); await pause(60); }
    await voir(p, J, 'objets-fin');
  },
  velo: async (p, J) => {
    await cibles(p, J, 'La bande cyclable de droite', ['Le milieu de la chaussée', 'La bande cyclable d’en face']); await info(p, J);
    await choix(p, J, 'Il s’arrête au feu', ['Il passe : il est à vélo', 'Il passe par le trottoir']); await adulte(p, J, 'au feu');
    await choix(p, J, 'Bras droit tendu', ['Bras gauche tendu', 'Aucun geste']); await adulte(p, J, 'avant de tourner à droite');
    await choix(p, J, 'Il s’arrête, pied à terre, et regarde', ['Il ralentit et passe si c’est libre']); await adulte(p, J, 'au stop');
    await choix(p, J, 'Il regarde derrière lui, puis tend le bras gauche', ['Il tend le bras droit', 'Il tourne d’un coup']);
  },
  angles: async (p, J) => {
    await zone(p, J, 'derriere', ['cote', 'devant', 'gauche']);
    await actif(p, '#actions .act[data-dit="J’ai vu"]'); await voir(p, J, 'angles-morts'); await garde(p); await toucher(p, '#actions .act[data-dit="J’ai vu"]');
    await choix(p, J, 'Il attend derrière que le camion ait tourné', ['Il le double par la droite, vite']);
    await choix(p, J, 'Ils attendent que le bus soit parti', ['Ils traversent devant le bus', 'Ils traversent juste derrière le bus']);
  },
  nuit: async (p, J) => {
    await choix(p, J, 'Je le cherche…');
    await actif(p, '#scene .objets .carte'); await voir(p, J, 'tenue'); await garde(p);
    for (const m of ['sombre', 'capuche']) if (J.erreur()) { await toucher(p, '#scene .carte[data-k="' + m + '"]'); await aide(p, J, m); await garde(p); }
    for (const k of ['gilet', 'brassard', 'lampe']) { await toucher(p, '#scene .carte[data-k="' + k + '"]'); await pause(60); }
    await choix(p, J, 'C’est trop juste pour s’arrêter', ['Il a largement le temps', 'Il klaxonne et tout va bien']);
  },
  urgence: async (p, J) => {
    await actif(p, '#scene .ordre .carte'); await voir(p, J, 'ordre'); await garde(p);
    J.tirage = await p.evaluate(() => [...document.querySelectorAll('#scene .ordre .carte')].map(c => c.dataset.k).join(','));
    if (J.erreur()) { await toucher(p, '#scene .carte[data-k="s"]'); await aide(p, J, 'secourir d’abord'); await garde(p); }
    for (const k of ['p', 'a', 's']) { await toucher(p, '#scene .carte[data-k="' + k + '"]'); await pause(80); }
    for (const n of ['15', '18', '112']) {
      await p.waitForFunction(k => document.querySelector('#scene .clavier') && document.querySelectorAll('#scene .numeros b').length === k, ['15', '18', '112'].indexOf(n), { timeout: 90000 });
      await voir(p, J, 'telephone-' + n); await garde(p);
      if (n === '15' && J.erreur()) { await numero(p, J, '13'); await aide(p, J, 'le 13'); await garde(p); }
      if (n === '18' && J.mode === 'toutes') { await numero(p, J, '17'); await info(p, J); await garde(p); }      // un vrai numéro d'urgence, mais pas le bon : pas une faute
      await numero(p, J, n);
    }
    await actif(p, '#scene .ordre .carte[data-k="ou"]'); await voir(p, J, 'dire'); await garde(p);
    J.tirage += ' / ' + await p.evaluate(() => [...document.querySelectorAll('#scene .ordre .carte')].map(c => c.dataset.k).join(','));      // deux mélanges : le même ordre deux fois de suite est très rare
    for (const m of ['midi', 'raccroche']) if (J.erreur()) { await toucher(p, '#scene .carte[data-k="' + m + '"]'); await aide(p, J, m); await garde(p); }
    for (const k of ['ou', 'quoi', 'combien']) { await toucher(p, '#scene .carte[data-k="' + k + '"]'); await pause(80); }
  }
};

// à 7 ans, Noa n'est jamais seul au bord de la route ou sur la route : un adulte (Papa) est dessiné tout près de lui
async function adulte(p, J, quand) {
  const d = await p.evaluate(() => { const c = a => a.genre ? a.habit : a.manteau, noa = Monde.acteurs.find(a => c(a) === '#f5b93a'), papa = Monde.acteurs.find(a => c(a) === '#4fa866'); return noa && papa ? Math.hypot(noa.x - papa.x, noa.y - papa.y) : -1; });
  if (d < 0 || d > 60) souci(J.ou + ' : pas d’adulte à côté de Noa ' + quand + (d < 0 ? '' : ' (à ' + Math.round(d) + ' unités)'));
}
// jouer la mission ouverte. mode : 'parfait', 'une' (une erreur volontaire, à la question n° quelle) ou 'toutes'
async function jouer(p, age, i, mode, quelle) {
  const id = IDS[age][i], J = { age, i, id, mode, fautes: 0, rates: 0, aides: [], q: 0, ou: p.taille.nom + '-' + age + '-' + (i + 1) + ' ' + id };
  J.erreur = () => { const n = J.q++; return mode === 'toutes' || (mode === 'une' && n === quelle); };
  await p.waitForSelector('body[data-ecran="jeu"]');
  const fin = p.waitForSelector('body[data-ecran="bravo"]', { timeout: 240000 });
  fin.catch(() => {});
  try { await MISSIONS[id](p, J); await fin; } catch (e) { souci(J.ou + ' : la mission ne va pas au bout (' + String(e.message).split('\n')[0].slice(0, 110) + ')'); await cap(p, 'BLOCAGE-' + J.ou.replace(/ /g, '-')); J.bloque = true; return J; }
  J.etoiles = await p.locator('#etoiles i.on').count(); J.attendues = etoilesAttendues(age, id, J.fautes);
  J.paquet = await p.locator('#paquet').isVisible();
  return J;
}
const album = (p, age) => p.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0), age);
const progres = p => p.evaluate(() => JSON.parse(localStorage.getItem('route-progres') || 'null'));

async function jouerAge(p, age, taille, complet) {
  await toucher(p, '.age[data-age="' + age + '"]'); await p.waitForSelector('body[data-ecran="carte"]');
  const n = IDS[age].length, J0 = { age, i: -1 }; await voir(p, J0, 'missions-debut');
  for (let i = 0; i < n; i++) {
    const id = IDS[age][i], nom = age + ' ans, mission ' + (i + 1) + ' (' + id + ')';
    await p.waitForSelector('body[data-ecran="carte"]');
    if (await p.locator('.mission:disabled').count()) souci(nom + ' : une mission est fermée, alors que tout doit être ouvert');
    await toucher(p, '.mission[data-i="' + i + '"]');
    let J, avant = await album(p, age), dejaGagne = false;
    if (complet) {
      J = await jouer(p, age, i, 'toutes'); if (J.bloque) { await p.evaluate(a => Jeu.choisirAge(a), age); continue; }
      const txt = J.fautes + ' erreur(s) volontaire(s), ' + J.aides.length + ' aide(s) : ' + J.etoiles + ' étoile(s)';
      dit(J.etoiles === J.attendues, nom + ', en se trompant partout : ' + txt + (J.etoiles === J.attendues ? '' : ' au lieu de ' + J.attendues) + (J.attendues ? '' : ' → mission à refaire'));
      await voir(p, J, J.attendues ? 'bravo-erreurs' : 'a-refaire', true);
      if (!J.attendues) {
        const m = await progres(p); if ((m && m[age] && m[age][id]) || J.paquet || await album(p, age) !== avant) souci(nom + ' : mission ratée mais gardée comme réussie ou récompensée');
        if (i + 1 < n) { await toucher(p, '#maison'); await p.waitForSelector('body[data-ecran="carte"]'); if (await p.locator('.mission:disabled').count()) souci(nom + ' : ratée, et une mission s’est fermée'); await toucher(p, '.mission[data-i="' + i + '"]'); }
        else await toucher(p, '#refaire');
      } else { dejaGagne = true; if (!J.paquet || await album(p, age) !== avant + 1) souci(nom + ' : pas de paquet à la première réussite'); await toucher(p, '#refaire'); }
      const J1 = J; J = await jouer(p, age, i, 'parfait'); if (J.bloque) { await p.evaluate(a => Jeu.choisirAge(a), age); continue; }
      if (J1.tirage && J.tirage && J1.tirage === J.tirage) souci(nom + ' : même tirage deux parties de suite (' + J.tirage + ')');
    } else { J = await jouer(p, age, i, 'une', (TAILLES.indexOf(taille) + i) % 3); if (J.bloque) { await p.evaluate(a => Jeu.choisirAge(a), age); continue; } }
    const m = await progres(p), ap = await album(p, age);
    const okPaquet = dejaGagne ? (!J.paquet && ap === avant + 1) : (J.attendues ? J.paquet && ap === avant + 1 : !J.paquet && ap === avant);
    dit(J.etoiles === J.attendues && okPaquet && (!J.attendues || (m && m[age][id] >= J.etoiles)), nom + (complet ? ', sans faute' : ', ' + J.fautes + ' erreur(s)') + (J.rates ? ' (dont ' + J.rates + ' traversée(s) ratée(s) malgré le robot)' : '') + ' : ' + J.etoiles + ' étoile(s)' + (J.etoiles === J.attendues ? '' : ' au lieu de ' + J.attendues) + ', paquet ' + (okPaquet ? 'comme il faut' : 'PAS comme il faut') + ' (album : ' + ap + ')');
    await voir(p, J, 'bravo', true);
    if (!J.attendues) { souci(nom + ' : le robot n’a pas réussi la mission'); await p.evaluate(a => Jeu.choisirAge(a), age); continue; }
    if (i + 1 < n && i % 2 === 0) { await toucher(p, '#suivant'); await p.waitForSelector('body[data-ecran="jeu"]'); const num = await p.textContent('#num'); if (num.trim().indexOf((i + 2) + ' /') !== 0) souci(nom + ' : « Suivant » n’ouvre pas la mission ' + (i + 2) + ' (' + num + ')'); await toucher(p, '#maison'); }
    else if (i + 1 < n) await toucher(p, '#maison'); else await toucher(p, '#suivant');
  }
  await p.waitForSelector('body[data-ecran="carte"]');
  dit(await p.locator('.mission.faite').count() === n, age + ' ans : les ' + n + ' missions sont marquées réussies');
  await voir(p, J0, 'missions-fin', true);
}

/* ───── les essais spéciaux ───── */
const T0 = TAILLES[0];
const premiere = async (p, age) => { await toucher(p, '.age[data-age="' + (age || '4') + '"]'); await toucher(p, '.mission[data-i="0"]'); return jouer(p, age || '4', 0, 'parfait'); };
async function speciaux(nav) {
  let p, J;
  console.log('un robot qui tape au hasard');
  const robot = [];
  for (const [age, i] of [['4', 0], ['4', 3], ['4', 4], ['7', 0], ['7', 3], ['7', 4], ['7', 5], ['7', 9]]) {
    p = await ouvrir(nav, T0); await p.evaluate(a => { Jeu.choisirAge(a[0]); Jeu.lancer(a[1]); }, [age, i]);
    let taps = 0;
    for (let k = 0; k < 220 && await p.evaluate(() => document.body.dataset.ecran) === 'jeu'; k++) {
      const b = p.locator('#actions .act:visible, .cible:visible, #scene [data-k]:visible, #scene button:visible, .regard:visible, #agentOk:visible'), n = await b.count();
      if (n) { await b.nth(Math.floor(Math.random() * n)).click({ timeout: 500, force: true }).catch(() => {}); taps++; }
      await pause(110);
    }
    const fini = await p.evaluate(() => document.body.dataset.ecran) === 'bravo', et = fini ? await p.locator('#etoiles i.on').count() : 0, m = await progres(p);
    robot.push(et); dit(!(et === 0 && m && m[age][IDS[age][i]]), age + ' ans, mission ' + (i + 1) + ' (' + IDS[age][i] + ') : ' + taps + ' touchers au hasard → ' + (fini ? (et ? 'finie avec ' + et + ' étoile(s)' : 'à refaire, rien de gagné') : 'pas finie') + (p.erreurs.length ? ' ; erreurs : ' + p.erreurs[0] : ''));
    if (p.erreurs.length) souci('robot : erreur console ' + p.erreurs[0]);
    await p.context().close();
  }

  // une mission de deux ou trois questions peut tomber juste par chance (une fois sur neuf pour « plan ») : on juge l'ensemble
  const total = robot.reduce((s, e) => s + e, 0), parfaites = robot.filter(e => e === 3).length;
  dit(total <= 8 && parfaites <= 1, 'robot : ' + total + ' étoile(s) sur ' + robot.length * 3 + ' en tapant au hasard, ' + parfaites + ' mission(s) à trois étoiles (attendu : 8 au plus, une seule parfaite au plus)');

  console.log('double toucher, deux doigts');
  p = await ouvrir(nav, T0, { rythme: 1 });
  await double(p, '.age[data-age="7"]'); await p.waitForSelector('body[data-ecran="carte"]');
  await double(p, '.mission[data-i="0"]'); await p.waitForSelector('body[data-ecran="jeu"]');
  await actif(p, '#actions .act[data-dit="Chemin B"]'); await pause(600);
  await double(p, '#actions .act[data-dit="Chemin A"]');          // deux touchers rapides sur une mauvaise réponse : une seule aide, qui reste affichée
  await pause(250); dit(await p.locator('#voile').isVisible(), 'double toucher sur une mauvaise réponse : l’aide reste à l’écran (elle n’est pas refermée par le second toucher)');
  await pause(500); await double(p, '#agentOk'); await pause(200);
  dit(!(await p.locator('#voile').isVisible()) && await p.locator('#actions .act').count() === 3, 'double toucher sur « Je réessaie » : l’aide se ferme, la question est toujours là');
  await p.evaluate(() => { Jeu.lancer(2); });                                  // « Entre deux voitures » : trois questions de suite au même endroit
  await actif(p, '#actions .act[data-dit="Non, il ne le voit pas"]'); await pause(600); await double(p, '#actions .act[data-dit="Non, il ne le voit pas"]');
  await p.waitForSelector('#voile:not([hidden]) #agent.info'); await pause(600); await toucher(p, '#agentOk');
  await actif(p, '#actions .act[data-dit="Non"]'); await pause(600); await double(p, '#actions .act[data-dit="Non"]'); await pause(500);
  dit(!(await p.locator('#voile').isVisible()) && await p.locator('#actions .act').count() === 3, 'double toucher sur une bonne réponse : la question suivante n’est pas répondue par accident');
  dit(!p.erreurs.length, 'double toucher : aucune erreur' + (p.erreurs[0] ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();
  p = await ouvrir(nav, TAILLES[3], { rythme: 1 });
  await p.evaluate(() => { Jeu.choisirAge('7'); Jeu.lancer(0); }); await actif(p, '#actions .act[data-dit="Chemin B"]'); await pause(600);
  const c = await p.context().newCDPSession(p), bo = async s => { const b = await p.locator(s).boundingBox(); return { x: Math.round(b.x + b.width / 2), y: Math.round(b.y + b.height / 2) }; };
  const deux = async (s1, s2) => { const a = await bo(s1), b = await bo(s2); await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [Object.assign({ id: 1 }, a), Object.assign({ id: 2 }, b)] }); await pause(40); await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await pause(300); };
  await deux('#actions .act[data-dit="Chemin A"]', '#actions .act[data-dit="Chemin B"]');
  if (await p.locator('#voile').isVisible()) await toucher(p, '#agentOk');
  const vivant = await p.evaluate(() => document.body.dataset.ecran === 'jeu' && (document.querySelectorAll('#actions .act').length === 3 || document.querySelectorAll('#actions .act').length === 0));
  await deux('#retour', '#son');
  dit(vivant && !p.erreurs.length && /jeu-route/.test(p.url()), 'deux doigts en même temps sur deux réponses, puis sur deux boutons de la barre : le jeu reste jouable, aucune erreur');
  await p.evaluate(() => { Jeu.choisirAge('4'); Jeu.lancer(2); }); await p.evaluate(r => Jeu.rythme && Jeu.rythme(r), 4);
  await actif(p, '.cible[data-dit="Le passage piéton"]'); await p.waitForFunction(() => !Monde.enMouvement()); await pause(300); await toucher(p, '.cible[data-dit="Le passage piéton"]');
  await actif(p, '#regG'); await pause(500); await deux('#regG', '#regD'); await pause(200);
  const faits = await p.locator('.pas-regard i.fait').count();
  await toucher(p, '#regG'); await pause(150); await toucher(p, '#regD'); await pause(150); await toucher(p, '#regG');
  dit(faits <= 1 && await p.waitForSelector('#actions .act[data-dit="Traverser"]', { timeout: 8000 }).then(() => true, () => false) && !p.erreurs.length, 'deux doigts sur les deux flèches du regard : au plus un regard compté (' + faits + '), le geste se termine normalement');
  await p.context().close();

  console.log('sauvegarde abîmée, localStorage interdit');
  for (const [nom, val] of [['JSON cassé', '{"4":{"trottoir":3'], ['valeurs absurdes', '{"4":{"trottoir":99,"bonhomme":"abc","gdg":-4,"voiture":2.7,"__proto__":5},"7":{"plan":null,"zzz":3},"muet":"oui"}'], ['mauvais types', '{"4":"x","7":[1,2],"muet":1}'], ['un nombre', '42'], ['null', 'null']]) {
    p = await ouvrir(nav, T0, { avant: 'try { if (!sessionStorage.getItem("pose")) { sessionStorage.setItem("pose", "1"); localStorage.setItem("route-progres", ' + JSON.stringify(val) + '); } } catch (e) {}' });
    await toucher(p, '.age[data-age="4"]'); await p.waitForSelector('.mission');
    const et = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.querySelectorAll('.et i.on').length)), ouvertes = await p.locator('.mission:not(:disabled)').count();
    await toucher(p, '.mission[data-i="0"]'); J = await jouer(p, '4', 0, 'parfait');
    const m = await progres(p), propre = m && typeof m[4] === 'object' && !Array.isArray(m[4]) && typeof m[7] === 'object' && !Array.isArray(m[7]) && Object.keys(m[4]).concat(Object.keys(m[7])).every(k => { const v = m[k in m[4] ? 4 : 7][k]; return v === 1 || v === 2 || v === 3; }) && typeof m.muet === 'boolean';
    dit(et.every(x => x >= 0 && x <= 3) && ouvertes >= 1 && J.etoiles === 3 && propre && !p.erreurs.length, 'sauvegarde « ' + nom + ' » : le jeu s’ouvre (' + ouvertes + ' mission(s) ouverte(s), étoiles ' + et.join('') + '), la mission 1 se gagne, la sauvegarde est réparée' + (propre ? '' : ' — NON : ' + JSON.stringify(m)) + (p.erreurs[0] ? ' ; erreur : ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  p = await ouvrir(nav, T0, { avant: 'Storage.prototype.getItem = function () { throw new Error("interdit"); }; Storage.prototype.setItem = function () { throw new Error("interdit"); };' });
  J = await premiere(p); dit(J.etoiles === 3 && !J.paquet && !p.erreurs.length, 'localStorage interdit : la mission se joue et se gagne, sans paquet annoncé, sans erreur' + (p.erreurs[0] ? ' : ' + p.erreurs[0] : ''));
  await toucher(p, '#suivant'); await p.waitForSelector('body[data-ecran="jeu"]'); dit(true, 'localStorage interdit : la mission suivante s’ouvre quand même pendant la partie');
  await p.context().close();

  console.log('rechargement, retour, changement de taille en pleine mission');
  p = await ouvrir(nav, T0, { depuis: ADR.replace(/jeu-route\/.*$/, 'jeu-route/style.css') });
  J = await premiere(p); await toucher(p, '#suivant'); await actif(p, '#actions .act'); await p.reload(); await p.waitForSelector('.age'); await regler(p);
  await toucher(p, '.age[data-age="4"]');
  dit(await p.locator('.mission.faite').count() === 1 && await p.locator('.mission:disabled').count() === 0, 'rechargement en pleine mission : retour à l’accueil, la mission 1 reste gagnée');
  await toucher(p, '.mission[data-i="1"]'); await actif(p, '#actions .act');
  await p.setViewportSize({ width: 820, height: 1180 }); await pause(500); await mesurer(p, 'tablette tournée en pleine mission'); await cap(p, 'tablette-tournee');
  await p.setViewportSize({ width: 1180, height: 820 }); await pause(300);
  await toucher(p, '#maison'); await p.waitForSelector('body[data-ecran="carte"]');
  const reste = await p.evaluate(() => ({ a: Monde.acteurs.length, f: Monde.etat.fige, c: document.querySelectorAll('.cible, #actions .act').length, h: !document.getElementById('hud').hidden }));
  dit(!reste.a && !reste.f && !reste.c && !reste.h, 'quitter une mission par le bouton des missions : plus de personnage, de bouton ni de feu qui traîne');
  await p.goBack(); await pause(300); await p.goForward(); await p.waitForSelector('.age'); await regler(p);
  await toucher(p, '.age[data-age="4"]');
  dit(await p.locator('.mission.faite').count() === 1 && !p.erreurs.length, 'bouton retour du navigateur puis « suivant » : le jeu revient à l’accueil, la progression est gardée, aucune erreur' + (p.erreurs[0] ? ' : ' + p.erreurs[0] : ''));
  dit(await p.locator('#retour').getAttribute('href') === '../jeux/', 'le lien « Jeux » mène à ../jeux/');
  await p.context().close();

  console.log('son coupé, voix absente, voix non française');
  const fausseVoix = v => 'window.__dits = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { return ' + v + '; }, speak: function (u) { window.__dits.push({ t: u.text, v: u.voice ? u.voice.lang : "", l: u.lang }); }, cancel: function () {}, addEventListener: function () {} } });';
  p = await ouvrir(nav, T0, { avant: fausseVoix('[{ lang: "en-US", localService: true, name: "Samantha" }, { lang: "fr-CA", localService: false, name: "Amelie" }, { lang: "fr-FR", localService: true, name: "Thomas" }]') });
  J = await premiere(p); await pause(1200 );
  let d = await p.evaluate(() => window.__dits);
  dit(d.length >= 6 && d.every(x => x.v === 'fr-FR' && x.l === 'fr-FR') && d.some(x => /Touche Papa/.test(x.t)) && d.some(x => /trottoir/.test(x.t)) && d.every(x => !/[<>]/.test(x.t)), 'à 4 ans, tout est dit à voix haute, avec la voix française : ' + d.length + ' phrases (consignes, félicitations, règle)');
  await toucher(p, '#son'); const n0 = (await p.evaluate(() => window.__dits)).length;
  dit(await p.locator('#son').getAttribute('aria-pressed') === 'true' && (await progres(p)).muet === true, 'son coupé : le bouton le montre, le choix est gardé');
  await toucher(p, '#suivant'); await actif(p, '#actions .act'); await pause(400);
  dit((await p.evaluate(() => window.__dits)).length === n0, 'son coupé : plus aucune phrase dite');
  await toucher(p, '#redire'); await pause(100); dit((await p.evaluate(() => window.__dits)).length === n0 + 1, 'son coupé : le bouton « écouter la consigne » la dit quand même');
  await p.reload(); await p.waitForSelector('.age'); dit(await p.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : toujours coupé après rechargement');
  await p.context().close();
  p = await ouvrir(nav, T0, { avant: fausseVoix('[{ lang: "en-US", localService: true, name: "Samantha" }]') });
  J = await premiere(p); d = await p.evaluate(() => window.__dits);
  dit(J.etoiles === 3 && d.length >= 4 && d.every(x => x.l === 'fr-FR' && !x.v) && !p.erreurs.length, 'aucune voix française installée : le jeu demande du français (lang fr-FR) sans imposer la voix anglaise, et se joue');
  await p.context().close();
  p = await ouvrir(nav, T0, { avant: 'Object.defineProperty(window, "speechSynthesis", { configurable: true, value: undefined }); window.AudioContext = undefined; window.webkitAudioContext = undefined;' });
  J = await premiere(p); await toucher(p, '#suivant'); await p.waitForSelector('body[data-ecran="jeu"]');
  dit(J.etoiles === 3 && !p.erreurs.length && !(await p.locator('#redire').isVisible()), 'ni voix ni son (speechSynthesis et AudioContext absents) : le jeu se joue, le bouton « écouter » est retiré' + (p.erreurs[0] ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();

  console.log('sans paquet.js, mouvement réduit');
  p = await ouvrir(nav, T0, { sansPaquet: true, calme: true });
  J = await premiere(p);
  const anim = await p.evaluate(() => { const b = document.getElementById('bravo'); return getComputedStyle(b).animationName + ' ' + document.querySelectorAll('#fete i').length; });
  dit(J.etoiles === 3 && !J.paquet && await p.evaluate(() => typeof Paquet === 'undefined') && !p.erreurs.length, 'sans paquet.js : la mission se gagne, aucun paquet annoncé, aucune erreur');
  dit(anim === 'none 0', 'mouvement réduit : ni animation du panneau ni confettis (' + anim + ')');
  await toucher(p, '#maison'); await toucher(p, '.mission[data-i="1"]'); J = await jouer(p, '4', 1, 'parfait');
  dit(J.etoiles === 3 && !p.erreurs.length, 'mouvement réduit : la mission du bonhomme vert se joue jusqu’au bout');
  await p.context().close();
}

(async () => {
  const nav = await chromium.launch();
  for (const taille of TAILLES.filter(x => !CHOIX || CHOIX.split(',').indexOf(x.nom) >= 0)) {
    console.log(taille.nom + ' ' + taille.w + ' × ' + taille.h + (taille.tactile ? ' (tactile)' : '') + ', rythme × ' + RYTHME);
    const p = await ouvrir(nav, taille), avant = soucis.length;
    await pause(1300); await mesurer(p, taille.nom + '-accueil'); await cap(p, taille.nom + '-accueil');
    await jouerAge(p, '4', taille, taille === T0);
    await toucher(p, '#changer'); await p.waitForSelector('body[data-ecran="accueil"]');
    await jouerAge(p, '7', taille, taille === T0);
    dit(await album(p, '4') === 8 && await album(p, '7') === 10, 'paquets de cartes : 8 pour les 4 ans, 10 pour les 7 ans, un par mission, une seule fois');
    dit(soucis.length === avant, taille.nom + ' : aucun souci de mise en page, de cible, d’aide ni d’étoiles');
    dit(!p.erreurs.length, taille.nom + ' : aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
    await p.context().close();
  }
  if (!CHOIX || CHOIX === '-' || /speciaux/.test(CHOIX)) await speciaux(nav);
  await nav.close();
  console.log('\n' + (soucis.length ? soucis.length + ' souci(s) :\n  ' + [...new Set(soucis)].join('\n  ') : 'Tout est bon.'));
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
