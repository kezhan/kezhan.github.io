// Joue tout « Le jardin des énigmes » comme un enfant (en touchant l'écran), aux deux âges et à cinq tailles, et vérifie
// les invariants : pas d'erreur console, rien hors écran ni caché, cibles d'au moins 44 px, pas de texte coupé, fin atteinte.
// Sort en code 1 au premier souci.
//
//   node jeu-logique/outils/jouer.js <url de base> <dossier de captures> [options]
//     <url de base>   l'adresse qui sert la racine du site (ex. http://127.0.0.1:8204/) ou directement le dossier du jeu
//     --rapide        mouvement réduit (attentes du jeu raccourcies), sans fautes volontaires ni épreuves
//     --tailles=1180x820,844x390     --ages=4,7     --sans-epreuves     --epreuves-seules     --epreuve=<mot du nom>     --sans-fautes     --sans-glisser     --ensemble=3 (parties en parallèle)
//     --tout          ne s'arrête pas au premier défaut d'affichage : les liste tous (et sort quand même en code 1)
//
// La solution de chaque énigme est lue dans la page (window.Jardin.etat.mod.p), mais tout est joué par de vrais touchers
// (page.touchscreen, CDP Input.dispatchTouchEvent pour glisser) ou de vrais clics de souris, aux coordonnées des éléments :
// un élément caché par un autre ou hors de l'écran fait donc échouer la partie.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');

const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
function option(nom, defaut) { const a = args.find(x => x.startsWith('--' + nom + '=')); return a ? a.split('=')[1] : defaut; }
let BASE = libres[0] || 'http://127.0.0.1:8204/';
if (!/\/$/.test(BASE)) BASE += '/';
const JEU = /jeu-logique\/$/.test(BASE) ? BASE : BASE + 'jeu-logique/';
const DOSSIER = libres[1] || path.join(process.cwd(), 'captures-jeu-logique');
const RAPIDE = args.includes('--rapide');
const FAUTES = !RAPIDE && !args.includes('--sans-fautes');
const EPREUVES = !RAPIDE && !args.includes('--sans-epreuves');
const TAILLES = option('tailles', '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
const AGES = option('ages', '4,7').split(',');
const ENSEMBLE = +option('ensemble', 3);
const GLISSER = !args.includes('--sans-glisser'), TOUT = args.includes('--tout'), releves = [];
const SOURIS = ['1024x768'];   // cette taille est jouée à la souris, les autres au doigt

class Souci extends Error {}
const attendre = ms => new Promise(r => setTimeout(r, ms));
function dire(...a) { console.log(...a); }

// ------------------------------------------------------------------------------------------------ la page
async function ouvrir(navigateur, W, H, o = {}) {
  const contexte = await navigateur.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: false, deviceScaleFactor: 1,
    reducedMotion: o.reduit ? 'reduce' : 'no-preference', locale: 'fr-FR' });
  const page = await contexte.newPage();
  page.soucis = []; page.nom = o.nom || W + 'x' + H; page.doigt = o.doigt !== false; page.reduit = !!o.reduit;
  // le réseau extérieur (polices) : une feuille vide, pour ne dépendre de rien
  await contexte.route(u => !/^https?:\/\/(127\.0\.0\.1|localhost)/.test(u.href), r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  if (o.sansPaquet) await contexte.route(/cartes\/paquet\.js/, r => r.fulfill({ status: 404, body: 'absent' }));
  page.on('pageerror', e => page.soucis.push('erreur de script : ' + e.message));
  page.on('console', m => { if (m.type() === 'error' && !(o.sansPaquet && /404/.test(m.text()))) page.soucis.push('console : ' + m.text()); });
  if (o.avant) await page.addInitScript(o.avant);
  if (o.stockage !== undefined) await page.addInitScript(v => { try { localStorage.setItem('jardin-enigmes', v); } catch (e) { /* rien */ } }, o.stockage);
  await page.goto(JEU, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.Jardin && document.body.dataset.ecran === 'accueil');
  await attendre(450);   // le jeu ignore les touchers pendant 380 ms après un changement d’écran (anti double toucher)
  return page;
}
function sansSouci(page, ou) { if (page.soucis.length) throw new Souci('[' + page.nom + '] ' + ou + ' : ' + page.soucis.join(' | ')); }

// attend que les animations qui finissent soient finies (les battements sans fin ne comptent pas)
async function repos(page, max = 2500) {
  await page.waitForFunction(() => !document.getAnimations().some(a => { const t = a.effect && a.effect.getComputedTiming(); return t && t.iterations !== Infinity && a.playState === 'running'; }), null, { timeout: max }).catch(() => {});
}

// ------------------------------------------------------------------------------------------------ les invariants
// Tout ce qui se touche doit être dans l'écran, assez grand, et vraiment atteignable (pas recouvert, pas sorti par un défilement).
async function invariants(page, ou) {
  await repos(page);
  const pbs = await page.evaluate(() => {
    const W = innerWidth, H = innerHeight, ecran = document.body.dataset.ecran, pbs = [];
    const racines = { accueil: '#accueil', carte: '#carte', jeu: '#jeu', bravo: '#bravo', final: '#final' };
    const boite = document.querySelector(racines[ecran]);
    const vus = (sel, dans) => Array.from((dans || document).querySelectorAll(sel)).filter(e => {
      if (e.closest('[hidden]')) return false; const s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none' && e.getClientRects().length;
    });
    const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.className.baseVal !== undefined ? e.className.baseVal : e.className).trim().split(/\s+/).join('.')) + (e.dataset && e.dataset.i !== undefined ? '[' + e.dataset.i + ']' : '');
    const touchables = vus('#barre a, #barre button').concat(vus('a, button, .piece, .cible, .marque, .touche', boite));
    touchables.forEach(e => {
      if (e.id === 'pieces') return;                                           // la table de la balance : un conteneur
      if (e.matches('.case') && !e.matches('.cible')) return;                    // case déjà remplie d'une grille : on n'y touche pas
      if (e.disabled) return;
      const r = e.getBoundingClientRect(), l = e.offsetWidth || r.width, h = e.offsetHeight || r.height;
      if (l < 43.5 || h < 43.5) pbs.push('cible trop petite ' + nom(e) + ' ' + Math.round(l) + 'x' + Math.round(h));
      if (r.left < -3 || r.top < -3 || r.right > W + 3 || r.bottom > H + 3) { pbs.push('hors écran ' + nom(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round)); return; }
      const x = (r.left + r.right) / 2, y = (r.top + r.bottom) / 2, sous = document.elementFromPoint(x, y);
      if (!sous || !(e.contains(sous) || sous.contains(e))) pbs.push('caché ' + nom(e) + ' par ' + (sous ? nom(sous) : 'rien'));
    });
    // les cases du labyrinthe
    if (ecran === 'jeu') vus('.labyrinthe .pas').slice(0, 1).forEach(e => { const r = e.getBoundingClientRect(); if (r.width < 43.5) pbs.push('case de labyrinthe trop petite ' + Math.round(r.width)); });
    // rien d'important ne dépasse de l'écran
    vus('.parterre, .rue, .enquete, .suite, .pesees, .chercher, #bulle, #plateau, .panneau, .carton, .carteIndice, .indicesTexte, .tableD, .rangement, .journal, #outil, .etoiles', document).forEach(e => {
      if (ecran === 'bravo' && e.closest('#jeu')) return;
      const r = e.getBoundingClientRect(); if (r.left < -3 || r.top < -3 || r.right > W + 3 || r.bottom > H + 3) pbs.push('dépasse de l’écran ' + nom(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round));
    });
    // texte coupé ou qu'il faut faire défiler
    vus('#consigne, #bulle, #plateau, #pieces, #nomNiv span, .indicesTexte, .panneau, .carton, .histoire, #bravoTexte, .age, .choix button, .choix a, #paquet, .journal li, .nbPesees, .pesee figcaption, .rangement small, .tete small, .coin small, #retour', document).forEach(e => {
      if (ecran === 'bravo' && e.closest('#jeu')) return;
      if (e.scrollHeight > e.clientHeight + 2 || e.scrollWidth > e.clientWidth + 2) pbs.push('texte coupé ou à faire défiler ' + nom(e) + ' (' + e.scrollWidth + 'x' + e.scrollHeight + ' dans ' + e.clientWidth + 'x' + e.clientHeight + ')');
    });
    // le casse-tête ne passe pas sous la bulle ni sous les pièces
    if (ecran === 'jeu') {
      const z = document.querySelector('#zone').firstElementChild, b = document.querySelector('#bulle').getBoundingClientRect(), p = document.querySelector('#plateau').getBoundingClientRect();
      if (z) { const r = z.getBoundingClientRect(); [['la bulle', b], ['les pièces', p]].forEach(q => { const dx = Math.min(r.right, q[1].right) - Math.max(r.left, q[1].left), dy = Math.min(r.bottom, q[1].bottom) - Math.max(r.top, q[1].top); if (dx > 4 && dy > 4) pbs.push('le casse-tête passe sous ' + q[0] + ' (' + Math.round(dx) + 'x' + Math.round(dy) + ')'); }); }
    }
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) pbs.push('la page déborde');
    return pbs;
  });
  if (pbs.length && TOUT) { pbs.forEach(x => { const l = '[' + page.nom + '] ' + ou + ' : ' + x; releves.push(l); dire('  !!  ' + l); }); }
  else if (pbs.length) throw new Souci('[' + page.nom + '] ' + ou + ' : ' + pbs.join(' ; '));
  sansSouci(page, ou);
}
async function capture(page, dossier, nom) {
  if (!dossier) return; fs.mkdirSync(dossier, { recursive: true });
  await page.screenshot({ path: path.join(dossier, nom + '.png') });
}

// ------------------------------------------------------------------------------------------------ toucher
async function centre(page, sel, o = {}) {
  const r = await page.evaluate(([sel, strict]) => {
    const e = typeof sel === 'string' ? document.querySelector(sel) : null; if (!e) return { absent: true };
    const r = e.getBoundingClientRect(), x = (r.left + r.right) / 2, y = (r.top + r.bottom) / 2, sous = document.elementFromPoint(x, y);
    return { x, y, ok: !!sous && (e.contains(sous) || sous.contains(e)), dedans: x >= 0 && y >= 0 && x <= innerWidth && y <= innerHeight, sous: sous ? (sous.id || sous.className.baseVal || sous.className || sous.tagName) : '' };
  }, [sel, true]);
  if (r.absent) throw new Souci('[' + page.nom + '] élément introuvable : ' + sel);
  if (!o.force && (!r.ok || !r.dedans)) throw new Souci('[' + page.nom + '] impossible de toucher ' + sel + ' (' + (r.dedans ? 'recouvert par ' + r.sous : 'hors écran') + ')');
  return r;
}
async function toucher(page, sel, o) {
  const c = await centre(page, sel, o);
  if (page.doigt) await page.touchscreen.tap(c.x, c.y); else await page.mouse.click(c.x, c.y);
  await attendre(page.reduit ? 25 : 45);
}
// glisser un élément sur un autre : au doigt (CDP) ou à la souris
async function glisser(page, de, vers) {
  const a = await centre(page, de), b = await centre(page, vers), n = 8;
  if (page.doigt) {
    const cdp = page.cdp || (page.cdp = await page.context().newCDPSession(page));
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (let i = 1; i <= n; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (b.x - a.x) * i / n, y: a.y + (b.y - a.y) * i / n, id: 1 }] }); await attendre(12); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(a.x, a.y); await page.mouse.down(); await page.mouse.move(b.x, b.y, { steps: n }); await page.mouse.up();
  }
  await attendre(120);
}
const etat = page => page.evaluate(() => { const e = window.Jardin.etat, m = e.mod; return { age: e.age, niv: e.niv, manche: e.manche, erreurs: e.erreurs, fini: e.fini, ecran: document.body.dataset.ecran, type: document.body.dataset.type,
  p: m ? m.p : null, noms: m ? m.noms : null, bulle: document.querySelector('#consigne').textContent, mode: document.querySelector('#bulle').dataset.mode, ok: !document.querySelector('#ok').hidden }; });
async function attendreVerrou(page) { await attendre(page.reduit ? 480 : 1400); }

// ------------------------------------------------------------------------------------------------ résoudre chaque sorte d'énigme
async function prendre(page, sel) { if (!await page.evaluate(s => document.querySelector(s).classList.contains('choisi'), sel)) await toucher(page, sel); }
const jouer = {
  async grille(page, e, o) {
    const p = e.p, n = p.spec.n; let premier = o.glisse;
    for (let v = 1; v <= n; v++) for (let r = 0; r < n; r++) for (let c = 0; c < n; c++) if (!p.grille[r][c] && p.sol[r][c] === v) {
      const piece = `.piece[data-v="${v}"]`, cas = `.case[data-r="${r}"][data-c="${c}"]`;
      if (await page.evaluate(s => !!document.querySelector(s + ' .jeton'), cas)) continue;      // déjà posé (par la faute volontaire, jamais : par prudence)
      if (premier) { premier = false; await glisser(page, piece, cas); } else { await prendre(page, piece); await toucher(page, cas); }
    }
  },
  async grilleFaute(page, e) {
    const p = e.p, n = p.spec.n;
    // une valeur déjà présente dans la ligne d'une case vide
    for (let r = 0; r < n; r++) for (let c = 0; c < n; c++) if (!p.grille[r][c]) { const v = p.grille[r].find(x => x); if (v) { await prendre(page, `.piece[data-v="${v}"]`); await toucher(page, `.case[data-r="${r}"][data-c="${c}"]`); return true; } }
    return false;
  },
  async tableau(page, e, o) {
    const p = e.p; let premier = o.glisse;
    for (const t of p.trous) {
      const i = p.plateau.findIndex(x => x.f === p.formes[t.r] && x.c === p.couleurs[t.c]), piece = `.piece[data-i="${i}"]`, cas = `.case[data-r="${t.r}"][data-c="${t.c}"]`;
      if (premier) { premier = false; await glisser(page, piece, cas); } else { await toucher(page, piece); await toucher(page, cas); }
    }
  },
  async tableauFaute(page, e) {
    const p = e.p, t = p.trous[0], i = p.plateau.findIndex(x => !(x.f === p.formes[t.r] && x.c === p.couleurs[t.c]));
    await toucher(page, `.piece[data-i="${i}"]`); await toucher(page, `.case[data-r="${t.r}"][data-c="${t.c}"]`); return true;
  },
  async laby(page, e, o) {
    const chemin = () => page.evaluate(() => { const m = window.Jardin.etat.mod, s = m.etat(), sol = window.Logique.laby.resoudre(m.p, s.pos, s.poche); return { pos: s.pos, chemin: sol ? sol.chemin : null }; });
    const position = () => page.evaluate(() => window.Jardin.etat.mod.etat().pos);
    if (o.glisse && page.doigt) {
      // le doigt glisse tout le long du chemin, sans se lever
      const c = await chemin(), cdp = page.cdp || (page.cdp = await page.context().newCDPSession(page));
      const pts = []; for (const i of c.chemin) pts.push(await centre(page, `.pas[data-i="${i}"]`));
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: pts[0].x, y: pts[0].y, id: 1 }] });
      for (let k = 1; k < pts.length; k++) for (let s = 1; s <= 3; s++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: pts[k - 1].x + (pts[k].x - pts[k - 1].x) * s / 3, y: pts[k - 1].y + (pts[k].y - pts[k - 1].y) * s / 3, id: 1 }] }); await attendre(16); }
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
      await attendre(150);
      if ((await etat(page)).fini) return;
    }
    for (let garde = 0; garde < 200; garde++) {
      const c = await chemin(); if (!c.chemin || c.chemin.length < 2) return;
      await toucher(page, `.pas[data-i="${c.chemin[1]}"]`);
      await page.waitForFunction(v => window.Jardin.etat.fini || (window.Jardin.etat.mod && window.Jardin.etat.mod.etat().pos === v), c.chemin[1], { timeout: 3000 }).catch(() => {});
      if ((await etat(page)).fini) return;
      if (await position() !== c.chemin[1]) throw new Souci('[' + page.nom + '] le personnage du labyrinthe n’avance pas');
    }
  },
  async labyFaute(page, e) {
    // on se cogne à un mur : toucher une case voisine sans passage
    const mur = await page.evaluate(() => { const m = window.Jardin.etat.mod, p = m.p, pos = m.etat().pos, L = window.Logique.laby; for (let d = 0; d < 4; d++) { const r = Math.floor(pos / p.w) + L.DR[d], c = pos % p.w + L.DC[d]; if (r >= 0 && r < p.h && c >= 0 && c < p.w && !(p.ouvert[pos] & L.BIT[d])) return r * p.w + c; } return -1; });
    if (mur >= 0) await toucher(page, `.pas[data-i="${mur}"]`);
    return false;   // pas de bulle d'erreur attendue
  },
  async maisons(page, e, o) {
    let premier = o.glisse;
    for (let a = 0; a < e.p.n; a++) { const piece = `.piece[data-a="${a}"]`, m = `.logis[data-h="${e.p.sol[a]}"]`; if (premier) { premier = false; await glisser(page, piece, m); } else { await toucher(page, piece); await toucher(page, m); } }
  },
  async maisonsFaute(page, e) {
    const n = e.p.n, faux = e.p.sol.map(h => (h + 1) % n);
    for (let a = 0; a < n; a++) { await toucher(page, `.piece[data-a="${a}"]`); await toucher(page, `.logis[data-h="${faux[a]}"]`); }
    return true;
  },
  async deduction(page, e) {
    for (let a = 0; a < e.p.n; a++) { const s = `.marque[data-a="${a}"][data-h="${e.p.sol[a]}"]`; await toucher(page, s); await toucher(page, s); }
  },
  async deductionFaute(page, e) {
    const n = e.p.n; for (let a = 0; a < n; a++) { const s = `.marque[data-a="${a}"][data-h="${(e.p.sol[a] + 1) % n}"]`; await toucher(page, s); await toucher(page, s); }
    return true;
  },
  async formes(page, e) { await toucher(page, `.piece[data-i="${e.p.reponse}"]`); },
  async formesFaute(page, e) { await toucher(page, `.piece[data-i="${(e.p.reponse + 1) % e.p.choix.length}"]`); return true; },
  async matrice(page, e) { await toucher(page, `.piece[data-i="${e.p.reponse}"]`); },
  async matriceFaute(page, e) { await toucher(page, `.piece[data-i="${(e.p.reponse + 1) % e.p.choix.length}"]`); return true; },
  async nombres(page, e) { for (const ch of String(e.p.termes[e.p.trou])) await toucher(page, `.touche[data-k="${ch}"]`); await toucher(page, '.touche[data-k="ok"]'); },
  async nombresFaute(page, e) { for (const ch of String(e.p.termes[e.p.trou] + 1)) await toucher(page, `.touche[data-k="${ch}"]`); await toucher(page, '.touche[data-k="⌫"]'); for (const ch of String(e.p.termes[e.p.trou] + 1).slice(-1)) await toucher(page, `.touche[data-k="${ch}"]`); await toucher(page, '.touche[data-k="ok"]'); return true; },
  async pesees(page, e) { for (const i of e.p.reponse.split(',')) await toucher(page, `.piece[data-i="${i}"]`); },
  async peseesFaute(page, e) {
    if (e.p.question === 'ordre') { for (const i of e.p.reponse.split(',').reverse()) await toucher(page, `.piece[data-i="${i}"]`); }
    else await toucher(page, `.piece[data-i="${(+e.p.reponse + 1) % e.p.n}"]`);
    return true;
  },
  async balance(page, e, o) {
    const n = e.p.n, poser = async (i, cote) => { await toucher(page, `.piece.pomme[data-i="${i}"]`); await toucher(page, `.plateauCible.${cote}`); };
    const peser = async () => { await toucher(page, '.peser'); };
    const suspects = () => page.evaluate(() => window.Jardin.etat.mod.suspects());
    if (n === 3) { await poser(0, 'g'); await poser(1, 'd'); await peser(); }
    else {
      for (const i of [0, 1, 2]) await poser(i, 'g'); for (const i of [3, 4, 5]) await poser(i, 'd');
      if (o.capture) await o.capture('pese');
      await peser();
      await page.waitForFunction(() => !document.querySelector('.peser').disabled, null, { timeout: 5000 });
      // on vide les plateaux (toucher un plateau reprend sa dernière pomme), puis une contre une parmi les suspectes
      for (let k = 0; k < 3; k++) { await toucher(page, '.plateauCible.g'); await toucher(page, '.plateauCible.d'); }
      const s = await suspects(); if (s.length !== 3) throw new Souci('[' + page.nom + '] balance : ' + s.length + ' suspectes après trois tas égaux');
      await poser(s[0], 'g'); await poser(s[1], 'd'); await peser();
    }
    await page.waitForFunction(nb => document.querySelectorAll('.piece.pomme:not(:disabled)').length === nb && document.querySelector('.peser').disabled, n, { timeout: 6000 });
    await attendre(80);
    const s = await suspects(); if (s.length !== 1) throw new Souci('[' + page.nom + '] balance : la bonne stratégie laisse ' + s.length + ' suspectes');
    await toucher(page, `.piece.pomme[data-i="${s[0]}"]`);
  },
  async balanceFaute(page, e) {
    // une mauvaise idée : tout peser d'un coup sans rien garder sur la table (ou désigner la mauvaise pomme)
    const n = e.p.n, poser = async (i, cote) => { await toucher(page, `.piece.pomme[data-i="${i}"]`); await toucher(page, `.plateauCible.${cote}`); };
    await toucher(page, '.peser');                                    // rien sur les plateaux : Lili explique
    await poser(0, 'g'); await poser(1, 'd');
    for (let k = 0; k < e.p.pesees; k++) { await page.waitForFunction(() => !document.querySelector('.peser').disabled, null, { timeout: 6000 }); await toucher(page, '.peser'); }
    await page.waitForFunction(nb => document.querySelectorAll('.piece.pomme:not(:disabled)').length === nb && document.querySelector('.peser').disabled, n, { timeout: 6000 });
    await attendre(80);
    const s = await page.evaluate(() => window.Jardin.etat.mod.suspects()), faux = [...Array(n).keys()].find(i => !(s.length === 1 && s[0] === i));
    await toucher(page, `.piece.pomme[data-i="${faux}"]`); return true;
  }
};

// ------------------------------------------------------------------------------------------------ un parterre en entier
async function parterre(page, i, o) {
  const dossier = o.dossier, nb = String(i + 1).padStart(2, '0');
  await page.waitForFunction(v => document.body.dataset.ecran === 'jeu' && window.Jardin.etat.niv === v && window.Jardin.etat.mod, i, { timeout: 5000 });
  await attendre(480);
  let e = await etat(page), premiere = true, tours = 0;
  const type = e.type, consigne = e.bulle;
  if (!consigne || consigne.length < 12) throw new Souci('[' + page.nom + '] parterre ' + (i + 1) + ' : pas de consigne');
  o.vus.push({ age: e.age, niv: i, type, p: JSON.stringify(e.p), reponse: e.p && e.p.reponse });
  while (true) {
    if (++tours > 12) throw new Souci('[' + page.nom + '] parterre ' + (i + 1) + ' (' + type + ') : trop de manches, on tourne en rond');
    e = await etat(page);
    const pref = 'a' + e.age + '-' + nb + '-' + type + (e.manche ? '-m' + (e.manche + 1) : '');
    await invariants(page, 'parterre ' + (i + 1) + ' (' + type + ') manche ' + (e.manche + 1));
    if (premiere) await capture(page, dossier, pref + '-1-debut');
    if (premiere && o.fautes) {
      // l'aide de Lili, puis une faute volontaire : l'explication doit apparaître, et les réponses rester visibles et touchables
      await toucher(page, '#indice'); await attendre(250);
      let a = await etat(page);
      if (a.bulle === consigne || a.mode !== 'aide' || a.bulle.length < 25) throw new Souci('[' + page.nom + '] parterre ' + (i + 1) + ' (' + type + ') : l’aide n’explique rien (« ' + a.bulle + ' »)');
      await invariants(page, 'parterre ' + (i + 1) + ' (' + type + ') après l’aide');
      await capture(page, dossier, pref + '-2-aide');
      const attendue = await jouer[type + 'Faute'](page, e);
      await attendre(page.reduit ? 400 : 950);
      a = await etat(page);
      if (attendue) {
        if (a.mode !== 'aide' || a.bulle === consigne || a.bulle.length < 30 || /^(essaie|encore|non)[ !.]*$/i.test(a.bulle)) throw new Souci('[' + page.nom + '] parterre ' + (i + 1) + ' (' + type + ') : la faute n’est pas expliquée (« ' + a.bulle + ' »)');
        o.explications.push({ age: e.age, niv: i, type, texte: a.bulle });
        await invariants(page, 'parterre ' + (i + 1) + ' (' + type + ') après une faute');
        await capture(page, dossier, pref + '-3-faute');
      }
      await attendreVerrou(page);
      if (a.ok) { await toucher(page, '#ok'); await attendre(page.reduit ? 700 : 2200); premiere = false; continue; }   // un nouveau casse-tête est planté, Lili montre par où commencer
      e = await etat(page);
    }
    premiere = false;
    const manche = e.manche;
    await jouer[type](page, e, { glisse: o.glisse && manche === 0, capture: nom => capture(page, dossier, pref + '-4-' + nom) });
    // la manche est gagnée : soit une autre arrive, soit c'est le carton de bravo
    await page.waitForFunction(m => document.body.dataset.ecran === 'bravo' || (window.Jardin.etat.manche > m && !window.Jardin.etat.fini), manche, { timeout: 8000 })
      .catch(() => { throw new Souci('[' + page.nom + '] parterre ' + (i + 1) + ' (' + type + ') : la bonne solution n’est pas acceptée'); });
    e = await etat(page);
    if (e.ecran === 'bravo') break;
    await attendre(480);
  }
  await invariants(page, 'bravo du parterre ' + (i + 1));
  await capture(page, dossier, 'a' + e.age + '-' + nb + '-' + type + '-9-bravo');
}

async function partie(navigateur, W, H, age) {
  const nom = W + 'x' + H + ' ' + age + ' ans', dossier = path.join(DOSSIER, W + 'x' + H), t0 = Date.now();
  const page = await ouvrir(navigateur, W, H, { nom, doigt: !SOURIS.includes(W + 'x' + H), reduit: RAPIDE });
  const o = { dossier, fautes: FAUTES, glisse: GLISSER, vus: [], explications: [] };
  try {
    await invariants(page, 'accueil'); await capture(page, dossier, 'a' + age + '-00-accueil');
    await toucher(page, `.age[data-age="${age}"]`); await attendre(450);
    await invariants(page, 'plan du jardin'); await capture(page, dossier, 'a' + age + '-00-carte-debut');
    const total = await page.evaluate(a => window.Niveaux[a].length, age);
    let paquets = 0;
    for (let i = 0; i < total; i++) {
      if (i === 0 || i % 5 === 3) {            // de temps en temps on repasse par le plan du jardin
        if (i) { await toucher(page, '#versCarte'); await attendre(450); await invariants(page, 'plan du jardin (parterre ' + (i + 1) + ')'); if (i === 3) await capture(page, dossier, 'a' + age + '-00-carte-milieu'); }
        if (!await page.evaluate(k => document.querySelector(`.plant[data-i="${k}"]`).classList.contains('ici'), i)) throw new Souci('[' + nom + '] le parterre ' + (i + 1) + ' n’est pas désigné sur le plan');
        await toucher(page, `.plant[data-i="${i}"]`);
      } else { await toucher(page, '#suivant'); }
      await parterre(page, i, o);
      if (await page.evaluate(() => !document.querySelector('#paquet').hidden)) { paquets++; await capture(page, dossier, 'a' + age + '-' + String(i + 1).padStart(2, '0') + '-paquet'); }
    }
    if (await page.evaluate(() => document.querySelector('#suivant').dataset.vers) !== 'final') throw new Souci('[' + nom + '] après le dernier parterre, le bouton ne mène pas à la fête');
    await toucher(page, '#suivant'); await attendre(500);
    await page.waitForFunction(() => document.body.dataset.ecran === 'final', null, { timeout: 4000 }).catch(() => { throw new Souci('[' + nom + '] la fête finale n’arrive pas'); });
    await capture(page, dossier, 'a' + age + '-99-final-fete');
    await invariants(page, 'fête finale'); await capture(page, dossier, 'a' + age + '-99-final');
    const memo = await page.evaluate(() => JSON.parse(localStorage.getItem('jardin-enigmes')));
    if (memo[age].faits.length !== total) throw new Souci('[' + nom + '] sauvegarde : ' + memo[age].faits.length + ' parterres notés sur ' + total);
    if (paquets !== 3) throw new Souci('[' + nom + '] ' + paquets + ' paquet(s) de cartes offert(s) au lieu de 3');
    await toucher(page, '#finCarte'); await attendre(450); await invariants(page, 'plan du jardin tout fleuri'); await capture(page, dossier, 'a' + age + '-99-carte-fleurie');
    dire('  ok  ' + nom + ' : ' + total + ' parterres, ' + o.explications.length + ' fautes expliquées, ' + Math.round((Date.now() - t0) / 1000) + ' s');
    return o;
  } catch (e) { await capture(page, dossier, 'SOUCI-a' + age).catch(() => {}); throw e;
  } finally { await page.context().close(); }
}

// ------------------------------------------------------------------------------------------------ les épreuves
async function allerAu(page, age, i) {     // ouvre un parterre déjà accessible, par le plan du jardin
  await attendre(450); await toucher(page, `.age[data-age="${age}"]`);
  await page.waitForFunction(() => document.body.dataset.ecran === 'carte', null, { timeout: 5000 }).catch(() => { throw new Souci('le plan du jardin ne s’ouvre pas après le choix de l’âge'); });
  await attendre(450); await toucher(page, `.plant[data-i="${i}"]`);
  await page.waitForFunction(v => document.body.dataset.ecran === 'jeu' && window.Jardin.etat.niv === v && window.Jardin.etat.mod, i); await attendre(420);
}
async function gagnerParterre(page, i) { await parterre(page, i, { dossier: null, fautes: false, glisse: false, vus: [], explications: [] }); }
const faitsJusqua = (n4, n7) => JSON.stringify({ son: true, 4: { faits: [...Array(n4).keys()] }, 7: { faits: [...Array(n7).keys()] } });

const epreuves = {
  'sauvegarde abîmée (JSON invalide)': async nav => {
    const page = await ouvrir(nav, 1180, 820, { stockage: '{"4":{"faits":[0,1', nom: 'sauvegarde invalide' });
    await allerAu(page, '4', 0); await gagnerParterre(page, 0); sansSouci(page, 'fin'); await page.context().close();
  },
  'sauvegarde abîmée (valeurs absurdes)': async nav => {
    for (const v of ['{"son":"oui","4":{"faits":["x",999,-1,2,2,1.5,null]},"7":{"faits":[1000000000]}}', '{"4":{"faits":{}},"7":{"faits":[]}}', '[]', 'null', '"bonjour"', '{"son":false,"4":{"faits":[0,0,0,0,0,0,0,0,0,0,0,0,0,0]},"7":{"faits":[]}}']) {
      const page = await ouvrir(nav, 1180, 820, { stockage: v, nom: 'sauvegarde ' + v.slice(0, 24) });
      await toucher(page, '.age[data-age="4"]'); await attendre(450); await invariants(page, 'plan du jardin');
      const r = await page.evaluate(() => ({ faits: document.querySelectorAll('.plant.fait').length, ouverts: document.querySelectorAll('.plant:not(:disabled)').length, ici: document.querySelectorAll('.plant.ici').length, memo: JSON.stringify(window.Jardin.memo) }));
      if (r.faits > 1 || r.ouverts > 4 || r.ici !== 1) throw new Souci('sauvegarde « ' + v + ' » : ' + r.faits + ' parterres fleuris, ' + r.ouverts + ' ouverts, ' + r.ici + ' désigné(s) — ' + r.memo);
      await toucher(page, '.plant.ici'); await page.waitForFunction(() => document.body.dataset.ecran === 'jeu'); sansSouci(page, 'jeu'); await page.context().close();
    }
  },
  'localStorage interdit': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'localStorage interdit', avant: () => { const non = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; Storage.prototype.removeItem = non; } });
    await allerAu(page, '4', 0); await gagnerParterre(page, 0); await toucher(page, '#suivant'); await gagnerParterre(page, 1); sansSouci(page, 'fin'); await page.context().close();
  },
  'paquet de cartes absent (404)': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'sans paquet.js', sansPaquet: true, stockage: faitsJusqua(3, 0) });
    await allerAu(page, '4', 3); await gagnerParterre(page, 3);
    if (await page.evaluate(() => !document.querySelector('#paquet').hidden)) throw new Souci('un paquet est annoncé alors que paquet.js manque');
    sansSouci(page, 'fin'); await page.context().close();
  },
  'sans voix (speechSynthesis absent), 4 ans': async nav => {
    const page = await ouvrir(nav, 820, 1180, { nom: 'sans voix', avant: () => { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); window.SpeechSynthesisUtterance = undefined; } });
    await allerAu(page, '4', 0);
    if (await page.evaluate(() => !document.querySelector('#redire').hidden)) throw new Souci('le bouton « écouter » reste affiché sans voix');
    // sans voix, l'aide montre d'abord la case, puis, redemandée, la pièce à prendre ET la case où la poser
    await toucher(page, '#indice'); await attendre(300);
    if (await page.evaluate(() => document.querySelectorAll('#zone .montre-c').length !== 1 || document.querySelectorAll('#pieces .piece.montre').length)) throw new Souci('la première aide doit montrer la case, sans donner la pièce');
    await toucher(page, '#indice'); await attendre(300);
    const r = await page.evaluate(() => ({ piece: document.querySelectorAll('#pieces .piece.montre').length, cible: document.querySelectorAll('#zone .montre-c').length }));
    if (r.piece !== 1 || r.cible !== 1) throw new Souci('sans voix : l’aide montre ' + r.piece + ' pièce(s) et ' + r.cible + ' case(s) (attendu 1 et 1)');
    await gagnerParterre(page, 0); sansSouci(page, 'fin'); await page.context().close();
  },
  'voix qui lève une exception, et voix sans français': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'voix cassée', avant: () => { Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: () => [{ lang: 'en-US', name: 'x' }], speak: () => { throw new Error('non'); }, cancel: () => { throw new Error('non'); } } }); } });
    await allerAu(page, '4', 0); await toucher(page, '#redire'); await gagnerParterre(page, 0); sansSouci(page, 'fin'); await page.context().close();
  },
  'son coupé (gardé après rechargement)': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'son coupé' });
    await toucher(page, '#son');
    if (await page.evaluate(() => document.querySelector('#son').getAttribute('aria-pressed')) !== 'true') throw new Souci('le bouton du son ne change pas d’état');
    await allerAu(page, '7', 0); await gagnerParterre(page, 0);
    await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.Jardin);
    const r = await page.evaluate(() => ({ son: document.querySelector('#son').getAttribute('aria-pressed'), ecran: document.body.dataset.ecran, faits: window.Jardin.memo[7].faits.length }));
    if (r.son !== 'true' || r.ecran !== 'accueil' || r.faits !== 1) throw new Souci('après rechargement : ' + JSON.stringify(r));
    sansSouci(page, 'fin'); await page.context().close();
  },
  'rechargement en cours de partie': async nav => {
    const page = await ouvrir(nav, 1024, 768, { nom: 'rechargement', stockage: faitsJusqua(0, 3) });
    await allerAu(page, '7', 3); await toucher(page, '.marque[data-a="0"][data-h="0"]');
    await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.Jardin && document.body.dataset.ecran === 'accueil'); await attendre(300);
    await invariants(page, 'accueil après rechargement');
    await allerAu(page, '7', 3); await gagnerParterre(page, 3);
    // retour au plan en pleine énigme, puis on y revient : rien ne traîne
    await toucher(page, '#suivant'); await page.waitForFunction(() => window.Jardin.etat.niv === 4 && window.Jardin.etat.mod); await attendre(450);
    await toucher(page, '#maison'); await attendre(450); await invariants(page, 'plan après abandon');
    await toucher(page, '.plant[data-i="4"]'); await gagnerParterre(page, 4); sansSouci(page, 'fin'); await page.context().close();
  },
  'double toucher sur « Suivant »': async nav => {
    // 7 ans : après le parterre 1, le suivant est une suite où un seul toucher répond. Le second toucher ne doit pas y répondre au hasard.
    for (let essai = 0; essai < 3; essai++) {
      const page = await ouvrir(nav, [1180, 844, 390][essai], [820, 390, 844][essai], { nom: 'double toucher suivant', stockage: faitsJusqua(0, 1) });
      await allerAu(page, '7', 0); await gagnerParterre(page, 0);
      const c = await centre(page, '#suivant');
      const t0 = Date.now(); await page.touchscreen.tap(c.x, c.y); await attendre(40); const t1 = Date.now(); await page.touchscreen.tap(c.x, c.y); await attendre(90); const t2 = Date.now(); await page.touchscreen.tap(c.x, c.y);
      const lent = Math.max(t1 - t0, t2 - t1, Date.now() - t2) > 280;   // au-delà de 300 ms, ce n'est plus un double toucher : le jeu a raison d'obéir
      await attendre(900);
      const e = await etat(page);
      if ((e.niv !== 1 || e.fini || e.erreurs || e.mode === 'aide' || e.ecran !== 'jeu') && lent) dire('  ..  double toucher sur « Suivant » (' + [1180, 844, 390][essai] + ' px) : non concluant, machine trop lente');
      else if (e.niv !== 1 || e.fini || e.erreurs || e.mode === 'aide' || e.ecran !== 'jeu') throw new Souci('double toucher sur « Suivant » : ' + JSON.stringify({ niv: e.niv, fini: e.fini, erreurs: e.erreurs, mode: e.mode, ecran: e.ecran }));
      await gagnerParterre(page, 1); sansSouci(page, 'fin'); await page.context().close();
    }
  },
  'double toucher sur une réponse et sur l’âge': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'double toucher réponse', stockage: faitsJusqua(0, 2) });
    // deux touchers rapprochés sur un âge : on arrive au plan, pas dans un parterre
    let c = await centre(page, '.age[data-age="7"]'); await page.touchscreen.tap(c.x, c.y); await attendre(50); await page.touchscreen.tap(c.x, c.y); await attendre(600);
    if (await page.evaluate(() => document.body.dataset.ecran) !== 'carte') throw new Souci('double toucher sur l’âge : on se retrouve dans « ' + await page.evaluate(() => document.body.dataset.ecran) + ' »');
    await toucher(page, '.plant[data-i="1"]'); await page.waitForFunction(() => window.Jardin.etat.mod); await attendre(450);
    const e = await etat(page); c = await centre(page, `.piece[data-i="${e.p.reponse}"]`);
    await page.touchscreen.tap(c.x, c.y); await attendre(30); await page.touchscreen.tap(c.x, c.y); await attendre(30); await page.touchscreen.tap(c.x, c.y);
    await attendre(400);
    const m = await page.evaluate(() => window.Jardin.etat.manche); if (m !== 1) throw new Souci('double toucher sur la bonne réponse : ' + m + ' manche(s) comptée(s)');
    // et pendant que la manche suivante arrive, continuer à taper au même endroit ne répond pas à la nouvelle énigme
    const t0 = Date.now(); let ecart = 0, dernier = t0;
    for (let k = 0; k < 8; k++) { await page.touchscreen.tap(c.x, c.y); ecart = Math.max(ecart, Date.now() - dernier); dernier = Date.now(); await attendre(120); }
    const f = await etat(page);
    // le jeu ignore les touchers qui s'enchaînent à moins de 300 ms, pendant 1,5 s au plus : si la machine de test est trop lente
    // pour tenir ce rythme, l'essai ne prouve rien
    if ((f.erreurs || f.mode === 'aide') && (ecart > 280 || Date.now() - t0 > 1400)) dire('  ..  tambouriner pendant le changement de manche : non concluant, machine trop lente (écart ' + ecart + ' ms)');
    else if (f.erreurs || f.mode === 'aide') throw new Souci('taper sans arrêt pendant le changement de manche répond à la manche suivante');
    sansSouci(page, 'fin'); await page.context().close();
  },
  'deux doigts en même temps': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'deux doigts' });
    await allerAu(page, '4', 0);
    const cdp = await page.context().newCDPSession(page), e = await etat(page), vide = []; e.p.grille.forEach((l, r) => l.forEach((v, c) => { if (!v) vide.push([r, c]); }));
    const a = await centre(page, '.piece[data-v="1"]'), b = await centre(page, '.piece[data-v="2"]'), z = await centre(page, `.case[data-r="${vide[0][0]}"][data-c="${vide[0][1]}"]`);
    // un doigt fait glisser une pièce, un autre se pose sur une deuxième pièce, puis tout se lève dans le désordre
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x, y: a.y - 60, id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y - 60, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + 30, y: a.y - 120, id: 1 }, { x: b.x + 40, y: b.y - 90, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: z.x, y: z.y, id: 1 }, { x: b.x + 80, y: b.y - 160, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: b.x + 80, y: b.y - 160, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await attendre(1500);
    // deux doigts posés exactement ensemble sur deux pièces, puis levés
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 3 }, { x: b.x, y: b.y, id: 4 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x, y: a.y - 80, id: 3 }, { x: b.x, y: b.y - 80, id: 4 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] });
    await attendre(1500);
    const r = await page.evaluate(() => ({ fantomes: document.querySelectorAll('.fantome').length, perdues: document.querySelectorAll('#pieces .piece.partie').length }));
    if (r.fantomes || r.perdues) throw new Souci('deux doigts : ' + r.fantomes + ' pièce(s) fantôme(s) restée(s) à l’écran, ' + r.perdues + ' pièce(s) disparue(s) du plateau');
    await attendre(300);
    let f = await etat(page); if (f.ok) { await toucher(page, '#ok'); await attendre(450); }
    await gagnerParterre(page, 0);
    // labyrinthe : deux doigts sur le chemin ne font pas sauter le lapin par-dessus une haie
    await toucher(page, '#versCarte'); await attendre(450);
    await page.evaluate(() => { window.Jardin.memo[4].faits.push(1); window.Jardin.carte(); }); await attendre(450);
    await toucher(page, '.plant[data-i="2"]'); await page.waitForFunction(() => window.Jardin.etat.niv === 2 && window.Jardin.etat.mod); await attendre(450);
    const loin = await page.evaluate(() => { const m = window.Jardin.etat.mod; return [m.p.depart, m.p.arrivee]; });
    const d = await centre(page, `.pas[data-i="${loin[0]}"]`), g = await centre(page, `.pas[data-i="${loin[1]}"]`);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: d.x, y: d.y, id: 5 }, { x: g.x, y: g.y, id: 6 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: d.x + 5, y: d.y - 5, id: 5 }, { x: g.x + 6, y: g.y + 6, id: 6 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await attendre(300);
    f = await etat(page); if (f.fini || f.ecran !== 'jeu') throw new Souci('deux doigts dans le labyrinthe : le lapin a sauté jusqu’à la carotte');
    await gagnerParterre(page, 2); sansSouci(page, 'fin'); await page.context().close();
  },
  'taper partout ne fait pas gagner (4 ans)': async nav => {
    // des touchers au hasard (tirage fixé) sur les pièces et les cases des quatre premières sortes d'énigmes : aucun parterre ne doit fleurir
    let s = 12345; const hasard = () => { s = (s * 1103515245 + 12345) & 0x7fffffff; return s / 0x7fffffff; };
    // (le labyrinthe est à part : s'y promener au hasard finit par mener à la carotte, c'est le propre d'un labyrinthe ;
    //  la réserve de pas ramène seulement au départ celui qui tourne en rond)
    for (const i of [0, 1, 3, 4]) {
      const page = await ouvrir(nav, 1024, 768, { nom: 'au hasard', stockage: faitsJusqua(i, 0), avant: () => { let g = 987654321; Math.random = () => { g = (g + 0x6D2B79F5) | 0; let t = Math.imul(g ^ (g >>> 15), 1 | g); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; } });
      await allerAu(page, '4', i);
      for (let k = 0; k < 70; k++) {
        const pts = await page.evaluate(() => Array.from(document.querySelectorAll('#jeu .piece:not(:disabled), #jeu .cible, #jeu .pas, #ok:not([hidden])')).filter(e => e.getClientRects().length && getComputedStyle(e).visibility !== 'hidden').map(e => { const r = e.getBoundingClientRect(); return [(r.left + r.right) / 2, (r.top + r.bottom) / 2]; }));
        if (!pts.length) break; const q = pts[Math.floor(hasard() * pts.length)]; await page.touchscreen.tap(q[0], q[1]); await attendre(160);
        if (await page.evaluate(() => document.body.dataset.ecran) === 'bravo') throw new Souci('4 ans, parterre ' + (i + 1) + ' : réussi en tapant au hasard (' + (k + 1) + ' touchers)');
      }
      sansSouci(page, 'fin'); await page.context().close();
    }
  },
  'longue explication : les réponses restent visibles (toutes tailles)': async nav => {
    // l'explication la plus longue du jeu (la balance à neuf pommes, ratée) et celle de l'enquête : pièces, aide et bouton restent touchables
    for (const [W, H] of TAILLES) {
      const page = await ouvrir(nav, W, H, { nom: W + 'x' + H + ' longue explication', stockage: faitsJusqua(0, 12) });
      await allerAu(page, '7', 11);
      const tour = async () => { const e = await etat(page); await jouer.balanceFaute(page, e); await attendre(900); await invariants(page, 'balance ratée (' + e.p.n + ' pommes)'); await capture(page, path.join(DOSSIER, W + 'x' + H), 'a7-12-balance-longue-' + e.p.n); await attendreVerrou(page); await toucher(page, '#ok'); await attendre(2300); await invariants(page, 'balance : nouvelle manche avec l’aide'); };
      await tour();
      const e = await etat(page); await jouer.balance(page, e, {}); await page.waitForFunction(() => window.Jardin.etat.manche === 1 && !window.Jardin.etat.fini, null, { timeout: 8000 }); await attendre(450);
      await tour();
      await toucher(page, '#maison'); await attendre(450); await toucher(page, '.plant[data-i="12"]'); await page.waitForFunction(() => window.Jardin.etat.niv === 12 && window.Jardin.etat.mod); await attendre(450);
      const d = await etat(page); await jouer.deductionFaute(page, d); await attendre(1000); await invariants(page, 'enquête ratée'); await capture(page, path.join(DOSSIER, W + 'x' + H), 'a7-13-deduction-longue');
      for (let k = 0; k < 6; k++) { await attendreVerrou(page); if ((await etat(page)).ok) { await toucher(page, '#ok'); await attendre(2300); } await toucher(page, '#indice'); await attendre(300); await invariants(page, 'enquête : aide n° ' + (k + 1)); }
      sansSouci(page, 'fin'); await page.context().close();
    }
  },
  'onglet caché : plus rien ne tourne': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'onglet caché', stockage: faitsJusqua(2, 0) });
    await allerAu(page, '4', 2);
    const cdp = await page.context().newCDPSession(page);
    const actives = () => page.evaluate(() => document.getAnimations().filter(a => a.playState === 'running').length);
    const avant = await actives();
    await page.evaluate(() => { Object.defineProperty(document, 'visibilityState', { configurable: true, get: () => 'hidden' }); Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); document.dispatchEvent(new Event('visibilitychange')); });
    await attendre(200); const cache = await actives();
    await page.evaluate(() => { Object.defineProperty(document, 'visibilityState', { configurable: true, get: () => 'visible' }); Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); document.dispatchEvent(new Event('visibilitychange')); });
    await attendre(200); const apres = await actives();
    if (cache > 0) throw new Souci('onglet caché : ' + cache + ' animation(s) tournent encore (avant : ' + avant + ')');
    if (apres === 0) throw new Souci('onglet revenu : les animations ne reprennent pas');
    await cdp.detach(); await gagnerParterre(page, 2); sansSouci(page, 'fin'); await page.context().close();
  },
  'les énigmes changent d’une partie à l’autre, la bonne réponse change de place': async nav => {
    const page = await ouvrir(nav, 1180, 820, { nom: 'variété' });
    const r = await page.evaluate(() => {
      const L = window.Logique, N = window.Niveaux, pbs = [];
      [4, 7].forEach(age => N[age].forEach((niv, i) => {
        const vus = {}, places = {}; let nb = 0;
        for (let k = 0; k < 40; k++) { const p = L.creer(niv, k % (niv.manches || 1), Math.random); vus[JSON.stringify(p)] = 1; if (p && typeof p.reponse === 'number') { places[p.reponse] = 1; nb = p.choix.length; } }
        if (niv.type !== 'balance' && Object.keys(vus).length < 12) pbs.push(age + ' ans, ' + niv.nom + ' : seulement ' + Object.keys(vus).length + ' énigmes différentes sur 40');
        if (nb && Object.keys(places).length < nb - 1) pbs.push(age + ' ans, ' + niv.nom + ' : la bonne réponse n’occupe que ' + Object.keys(places).length + ' places sur ' + nb);
      }));
      return pbs;
    });
    if (r.length) throw new Souci(r.join(' ; '));
    await page.context().close();
  }
};

// ------------------------------------------------------------------------------------------------ tout lancer
(async () => {
  const navigateur = await chromium.launch(), t0 = Date.now();
  let code = 0;
  try {
    dire('Le jardin des énigmes — ' + JEU + ' — captures : ' + DOSSIER + (RAPIDE ? ' — mode rapide' : ''));
    const file = []; if (!args.includes('--epreuves-seules')) for (const [W, H] of TAILLES) for (const age of AGES) file.push([W, H, age]);
    const tout = [];
    await Promise.all([...Array(Math.max(1, ENSEMBLE))].map(async () => { while (file.length) { const [W, H, age] = file.shift(); tout.push(await partie(navigateur, W, H, age)); } }));
    // d'une partie à l'autre, les énigmes ne sont pas les mêmes
    const parNiveau = {}; tout.forEach(o => o.vus.forEach(v => { if (v.type !== 'balance') (parNiveau[v.age + '/' + v.niv] = parNiveau[v.age + '/' + v.niv] || []).push(v.p); }));
    Object.keys(parNiveau).forEach(k => { const l = parNiveau[k]; if (l.length >= 3 && new Set(l).size < 2) throw new Souci('parterre ' + k + ' : la même énigme à chaque partie'); });
    if (FAUTES) {
      const textes = {}; tout.forEach(o => o.explications.forEach(x => { textes[x.age + ' ans · ' + x.type] = x.texte; }));
      fs.mkdirSync(DOSSIER, { recursive: true }); fs.writeFileSync(path.join(DOSSIER, 'explications.json'), JSON.stringify(textes, null, 1));
    }
    if (EPREUVES) for (const nom of Object.keys(epreuves).filter(n => n.includes(option('epreuve', '')))) { const t = Date.now(); await epreuves[nom](navigateur); dire('  ok  épreuve : ' + nom + ' (' + Math.round((Date.now() - t) / 1000) + ' s)'); }
    if (releves.length) throw new Souci(releves.length + ' défaut(s) d’affichage relevé(s)');
    dire('TOUT EST BON en ' + Math.round((Date.now() - t0) / 1000) + ' s');
  } catch (e) {
    code = 1; dire('\nSOUCI : ' + (e instanceof Souci ? e.message : e.stack));
  }
  await navigateur.close().catch(() => {});
  process.exit(code);
})();
