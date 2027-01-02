/* The market of the open city (ticket GR44): one goes there to buy fruit, and everything one has to work out comes from what one does.
 *   the stall: the fruit of the month beside a fruit that is not in season (the seasons are those of France, read month by month: outils-jeux/sources.md) ; from 7 up, two stalls sell the same fruit, one by the kilo, the other by
 *     another quantity: which one is cheaper for a kilo is for the child to see, and nothing forbids the dearer one ;
 *   the scales: a dial and its needle. Each touch on the crate lays a handful on the tray, the needle turns ; a touch on the tray takes one back. Small ones fill up to the red mark, the others read the dial ;
 *   the change: one hands a note, and takes one's own change in the till, coin after coin on a ribbon that goes from the price to the note. At 11 the price is not written: the change one takes says which price one believed.
 * A mistake is explained and never blocks ; without enough money one helps with the crates and the fruit is given. The prices and the stall are invented, and the last card says so.
 * etal(o) → { proposer(genre), debut(), etat(), mois(m) } ; o: { $, Son, carte, bouton, gagner, niveau, tr, garde, journal, garder, retour }
 * For the robot (outils/marche.js): crates carry data-cagette, the scales data-k="cagette" and "plateau" and data-poids on the drawing, the coins data-v, the ribbon data-somme. */
import { dit } from './monnaie.js?v=1';
const { floor, min, max, PI, sin, cos, ceil, sqrt, random } = Math, NS = 'http://www.w3.org/2000/svg', ENCRE = '#2b2440';
const el = (n, a, p, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t !== undefined) e.textContent = t; if (p) p.appendChild(e); return e; };
const T = (t, v) => { for (const k in v) t = t.replace('{' + k + '}', v[k]); return t; };

export const MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
// s: the months (1 to 12) when the fruit is in season in France ; n, r: how many pieces make a handful of about 250 g in the drawing, and their size
export const FRUITS = {
  pomme: { nom: 'Pommes', saison: 'En France, la saison des pommes va d’août à avril.', s: [8, 9, 10, 11, 12, 1, 2, 3, 4], c: '#d8453a', n: 1, r: 12 },
  poire: { nom: 'Poires', saison: 'En France, la saison des poires va d’août à mars.', s: [8, 9, 10, 11, 12, 1, 2, 3], c: '#b9c94a', n: 1, r: 11, poire: true },
  clementine: { nom: 'Clémentines', saison: 'En France, la saison des clémentines va de novembre à février.', s: [11, 12, 1, 2], c: '#f28c28', n: 3, r: 7 },
  orange: { nom: 'Oranges', saison: 'En France, la saison des oranges va de janvier à mars.', s: [1, 2, 3], c: '#f0a030', n: 1, r: 12 },
  fraise: { nom: 'Fraises', saison: 'En France, la saison des fraises va de mai à juillet.', s: [5, 6, 7], c: '#e0304a', n: 6, r: 5 },
  cerise: { nom: 'Cerises', saison: 'En France, la saison des cerises, c’est juin et juillet.', s: [6, 7], c: '#a3152d', n: 8, r: 4.2 },
  peche: { nom: 'Pêches', saison: 'En France, la saison des pêches va de juin à septembre.', s: [6, 7, 8, 9], c: '#f6a96b', n: 2, r: 9 },
  prune: { nom: 'Prunes', saison: 'En France, la saison des prunes va de juillet à septembre.', s: [7, 8, 9], c: '#6a3d8f', n: 4, r: 6 },
};
// month by month: the fruit of the season, and one that is not
export const PAIRES = [['clementine', 'fraise'], ['orange', 'cerise'], ['poire', 'fraise'], ['pomme', 'peche'], ['fraise', 'clementine'], ['cerise', 'orange'], ['peche', 'clementine'], ['peche', 'orange'], ['prune', 'clementine'], ['pomme', 'cerise'], ['clementine', 'fraise'], ['poire', 'fraise']];
// by level, the crates from left to right: [which fruit (0 in season, 1 not), which stall (0 red, 1 green), price in cents, for how many grams]
export const OFFRES = [[[0, 0, 200, 1000], [1, 0, 600, 1000]], [[0, 0, 350, 1000], [1, 0, 800, 1000], [0, 1, 600, 2000]], [[0, 0, 120, 400], [1, 0, 90, 100], [0, 1, 50, 250]]];
export const auKilo = q => q[2] * 1000 / q[3], BUT = [1000, 2000, 0], PIECES = [[100, 200], [50, 100, 200], [10, 20, 50, 100, 200, 500]];
export const billet = p => [500, 1000, 2000, 5000].find(b => b > p);
export const poids = g => g < 1000 ? g + ' g' : g % 1000 ? floor(g / 1000) + ' kg ' + g % 1000 + ' g' : g / 1000 + ' kg';
const POUR = { 1000: 'le kilo', 2000: 'les 2 kilos', 400: 'les 400 g', 250: 'les 250 g', 100: 'les 100 g' }, ETALS = ['Étal rouge', 'Étal vert'], TOILES = ['#d8453a', '#3f8a5a'];

const STYLE = '.note.etal { display: block; margin: 6px auto; width: 100%; max-width: 560px; } .etal svg { display: block; width: 100%; -webkit-user-select: none; user-select: none; touch-action: manipulation; border-radius: 16px; } .etal svg text { font-family: inherit; font-weight: 800; text-anchor: middle; pointer-events: none; } .etal [role="button"] { cursor: pointer; outline: none; } .etal [role="button"]:focus-visible .cadre { stroke: #3f78cf; stroke-width: 4; }'
  + ' .etal .choisie .cadre { stroke: #1d2340; stroke-width: 4; fill: #ffe9a8; } .note.etal p { margin: 4px 0 0; font-size: 18px; font-weight: 700; color: #2b2440; text-align: center; } .note.etal ul { margin: 6px 0 0; padding: 0; list-style: none; display: grid; gap: 4px; font-size: 16px; font-weight: 700; color: #4b5878; text-align: left; } .etal ul b { color: #2b2440; }'
  + ' #choix.caisseMarche { display: flex; gap: 8px; flex-wrap: wrap; justify-content: center; } #choix.caisseMarche button { flex: 0 0 auto; width: 60px; height: 60px; min-height: 0; padding: 0; border-radius: 50%; border: 3px solid #2b2440; background: var(--c, #f3c64b); color: #2b2440; font-size: 18px; font-weight: 800; box-shadow: inset 0 -4px 0 rgba(0,0,0,.14); }';
function style() { if (document.getElementById('styleEtal')) return; const s = document.createElement('style'); s.id = 'styleEtal'; s.textContent = STYLE; document.head.appendChild(s); }
const TEINTE = v => v >= 500 ? '#b9e0b0' : v >= 100 ? '#f3c64b' : '#e0a06a';

// a handful of fruit: n pieces around (x, y)
function lot(p, f, x, y, k = 1) {
  const g = el('g', { transform: `translate(${x} ${y}) scale(${k})` }, p), c = ceil(sqrt(f.n)), r = f.r;
  for (let j = 0; j < f.n; j++) { const a = j % c, b = floor(j / c), X = (a - (min(c, f.n - b * c) - 1) / 2) * r * 1.7, Y = -b * r * 1.5;
    if (f.poire) el('circle', { cx: X, cy: Y - r * 1.05, r: r * .62, fill: f.c, stroke: ENCRE, 'stroke-width': 1.5 }, g);
    el('circle', { cx: X, cy: Y, r, fill: f.c, stroke: ENCRE, 'stroke-width': 1.5 }, g); el('path', { d: `M${X} ${Y - r * (f.poire ? 1.6 : .95)}q1 -${r * .5} ${r * .45} -${r * .6}`, fill: 'none', stroke: '#3f6b2c', 'stroke-width': 2, 'stroke-linecap': 'round' }, g); }
  return g;
}
const cagette = (p, f, x, y, w) => { el('path', { d: `M${x} ${y}h${w}l-8 44h${16 - w}z`, fill: '#d9a86a', stroke: ENCRE, 'stroke-width': 2.5, 'stroke-linejoin': 'round', class: 'cadre' }, p); el('path', { d: `M${x + 3} ${y + 15}h${w - 6}M${x + 6} ${y + 30}h${w - 12}`, stroke: '#a9773d', 'stroke-width': 2 }, p); const n = max(2, floor(w / 38)); for (let j = 0; j < n; j++) lot(p, f, x + (j + .5) * w / n, y - 3, w > 150 ? 1.15 : 1); };
const bouton2 = (g, nom, f) => { g.setAttribute('role', 'button'); g.setAttribute('tabindex', 0); g.setAttribute('aria-label', nom); g.addEventListener('click', f); g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } }); };

export function etal(o) {
  const { $, Son, carte, bouton, tr } = o, lv = () => min(2, o.niveau()), M = () => o.journal(), QUI = 'Le marché'; let force = 0, vu = null;
  const offre = q => dit(q[2]) + ' ' + POUR[q[3]], moisLa = () => force || new Date().getMonth() + 1, fruits = () => PAIRES[moisLa() - 1].map(k => FRUITS[k]), prixDit = c => tr(dit(c));
  const note = () => { const w = document.createElement('div'); w.className = 'note etal'; $('texte').after(w); return w; };

  // ---------- the stall: what is sold this month, and for how much
  function debut(aide) {
    style(); const n = lv(), F = fruits(), Q = OFFRES[n], N = Q.length, m = moisLa(); vu = { etape: 'etal', mois: m, n };
    carte({ nom: QUI, texte: T(n ? 'Nous sommes en {x}. Deux marchands vendent des fruits. Regarde bien les ardoises : le prix n’est pas toujours donné pour un kilo. Touche la cagette que tu choisis.' : 'Nous sommes en {x}. Voici deux cagettes de fruits. Touche celle que tu choisis.', { x: MOIS[m - 1] }) });
    const w = note(), etroit = w.clientWidth < 430, cw = etroit ? 132 : N > 2 ? 122 : 170, x0 = (400 - N * cw - (N - 1) * 8) / 2, svg = el('svg', { viewBox: etroit ? '0 0 300 ' + N * 92 : '0 0 400 214', role: 'group', 'aria-label': 'L’étal du marché' }, w);
    el('rect', { width: 400, height: 300, fill: '#f6efe0' }, svg);
    Q.forEach((q, i) => { const x = etroit ? 6 : x0 + i * (cw + 8), y = etroit ? i * 92 : 0, f = F[q[0]], g = el('g', { 'data-cagette': i }, svg), ax = etroit ? 150 : x + 6, ay = etroit ? y + 14 : 150, aw = etroit ? 144 : cw - 12, am = ax + aw / 2;
      el('rect', etroit ? { x: 2, y: y + 2, width: 296, height: 88, rx: 12, fill: 'transparent' } : { x: x - 2, y: 2, width: cw + 4, height: 210, rx: 12, fill: 'transparent' }, g); for (let j = 0; j < 6; j++) el('path', { d: `M${x + j * cw / 6} ${y + 4}h${cw / 6}v${etroit ? 10 : 18}q-${cw / 12} ${etroit ? 7 : 10} -${cw / 6} 0z`, fill: j % 2 ? '#fff' : TOILES[q[1]], stroke: ENCRE, 'stroke-width': 1.5 }, g);
      if (etroit) { cagette(g, f, x + 14, y + 52, cw - 28); el('rect', { x: ax, y: ay - 12, width: aw, height: 20, rx: 10, fill: q[0] ? '#cfe3f3' : '#cfe8c4', stroke: ENCRE, 'stroke-width': 1.5 }, g); el('text', { x: am, y: ay + 3, 'font-size': 13, fill: ENCRE, translate: 'no' }, g, tr(q[0] ? 'de loin' : 'de saison')); el('rect', { x: ax, y: ay + 12, width: aw, height: 62, rx: 8, fill: '#2f3b36', stroke: '#8a6a3c', 'stroke-width': 3 }, g); [[f.nom, 30, 15, '#fff'], [0, 50, 17, '#ffe08a'], [POUR[q[3]], 67, 14, '#fff']].forEach(([t, dy, fs, c]) => el('text', { x: am, y: ay + dy, 'font-size': fs, fill: c, translate: 'no' }, g, t ? tr(t) : prixDit(q[2]))); }
      else { el('rect', { x: x + cw / 2 - 46, y: 40, width: 92, height: 22, rx: 11, fill: q[0] ? '#cfe3f3' : '#cfe8c4', stroke: ENCRE, 'stroke-width': 1.5 }, g); el('text', { x: x + cw / 2, y: 56, 'font-size': 13, fill: ENCRE, translate: 'no' }, g, tr(q[0] ? 'de loin' : 'de saison')); cagette(g, f, x + 8, 100, cw - 16);
        el('rect', { x: ax, y: ay, width: aw, height: 60, rx: 8, fill: '#2f3b36', stroke: '#8a6a3c', 'stroke-width': 3 }, g); el('text', { x: am, y: 168, 'font-size': 14, fill: '#fff', translate: 'no' }, g, tr(f.nom)); el('text', { x: am, y: 187, 'font-size': 16, fill: '#ffe08a', translate: 'no' }, g, prixDit(q[2])); el('text', { x: am, y: 203, 'font-size': 13, fill: '#fff', translate: 'no' }, g, tr(POUR[q[3]])); }
      bouton2(g, f.nom, () => { Son.bruit('tic'); choisir(i); }); });
    if (n && aide) { const l = document.createElement('ul'); Q.forEach(q => { const li = document.createElement('li'), b = document.createElement('b'), k = auKilo(q); b.setAttribute('translate', 'no'); b.textContent = T('{x}, {y} :', { x: tr(ETALS[q[1]]), y: tr(F[q[0]].nom).toLowerCase() });
        const s = document.createElement('span'); s.textContent = ' ' + (q[3] === 1000 ? T('c’est déjà le prix du kilo, {y}.', { y: dit(k) }) : q[3] === 2000 ? T('{x} pour 2 kilos ; pour 1 kilo, la moitié : {y}.', { x: dit(q[2]), y: dit(k) }) : q[3] === 400 ? T('{x} pour 400 g, donc {z} pour 100 g ; un kilo, c’est dix fois 100 g : {y}.', { x: dit(q[2]), z: dit(q[2] / 4), y: dit(k) }) : q[3] === 250 ? T('{x} pour 250 g ; un kilo, c’est quatre fois 250 g : {y}.', { x: dit(q[2]), y: dit(k) }) : T('{x} pour 100 g ; un kilo, c’est dix fois 100 g : {y}.', { x: dit(q[2]), y: dit(k) })); li.append(b, s); l.appendChild(li); }); w.appendChild(l); vu.aide = true; }
    else if (n) bouton($('suite'), 'Combien pour un kilo ?', () => debut(true), true);
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }

  // ---------- a crate is chosen: what the season says about it
  function choisir(i) {
    const n = lv(), F = fruits(), q = OFFRES[n][i], f = F[q[0]]; vu = { etape: 'choix', i, n };
    carte({ nom: tr(f.nom), texte: f.saison + ' ' + (q[0] ? T('En {x}, celles-ci viennent de loin.', { x: MOIS[moisLa() - 1] }) : T('En {x}, c’est le bon moment.', { x: MOIS[moisLa() - 1] })) });
    bouton($('suite'), 'Peser ces fruits', () => peser(i)); bouton($('suite'), 'Voir les autres cagettes', () => debut(), true);
  }

  // ---------- the scales: a handful on the tray, and the needle turns
  function peser(i) {
    const n = lv(), F = fruits(), q = OFFRES[n][i], f = F[q[0]], but = BUT[n], lots = []; let w = 0; vu = { etape: 'balance', i, n, poids: 0 };
    const mot0 = !n ? 'Il te faut 1 kilo. Touche la cagette : une poignée tombe sur le plateau, et l’aiguille tourne. Arrête-toi quand l’aiguille est sur le trait rouge.' : n < 2 ? 'Il te faut 2 kilos pour la compote. Touche la cagette pour ajouter une poignée, le plateau pour en reprendre une. Lis le cadran : l’aiguille doit arriver au 2.' : 'Prends ce que tu veux. Touche la cagette pour ajouter une poignée, le plateau pour en reprendre une. Les petits traits du cadran valent 100 grammes.';
    carte({ nom: 'La balance', texte: mot0 });
    const W = note(), svg = el('svg', { viewBox: '0 0 400 240', role: 'group', 'aria-label': 'La balance', 'data-poids': 0 }, W), A = g => (-135 + g / 3000 * 270) * PI / 180, CX = 280, CY = 168;
    el('rect', { width: 400, height: 240, fill: '#f6efe0' }, svg);
    const gc = el('g', { 'data-k': 'cagette' }, svg); el('rect', { x: 4, y: 84, width: 150, height: 150, rx: 14, fill: 'transparent' }, gc); cagette(gc, f, 14, 150, 130); el('circle', { cx: 136, cy: 112, r: 17, fill: '#58a65c', stroke: ENCRE, 'stroke-width': 2.5 }, gc); el('text', { x: 136, y: 120, 'font-size': 24, fill: '#fff' }, gc, '+');
    el('path', { d: `M${CX - 78} 232l14 -134h128l14 134z`, fill: '#c8553d', stroke: ENCRE, 'stroke-width': 3, 'stroke-linejoin': 'round' }, svg); el('rect', { x: CX - 7, y: 84, width: 14, height: 16, fill: '#8f8b80', stroke: ENCRE, 'stroke-width': 2 }, svg);
    const gp = el('g', { 'data-k': 'plateau' }, svg); el('rect', { x: CX - 100, y: 4, width: 200, height: 92, rx: 14, fill: 'transparent' }, gp); el('path', { d: `M${CX - 92} 72h184q-14 16 -40 16h-104q-26 0 -40 -16z`, fill: '#d9dde2', stroke: ENCRE, 'stroke-width': 3, 'stroke-linejoin': 'round', class: 'cadre' }, gp); const tas = el('g', {}, gp);
    el('circle', { cx: CX, cy: CY, r: 60, fill: '#fffaf0', stroke: ENCRE, 'stroke-width': 3 }, svg);
    for (let g = 0; g <= 3000; g += n ? 100 : 250) { const a = A(g), kg = g % 1000 === 0, demi = g % 500 === 0, r0 = kg ? 44 : demi ? 48 : 52; el('line', { x1: CX + sin(a) * r0, y1: CY - cos(a) * r0, x2: CX + sin(a) * 58, y2: CY - cos(a) * 58, stroke: ENCRE, 'stroke-width': kg ? 3.5 : demi ? 2.5 : 1.3 }, svg); if (kg) el('text', { x: CX + sin(a) * 34, y: CY - cos(a) * 34 + 6, 'font-size': 17, fill: ENCRE, translate: 'no' }, svg, String(g / 1000)); }
    el('text', { x: CX, y: CY + 34, 'font-size': 13, fill: '#4b5878', translate: 'no' }, svg, 'kg');
    if (but) { const a = A(but); el('path', { d: 'M0 -61l-7 -12h14z', fill: '#e2543b', stroke: ENCRE, 'stroke-width': 1.5, transform: `translate(${CX} ${CY}) rotate(${a * 180 / PI})` }, svg); }
    const aig = el('g', {}, svg); el('path', { d: 'M-3 8L0 -50L3 8z', fill: '#e2543b', stroke: ENCRE, 'stroke-width': 1.5, 'stroke-linejoin': 'round' }, aig); el('circle', { r: 6, fill: ENCRE }, aig);
    let ang = A(0), vit = 0, t0 = 0; const tourne = t => { if (!svg.isConnected) return; const dt = min(.05, (t - t0) / 1000 || .016); t0 = t; vit += ((A(w) - ang) * 90 - vit * 9) * dt; ang += vit * dt; aig.setAttribute('transform', `translate(${CX} ${CY}) rotate(${(ang * 180 / PI).toFixed(2)})`); requestAnimationFrame(tourne); }; requestAnimationFrame(tourne);
    const lire = document.createElement('p'); W.appendChild(lire);
    const maj = () => { svg.setAttribute('data-poids', w); vu.poids = w; tas.replaceChildren(); lots.forEach((g, j) => lot(tas, f, CX - 52 + (j % 4) * 35 + (floor(j / 4) % 2) * 16, 68 - floor(j / 4) * 15, .95)); lire.textContent = ''; };
    bouton2(gc, 'Ajouter une poignée', () => { if (lots.length >= 14) { $('texte').textContent = 'Le plateau est plein.'; return Son.bruit('non'); } const g = !n ? 250 : n < 2 ? 200 + 10 * floor(random() * 11) : 170 + 10 * floor(random() * 17); lots.push(g); w += g; Son.bruit('tic'); maj(); if (but && w === but) Son.bruit('juste'); });
    bouton2(gp, 'Reprendre une poignée', () => { if (!lots.length) return; w -= lots.pop(); Son.bruit('piece'); maj(); });
    bouton($('suite'), 'C’est pesé', () => {
      const non = t => { Son.bruit('non'); $('texte').textContent = t; };
      if (!n) { if (w < but) return non(w ? 'Pas encore : l’aiguille n’est pas arrivée au trait rouge. Touche la cagette.' : 'Le plateau est vide. Touche la cagette : une poignée tombe sur le plateau.'); if (w > but) return non('C’est trop : l’aiguille a dépassé le trait rouge. Touche le plateau pour reprendre une poignée.'); return regler(i, but, but, ''); }
      if (n < 2) { if (w < but) return non(T('L’aiguille montre {=w} : ce n’est pas encore 2 kilos. Ajoute des fruits.', { '=w': poids(floor(w / 100) * 100) })); if (w >= but + 300) return non('Il y en a bien plus que 2 kilos : l’aiguille a dépassé le 2 de plusieurs traits. Touche le plateau pour en reprendre.'); return regler(i, w, but, w > but ? 'Deux kilos, et un petit peu plus : le petit peu, Sami te l’offre.' : 'Deux kilos tout juste !'); }
      if (w < 300) return non('Il n’y a presque rien sur le plateau. Ajoute des fruits.'); const c = floor(w / 100) * 100;
      regler(i, w, c, w % 100 ? T('L’aiguille est entre deux traits : Sami compte {=w}, le trait du dessous.', { '=w': poids(c) }) : T('L’aiguille est sur un trait : {=w} tout juste.', { '=w': poids(c) }));
    });
    bouton($('suite'), 'Changer de fruits', () => debut(), true); maj();
  }

  // ---------- paying: the purse, then one's own change
  function regler(i, pese, compte, mot) {
    const n = lv(), q = OFFRES[n][i], P = compte * auKilo(q) / 1000, G = o.garde();
    G.regler(P, () => rendre(i, compte, P, mot), [['Prendre d’autres fruits', () => debut()], ['Aider à ranger les cagettes', () => { carte({ nom: QUI, texte: 'Tu aides Sami à empiler les cagettes vides. En échange, tes fruits te sont offerts.' }); bouton($('suite'), 'Continuer', () => fin(i, compte, 0)); }]]);
  }
  function rendre(i, g, P, mot) {
    const n = lv(), q = OFFRES[n][i], B = billet(P), du = B - P, mis = []; let fautes = 0, cache = n > 1; vu = { etape: 'monnaie', i, n, prix: P, billet: B, somme: 0 };
    const mot0 = (n > 1 ? T('Ces fruits coûtent {x}. Tu tends un billet de {y}. Sami a les mains pleines : prends toi-même ta monnaie dans la caisse. Le prix, c’est toi qui le calcules.', { x: offre(q), y: dit(B) }) : n ? T('2 kilos à {x} : cela fait {z}. Tu tends un billet de {y}. Sami a les mains pleines : prends toi-même ta monnaie. Pose des pièces sur le ruban, du prix jusqu’au billet.', { x: offre(q), z: dit(P), y: dit(B) }) : T('Cela fait {x}. Tu donnes un billet de {y}. Sami te rend la monnaie : touche les pièces pour aller du prix jusqu’au billet.', { x: dit(P), y: dit(B) }));
    carte({ nom: 'La monnaie', texte: mot0 });
    const W = note(); if (mot) { const a = document.createElement('p'); a.textContent = mot; W.appendChild(a); } const VW = W.clientWidth < 430 ? 300 : 400, svg = el('svg', { viewBox: '0 0 ' + VW + ' 96', role: 'img', 'aria-label': 'Le ruban de la monnaie', 'data-somme': 0 }, W), X = c => 22 + c / B * (VW - 44), dessin = el('g', {}, svg), lire = document.createElement('p'); lire.setAttribute('translate', 'no'); W.appendChild(lire);
    const somme = () => mis.reduce((a, b) => a + b, 0), ch = c => tr(dit(c)).replace(/\s.*$/, '');
    const trace = () => { dessin.replaceChildren(); const s = somme(); svg.setAttribute('data-somme', s); vu.somme = s;
      el('rect', { x: 0, y: 0, width: VW, height: 96, fill: '#f6efe0' }, dessin); el('rect', { x: X(0), y: 40, width: VW - 44, height: 22, rx: 4, fill: '#fffaf0', stroke: ENCRE, 'stroke-width': 2 }, dessin);
      let a = cache ? B - s : P; const trop = cache ? s > B : P + s > B; mis.forEach(v => { const x0 = X(max(0, a)), x1 = X(min(B, a + v)); if (x1 > x0) { el('rect', { x: x0, y: 40, width: x1 - x0, height: 22, fill: a + v > B ? '#f4a7a0' : TEINTE(v), stroke: ENCRE, 'stroke-width': 1.5 }, dessin); if (x1 - x0 > 20) el('text', { x: (x0 + x1) / 2, y: 56, 'font-size': 12, fill: ENCRE }, dessin, ch(v)); } a += v; });
      const pas = B > 1000 ? 100 : n > 1 && B <= 500 ? 10 : n ? 50 : 100; for (let c = 0; c <= B; c += pas) { const e = c % 100 === 0; el('line', { x1: X(c), x2: X(c), y1: e ? 62 : 62, y2: e ? 72 : 67, stroke: ENCRE, 'stroke-width': e ? 2 : 1 }, dessin); if (e && (B <= 1000 || c % 200 === 0 || c % 500 === 0) && (B < 5000 || c % 500 === 0)) el('text', { x: X(c), y: 88, 'font-size': 13, fill: ENCRE }, dessin, String(c / 100)); }
      if (!cache) { el('path', { d: `M${X(P)} 38l-7 -11h14z`, fill: '#e2543b', stroke: ENCRE, 'stroke-width': 1.5 }, dessin); el('text', { x: max(30, min(VW - 90, X(P))), y: 20, 'font-size': 13, fill: '#9c1f3a' }, dessin, tr('le prix')); }
      el('path', { d: `M${X(B)} 38l-7 -11h14z`, fill: '#3f8a5a', stroke: ENCRE, 'stroke-width': 1.5 }, dessin); el('text', { x: VW - 32, y: 20, 'font-size': 13, fill: '#2c6a44' }, dessin, tr('le billet'));
      lire.textContent = !mis.length ? '' : cache ? tr('Ma monnaie :') + ' ' + tr(dit(s)) : ch(P) + mis.map(v => ' + ' + ch(v)).join('') + ' = ' + ch(P + s);
      if (trop) { Son.bruit('non'); $('texte').textContent = cache ? 'Ta monnaie vaut plus que le billet : c’est impossible. Reprends une pièce.' : T('Tu as dépassé le billet : {x}, c’est plus que {y}. Reprends une pièce.', { x: dit(P + s), y: dit(B) }); }
      else if (!n && s === du) setTimeout(() => { if (svg.isConnected) fin(i, g, P); }, 700); };
    $('choix').className = 'caisseMarche'; PIECES[n].forEach(v => { const b = bouton($('choix'), '', () => { if (mis.length > 30 || (!n && somme() === du)) return; mis.push(v); Son.bruit('piece'); if (!n) Son.dire(ch(P + somme())); trace(); }); b.textContent = ch(v); b.dataset.v = v; b.setAttribute('translate', 'no'); b.setAttribute('aria-label', dit(v)); b.style.setProperty('--c', TEINTE(v)); });
    bouton($('suite'), 'Voilà ma monnaie', () => { const s = somme(); if (s === du) return fin(i, g, P); Son.bruit('non');
      if (!cache) { $('texte').textContent = s > du ? T('Tu as dépassé le billet : {x}, c’est plus que {y}. Reprends une pièce.', { x: dit(P + s), y: dit(B) }) : T('Tu es à {x}, et le billet vaut {y}. Continue d’ajouter des pièces.', { x: dit(P + s), y: dit(B) }); return; }
      if (++fautes < 2 && s < B) { $('texte').textContent = T('Ta monnaie fait {x} : les fruits auraient donc coûté {y}. Recompte : il y a {=w} sur la balance, à {z}.', { x: dit(s), y: dit(B - s), '=w': poids(g), z: offre(q) }); return; }
      cache = false; mis.length = 0; trace(); $('texte').textContent = T('Comptons ensemble. Un kilo coûte {k}, donc 100 g coûtent {c}. Il y a {n} fois 100 g sur la balance : {y}. Le prix est maintenant sur le ruban : va du prix jusqu’au billet.', { k: dit(auKilo(q)), c: dit(auKilo(q) / 10), n: g / 100, y: dit(P) }); });
    bouton($('suite'), 'Reprendre une pièce', () => { if (mis.length) { mis.pop(); Son.bruit('piece'); $('texte').textContent = mot0; trace(); } }, true); trace();
  }

  // ---------- the basket, and what the slates said
  function fin(i, g, P) {
    const n = lv(), F = fruits(), Q = OFFRES[n], q = Q[i], f = F[q[0]], k = auKilo(q), G = o.garde(), m = M(), autre = Q.find(x => x !== q && x[0] === q[0]), saison = Q.find(x => !x[0] && auKilo(x) === min(...Q.filter(y => !y[0]).map(auKilo)));
    if (P) { G.noter('manger', P, 'marché'); o.gagner('marche-' + n, n); } m.marches = (m.marches || 0) + 1; o.garder(); Son.bruit('fete'); vu = { etape: 'panier', i, n, prix: P, poids: g };
    const dire = q[0] ? T('Au kilo, ces fruits venus de loin coûtaient {x} ; ceux de saison, {y}.', { x: dit(k), y: dit(auKilo(saison)) }) : !autre ? T('Tu as pris les fruits de saison : {x} le kilo, au lieu de {y} pour ceux qui viennent de loin.', { x: dit(k), y: dit(auKilo(Q.find(x => x[0]))) }) : k < auKilo(autre) ? T('Tu as trouvé l’étal le moins cher : {x} le kilo, au lieu de {y} à l’autre étal.', { x: dit(k), y: dit(auKilo(autre)) }) : T('À l’autre étal, les mêmes fruits coûtaient {y} le kilo, au lieu de {x} ici. Pour comparer deux ardoises, on cherche le prix d’un kilo.', { x: dit(k), y: dit(auKilo(autre)) });
    carte({ nom: 'Ton panier', texte: T('{f} : {=w} dans ton panier.', { f: f.nom, '=w': poids(g) }) + ' ' + (P ? T('Le compte est bon : {x}.', { x: dit(P) }) + ' ' : '') + dire });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 120', role: 'img', 'aria-label': 'Ton panier' }, w); el('rect', { width: 400, height: 120, fill: '#f6efe0' }, svg); el('path', { d: 'M120 58h160l-16 54h-128z', fill: '#d9a86a', stroke: ENCRE, 'stroke-width': 3, 'stroke-linejoin': 'round' }, svg); el('path', { d: 'M140 58q60 -70 120 0', fill: 'none', stroke: '#a9773d', 'stroke-width': 6, 'stroke-linecap': 'round' }, svg); for (let j = 0; j < min(8, ceil(g / 250)); j++) lot(svg, f, 150 + (j % 4) * 34 + (floor(j / 4) % 2) * 14, 56 - floor(j / 4) * 13);
    const p = document.createElement('p'); p.textContent = 'Les saisons sont celles de la France. Les prix et l’étal sont inventés. Au marché ou chez toi, cherche sur l’étiquette d’où viennent les fruits.'; w.appendChild(p);
    bouton($('suite'), 'Continuer', () => o.retour()); bouton($('suite'), 'Refaire le marché', () => debut(), true);
  }

  return { proposer: B => B === 'marche' ? [['Faire le marché', () => debut()]] : [], debut, etat: () => vu, mois(m) { force = m; } };
}
