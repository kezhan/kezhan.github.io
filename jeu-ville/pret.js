/* The library of the open city (ticket GR44): one borrows a book, and brings it back.
 *   the catalogue: three books, each with its shelf mark, the address of the book (outils-jeux/sources.md). Small ones: a coloured dot and a letter ; from 7: a number then three letters, and first the right bay ; from 11: numbers with a point,
 *     where 599.74 stands before 599.8 ;
 *   the shelf: eight books in order, read like a page. One pulls a book out with a finger: if it is not the one, its own mark says whether to look further on or before. After three books pulled for nothing, the right one leans out ;
 *   the date: the loan lasts one week, three weeks or 30 days ; one touches the day to bring the book back on a calendar that begins this week. A wrong day says how many days away it is ; the right one is stamped on the card ;
 *   bringing back: early, on the day or late, it is said and counted ; being late costs nothing.
 * The books, the marks and the length of the loan are invented, and the card says so. The day is the real day one plays.
 * pret(o) → { proposer(genre), emprunter(), rendre(), etat(), jour(iso) } ; o: { $, Son, carte, bouton, gagner, niveau, tr, journal, garder, retour }
 * For the robot (outils/biblio.js): bays carry data-baie, books data-livre (their rank on the shelf), days data-jour (days from today) ; etat() gives the step and what is looked for. */
const { floor, min, max, round } = Math, NS = 'http://www.w3.org/2000/svg', ENCRE = '#2b2440';
const el = (n, a, p, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t !== undefined) e.textContent = t; if (p) p.appendChild(e); return e; };
const T = (t, v) => { for (const k in v) t = t.replace('{' + k + '}', v[k]); return t; };
const MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'], JOURS = ['dimanche', 'lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi'], COURTS = ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.', 'sam.', 'dim.'];

// a shelf mark: [number or colour, letters] ; the colours of the small ones come in this order on the shelf
export const COULEURS = { rouge: ['#e2543b', 'une pastille rouge'], vert: ['#58a65c', 'une pastille verte'], bleu: ['#3f78cf', 'une pastille bleue'] }, ORDRE = ['rouge', 'vert', 'bleu'];
export const BAIES = [[100, 399, 'Histoires du monde'], [400, 699, 'Nature et sciences'], [700, 999, 'Arts et jeux']];
// by level: the three books one may want [title, bay, rank on the shelf], and the shelf of each bay, in order
export const RAYONS = [
  { envies: [['Le gros gâteau', 0, 1], ['Le petit loup', 0, 4], ['La lune ronde', 0, 7]], baies: [[['rouge', 'B'], ['rouge', 'G'], ['rouge', 'P'], ['vert', 'C'], ['vert', 'L'], ['vert', 'R'], ['bleu', 'A'], ['bleu', 'L']]] },
  { envies: [['Contes du vent', 0, 6], ['Les loups', 1, 5], ['Dessiner les animaux', 2, 3]], baies: [
    [[152, 'AMI'], [220, 'NOE'], [291, 'MYT'], [305, 'VIL'], [398, 'AND'], [398, 'PER'], [398, 'VEN'], [399, 'JEU']],
    [[510, 'NOM'], [523, 'ETO'], [551, 'VOL'], [582, 'ARB'], [590, 'BER'], [590, 'LOU'], [595, 'INS'], [598, 'OIS']],
    [[708, 'MUS'], [736, 'PAP'], [741, 'BED'], [741, 'DES'], [745, 'BRI'], [780, 'CHA'], [793, 'JEU'], [796, 'BAL']]] },
  { envies: [['Bêtes des contes', 0, 3], ['Les loups de Sibérie', 1, 6], ['Pliages de papier', 2, 6]], baies: [
    [['394.2', 'FET'], ['398.2', 'CON'], ['398.21', 'FEE'], ['398.245', 'BET'], ['398.3', 'NAT'], ['398.8', 'COM'], ['398.9', 'PRO'], ['399', 'JEU']],
    [['591.5', 'COM'], ['597.9', 'SER'], ['598.2', 'OIS'], ['599.32', 'LAP'], ['599.4', 'CHA'], ['599.5', 'BAL'], ['599.74', 'LOU'], ['599.8', 'SIN']],
    [['741.2', 'CRA'], ['741.5', 'BED'], ['741.51', 'DES'], ['741.6', 'AFF'], ['743.6', 'ANI'], ['745.5', 'BRI'], ['745.54', 'PAP'], ['745.592', 'JOU']]] }];
export const PRET = [7, 21, 30], LIGNES = [3, 5, 6];
// the order of two marks: negative when a stands before b ; [which part differs: 0 the number or colour, 1 the letters]
export function compare(a, b) { const x = ORDRE.includes(a[0]) ? ORDRE.indexOf(a[0]) - ORDRE.indexOf(b[0]) : +a[0] - +b[0]; return x ? [x, 0] : [a[1] < b[1] ? -1 : a[1] > b[1] ? 1 : 0, 1]; }
export const cote = c => ORDRE.includes(c[0]) ? c[1] : c[0] + ' ' + c[1];
const iso = d => d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2), deIso = s => { const [y, m, j] = s.split('-').map(Number); return new Date(y, m - 1, j, 12); }, plus = (d, n) => new Date(d.getFullYear(), d.getMonth(), d.getDate() + n, 12), ecart = (a, b) => round((b - a) / 864e5);
export const ecritJour = d => JOURS[d.getDay()] + ' ' + (d.getDate() === 1 ? '1er' : d.getDate()) + ' ' + MOIS[d.getMonth()];

const STYLE = '.note.pret { display: block; margin: 6px auto; width: 100%; max-width: 520px; } .pret svg { display: block; width: 100%; margin: 0 auto; -webkit-user-select: none; user-select: none; touch-action: manipulation; border-radius: 16px; } .pret svg.cal { max-width: 400px; } .pret svg text { font-family: inherit; font-weight: 800; text-anchor: middle; pointer-events: none; } .pret [role="button"] { cursor: pointer; outline: none; } .pret [role="button"]:focus-visible .cadre { stroke: #3f78cf; stroke-width: 5; }'
  + ' .pret .sorti { transform: translateY(-9px); } .pret .sorti .cadre { stroke-width: 4.5; } .pret .aide .cadre { stroke: #e2543b; stroke-width: 5; } .pret .aide { transform: translateY(-9px) rotate(-3deg); transform-box: fill-box; transform-origin: 50% 100%; } .note.pret p { margin: 6px 0 0; font-size: 16px; font-weight: 700; color: #4b5878; text-align: center; }'
  + ' .note.carteBib { display: grid; gap: 4px; margin: 8px auto; width: 100%; box-sizing: border-box; max-width: 420px; padding: 12px 16px; border-radius: 14px; background: #eaf1fb; border: 3px solid #2b2440; border-top: 14px solid #3f5f9f; color: #2b2440; text-align: left; } .carteBib b { font-size: 18px; } .carteBib span { font-size: 16px; font-weight: 700; } .carteBib i { font-style: normal; display: inline-block; margin-left: 6px; padding: 1px 8px; border: 2.5px solid #c8553d; border-radius: 6px; color: #c8553d; font-weight: 800; transform: rotate(-2deg); } .carteBib small { font-size: 14px; font-weight: 600; color: #4b5878; }'
  + ' #choix.catalogue { display: grid; gap: 8px; } #choix.catalogue button { display: flex; gap: 12px; align-items: center; justify-content: flex-start; text-align: left; min-height: 60px; } #choix.catalogue svg { flex: 0 0 auto; width: 44px; height: 52px; }';
function style() { if (document.getElementById('stylePret')) return; const s = document.createElement('style'); s.id = 'stylePret'; s.textContent = STYLE; document.head.appendChild(s); }
const DOS = ['#c8553d', '#3f8a5a', '#e0a254', '#5a7fd6', '#8f3f8a', '#1f8178', '#d9601e', '#7a6a4f'];
const bouton2 = (g, nom, f) => { g.setAttribute('role', 'button'); g.setAttribute('tabindex', 0); g.setAttribute('aria-label', nom); g.addEventListener('click', f); g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } }); };
// the sticker of a mark, w wide, centred on (x, y)
function pastille(p, c, x, y, w = 64) {
  const h = w * .62; el('rect', { x: x - w / 2, y: y - h / 2, width: w, height: h, rx: 6, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2 }, p);
  if (ORDRE.includes(c[0])) { el('circle', { cx: x - w * .2, cy: y, r: h * .3, fill: COULEURS[c[0]][0], stroke: ENCRE, 'stroke-width': 1.5 }, p); el('text', { x: x + w * .2, y: y + h * .22, 'font-size': h * .62, fill: ENCRE, translate: 'no' }, p, c[1]); }
  else { el('text', { x, y: y - h * .06, 'font-size': String(c[0]).length > 5 ? h * .34 : h * .4, fill: ENCRE, translate: 'no' }, p, String(c[0])); el('text', { x, y: y + h * .36, 'font-size': h * .36, fill: '#9c1f3a', translate: 'no' }, p, c[1]); }
}
// the cover of a book of the small ones: a cake, a wolf, a moon
function image(p, k, x, y) { const g = el('g', { transform: `translate(${x} ${y})` }, p);
  if (k === 0) { el('rect', { x: -11, y: -2, width: 22, height: 12, rx: 3, fill: '#f6cfa0', stroke: ENCRE, 'stroke-width': 1.5 }, g); el('rect', { x: -1, y: -10, width: 2, height: 8, fill: '#e2543b' }, g); el('circle', { cy: -12, r: 2.2, fill: '#f0b429' }, g); }
  else if (k === 1) { el('path', { d: 'M-10 -3l2 -10l6 6zM10 -3l-2 -10l-6 6z', fill: '#8a8f99', stroke: ENCRE, 'stroke-width': 1.5, 'stroke-linejoin': 'round' }, g); el('circle', { cy: 2, r: 10, fill: '#a9aeb8', stroke: ENCRE, 'stroke-width': 1.5 }, g); el('circle', { cx: -4, r: 1.5, fill: ENCRE }, g); el('circle', { cx: 4, r: 1.5, fill: ENCRE }, g); el('circle', { cy: 6, r: 2, fill: ENCRE }, g); }
  else { el('circle', { r: 11, fill: '#f6e27a', stroke: ENCRE, 'stroke-width': 1.5 }, g); el('circle', { cx: -4, cy: -3, r: 2.5, fill: '#e0c95a' }, g); el('circle', { cx: 4, cy: 4, r: 3, fill: '#e0c95a' }, g); } }

export function pret(o) {
  const { $, Son, carte, bouton, tr } = o, lv = () => min(2, o.niveau()), M = () => o.journal(), QUI = 'La bibliothèque'; let force = '', vu = null;
  const jourLa = () => force ? deIso(force) : (() => { const d = new Date(); return new Date(d.getFullYear(), d.getMonth(), d.getDate(), 12); })(), livres = () => { const m = M(); if (!Array.isArray(m.livres)) m.livres = []; return m.livres; };
  const note = c => { const w = document.createElement('div'); w.className = 'note ' + (c || 'pret'); $('texte').after(w); return w; };
  const couv = (k, i, n) => { const s = el('svg', { viewBox: '0 0 44 52', 'aria-hidden': 'true' }); el('rect', { x: 2, y: 2, width: 40, height: 48, rx: 4, fill: DOS[(i * 3 + n) % 8], stroke: ENCRE, 'stroke-width': 2.5 }, s); el('rect', { x: 6, y: 2, width: 3, height: 48, fill: 'rgba(0,0,0,.18)' }, s); if (!n) { el('circle', { cx: 24, cy: 26, r: 15, fill: '#fffdf6' }, s); image(s, k, 24, 26); } else el('path', { d: 'M14 16h20M14 24h20M14 32h12', stroke: '#fffdf6', 'stroke-width': 3, 'stroke-linecap': 'round' }, s); return s; };

  // ---------- the catalogue
  function emprunter() {
    style(); const n = lv(), R = RAYONS[n]; vu = { etape: 'catalogue', n };
    carte({ nom: 'Le catalogue', texte: n ? 'Quel livre veux-tu emprunter ? Chaque livre a une cote : c’est son adresse sur les rayons. Un nombre pour le sujet, puis trois lettres.' : 'Quel livre veux-tu emporter à la maison ? Chaque livre a une étiquette : une pastille de couleur et une lettre.' });
    $('choix').className = 'catalogue'; R.envies.forEach((e, i) => { const b = bouton($('choix'), e[0], () => { Son.bruit('tic'); n ? baie(i) : rayon(i, 0); }); b.prepend(couv(i, i, n)); b.dataset.envie = i; });
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }

  // ---------- the right bay: between which numbers is mine ?
  function baie(i, deja) {
    const n = lv(), R = RAYONS[n], e = R.envies[i], c = R.baies[e[1]][e[2]]; vu = { etape: 'baie', n, i, cote: cote(c), baie: e[1] };
    carte({ nom: e[0], texte: deja || T('La cote de ce livre : {=c}. Les rayons sont rangés par nombres. Touche le rayon où se trouve ce nombre.', { '=c': cote(c) }) });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 190', role: 'group', 'aria-label': 'Les rayons' }, w); el('rect', { width: 400, height: 190, fill: '#efe6d2' }, svg);
    BAIES.forEach((b, k) => { const x = 8 + k * 131, g = el('g', { 'data-baie': k }, svg); el('rect', { x, y: 6, width: 122, height: 178, rx: 8, fill: '#b98a55', stroke: ENCRE, 'stroke-width': 3, class: 'cadre' }, g);
      for (let r = 0; r < 3; r++) { el('rect', { x: x + 7, y: 62 + r * 40, width: 108, height: 34, fill: '#6f4f2c' }, g); for (let j = 0; j < 9; j++) el('rect', { x: x + 9 + j * 11.6, y: 66 + r * 40 + (j * 5 + r * 3 + k) % 4 * 2, width: 10, height: 30 - (j * 5 + r * 3 + k) % 4 * 2, fill: DOS[(j + r * 2 + k * 3) % 8] }, g); }
      el('rect', { x: x + 7, y: 12, width: 108, height: 44, rx: 6, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2 }, g); el('text', { x: x + 61, y: 31, 'font-size': 16, fill: ENCRE, translate: 'no' }, g, b[0] + ' – ' + b[1]); el('text', { x: x + 61, y: 49, 'font-size': 10.5, fill: '#4b5878', translate: 'no' }, g, tr(b[2]));
      bouton2(g, b[0] + ' – ' + b[1], () => { if (k === e[1]) { Son.bruit('juste'); return rayon(i, 0); } Son.bruit('non'); baie(i, T('Ce rayon va de {=a} à {=b}. Ton livre porte {=c} : ce nombre n’est pas entre les deux. Cherche un autre rayon.', { '=a': b[0], '=b': b[1], '=c': c[0] })); }); });
    bouton($('suite'), 'Un autre livre', () => emprunter(), true);
  }

  // ---------- the shelf: eight books in order ; one pulls a book out
  function rayon(i, fautes) {
    const n = lv(), R = RAYONS[n], e = R.envies[i], L = R.baies[e[1]], c = L[e[2]], dos = []; vu = { etape: 'rayon', n, i, cote: cote(c), rang: e[2], fautes };
    const mot0 = !n ? 'Voici le rayon. Les livres sont rangés par couleur, puis par lettre, comme l’alphabet. Touche un livre pour le sortir : trouve celui qui a la même étiquette.' : n < 2 ? T('Voici le rayon. Il se lit comme une page : de gauche à droite, puis la ligne du dessous. Les livres sont rangés par nombre, puis par lettres. Sors le livre {=c}.', { '=c': cote(c) }) : T('Voici le rayon. Il se lit comme une page. Les nombres à point se rangent chiffre après chiffre : 599.5 vient après 599.32. Sors le livre {=c}.', { '=c': cote(c) });
    carte({ nom: e[0], texte: mot0 });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 262', role: 'group', 'aria-label': 'Le rayon' }, w); el('rect', { width: 400, height: 262, fill: '#efe6d2' }, svg);
    el('text', { x: 64, y: 21, 'font-size': 13, fill: '#4b5878', translate: 'no' }, svg, tr('Tu cherches :')); pastille(svg, c, 158, 17, 52);
    [0, 1].forEach(r => el('rect', { x: 4, y: 136 + r * 114, width: 392, height: 10, rx: 3, fill: '#8a6a3c', stroke: ENCRE, 'stroke-width': 2 }, svg));
    L.forEach((q, j) => { const x = 14 + (j % 4) * 95, y = 36 + floor(j / 4) * 114, g = el('g', { 'data-livre': j, translate: 'no' }, svg); el('rect', { x: x - 4, y: y - 2, width: 94, height: 104, fill: 'transparent' }, g); el('rect', { x, y, width: 86, height: 100, rx: 5, fill: DOS[(j * 3 + e[1] + n) % 8], stroke: ENCRE, 'stroke-width': 2.5, class: 'cadre' }, g); el('rect', { x: x + 6, y, width: 5, height: 100, fill: 'rgba(0,0,0,.16)' }, g); el('path', { d: `M${x + 24} ${y + 16}h44M${x + 24} ${y + 28}h30`, stroke: 'rgba(255,255,255,.75)', 'stroke-width': 4, 'stroke-linecap': 'round' }, g); pastille(g, q, x + 46, y + 70, 70);
      dos.push(g); bouton2(g, cote(q), () => sortir(j)); });
    const lire = document.createElement('p'); lire.textContent = n ? 'Dans ce jeu, les livres et leurs cotes sont inventés.' : ''; w.appendChild(lire);
    function sortir(j) { dos.forEach((g, k) => g.classList.toggle('sorti', k === j)); const q = L[j]; if (j === e[2]) { Son.bruit('juste'); return trouve(i); } Son.bruit('non'); vu.fautes = ++fautes; const [s, ou] = compare(c, q), loin = s > 0;
      $('texte').textContent = !n ? (ou ? T(loin ? 'La couleur est la bonne. Mais ce livre porte la lettre {=a}, et tu cherches le {=b} : c’est plus loin dans l’alphabet. Cherche plus loin.' : 'La couleur est la bonne. Mais ce livre porte la lettre {=a}, et tu cherches le {=b} : c’est avant, dans l’alphabet. Cherche avant.', { '=a': q[1], '=b': c[1] }) : T('Ce livre a {x}. Tu cherches {y}.', { x: COULEURS[q[0]][1], y: COULEURS[c[0]][1] }))
        : ou ? T(loin ? 'Le nombre est le bon. Mais les lettres sont {=a}, et tu cherches {=b} : c’est plus loin dans l’alphabet. Cherche plus loin sur le rayon.' : 'Le nombre est le bon. Mais les lettres sont {=a}, et tu cherches {=b} : c’est avant, dans l’alphabet. Cherche avant sur le rayon.', { '=a': q[1], '=b': c[1] })
        : T(loin ? 'Ce livre porte {=a}. Tu cherches {=b}, qui est plus grand : cherche plus loin sur le rayon.' : 'Ce livre porte {=a}. Tu cherches {=b}, qui est plus petit : cherche avant sur le rayon.', { '=a': q[0], '=b': c[0] }) + (n > 1 && floor(+q[0]) === floor(+c[0]) ? ' ' + 'Après le point, compare le premier chiffre, puis le suivant.' : '');
      if (fautes >= 3) dos[e[2]].classList.add('aide'); }
    bouton($('suite'), n ? 'Un autre rayon' : 'Un autre livre', () => n ? baie(i) : emprunter(), true);
  }

  // ---------- the book is found: until when may one keep it ?
  function trouve(i) {
    const n = lv(), R = RAYONS[n], e = R.envies[i], c = R.baies[e[1]][e[2]], D = PRET[n], auj = jourLa(), lundi = plus(auj, -((auj.getDay() + 6) % 7)), cases = {}; let fautes = 0, fait = false; vu = { etape: 'date', n, i, cote: cote(c), pret: D, jour: iso(auj) };
    const mot0 = T('Tu l’as trouvé ! Nous sommes le {d}.', { d: ecritJour(auj) }) + ' ' + (!n ? 'Tu peux le garder une semaine : sept jours. Touche, sur le calendrier, le jour où tu le rapportes.' : n < 2 ? 'Le prêt dure trois semaines. Touche, sur le calendrier, le jour où il faut le rapporter.' : 'Le prêt dure 30 jours. Touche, sur le calendrier, le dernier jour pour le rapporter.');
    carte({ nom: e[0], texte: mot0 });
    const w = note(), NL = LIGNES[n], svg = el('svg', { viewBox: '0 0 400 ' + (36 + NL * 56), class: 'cal', role: 'group', 'aria-label': 'Le calendrier' }, w); el('rect', { width: 400, height: 36 + NL * 56, fill: '#fffdf6' }, svg);
    COURTS.forEach((t, k) => el('text', { x: 28.5 + k * 57, y: 20, 'font-size': 14, fill: k > 4 ? '#9c1f3a' : '#4b5878', translate: 'no' }, svg, tr(t)));
    const mois = []; for (let j = 0; j < NL * 7; j++) { const d = plus(lundi, j), k = ecart(auj, d), x = (j % 7) * 57, y = 30 + floor(j / 7) * 56, g = el('g', { 'data-jour': k }, svg), m = d.getMonth(); if (!mois.includes(m)) mois.push(m);
      el('rect', { x, y, width: 57, height: 56, fill: 'transparent' }, g); el('rect', { x: x + 1.5, y: y + 1.5, width: 54, height: 53, rx: 8, fill: k < 0 ? '#eceae4' : mois.indexOf(m) % 2 ? '#e3eefb' : '#fff3d6', stroke: ENCRE, 'stroke-width': k ? 1.5 : 4, class: 'cadre' }, g); el('text', { x: x + 28.5, y: y + 36, 'font-size': 21, fill: k < 0 ? '#9a948c' : ENCRE, translate: 'no' }, g, String(d.getDate())); if (!k) el('circle', { cx: x + 28.5, cy: y + 10, r: 4.5, fill: '#e2543b' }, g);
      cases[k] = g; if (k >= 0) bouton2(g, ecritJour(d), () => toucher(k, d, g)); }
    const leg = document.createElement('p'), pr = document.createElement('span'); pr.textContent = 'Le point rouge : aujourd’hui.'; leg.appendChild(pr); mois.forEach((m, k) => { const q = document.createElement('span'); q.textContent = MOIS[m]; q.style.cssText = 'display:inline-block;margin-left:8px;padding:0 8px;border:1.5px solid #2b2440;border-radius:6px;background:' + (k % 2 ? '#e3eefb' : '#fff3d6'); leg.appendChild(q); }); w.appendChild(leg);
    function toucher(k, d, g) { if (fait) return; if (k === D) { fait = true; Son.bruit('juste'); el('rect', { x: +g.children[1].getAttribute('x') + 3, y: +g.children[1].getAttribute('y') + 3, width: 48, height: 47, rx: 6, fill: 'none', stroke: '#c8553d', 'stroke-width': 4, transform: `rotate(-4 ${+g.children[1].getAttribute('x') + 27} ${+g.children[1].getAttribute('y') + 26})` }, g); vu.rendre = iso(d);
        $('texte').textContent = T(!n ? 'Oui : le {d}, sept jours plus tard, le même jour de la semaine.' : n < 2 ? 'Oui : le {d}. Trois semaines, c’est 21 jours, et le même jour de la semaine.' : 'Oui : le {d}. 30 jours, c’est quatre semaines et deux jours.', { d: ecritJour(d) }); $('suite').replaceChildren(); bouton($('suite'), 'Tamponner ma carte', () => fin(i, d)); return; }
      Son.bruit('non'); fautes++; vu.fautes = fautes; $('texte').textContent = (!k ? 'Ce jour-là, c’est aujourd’hui.' : k === 1 ? T('Le {d}, c’est demain.', { d: ecritJour(d) }) : T('Le {d}, c’est dans {n} jours.', { d: ecritJour(d), n: k })) + ' ' + (!n ? 'Une semaine, c’est 7 jours : la même colonne, la ligne juste en dessous.' : n < 2 ? 'Trois semaines, c’est 3 fois 7 jours : descends de trois lignes, dans la même colonne.' : '30 jours, c’est 4 semaines et 2 jours : descends de quatre lignes, puis avance de deux jours.');
      if (fautes >= 2 && cases[D]) cases[D].classList.add('aide'); }
    bouton($('suite'), 'Un autre livre', () => emprunter(), true);
  }

  // ---------- the card, stamped
  const fiche = () => { const m = M(), w = note('carteBib'), b = document.createElement('b'), L = livres(); if (!m.carteBib) m.carteBib = 1000 + floor(Math.random() * 9000); b.textContent = T('Carte de lecteur n° {n}', { n: m.carteBib }); w.appendChild(b);
    L.slice(-4).forEach(l => { const s = document.createElement('span'), t = document.createElement('i'); s.setAttribute('translate', 'no'); s.textContent = tr(l.t) + ' · ' + l.c; t.textContent = tr(ecritJour(deIso(l.r))); s.appendChild(t); w.appendChild(s); }); if (!L.length) { const s = document.createElement('span'); s.textContent = 'Aucun livre en ce moment.'; w.appendChild(s); }
    const q = document.createElement('small'); q.textContent = 'Les livres, les cotes et la durée du prêt sont inventés. Dans une vraie bibliothèque aussi, la cote est l’adresse du livre : il n’a qu’une place.'; w.appendChild(q); return w; };
  function fin(i, d) {
    const n = lv(), R = RAYONS[n], e = R.envies[i], c = R.baies[e[1]][e[2]]; livres().push({ t: e[0], c: cote(c), r: iso(d), p: iso(jourLa()) }); o.gagner('biblio-' + n, n); o.garder(); Son.bruit('fete'); vu = { etape: 'carte', n, i, rendre: iso(d) };
    carte({ nom: 'Ta carte de lecteur', texte: T('Le livre est dans ton sac. La date est tamponnée sur ta carte : à rendre le {d}, au plus tard. Avant, c’est encore mieux.', { d: ecritJour(d) }) }); fiche();
    bouton($('suite'), 'Continuer', () => o.retour()); bouton($('suite'), 'Emprunter un autre livre', () => emprunter(), true);
  }

  // ---------- bringing a book back
  function rendre() {
    style(); const L = livres(), auj = jourLa(); vu = { etape: 'retour', livres: L.length };
    carte({ nom: QUI, texte: L.length > 1 ? 'Quel livre rapportes-tu ?' : 'Tu rapportes ton livre ?' }); fiche();
    $('choix').className = 'catalogue'; L.forEach((l, k) => bouton($('choix'), l.t, () => { const r = ecart(auj, deIso(l.r)); L.splice(k, 1); o.garder(); Son.bruit(r < 0 ? 'boing' : 'juste'); vu = { etape: 'rendu', ecart: r };
      carte({ nom: l.t, texte: (r > 1 ? T('Tu rends ce livre {n} jours avant la date : quelqu’un d’autre pourra le lire plus tôt.', { n: r }) : r === 1 ? 'Tu rends ce livre la veille de la date : quelqu’un d’autre pourra le lire plus tôt.' : !r ? 'Tu rends ce livre le jour même de la date : juste à temps.' : r === -1 ? 'Ce livre a un jour de retard. Ici, cela ne coûte rien ; mais quelqu’un l’attendait peut-être.' : T('Ce livre a {n} jours de retard. Ici, cela ne coûte rien ; mais quelqu’un l’attendait peut-être.', { n: -r })) + ' ' + T('Il retourne à son adresse : {=c}.', { '=c': l.c }) });
      bouton($('suite'), 'Continuer', () => o.retour()); bouton($('suite'), 'Emprunter un livre', () => emprunter(), true); }));
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }

  return { proposer: B => B !== 'biblio' ? [] : livres().length ? [['Rendre un livre', () => rendre()], ['Emprunter un livre', () => emprunter(), true]] : [['Emprunter un livre', () => emprunter()]], emprunter, rendre, etat: () => vu, jour(s) { force = s; } };
}
