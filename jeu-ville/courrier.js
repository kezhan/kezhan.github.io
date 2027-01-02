/* The post office of the open city (ticket GR44): one sends a letter to a friend, and an answer comes back another day.
 *   the envelope filled (from 7): each sheet slipped in weighs, the letter scale shows the grams and the table of prices lights its line: one sheet more, and the price may jump. At 11 the weights are written and the scale
 *     only speaks when one weighs: how many sheets stay under 20 g is for the child to work out, and nothing forbids the heavier letter ;
 *   the address: the lines are loose strips ; one lays them on the envelope from top to bottom, from the name to the town (outils-jeux/sources.md). One's own address goes on the back ;
 *   the stamp: paid, then stuck in one corner: top right, above the address ;
 *   the slot: the letter drops in the box. Before the collection hour it leaves today, after it tomorrow. Another day, the friend has answered.
 * A mistake is explained and never blocks ; without enough money one helps to sort and the stamp is given. The friend, the address, the prices and the hours are invented, and the last card says so.
 * courrier(o) → { proposer(genre), ecrire(), reponse(), etat(), jour(iso) } ; o: { $, Son, carte, bouton, gagner, niveau, tr, garde, payer, journal, garder, retour, heureLa }
 * For the robot (outils/poste.js): data-k="pile", "photo", "enveloppe" ; the strips carry data-bande (nom, rue, ville, moi) ; the corners data-coin (hg, hd, bg, bd) ; the slot data-k="fente" ; the drawing carries data-poids. */
import { dit } from './monnaie.js?v=1';
const { floor, min, round } = Math, NS = 'http://www.w3.org/2000/svg', ENCRE = '#2b2440';
const el = (n, a, p, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t !== undefined) e.textContent = t; if (p) p.appendChild(e); return e; };
const T = (t, v) => { for (const k in v) t = t.replace('{' + k + '}', v[k]); return t; };

// by level: what the envelope, a sheet and a photo weigh, in tenths of a gram ; the bands of the table: up to how many grams, for how many cents
export const POIDS = [null, { env: 50, feuille: 50, photo: 0 }, { env: 60, feuille: 45, photo: 30 }], TARIFS = [[20, 100], [100, 200], [250, 400]], LEVEE = 16;
export const pese = (n, f, ph) => POIDS[n] ? POIDS[n].env + f * POIDS[n].feuille + (ph ? POIDS[n].photo : 0) : 100;
export const tarif = d => TARIFS.find(t => d <= t[0] * 10) || TARIFS[2];
export const grammes = d => (d % 10 ? (d / 10).toFixed(1).replace('.', ',') : String(d / 10)) + ' g';
// the strips of the address: what is written, and where it belongs (0, 1, 2: the lines of the front, from top to bottom ; 3: the back)
export const BANDES = [['nom', 'Mei Lampion', 0], ['rue', '8 rue du Cerf-Volant', 1], ['ville', '01000 CURIOPOLIS', 2], ['moi', 'Ton adresse à toi', 3]], MELE = [2, 3, 0, 1];
const iso = d => d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2), ecritH = h => { const m = round(h * 60); return floor(m / 60) + ' h' + (m % 60 ? ' ' + ('0' + m % 60).slice(-2) : ''); };

const STYLE = '.note.courrier { display: block; margin: 6px auto; width: 100%; max-width: 520px; } .courrier svg { display: block; width: 100%; -webkit-user-select: none; user-select: none; touch-action: manipulation; border-radius: 16px; } .courrier svg text { font-family: inherit; font-weight: 800; text-anchor: middle; pointer-events: none; } .courrier [role="button"] { cursor: pointer; outline: none; } .courrier [role="button"]:focus-visible .cadre { stroke: #3f78cf; stroke-width: 5; }'
  + ' .courrier .tombe { transition: transform .7s ease-in; transform: translate(0, 78px) scale(.8, .1); transform-box: fill-box; transform-origin: 50% 0; } .note.courrier p { margin: 6px 0 0; font-size: 16px; font-weight: 700; color: #4b5878; text-align: center; }'
  + ' #choix.bandes { display: grid; gap: 8px; grid-template-columns: 1fr 1fr; } @media (max-width: 560px) { #choix.bandes { grid-template-columns: 1fr; gap: 6px; } .courrier svg.petite { width: 76%; margin: 0 auto; } } #choix.bandes button { display: flex; gap: 10px; align-items: center; justify-content: flex-start; text-align: left; min-height: 52px; background: #fffdf6; border: 2.5px dashed #2b2440; border-radius: 10px; box-shadow: none; font-size: 18px; } #choix.bandes button:disabled { opacity: .3; } #choix.bandes button svg { flex: 0 0 auto; width: 34px; height: 34px; } #choix.bandes button b { display: inline-grid; place-items: center; width: 28px; height: 28px; border-radius: 50%; background: #e2543b; color: #fff; }';
function style() { if (document.getElementById('styleCourrier')) return; const s = document.createElement('style'); s.id = 'styleCourrier'; s.textContent = STYLE; document.head.appendChild(s); }
const bouton2 = (g, nom, f) => { g.setAttribute('role', 'button'); g.setAttribute('tabindex', 0); g.setAttribute('aria-label', nom); g.addEventListener('click', f); g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } }); };
// the small pictures of the strips: somebody, a house, a town
function picto(k) { const s = el('svg', { viewBox: '-17 -17 34 34', 'aria-hidden': 'true' }), a = { fill: '#fff3d6', stroke: ENCRE, 'stroke-width': 2, 'stroke-linejoin': 'round' };
  if (k === 0) { el('path', { d: 'M-10 15c0 -12 4 -16 10 -16s10 4 10 16z', ...a, fill: '#e2543b' }, s); el('circle', { cy: -7, r: 7, ...a, fill: '#f2c9a0' }, s); }
  else if (k === 1) { el('path', { d: 'M-12 14v-14l12 -11l12 11v14z', ...a }, s); el('rect', { x: -3, y: 3, width: 7, height: 11, fill: '#3f78cf', stroke: ENCRE, 'stroke-width': 1.5 }, s); }
  else if (k === 2) [[-15, 2, 9], [-5, -8, 11], [7, -1, 8]].forEach(([x, y, w], i) => { el('rect', { x, y, width: w, height: 14 - y, ...a, fill: ['#f3e2bd', '#cfe3f2', '#dfe9c9'][i] }, s); el('path', { d: `M${x - 1} ${y}l${w / 2 + 1} -6l${w / 2 + 1} 6z`, ...a, fill: '#c8553d' }, s); });
  else { el('path', { d: 'M-12 14v-14l12 -11l12 11v14z', ...a, fill: '#dfe9c9' }, s); el('path', { d: 'M-4 6l3 4l6 -8', fill: 'none', stroke: '#2c6a44', 'stroke-width': 3, 'stroke-linecap': 'round' }, s); } return s; }
const timbre = (p, x, y, prix, tr) => { const g = el('g', { transform: `translate(${x} ${y})` }, p); el('rect', { x: -22, y: -27, width: 44, height: 54, rx: 3, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2, 'stroke-dasharray': '3 2.5' }, g); el('rect', { x: -17, y: -22, width: 34, height: 30, fill: '#cfe3f2' }, g); el('path', { d: 'M-17 8l10 -14l8 9l6 -6l10 11z', fill: '#58a65c' }, g); el('circle', { cx: 9, cy: -14, r: 4.5, fill: '#f0b429' }, g); el('text', { y: 22, 'font-size': 11, fill: ENCRE, translate: 'no' }, g, tr(dit(prix))); return g; };

export function courrier(o) {
  const { $, Son, carte, bouton, tr } = o, lv = () => min(2, o.niveau()), M = () => o.journal(), QUI = 'La poste'; let force = '', vu = null;
  const jourLa = () => force || iso(new Date()), note = () => { const w = document.createElement('div'); w.className = 'note courrier'; $('texte').after(w); return w; };

  // ---------- what goes in the envelope: the weight, and the line of the table
  function ecrire() { style(); if (!lv()) return adresse(1, false, TARIFS[0][1]); remplir(2, false); }
  function remplir(f, ph, pesee) {
    const n = lv(), P = POIDS[n], d = pese(n, f, ph), t = tarif(d), montre = n < 2 || pesee; vu = { etape: 'enveloppe', n, feuilles: f, photo: ph, poids: d, prix: t[1], pesee: !!montre };
    carte({ nom: 'Une lettre pour Mei', texte: n < 2 ? 'Tu écris à Mei. Touche la pile pour glisser une feuille dans l’enveloppe, l’enveloppe pour en reprendre une. Regarde la balance et le tableau : le prix dépend du poids.'
      : !pesee ? T('Tu écris à Mei. Une feuille pèse {=a}, une photo {=b}, l’enveloppe {=c}. Remplis l’enveloppe, puis pèse-la. Jusqu’à 20 g, c’est le petit prix.', { '=a': grammes(P.feuille), '=b': grammes(P.photo), '=c': grammes(P.env) })
        : T('La balance affiche {=w}.', { '=w': grammes(d) }) });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 252', role: 'group', 'aria-label': 'L’enveloppe et la balance', 'data-poids': d }, w); el('rect', { width: 400, height: 252, fill: '#f3ead6' }, svg);
    const gp = el('g', { 'data-k': 'pile' }, svg); el('rect', { x: 4, y: 6, width: 96, height: 106, rx: 12, fill: 'transparent' }, gp); for (let j = 3; j >= 0; j--) el('rect', { x: 18 + j * 3, y: 22 - j * 3, width: 62, height: 80, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2, class: j ? '' : 'cadre' }, gp); el('path', { d: 'M28 38h42M28 50h42M28 62h30', stroke: '#8fb8d8', 'stroke-width': 3, 'stroke-linecap': 'round' }, gp); el('circle', { cx: 84, cy: 22, r: 14, fill: '#58a65c', stroke: ENCRE, 'stroke-width': 2.5 }, gp); el('text', { x: 84, y: 29, 'font-size': 21, fill: '#fff' }, gp, '+');
    bouton2(gp, 'Ajouter une feuille', () => { if (f >= 8) { Son.bruit('non'); $('texte').textContent = 'L’enveloppe est pleine.'; return; } Son.bruit('tic'); remplir(f + 1, ph); });
    if (P.photo) { const g = el('g', { 'data-k': 'photo' }, svg); el('rect', { x: 4, y: 150, width: 96, height: 96, rx: 12, fill: 'transparent' }, g); el('rect', { x: 22, y: 170, width: 60, height: 50, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2.5, class: 'cadre', opacity: ph ? .35 : 1 }, g); el('rect', { x: 27, y: 175, width: 50, height: 34, fill: '#cfe3f2', opacity: ph ? .35 : 1 }, g); el('circle', { cx: 42, cy: 187, r: 6, fill: '#f0b429', opacity: ph ? .35 : 1 }, g); el('path', { d: 'M27 209l16 -14l12 9l8 -6l14 11z', fill: '#58a65c', opacity: ph ? .35 : 1 }, g); bouton2(g, ph ? 'Reprendre la photo' : 'Ajouter la photo', () => { Son.bruit('tic'); remplir(f, !ph); }); }
    const ge = el('g', { 'data-k': 'enveloppe' }, svg); el('rect', { x: 108, y: 6, width: 134, height: 130, rx: 12, fill: 'transparent' }, ge); for (let j = 0; j < f; j++) el('rect', { x: 126 + (j % 4) * 5, y: 40 - j * 4, width: 80, height: 60, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 1.5 }, ge); if (ph) el('rect', { x: 170, y: 30, width: 44, height: 36, fill: '#cfe3f2', stroke: ENCRE, 'stroke-width': 1.5 }, ge); el('path', { d: 'M114 62h122v66h-122z', fill: '#f6cf8f', stroke: ENCRE, 'stroke-width': 3, 'stroke-linejoin': 'round', class: 'cadre' }, ge); el('path', { d: 'M114 62l61 38l61 -38', fill: 'none', stroke: ENCRE, 'stroke-width': 2.5 }, ge); el('text', { x: 175, y: 122, 'font-size': 15, fill: ENCRE, translate: 'no' }, ge, '× ' + f);
    bouton2(ge, 'Reprendre une feuille', () => { if (f <= 1) { Son.bruit('non'); $('texte').textContent = 'Il faut au moins une feuille : c’est ta lettre.'; return; } Son.bruit('piece'); remplir(f - 1, ph); });
    // the letter scale and its screen
    el('path', { d: 'M262 128h124l8 22h-140z', fill: '#8b909b', stroke: ENCRE, 'stroke-width': 3, 'stroke-linejoin': 'round' }, svg); el('rect', { x: 270, y: 116, width: 108, height: 12, rx: 4, fill: '#d9dde2', stroke: ENCRE, 'stroke-width': 2.5 }, svg); el('rect', { x: 286, y: 86, width: 76, height: 30, rx: 6, fill: '#20303a', stroke: ENCRE, 'stroke-width': 2.5 }, svg); el('text', { x: 324, y: 108, 'font-size': 19, fill: montre ? '#9cf0b0' : '#5f7a86', translate: 'no' }, svg, montre ? grammes(d) : '? g');
    // the table of prices
    TARIFS.forEach((q, k) => { const y = 160 + k * 30, la = montre && q === t; el('rect', { x: 108, y, width: 286, height: 27, rx: 6, fill: la ? '#ffe08a' : '#fffdf6', stroke: ENCRE, 'stroke-width': la ? 3 : 1.5 }, svg); el('text', { x: 196, y: y + 19, 'font-size': 16, fill: ENCRE, translate: 'no' }, svg, T(tr('jusqu’à {=g} g'), { '=g': q[0], g: q[0] })); el('text', { x: 338, y: y + 19, 'font-size': 16, fill: '#9c1f3a', translate: 'no' }, svg, tr(dit(q[1]))); });
    if (n > 1 && pesee) { const q = document.createElement('p'); q.className = 'dit'; q.textContent = (d <= 200 ? T('Pas plus de {=v} : c’est le petit prix, {x}.', { '=v': '20 g', x: dit(t[1]) }) : T('C’est plus de {=v} : il y a {=w} de trop pour le petit prix.', { '=v': '20 g', '=w': grammes(d - 200) }) + ' ' + T('Cette lettre coûte {x}.', { x: dit(t[1]) }) + ' ' + 'Tu peux la garder ainsi, ou l’alléger.'); w.appendChild(q); }
    if (n > 1 && !pesee) bouton($('suite'), 'Peser la lettre', () => { Son.bruit('tic'); remplir(f, ph, true); }); else bouton($('suite'), 'Fermer l’enveloppe', () => adresse(f, ph, t[1]));
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }

  // ---------- the address: the strips laid from top to bottom ; one's own on the back
  function adresse(f, ph, prix, fautes = 0, mot) {
    const n = lv(), B = n ? BANDES : BANDES.slice(0, 3), devant = [], dos = []; let cote = 0; vu = { etape: 'adresse', n, prix, fautes };
    const mot0 = mot || (n ? 'L’enveloppe est fermée. Écris l’adresse : touche les bandes dans l’ordre, de la première ligne à la dernière. Ton adresse à toi ne va pas du même côté : retourne l’enveloppe.' : 'Voici l’enveloppe pour Mei. Touche les bandes dans l’ordre, de haut en bas : à qui est la lettre, puis sa maison, puis sa ville.');
    carte({ nom: 'L’adresse', texte: mot0 });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 190', role: 'img', 'aria-label': 'L’enveloppe', class: 'petite' }, w), dessin = el('g', {}, svg);
    const trace = () => { dessin.replaceChildren(); el('rect', { width: 400, height: 190, fill: '#f3ead6' }, dessin); el('rect', { x: 20, y: 12, width: 360, height: 166, rx: 8, fill: '#f6cf8f', stroke: ENCRE, 'stroke-width': 3 }, dessin);
      if (cote) { el('path', { d: 'M20 14l180 96l180 -96', fill: 'none', stroke: ENCRE, 'stroke-width': 2.5 }, dessin); el('text', { x: 200, y: 166, 'font-size': 13, fill: '#7a5a2c', translate: 'no' }, dessin, tr('le dos')); dos.forEach((k, j) => el('text', { x: 200, y: 40 + j * 22, 'font-size': 15, fill: ENCRE, translate: 'no' }, dessin, tr(B[k][1]))); }
      else { el('rect', { x: 318, y: 22, width: 48, height: 58, rx: 3, fill: 'none', stroke: '#7a5a2c', 'stroke-width': 1.5, 'stroke-dasharray': '4 3' }, dessin); [0, 1, 2].forEach(j => el('line', { x1: 96, x2: 304, y1: 92 + j * 30, y2: 92 + j * 30, stroke: '#7a5a2c', 'stroke-width': 1.5 }, dessin)); devant.forEach((k, j) => j < 3 ? el('text', { x: 200, y: 86 + j * 30, 'font-size': 17, fill: ENCRE, translate: 'no' }, dessin, tr(B[k][1])) : el('text', { x: 200, y: 172, 'font-size': 12, fill: '#9c1f3a', translate: 'no' }, dessin, tr(B[k][1]))); } };
    $('choix').className = 'bandes'; const btn = {}; MELE.filter(k => k < B.length).forEach(k => { const b = bouton($('choix'), B[k][1], () => { (cote ? dos : devant).push(k); b.disabled = true; Son.bruit('tic'); trace(); if (devant.length + dos.length === B.length) setTimeout(verifier, 450); }); b.dataset.bande = B[k][0]; b.prepend(picto(k)); if (fautes > 1) { const q = document.createElement('b'); q.textContent = k < 3 ? k + 1 : '↻'; q.setAttribute('translate', 'no'); b.prepend(q); } btn[k] = b; });
    function verifier() { if (!svg.isConnected) return; const bon = devant.join() === '0,1,2' && (B.length < 4 || dos.join() === '3'); if (bon) { Son.bruit('juste'); return payer(f, ph, prix); } Son.bruit('non');
      adresse(f, ph, prix, fautes + 1, devant.includes(3) || dos.some(k => k < 3) ? 'Devant, on écrit l’adresse de Mei, et seulement elle. Ton adresse à toi va au dos : si la lettre se perd, elle pourra revenir chez toi. Recommence.' : devant[0] !== 0 ? 'La première ligne, c’est le nom : à qui est la lettre ? Ensuite sa rue, et la ville tout en bas. Recommence.' : 'Après le nom vient la rue, et la ville tout en bas : on va de la personne à sa ville. Recommence.'); }
    if (n) bouton($('suite'), 'Retourner l’enveloppe', () => { cote = 1 - cote; Son.bruit('tic'); trace(); vu.cote = cote; });
    bouton($('suite'), 'Effacer', () => { devant.length = 0; dos.length = 0; Object.values(btn).forEach(b => { b.disabled = false; }); trace(); }, true); trace();
  }

  // ---------- the stamp: paid for, then stuck in the right corner
  function payer(f, ph, prix) {
    const G = o.garde(), texte = T('L’adresse est bien écrite, du nom à la ville. Le timbre coûte {x}. Pose les pièces.', { x: dit(prix) });
    G.regler(prix, () => { carte({ nom: QUI, texte }); o.payer(prix, texte, () => { G.noter('maison', prix, 'timbre'); coller(f, ph, prix, true); }); }, [['Aider à trier le courrier', () => { carte({ nom: QUI, texte: 'Tu aides à trier un sac de lettres, ville par ville. En échange, ton timbre est offert.' }); bouton($('suite'), 'Continuer', () => coller(f, ph, prix, false)); }], ['Retour', () => o.retour()]]);
  }
  function coller(f, ph, prix, paye) {
    const n = lv(); let colle = false; vu = { etape: 'timbre', n, prix, paye };
    carte({ nom: 'Le timbre', texte: 'Voici ton timbre. Où le colles-tu ? Touche un coin de l’enveloppe.' });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 190', role: 'group', 'aria-label': 'L’enveloppe' }, w); el('rect', { width: 400, height: 190, fill: '#f3ead6' }, svg); el('rect', { x: 20, y: 12, width: 360, height: 166, rx: 8, fill: '#f6cf8f', stroke: ENCRE, 'stroke-width': 3 }, svg);
    BANDES.slice(0, 3).forEach((b, j) => el('text', { x: 200, y: 86 + j * 30, 'font-size': 17, fill: ENCRE, translate: 'no' }, svg, tr(b[1])));
    [['hg', 24, 16], ['hd', 312, 16], ['bg', 24, 112], ['bd', 312, 112]].forEach(([k, x, y]) => { const g = el('g', { 'data-coin': k }, svg); el('rect', { x, y, width: 64, height: 62, rx: 6, fill: 'rgba(255,255,255,.35)', stroke: '#7a5a2c', 'stroke-width': 2, 'stroke-dasharray': '5 4', class: 'cadre' }, g);
      bouton2(g, { hg: 'En haut à gauche', hd: 'En haut à droite', bg: 'En bas à gauche', bd: 'En bas à droite' }[k], () => { if (colle) return; if (k !== 'hd') { Son.bruit('non'); $('texte').textContent = 'Pas dans ce coin. Le timbre se colle en haut à droite, au-dessus de l’adresse.'; return; } colle = true; Son.bruit('juste'); timbre(svg, x + 32, y + 31, prix, tr); $('texte').textContent = 'En haut à droite, au-dessus de l’adresse : c’est sa place. Ta lettre est prête.'; bouton($('suite'), 'Aller à la boîte aux lettres', () => boite(f, ph, prix, paye)); }); });
  }

  // ---------- the box: the letter drops in, before or after the collection
  function boite(f, ph, prix, paye) {
    const n = lv(), h = o.heureLa(), avant = h < LEVEE; let parti = false; vu = { etape: 'boite', n, avant };
    carte({ nom: 'La boîte aux lettres', texte: n ? T('Il est {h}. Sur la boîte, il est écrit : levée à {i}. Glisse ta lettre dans la fente.', { h: ecritH(h), i: ecritH(LEVEE) }) : 'Voici la boîte aux lettres. Touche la fente : ta lettre glisse dedans.' });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 210', role: 'group', 'aria-label': 'La boîte aux lettres' }, w); el('rect', { width: 400, height: 210, fill: '#f3ead6' }, svg);
    el('rect', { x: 120, y: 58, width: 160, height: 146, rx: 14, fill: '#f0b429', stroke: ENCRE, 'stroke-width': 3 }, svg); el('rect', { x: 146, y: 124, width: 108, height: 44, rx: 6, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2 }, svg); el('text', { x: 200, y: 143, 'font-size': 13, fill: ENCRE, translate: 'no' }, svg, tr('Levée')); el('text', { x: 200, y: 161, 'font-size': 15, fill: '#9c1f3a', translate: 'no' }, svg, tr(ecritH(LEVEE)));
    const lettre = el('g', {}, svg); el('rect', { x: 158, y: 6, width: 84, height: 50, rx: 4, fill: '#f6cf8f', stroke: ENCRE, 'stroke-width': 2.5 }, lettre); timbre(lettre, 228, 22, prix, tr).setAttribute('transform', 'translate(228 22) scale(.42)'); el('path', { d: 'M176 30h34M176 38h34M176 46h24', stroke: ENCRE, 'stroke-width': 2, 'stroke-linecap': 'round' }, lettre);
    const g = el('g', { 'data-k': 'fente' }, svg); el('rect', { x: 130, y: 64, width: 140, height: 56, rx: 10, fill: 'transparent' }, g); el('rect', { x: 146, y: 84, width: 108, height: 14, rx: 7, fill: '#20303a', stroke: ENCRE, 'stroke-width': 2.5, class: 'cadre' }, g);
    bouton2(g, 'Glisser la lettre dans la fente', () => { if (parti) return; parti = true; lettre.classList.add('tombe'); Son.bruit('tape'); setTimeout(() => { if (svg.isConnected) fin(f, ph, prix, paye, avant, h); }, 900); });
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }
  function fin(f, ph, prix, paye, avant, h) {
    const n = lv(), m = M(); m.lettre = { a: 'Mei', j: jourLa(), f, ph: ph ? 1 : 0, n }; m.lettres = (m.lettres || 0) + 1; if (paye) o.gagner('poste-' + n, n); o.garder(); Son.bruit('fete'); vu = { etape: 'partie', n, avant, prix };
    carte({ nom: 'Ta lettre est partie', texte: (n ? T(avant ? 'Il est {h}, avant la levée : ta lettre part aujourd’hui.' : 'Il est {h}, la levée est déjà passée : ta lettre dort dans la boîte, et partira demain.', { h: ecritH(h) }) : 'Ta lettre est dans la boîte. Le facteur viendra la chercher.') + ' ' + 'Reviens un autre jour : Mei t’aura peut-être répondu.' });
    const w = note(), p = document.createElement('p'); p.textContent = 'Mei, son adresse, les prix et l’heure de la levée sont inventés. Sur une vraie enveloppe aussi, l’adresse va du nom à la ville, et le timbre se colle en haut à droite.'; w.appendChild(p);
    bouton($('suite'), 'Continuer', () => o.retour());
  }

  // ---------- another day: the answer
  function reponse() {
    style(); const m = M(), l = m.lettre || { f: 1 }; delete m.lettre; o.garder(); Son.bruit('fete'); vu = { etape: 'reponse' };
    carte({ nom: 'Une carte de Mei', texte: (l.f > 1 ? T('« Merci pour ta lettre : {n} feuilles, j’ai tout lu ! », écrit Mei.', { n: l.f }) : '« Merci pour ta lettre ! », écrit Mei.') + ' ' + (l.ph ? '« Ta photo est sur mon mur. »' + ' ' : l.n > 1 ? '« La prochaine fois, glisse une photo ! »' + ' ' : '') + 'Sa carte a fait le même chemin que ta lettre, dans l’autre sens.' });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 170', role: 'img', 'aria-label': 'Une carte postale' }, w); el('rect', { width: 400, height: 170, fill: '#f3ead6' }, svg); el('rect', { x: 40, y: 10, width: 320, height: 150, rx: 6, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 3 }, svg); el('rect', { x: 50, y: 20, width: 150, height: 130, fill: '#cfe3f2' }, svg); el('circle', { cx: 166, cy: 48, r: 14, fill: '#f0b429' }, svg); el('path', { d: 'M50 150l44 -56l34 34l24 -22l48 44z', fill: '#58a65c' }, svg); el('line', { x1: 212, x2: 212, y1: 22, y2: 148, stroke: '#9a948c', 'stroke-width': 1.5 }, svg); [0, 1, 2].forEach(j => el('line', { x1: 226, x2: 346, y1: 96 + j * 20, y2: 96 + j * 20, stroke: '#9a948c', 'stroke-width': 1.5 }, svg)); timbre(svg, 326, 46, TARIFS[0][1], tr);
    bouton($('suite'), 'Continuer', () => o.retour()); bouton($('suite'), 'Écrire à Mei', () => ecrire(), true);
  }

  return { proposer: B => { if (B !== 'poste') return []; const l = M().lettre; return l && l.j < jourLa() ? [['Une réponse est arrivée', () => reponse()], ['Écrire à Mei', () => ecrire(), true]] : [['Écrire à Mei', () => ecrire()]]; }, ecrire, reponse, etat: () => vu, jour(s) { force = s; } };
}
