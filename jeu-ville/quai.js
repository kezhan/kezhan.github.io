/* The station of the open city (ticket GR44): one takes a train by reading, from the departures board to one's own seat.
 *   the ticket: a destination, paid ; it says the coach and the seat, never the platform: that is on the board, as in a real station ;
 *   the board: the hours follow the hour of the city. The small ones find the picture of where they go ; from 7 the same town has two trains and the ticket gives the hour ; at 11 the board only names the end of
 *     the line, and the stops are written small under it: one's own town is one of them, and the first train that stops there is the right one ;
 *   the platform: its number is read at the end of the line of one's train ;
 *   the coach: written on the ticket, and on the coaches. At 11 the train is not there yet: a sign says at which mark of the platform each coach will stop ; one stands there, and the train comes in ;
 *   the seat: a coach seen from above, the numbers on the seats (at 11: odd on one side of the aisle, even on the other). The train leaves, and the stops go by until one's own.
 * A mistake is explained and never blocks ; after two, the right thing shows itself. Without money one carries a suitcase and the ticket is given. Towns, hours, prices and numbers are invented, the last card says so.
 * quai(o) → { proposer(genre), partir(), etat() } ; o: { $, Son, carte, bouton, gagner, niveau, tr, garde, payer, journal, garder, retour, heureLa }
 * For the robot (outils/train.js): the destinations data-but, the lines of the board data-ligne, the platforms data-voie, the coaches data-voiture, the marks data-repere, the seats data-place. */
import { dit } from './monnaie.js?v=1';
const { floor, min, round } = Math, NS = 'http://www.w3.org/2000/svg', ENCRE = '#2b2440';
const el = (n, a, p, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t !== undefined) e.textContent = t; if (p) p.appendChild(e); return e; };
const T = (t, v) => { for (const k in v) t = t.replace('{' + k + '}', v[k]); return t; }, h = (t, c, p, s) => { const e = document.createElement(t); if (c) e.className = c; if (s !== undefined) { e.setAttribute('translate', 'no'); e.textContent = s; } if (p) p.appendChild(e); return e; };

export const LIEUX = ['la mer', 'la montagne', 'la forêt'], VILLES = ['Port-Lune', 'Mont-Chouette', 'Val-Cerise', 'Bois-Joli', 'Pont-aux-Chats', 'Les Trois-Moulins'], REPERES = 'ABCDEF';
// by level: the lines of the board [minutes from now, end of the line, platform, stops on the way] ; how many platforms and coaches ; the price ; the minutes late of each train
export const GARES = [
  { lignes: [[5, 1, 2, []], [12, 0, 3, []], [20, 2, 1, []]], voies: 3, voitures: 3, prix: 200, buts: [0, 1, 2] },
  { lignes: [[4, 1, 5, []], [9, 0, 2, []], [17, 2, 6, []], [26, 0, 4, []], [38, 3, 1, []]], voies: 6, voitures: 5, prix: 400, buts: [0] },
  { lignes: [[4, 3, 2, [5]], [9, 2, 6, [1, 3]], [17, 0, 3, [1, 4]], [26, 3, 5, [4, 5]], [38, 0, 1, [4, 1]]], voies: 6, voitures: 6, prix: 600, buts: [4, 1], retards: [0, 5, 10, 0, 0] }];
/* the journey of the day: k counts the journeys already made, so that it changes ; but: chosen by the child among buts (small ones), else given */
export function voyage(n, k, but) { const G = GARES[n], b = but === undefined ? G.buts[k % G.buts.length] : but, bons = G.lignes.map((l, i) => l[1] === b || l[3].includes(b) ? i : -1).filter(i => i >= 0), ligne = n === 1 ? bons[k % bons.length] : bons[0];
  return { but: b, ligne, bons, voie: G.lignes[ligne][2], voiture: 1 + (k + n + 1) % G.voitures, place: n ? (n > 1 ? 41 : 11) + (k * (n > 1 ? 5 : 7) + (n > 1 ? 16 : 9)) % 24 : 1 + (k * 3 + 4) % 8 }; }
// the seat at column c, row r of the coach seen from above (rows 0.. above the aisle, then below)
export const numero = (n, c, r) => !n ? 1 + c * 2 + r : n < 2 ? 11 + c * 4 + r : 41 + c * 4 + [0, 2, 1, 3][r], voitureAu = (n, j) => GARES[n].voitures - j;
export const ecritM = m => { m = ((round(m) % 1440) + 1440) % 1440; return floor(m / 60) + ' h' + (m % 60 ? ' ' + ('0' + m % 60).slice(-2) : ''); };

const STYLE = '.note.gare { display: block; margin: 6px auto; width: 100%; max-width: 520px; } .gare svg { display: block; width: 100%; -webkit-user-select: none; user-select: none; touch-action: manipulation; border-radius: 16px; } .gare svg text { font-family: inherit; font-weight: 800; text-anchor: middle; pointer-events: none; } .gare [role="button"] { cursor: pointer; outline: none; } .gare [role="button"]:focus-visible .cadre { stroke: #3f78cf; stroke-width: 5; } .gare .aide .cadre { stroke: #e2543b; stroke-width: 5; }'
  + ' .billetTrain { display: flex; flex-wrap: wrap; gap: 4px 12px; align-items: center; justify-content: center; margin: 6px auto; padding: 6px 12px; max-width: 520px; background: #fffdf6; border: 2.5px solid #2b2440; border-left: 10px solid #e2543b; border-radius: 10px; font-weight: 800; font-size: 16px; color: #2b2440; } .billetTrain b { color: #9c1f3a; } .billetTrain i { font-style: normal; font-size: 13px; color: #6b5f7a; flex-basis: 100%; text-align: center; }'
  + ' #choix.tableauGare { display: grid; gap: 5px; padding: 8px; background: #1c2440; border-radius: 14px; } #choix.tableauGare button { display: grid; grid-template-columns: 4.6em 1fr auto; gap: 2px 8px; align-items: center; text-align: left; min-height: 50px; padding: 5px 10px; background: #0f1630; color: #ffe08a; border: 2px solid #3a4a7a; border-radius: 8px; box-shadow: none; font-size: 18px; } #choix.tableauGare button.aide { border-color: #ffb13b; background: #2a2f57; } #choix.tableauGare button.parti { opacity: .45; }'
  + ' #choix.tableauGare button span { display: flex; align-items: center; flex-wrap: wrap; } #choix.tableauGare button u { text-decoration: none; color: #fff; font-variant-numeric: tabular-nums; } #choix.tableauGare button s { text-decoration: none; display: inline-grid; place-items: center; min-width: 34px; height: 34px; padding: 0 4px; border-radius: 6px; background: #fff; color: #17458f; font-size: 20px; } #choix.tableauGare button small { grid-column: 2 / 4; font-size: 13px; color: #b9c6ea; font-weight: 700; } #choix.tableauGare button em { font-style: normal; color: #ff9d7a; font-size: 13px; margin-left: 6px; } #choix.tableauGare button svg { width: 34px; height: 34px; vertical-align: middle; margin-right: 6px; }'
  + ' #choix.voies { display: grid; grid-template-columns: repeat(3, 1fr); gap: 8px; } #choix.voies button { min-height: 64px; background: #17458f; color: #fff; font-size: 26px; border-radius: 10px; } #choix.buts { display: grid; gap: 8px; } #choix.buts button { min-height: 54px; font-size: 19px; display: flex; gap: 10px; align-items: center; justify-content: flex-start; } #choix.buts button svg { width: 38px; height: 38px; flex: 0 0 auto; }'
  + ' .gare .arrive { animation: gareArrive 1.2s ease-out both; } @keyframes gareArrive { from { transform: translateX(420px); } to { transform: none; } } .gare .file { animation: gareFile 2.4s linear both; } @keyframes gareFile { from { transform: none; } to { transform: translateX(-400px); } } @media (prefers-reduced-motion: reduce) { .gare .arrive, .gare .file { animation-duration: .01s; } } .note.gare p { margin: 6px 0 0; font-size: 15px; font-weight: 700; color: #4b5878; text-align: center; }';
function style() { if (document.getElementById('styleGare')) return; const s = document.createElement('style'); s.id = 'styleGare'; s.textContent = STYLE; document.head.appendChild(s); }
const bouton2 = (g, nom, f) => { g.setAttribute('role', 'button'); g.setAttribute('tabindex', 0); g.setAttribute('aria-label', nom); g.addEventListener('click', f); g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } }); };
// where the small ones go: the sea, the mountain, the forest
function image(k) { const s = el('svg', { viewBox: '0 0 34 34', 'aria-hidden': 'true' }); el('rect', { width: 34, height: 34, rx: 6, fill: ['#bfe3f5', '#dfeaf5', '#e3f0d4'][k] }, s);
  if (k === 0) { el('circle', { cx: 25, cy: 9, r: 5, fill: '#f0b429' }, s); el('path', { d: 'M0 20q4 -5 8.500 0t8.500 0t8.500 0t8.500 0V34H0z', fill: '#3f78cf' }, s); el('path', { d: 'M0 27q4 -4 8.500 0t8.500 0t8.500 0t8.500 0V34H0z', fill: '#2c5ca8' }, s); }
  else if (k === 1) { el('path', { d: 'M1 32L13 8l8 14l4 -6l8 16z', fill: '#8b909b' }, s); el('path', { d: 'M13 8l-4 8l4 -2l3 3l2 -1z', fill: '#fff' }, s); }
  else [[9, 30], [24, 31], [16, 26]].forEach(([x, y], i) => { el('rect', { x: x - 1.500, y: y - 6, width: 3, height: 7, fill: '#7a5a2c' }, s); el('path', { d: `M${x} ${y - 24}l8 18h-16z`, fill: ['#2c6a44', '#58a65c', '#3f8a52'][i] }, s); }); return s; }
const wagon = (p, x, y, w, num, loco) => { const g = el('g', {}, p); el('rect', { x, y, width: w, height: 40, rx: loco ? 14 : 6, fill: loco ? '#e2543b' : '#3f78cf', stroke: ENCRE, 'stroke-width': 2.5, class: 'cadre' }, g); if (!loco) { for (let i = 0; i < 3; i++) el('rect', { x: x + 6 + i * (w - 12) / 3, y: y + 6, width: (w - 12) / 3 - 4, height: 12, rx: 2, fill: '#dff1fb' }, g); el('rect', { x: x + w / 2 - 12, y: y + 20, width: 24, height: 17, rx: 3, fill: '#fff' }, g); el('text', { x: x + w / 2, y: y + 34, 'font-size': 15, fill: ENCRE, translate: 'no' }, g, num); } else el('rect', { x: x + w - 26, y: y + 7, width: 18, height: 12, rx: 3, fill: '#dff1fb' }, g);
  [x + 12, x + w - 12].forEach(cx => el('circle', { cx, cy: y + 42, r: 5, fill: ENCRE }, g)); return g; };

export function quai(o) {
  const { $, Son, carte, bouton, tr } = o, lv = () => min(2, o.niveau()), M = () => o.journal(); let vu = null, V = null;
  const note = c => { const w = document.createElement('div'); w.className = 'note ' + (c || 'gare'); $('texte').after(w); return w; }, nom = (n, b) => n ? VILLES[b] : LIEUX[b];
  // the ticket, shown at every step: what it says, and what it does not
  function billet() { const n = V.n, w = note('billetTrain'); h('span', '', w, n ? VILLES[V.but] : tr(LIEUX[V.but])); if (n === 1) { const s = h('span', '', w); s.textContent = T('Départ {h}', { h: ecritM(V.t0 + GARES[1].lignes[V.ligne][0]) }); } [['Voiture {n}', V.voiture], ['Place {n}', V.place]].forEach(([t, v]) => { const s = h('b', '', w); s.textContent = T(t, { n: v }); }); const i = h('i', '', w); i.textContent = 'La voie n’est pas sur le billet : elle est sur le tableau.'; return w; }

  // ---------- where to, and the ticket
  function partir() {
    style(); const n = lv(), G = GARES[n], k = M().trains || 0;
    const prendre = but => { const v = voyage(n, k, but), texte = T(n ? 'Un billet pour {=v} : {x}. Pose les pièces.' : 'Un billet pour {y} : {x}. Pose les pièces.', { '=v': VILLES[v.but], y: LIEUX[v.but], x: dit(G.prix) }), fait = paye => { V = { ...v, n, paye, t0: round(o.heureLa() * 60), fautes: 0 }; tableau(); };
      o.garde().regler(G.prix, () => { carte({ nom: 'Le guichet', texte }); o.payer(G.prix, texte, () => { o.garde().noter('voyager', G.prix, 'train'); fait(true); }); }, [['Aider à porter une valise', () => { carte({ nom: 'Le guichet', texte: 'Tu aides une voyageuse à porter sa valise jusqu’au quai. En échange, ton billet est offert.' }); bouton($('suite'), 'Continuer', () => fait(false)); }], ['Retour', () => o.retour()]]); };
    vu = { etape: 'guichet', n };
    if (G.buts.length < 2 || n > 1) { const v = voyage(n, k); carte({ nom: 'Le guichet', texte: T('Aujourd’hui, le train t’emmène à {=v}. Il te faut un billet : {x}.', { '=v': VILLES[v.but], x: dit(G.prix) }) }); bouton($('suite'), 'Prendre mon billet', () => prendre(v.but)); bouton($('suite'), 'Retour', () => o.retour(), true); return; }
    carte({ nom: 'Le guichet', texte: T('Où veux-tu aller en train ? Le billet coûte {x}.', { x: dit(G.prix) }) }); $('choix').className = 'buts'; G.buts.forEach(b => { const q = bouton($('choix'), LIEUX[b], () => prendre(b)); q.dataset.but = b; q.prepend(image(b)); }); bouton($('suite'), 'Retour', () => o.retour(), true);
  }

  // ---------- the departures board
  function tableau(mot) {
    const n = V.n, G = GARES[n]; vu = { etape: 'tableau', n, ligne: V.ligne, voyage: V };
    carte({ nom: 'Le tableau des départs', texte: mot || (!n ? 'Voici ton billet, et le tableau des départs. Quel train va où tu vas ? Touche sa ligne.' : n < 2 ? T('Voici ton billet. Sur le tableau, deux trains vont à {=v} : lequel est le tien ? Lis l’heure sur ton billet, puis touche sa ligne.', { '=v': VILLES[V.but] })
      : T('Voici ton billet. Le tableau ne nomme que le bout de chaque ligne : les arrêts sont écrits en petit. Touche le premier train qui s’arrête à {=v}.', { '=v': VILLES[V.but] })) });
    billet(); $('choix').className = 'tableauGare';
    G.lignes.forEach((l, i) => { const b = bouton($('choix'), '', () => choisir(i)); b.dataset.ligne = i; b.textContent = ''; h('u', '', b, tr(ecritM(V.t0 + l[0]))); const d = h('span', '', b, n ? VILLES[l[1]] : tr(LIEUX[l[1]])); if (!n) d.prepend(image(l[1])); if (G.retards && G.retards[i]) { const e = h('em', '', d); e.textContent = tr(T('retard {n} min', { n: G.retards[i] })); } h('s', '', b, l[2]);
      if (l[3].length) h('small', '', b, l[3].map(x => VILLES[x]).join(' · ')); b.setAttribute('aria-label', T('Le train de {h}', { h: ecritM(V.t0 + l[0]) })); if (V.fautes > 1 && i === V.ligne) b.classList.add('aide'); });
    bouton($('suite'), 'Retour', () => o.retour(), true);
  }
  function choisir(i) {
    const n = V.n, G = GARES[n], l = G.lignes[i]; if (i === V.ligne) { Son.bruit('juste'); V.fautes = 0; return voie(); } Son.bruit('non'); V.fautes++;
    tableau(!n ? T('Ce train va à {x}. Toi, tu vas à {y} : cherche son image sur le tableau.', { x: LIEUX[l[1]], y: LIEUX[V.but] })
      : n < 2 ? (l[1] === V.but ? T('Ce train va bien à {=v}, mais il part à {h}. Ce n’est pas l’heure de ton billet.', { '=v': VILLES[V.but], h: ecritM(V.t0 + l[0]) }) : T('Ce train va à {=a}. Ton billet dit {=b}.', { '=a': VILLES[l[1]], '=b': VILLES[V.but] }))
        : V.bons.includes(i) ? T('Ce train s’arrête bien à {=v}, mais un autre y passe avant lui. Cherche plus haut sur le tableau.', { '=v': VILLES[V.but] }) : T('Ce train va à {=a} sans passer par {=b}. Lis les arrêts, en petit sous chaque ligne.', { '=a': VILLES[l[1]], '=b': VILLES[V.but] }));
  }

  // ---------- the platform: its number is at the end of the line
  function voie(mot) {
    const n = V.n, G = GARES[n], l = G.lignes[V.ligne]; vu = { etape: 'voie', n, voie: V.voie };
    carte({ nom: 'Les voies', texte: mot || 'C’est ton train. Sur quelle voie part-il ? Le numéro est au bout de sa ligne. Touche cette voie.' });
    const w = note(), r = h('div', '', w); r.id = 'ligneGare'; r.style.cssText = 'display:grid;grid-template-columns:4.6em 1fr auto;gap:8px;align-items:center;padding:6px 12px;background:#0f1630;color:#ffe08a;border-radius:10px;font-weight:800;font-size:18px'; h('span', '', r, tr(ecritM(V.t0 + l[0]))).style.color = '#fff'; h('span', '', r, n ? VILLES[l[1]] : tr(LIEUX[l[1]])); const s = h('span', '', r, l[2]); s.style.cssText = 'display:inline-grid;place-items:center;min-width:34px;height:34px;border-radius:6px;background:#fff;color:#17458f;font-size:20px';
    $('choix').className = 'voies'; for (let v = 1; v <= G.voies; v++) { const b = bouton($('choix'), String(v), () => { if (v === V.voie) { Son.bruit('juste'); V.fautes = 0; return n > 1 ? repere() : train(); } Son.bruit('non'); V.fautes++; voie('Ce n’est pas cette voie. Regarde la ligne de ton train : quel numéro est écrit au bout ?'); }); b.dataset.voie = v; b.setAttribute('translate', 'no'); b.setAttribute('aria-label', T('Voie {n}', { n: v })); if (V.fautes > 1 && v === V.voie) b.style.outline = '5px solid #ffb13b'; }
  }

  // ---------- the coach: the train stands at the platform (under 11)
  function train(mot) {
    const n = V.n, G = GARES[n], N = G.voitures, w0 = n ? 64 : 92; vu = { etape: 'voiture', n, voiture: V.voiture };
    carte({ nom: T('Voie {n}', { n: V.voie }), texte: mot || 'Le train est à quai. Ton billet dit dans quelle voiture monter : le numéro est écrit sur chaque voiture. Touche la tienne.' });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 110', role: 'group', 'aria-label': 'Le train à quai' }, w); el('rect', { width: 400, height: 110, fill: '#dfeaf5' }, svg); el('rect', { y: 78, width: 400, height: 32, fill: '#cfc8b8' }, svg); el('rect', { y: 76, width: 400, height: 5, fill: '#f0b429' }, svg);
    const x0 = (400 - (N * (w0 + 4) + 44)) / 2; for (let j = 0; j < N; j++) { const num = voitureAu(n, j), g = wagon(svg, x0 + j * (w0 + 4), 30, w0, num); g.dataset.voiture = num; el('rect', { x: x0 + j * (w0 + 4), y: 14, width: w0, height: 80, fill: 'transparent' }, g); if (V.fautes > 1 && num === V.voiture) g.classList.add('aide');
      bouton2(g, T('Voiture {n}', { n: num }), () => { if (num === V.voiture) { Son.bruit('juste'); V.fautes = 0; return places(); } Son.bruit('non'); V.fautes++; train(T('C’est la voiture {n}. Ce n’est pas celle de ton billet : relis-le.', { n: num })); }); } wagon(svg, x0 + N * (w0 + 4), 30, 44, '', true); billet();
  }
  // at 11: the train is not there ; a sign says at which mark each coach stops ; one stands at a mark, and the train comes in
  function repere(mot, la) {
    const n = V.n, N = GARES[n].voitures, w0 = 60; vu = { etape: 'repere', n, voiture: V.voiture, repere: REPERES[N - V.voiture] };
    carte({ nom: T('Voie {n}', { n: V.voie }), texte: mot || 'Le train n’est pas encore là. Le panneau montre où s’arrêtera chaque voiture, devant quelle lettre du quai. Va attendre devant la tienne : touche sa lettre.' });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 176', role: 'group', 'aria-label': 'Le quai et ses repères' }, w); el('rect', { width: 400, height: 176, fill: '#dfeaf5' }, svg);
    // the sign: the train in small, a letter under each coach
    el('rect', { x: 40, y: 4, width: 320, height: 58, rx: 8, fill: '#fffdf6', stroke: ENCRE, 'stroke-width': 2.5 }, svg); for (let j = 0; j < N; j++) { el('rect', { x: 52 + j * 50, y: 9, width: 46, height: 24, rx: 4, fill: '#3f78cf', stroke: ENCRE, 'stroke-width': 1.500 }, svg); el('text', { x: 75 + j * 50, y: 27, 'font-size': 17, fill: '#fff', translate: 'no' }, svg, voitureAu(n, j)); el('text', { x: 75 + j * 50, y: 54, 'font-size': 18, fill: '#9c1f3a', translate: 'no' }, svg, REPERES[j]); }
    el('rect', { y: 132, width: 400, height: 44, fill: '#cfc8b8' }, svg); el('rect', { y: 130, width: 400, height: 5, fill: '#f0b429' }, svg); const rame = el('g', { class: la !== undefined ? 'arrive' : '', visibility: la !== undefined ? 'visible' : 'hidden' }, svg); for (let j = 0; j < N; j++) wagon(rame, 8 + j * 64, 84, w0, voitureAu(n, j));
    for (let j = 0; j < N; j++) { const g = el('g', { 'data-repere': REPERES[j] }, svg); el('rect', { x: 6 + j * 64, y: 78, width: 64, height: 98, fill: 'transparent' }, g); el('rect', { x: 20 + j * 64, y: 140, width: 36, height: 30, rx: 6, fill: la === j ? '#ffe08a' : '#17458f', stroke: ENCRE, 'stroke-width': 2.500, class: 'cadre' }, g); el('text', { x: 38 + j * 64, y: 162, 'font-size': 19, fill: la === j ? ENCRE : '#fff', translate: 'no' }, g, REPERES[j]); if (V.fautes > 1 && voitureAu(n, j) === V.voiture) g.classList.add('aide');
      bouton2(g, T('Le repère {=r}', { '=r': REPERES[j] }), () => { const num = voitureAu(n, j); Son.bruit('tic'); if (num === V.voiture) { V.fautes = 0; repere(T('Le train entre en gare et s’arrête : la voiture {n} est juste devant toi. Tu n’as pas eu à courir.', { n: num }), j); Son.bruit('juste'); bouton($('suite'), 'Monter dans la voiture', () => places()); return; } V.fautes++; repere(T('Le train s’arrête : devant toi, c’est la voiture {n}. Ce n’est pas la tienne. Marche le long du quai : touche la lettre de ta voiture.', { n: num }), j); }); }
    billet();
  }

  // ---------- the seat, in the coach seen from above
  function places(mot) {
    const n = V.n, C = n ? 6 : 4, R = n ? 4 : 2, L = n ? 57 : 84, Hc = n ? 57 : 62, x0 = (400 - C * L) / 2, Ht = 30 + R * Hc + 26; vu = { etape: 'place', n, place: V.place };
    carte({ nom: T('Voiture {n}', { n: V.voiture }), texte: mot || (n > 1 ? 'Te voici dans la voiture. Cherche ta place : les numéros impairs sont d’un côté du couloir, les pairs de l’autre. Touche ton siège.' : 'Te voici dans la voiture, vue d’en haut. Chaque siège a son numéro. Touche le tien.') });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 ' + Ht, role: 'group', 'aria-label': 'Les sièges de la voiture' }, w); el('rect', { width: 400, height: Ht, rx: 26, fill: '#e9eef6', stroke: ENCRE, 'stroke-width': 3 }, svg); el('rect', { x: 14, y: 14 + (R / 2) * Hc, width: 372, height: 28, fill: '#cdd6e6' }, svg);
    for (let c = 0; c < C; c++) for (let r = 0; r < R; r++) { const num = numero(n, c, r), x = x0 + c * L, y = 14 + r * Hc + (r >= R / 2 ? 28 : 0), g = el('g', { 'data-place': num }, svg); el('rect', { x, y, width: L, height: Hc, fill: 'transparent' }, g); el('rect', { x: x + 4, y: y + 4, width: L - 8, height: Hc - 8, rx: 10, fill: '#3f78cf', stroke: ENCRE, 'stroke-width': 2.500, class: 'cadre' }, g); el('rect', { x: x + 4, y: y + 4, width: 9, height: Hc - 8, rx: 4, fill: '#2c5ca8' }, g); el('text', { x: x + L / 2 + 4, y: y + Hc / 2 + 7, 'font-size': 19, fill: '#fff', translate: 'no' }, g, num); if (V.fautes > 1 && num === V.place) g.classList.add('aide');
      bouton2(g, T('Place {n}', { n: num }), () => { if (num === V.place) { Son.bruit('juste'); return depart(); } Son.bruit('non'); V.fautes++; places(n > 1 ? T('Ici, c’est la place {n}. Regarde si ton numéro est pair ou impair : cela dit de quel côté du couloir chercher.', { n: num }) : T('Ici, c’est la place {n}. Ce n’est pas celle de ton billet : cherche encore.', { n: num })); }); }
    billet();
  }

  // ---------- the train leaves: the window, then the stops until one's own
  function depart() {
    const n = V.n, G = GARES[n], l = G.lignes[V.ligne], m = M(), tard = G.retards ? G.retards[V.ligne] : 0, t = V.t0 + l[0] + tard, arrets = [...l[3], l[1]], rang = arrets.indexOf(V.but) + 1; m.trains = (m.trains || 0) + 1; if (V.paye) o.gagner('train-' + n, n); o.garder(); Son.bruit('fete'); vu = { etape: 'parti', n, rang, depart: t };
    carte({ nom: 'En voiture !', texte: (n ? (tard ? T('Tu es à ta place. Avec son retard, le train part à {h}.', { h: ecritM(t) }) : T('Tu es à ta place. Le train part à {h}.', { h: ecritM(t) })) : 'Tu es à ta place. Le train siffle et part !') + ' ' + (!n ? T('Regarde par la fenêtre : tu vas à {y}.', { y: LIEUX[V.but] }) : rang > 1 ? T('Tu descendras au {n}e arrêt. Regarde par la fenêtre.', { n: rang }) : 'Tu descendras au premier arrêt. Regarde par la fenêtre.') });
    const w = note(), svg = el('svg', { viewBox: '0 0 400 150', role: 'img', 'aria-label': 'La fenêtre du train' }, w); el('rect', { width: 400, height: 150, fill: '#bfe3f5' }, svg); const f = el('g', { class: 'file' }, svg); for (let i = 0; i < 2; i++) { const g = el('g', { transform: `translate(${i * 400} 0)` }, f); el('path', { d: 'M0 110q50 -50 100 -10t100 -20t100 10t100 -10V150H0z', fill: '#8ec77a' }, g); el('path', { d: 'M0 128q60 -24 120 -6t140 -8t140 6V150H0z', fill: '#58a65c' }, g); [[60, 96], [210, 88], [330, 100]].forEach(([x, y]) => { el('rect', { x: x - 2, y: y, width: 4, height: 14, fill: '#7a5a2c' }, g); el('circle', { cx: x, cy: y - 6, r: 12, fill: '#2c6a44' }, g); }); }
    el('rect', { x: 4, y: 4, width: 392, height: 142, rx: 18, fill: 'none', stroke: ENCRE, 'stroke-width': 8 }, svg); el('line', { x1: 200, x2: 200, y1: 4, y2: 146, stroke: ENCRE, 'stroke-width': 6 }, svg);
    if (n) { const q = h('p', '', w); q.setAttribute('translate', 'no'); arrets.forEach((a, i) => { const s = h(a === V.but ? 'b' : 'span', '', q, VILLES[a]); if (a === V.but) s.style.color = '#9c1f3a'; if (i < arrets.length - 1) q.append(' → '); }); }
    const p = h('p', '', w); p.textContent = 'Les villes, les heures, les voies et le prix sont inventés. Dans une vraie gare aussi, un grand tableau montre les trains qui partent, leurs retards, et parfois tous leurs arrêts.';
    bouton($('suite'), 'Continuer', () => o.retour());
  }

  return { proposer: B => B === 'station' ? [['Prendre le train', () => partir()]] : [], partir, etat: () => vu };
}
