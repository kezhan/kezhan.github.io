/* Académia : les épreuves des poids (ticket D6) : la dalle et son monte-charge devant le Dojo ; la grande balance devant le château du Duché.
   La balance (balance: true) : des sacs à gauche, un poids fixe à droite, et l'enfant ajoute à droite jusqu'à l'égalité (« 7 + 5 = 8 + ? ») ;
   des nénuphars (monte) mènent alors à l'îlot (haut) du roi des grenouilles (cloche). Son volume : js/jeu3d/batiment_balance.js. autre, le plateau des sacs.
   Le bac (bac: true), à Albion : un bac glisse le long d'une ligne de onze numéros ; l'enfant le mène du numéro de départ (fixe) à celui du drapeau (fixe + but)
   avec des boutons + et − (« 3 + 5 − 2 = 6 »). Arrivé, il fait le pont (monte : la première des onze places, monteDe donne la bonne). Son volume : batiment_bac.js.
   L'horloge (horloge: true), à Germania : fixe est l'heure affichée, fixe + but l'heure du départ, en minutes ; des boutons + et − font tourner les aiguilles
   (« 8 h + 1 h + 30 min = 9 h 30 »). À l'heure juste, une cabine (monte) mène à la marmotte. Son volume : batiment_horloge.js.
   Le parterre (parterre: true), au Jardin : cinq boutons règlent le nombre de rangées et le nombre de fleurs par rangée, et font tourner le parterre
   (« 3 rangées de 4 », « 3 × 4 = 12 »). POIDS.p = {M, n, r, c, vr, vc, tour, mini} : le plus grand côté, les fleurs commandées, l'état, ce que la commande fixe
   (rangées, fleurs par rangée, barrières autour ; 0 : libre), le moins de touches possible. Juste, une marguerite géante (monte) mène au hérisson. Son volume : batiment_parterre.js.
   Le robot (robot: true), à l'Observatoire : une suite de commandes à écrire, puis à lancer. Ses règles : epreuve_robot.js ; son volume : batiment_robot.js.
   Au Dojo : Une dalle demande un nombre ; l'enfant y pose des poids, un par un. Quand la somme
   est juste, le monte-charge marche : il s'y tient, la plate-forme monte à la tour, et là-haut une cloche donne le nombre suivant.
   Rien n'est fermé pour autant : l'épreuve est à côté du chemin. On enlève un poids en touchant la dalle, ou sa place vide.
   Le niveau suit l'enfant : il part de son âge, monte après deux nombres faits sans tâtonner, redescend après deux longs essais.
   Gardé : P().maisons.grands[région].e = {niv, n (nombres trouvés), suite, juste}. Le volume : js/jeu3d/batiment_monte.js. Les lieux sont en cases :
   haut, la tour ; monte, la plate-forme ; dalle ; places, un poids chacune ; pres, d'où l'on touche sans marcher ; vue, ce que l'on regarde alors ; cloche ; pris, ce qui barre. */
const EPREUVES_POIDS = {dojo: {haut: [12, 17, 43, 45], monte: [17, 19, 43, 45], h: 2.4, dalle: [15, 46], devantDalle: [14, 48], places: [[9, 46], [10, 46], [11, 46], [12, 46], [13, 46]], pres: [9, 19, 47, 49], vue: [13.1], cloche: [12, 43, 1, 2], devantCloche: [13, 44],
  pris: [...[11, 12, 13, 14, 15, 16].flatMap(x => [[x, 42], [x, 45]]), [11, 43], [11, 44], [12, 43], [12, 44], [9, 46], [10, 46], [11, 46], [12, 46], [13, 46], [15, 46], [16, 46]]},
  duche: {balance: true, haut: [32, 35, 38, 40], monte: [33, 34, 40, 42], h: 0, dalle: [31, 44], autre: [27, 44], devantDalle: [33, 48], places: [[27, 46], [28, 46], [29, 46], [30, 46], [31, 46]], pres: [24, 35, 47, 49], vue: [29.5], cloche: [33, 38, 1, 1], devantCloche: [32, 38],
    libre: [24, 35, 42, 49], pris: [[33, 38], ...[26, 27, 28, 29, 30, 31, 32].flatMap(x => [[x, 43], [x, 44]]), [27, 46], [28, 46], [29, 46], [30, 46], [31, 46]]},
  albion: {bac: true, haut: [25, 37, 35, 37], monte: [25, 26, 37, 42], h: 0, large: 12.4, dalle: [30, 35], devantDalle: [30, 47], places: [[26, 44], [28, 44], [30, 44], [32, 44], [34, 44]], pres: [24, 37, 45, 49], vue: [30.5], recul: 2.6, cloche: [36, 36, 1, 1], devantCloche: [35, 36],
    libre: [25, 37, 42, 49], pris: [[36, 36], [36, 47], [27, 35], [33, 35], ...[26, 28, 30, 32, 34].map(x => [x, 44])]},
  germania: {horloge: true, haut: [33, 36, 42, 44], monte: [33, 35, 44, 46], h: 1.9, large: 13, dalle: [28, 43], devantDalle: [29, 48], places: [[24, 45], [26, 45], [28, 45], [30, 45], [32, 45]], pres: [24, 33, 46, 49], vue: [30], cloche: [35, 42, 1, 1], devantCloche: [34, 42],
    libre: [24, 36, 42, 49], pris: [[35, 42], [35, 44], [35, 45], [35, 47], ...[24, 25, 26, 27, 28, 29, 30, 31, 32].flatMap(x => [[x, 42], [x, 43], [x, 44], [x, 45]])]},
  jardin: {parterre: true, haut: [33, 36, 42, 44], monte: [33, 35, 44, 46], h: 1.9, large: 13, dalle: [28, 43], devantDalle: [28, 48], places: [[24, 45], [26, 45], [28, 45], [30, 45], [32, 45]], pres: [24, 33, 46, 49], vue: [30], cloche: [35, 42, 1, 1], devantCloche: [34, 42],
    libre: [24, 36, 42, 49], pris: [[35, 42], [35, 44], [35, 45], ...[24, 25, 26, 27, 28, 29, 30, 31, 32].flatMap(x => [[x, 42], [x, 43], [x, 44], [x, 45]])]},
  observatoire: {robot: true, haut: [33, 36, 42, 44], monte: [33, 35, 44, 46], h: 1.9, large: 13, dalle: [28, 43], devantDalle: [28, 48], places: [[24, 45], [26, 45], [28, 45], [30, 45], [32, 45]], pres: [24, 33, 46, 49], vue: [30], recul: .8, cloche: [35, 42, 1, 1], devantCloche: [34, 42],
    libre: [24, 36, 42, 49], pris: [[35, 42], [35, 44], [35, 45], ...[24, 25, 26, 27, 28, 29, 30, 31, 32].flatMap(x => [[x, 42], [x, 43], [x, 44], [x, 45]])]}};
// le parterre : [le plus grand côté, ce que la commande dit en plus du nombre de fleurs] : tout (« 2 rangées de 3 »), rien, une des deux mesures, les barrières autour
const NIVEAUX_PARTERRE = [[3, "tout"], [4, ""], [5, "rangs"], [6, ""], [8, "un"], [10, "un"], [10, "tour"]];
// l'horloge, en minutes : [les boutons possibles, le pas du départ, combien de boutons pour la réponse, combien donnés, peut-on reculer, l'après-midi]
const NIVEAUX_HEURE = [[[60, 120, 180, 240], 60, 1, 3], [[60, 120, 180, 240, 300], 60, 2, 4], [[30, 60, 90, 120, 180], 30, 2, 4], [[15, 30, 45, 60, 120], 15, 2, 5], [[5, 10, 15, 20, 30, 60, 120], 5, 2, 5], [[5, 10, 15, 20, 25, 30, 60], 5, 2, 5, 1], [[1, 2, 3, 5, 10, 20, 30, 60], 1, 3, 5, 1, 1]];
// le bac : [le premier numéro, le pas, peut-on reculer, combien de boutons pour la réponse, combien de boutons donnés]
const NIVEAUX_BAC = [[0, 1, 0, 1, 3], [0, 1, 0, 2, 4], [0, 1, 1, 1, 4], [0, 1, 1, 2, 5], [0, 10, 1, 2, 5], [-5, 1, 1, 2, 5], [0, .1, 1, 2, 5]];
// la balance : [le plus grand total, combien de sacs, un poids fixe à droite, combien de poids à ajouter, combien de poids donnés, le pas]
const NIVEAUX_BALANCE = [[5, 1, 0, 1, 3, 1], [10, 1, 0, 2, 4, 1], [10, 1, 1, 1, 4, 1], [20, 1, 1, 1, 5, 1], [20, 2, 1, 1, 5, 1], [100, 2, 1, 1, 5, 1], [1000, 2, 1, 2, 5, 10]];
// [le plus grand nombre demandé, combien de poids, en combien de poids la réponse se fait, le pas]
const NIVEAUX_POIDS = [[5, 3, 2, 1], [10, 4, 2, 1], [20, 5, 3, 1], [50, 5, 3, 1], [100, 5, 3, 1], [1000, 5, 3, 10], [10, 5, 3, .1]];
const POIDS = {region: null, but: 0, gauche: [], fixe: 0, ligne: [0, 1], l: [], coups: 0, h: 0, vers: 0, attend: null};
const epreuveDe = region => EPREUVES_POIDS[region] || null;
const nombrePoids = v => String(Math.round(v * 10) / 10).replace(".", ",");
const sommePoids = () => Math.round(POIDS.l.reduce((n, p) => n + (p.sur ? p.v : 0), 0) * 10) / 10;
const suiviPoids = region => { const g = grandDe(region); return g.e = g.e || {niv: Math.max(0, Math.min(6, [0, 0, 0, 0, 0, 1, 1, 2, 3, 4, 5][ageDuJour(P())] ?? 6)), n: 0, suite: 0, juste: false}; };
function reparerEpreuve(e){
  if (!e || typeof e !== "object") return null; const n = (v, m) => Math.max(0, Math.min(m, Math.floor(Number(v) || 0)));
  return {niv: n(e.niv, 6), n: n(e.n, 9999), suite: Math.max(-1, Math.min(1, Math.floor(Number(e.suite) || 0))), juste: !!e.juste, ...(e.x === undefined ? {} : {x: n(e.x, 10)})};
}
// un nombre et ses poids : la réponse se fait avec `part` d'entre eux ; les autres sont là pour choisir. Jamais deux poids pareils
function tirerPoids(niv, hasard = Math.random){
  const [max, combien, part, pas] = NIVEAUX_POIDS[niv], M = Math.round(max / pas), R = n => Math.floor(hasard() * n);
  for (let essai = 0; essai < 400; essai++) {
    const but = Math.max(3, Math.ceil(M * .45) + R(Math.floor(M * .55) + 1)), l = []; let reste = but;
    for (let i = part; i > 1; i--) { const v = 1 + R(Math.max(1, Math.min(reste - i, Math.ceil(but * .7)))); l.push(v); reste -= v; } l.push(reste);
    if (reste < 1 || but > M || new Set(l).size < l.length) continue;
    for (let k = 0; l.length < combien && k < 60; k++) { const v = 1 + R(Math.max(3, but - 1)); if (!l.includes(v)) l.push(v); }
    if (l.length < combien || (pas < 1 && l.every(v => v % 10 === 0))) continue;
    l.sort((a, b) => a - b); const net = v => Math.round(v * pas * 10) / 10; return {but: net(but), l: l.map(net)};
  }
  return {but: 3, l: [1, 2, 3, 4, 5].slice(0, combien)};
}
// la balance : but, ce qui manque à droite. Parmi les poids, les pièges : le total de gauche (« 7 + 5 = 8 + 12 »), le voisin de la réponse
function tirerBalance(niv, hasard = Math.random){
  const [max, sacs, fixe, part, combien, pas] = NIVEAUX_BALANCE[niv], M = max / pas, R = (a, b) => a + Math.floor(hasard() * (b - a + 1));
  for (let essai = 0; essai < 600; essai++) {
    const tout = R(Math.max(2, Math.ceil(M * .4)), M), a = sacs > 1 ? R(1, tout - 1) : tout, gauche = sacs > 1 ? [a, tout - a] : [a], f = fixe ? R(1, tout - part) : 0, but = tout - f, l = []; let reste = but;
    for (let i = part; i > 1; i--) { const v = R(1, Math.max(1, reste - i + 1)); l.push(v); reste -= v; } l.push(reste);
    if (reste < 1 || new Set(l).size < l.length || (fixe && (f === but || gauche.includes(f))) || (sacs > 1 && a === tout - a)) continue;
    for (const v of [fixe ? tout : but + 1, but + (hasard() < .5 ? 1 : -1)]) if (l.length < combien && v > 0 && !l.includes(v)) l.push(v);
    for (let k = 0; l.length < combien && k < 60; k++) { const v = R(1, Math.max(4, Math.min(M, but + 4))); if (!l.includes(v)) l.push(v); }
    if (l.length < combien) continue; l.sort((a, b) => a - b); const net = v => v * pas; return {but: net(but), l: l.map(net), gauche: gauche.map(net), fixe: net(f)};
  }
  return {but: 2, l: [1, 2, 3, 4, 5].slice(0, combien), gauche: [2], fixe: 0};
}
// le bac : départ et arrivée sur la ligne, et des boutons dont les pièges sont l'opposé et les voisins de la réponse
const net10 = v => Math.round(v * 10) / 10;
function tirerBac(niv, hasard = Math.random){
  const [base, pas, recule, part, combien] = NIVEAUX_BAC[niv], R = (a, b) => a + Math.floor(hasard() * (b - a + 1)), dedans = i => i >= 0 && i <= 10;
  for (let essai = 0; essai < 800; essai++) {
    const a = recule ? R(0, 10) : R(0, 6), b = R(0, 10), d = b - a; if (!d || (!recule && d < part)) continue; let l = [d];
    if (part > 1) { const m = recule ? (hasard() < .5 ? 1 : -1) * R(1, 8) : R(1, d - 1), q = d - m; if (!q || q === m || Math.abs(q) > 9 || (recule && m * q > 0) || !dedans(a + m)) continue; l = [m, q]; }
    for (const v of [recule ? -l[0] : l[0] + 1, l[l.length - 1] + (hasard() < .5 ? 1 : -1)]) if (l.length < combien && v && (recule || v > 0) && !l.includes(v)) l.push(v);
    for (let k = 0; l.length < combien && k < 60; k++) { const v = R(1, 7) * (recule && hasard() < .5 ? -1 : 1); if (!l.includes(v)) l.push(v); }
    if (l.length < combien) continue; l.sort((p, q) => p - q); return {but: net10(d * pas), fixe: net10(base + a * pas), l: l.map(v => net10(v * pas)), ligne: [base, pas]};
  }
  return {but: net10(2 * pas), fixe: net10(base + pas), l: [1, 2, 3, 4, 5].slice(0, combien).map(v => net10(v * pas)), ligne: [base, pas]};
}
// l'horloge : l'heure affichée, l'heure du départ, et des boutons ; aucun bouton ne donne la réponse à lui seul, sauf au premier niveau
function tirerHeure(niv, hasard = Math.random){
  const [liste, pas, part, combien, recule, soir] = NIVEAUX_HEURE[niv], R = (a, b) => a + Math.floor(hasard() * (b - a + 1)), base = soir ? 780 : 60;
  for (let essai = 0; essai < 800; essai++) {
    const a = base + R(0, Math.floor((soir ? 480 : 540) / pas)) * pas, l = [], tirer = () => { const v = liste[R(0, liste.length - 1)] * (recule && hasard() < .4 ? -1 : 1); if (!l.some(q => Math.abs(q) === Math.abs(v))) l.push(v); };
    for (let k = 0; l.length < part && k < 40; k++) tirer(); const d = l.reduce((n, v) => n + v, 0), f = a + d; if (l.length < part || !d || f < base || f >= (soir ? 1440 : 780)) continue;
    if (recule && !l.some(v => v < 0)) continue; if (niv > 1 && niv < 6 && f % 60 === 0 && hasard() < .8) continue;
    if (part > 1 && l.some(v => v === d)) continue; for (let k = 0; l.length < combien && k < 60; k++) tirer(); if (l.length < combien || (part > 1 && l.includes(d))) continue;
    l.sort((p, q) => p - q); return {but: d, fixe: a, l};
  }
  return {but: liste[0], fixe: base, l: liste.slice(0, combien)};
}
// le parterre : les façons de planter la commande, puis un tirage qui ne commence jamais tout près de la réponse
const facons = p => { const l = []; for (let r = 1; r <= p.M; r++) for (let c = 1; c <= p.M; c++) if (r * c === p.n && (!p.vr || r === p.vr) && (!p.vc || c === p.vc) && (!p.tour || 2 * (r + c) === p.tour)) l.push([r, c]); return l; };
function tirerParterre(niv, hasard = Math.random){
  const [M, dit] = NIVEAUX_PARTERRE[niv], R = (a, b) => a + Math.floor(hasard() * (b - a + 1)); let p = null;
  for (let essai = 0; essai < 400; essai++) {
    const petit = niv < 2 ? 1 : niv < 4 ? 2 : 3, r = R(petit, M), c = R(petit, M), un = dit === "un" && hasard() < .5; if (r * c < 3 || (dit === "tour" && Math.abs(r - c) > 5)) continue;
    p = {M, n: r * c, vr: dit === "tout" || dit === "rangs" || (dit === "un" && !un) ? r : 0, vc: dit === "tout" || un ? c : 0, tour: dit === "tour" ? 2 * (r + c) : 0, r: R(Math.ceil(M / 3), Math.ceil(M * 2 / 3)), c: R(Math.ceil(M / 3), Math.ceil(M * 2 / 3))};
    p.mini = Math.min(...facons(p).map(([a, b]) => Math.min(Math.abs(a - p.r) + Math.abs(b - p.c), 1 + Math.abs(a - p.c) + Math.abs(b - p.r)))); if (p.mini >= Math.min(2, M - 2)) break;
  }
  return {but: p.n, l: [0, 1, 2, 3, 4], p};
}
const fleursDites = n => n + (n > 1 ? " fleurs" : " fleur"), rangsDits = r => r + (r > 1 ? " rangées" : " rangée"), parterreDit = (r, c) => rangsDits(r) + " de " + c;
const parterreJuste = p => facons(p).some(([r, c]) => r === p.r && c === p.c);
// ce que la commande demande : [en grand, en petit]
const commandeFleurs = p => p.vr && p.vc ? [parterreDit(p.vr, p.vc), ""] : [fleursDites(p.n), p.vr ? "en " + rangsDits(p.vr) : p.vc ? p.vc + " par rangée" : p.tour ? "et " + p.tour + " barrières" : "comme tu veux"];
const direParterre = juste => { const p = POIDS.p, [a, b] = commandeFleurs(p); return juste ? "Le parterre est fleuri ! La grande marguerite a poussé : monte dessus, le hérisson t'attend !" : `Le hérisson voudrait ${a}${b === "comme tu veux" ? ", plantées comme tu veux" : b ? (p.vc ? ", " : " ") + b + (p.tour ? " tout autour" : "") : ""}. Les boutons ajoutent ou enlèvent une rangée, ou une fleur à chaque rangée.`; };
function bougerParterre(region, i){
  const s = suiviPoids(region), p = POIDS.p, son = n => { if (typeof jouerSon === "function") jouerSon(n); }; if (s.juste) return;
  const k = i < 2 ? "r" : "c", v = p[k] + (i === 0 || i === 3 ? -1 : 1); POIDS.touche = {i, t: performance.now()};
  if (i !== 2 && (v < 1 || v > p.M)) { son("bouton"); return annoncerPassage(v < 1 ? (k === "r" ? "Il faut garder au moins une rangée !" : "Il faut garder au moins une fleur par rangée !") : "Le parterre est plein de ce côté : il n'y a plus de place !"); }
  if (i === 2) [p.r, p.c] = [p.c, p.r]; else p[k] = v; POIDS.coups++; son("coup");
  const n = p.r * p.c, ici = `${parterreDit(p.r, p.c)}, ça fait ${fleursDites(n)}`;
  if (!parterreJuste(p)) {
    if (n !== p.n) return annoncerPassage(`${ici}. ` + (n < p.n ? `Il en faut ${p.n} : il en manque ${p.n - n} !` : `Il en faut ${p.n} : c'est ${n - p.n} de trop !`));
    if (p.tour) return annoncerPassage(`${ici} : c'est le bon compte ! Mais il y a ${2 * (p.r + p.c)} barrières autour, et il en faut ${p.tour}. ` + (2 * (p.r + p.c) > p.tour ? "Un parterre moins long en demande moins." : "Un parterre plus long en demande plus."));
    return annoncerPassage(`${ici} : c'est le bon compte ! Mais il faut ${p.vr && p.vc ? parterreDit(p.vr, p.vc) : p.vr ? rangsDits(p.vr) : p.vc + " fleurs par rangée"}.` + (facons(p).some(([a, b]) => a === p.c && b === p.r) ? " Et si tu faisais tourner le parterre ?" : ""));
  }
  s.n++; s.juste = true; s.suite = POIDS.coups <= p.mini + 1 ? s.suite + 1 : POIDS.coups > p.mini * 2 + 8 ? Math.min(0, s.suite) - 1 : 0; const niv = s.niv; gagnerPoids(region, s);
  return annoncerPassage(`${p.r} fois ${p.c}, égale ${n}` + (niv > 0 && p.r !== p.c ? `, et ${p.c} fois ${p.r} aussi` : "") + " ! Tout fleurit, et la grande marguerite pousse : monte dessus, le hérisson t'attend !");
}
const heureDite = m => { const v = ((m % 1440) + 1440) % 1440, r = v % 60; return Math.floor(v / 60) + " h" + (r ? " " + String(r).padStart(2, "0") : ""); };
const dureeDite = m => m < 60 ? m + " min" : Math.floor(m / 60) + " h" + (m % 60 ? " " + String(m % 60).padStart(2, "0") : ""), dureeCourte = m => m < 60 ? [String(m), "min"] : m % 60 ? [Math.floor(m / 60) + " h", String(m % 60)] : [String(m / 60), "h"];
// une heure en allemand : « halb zehn », c'est neuf heures et demie, la moitié du chemin vers dix
const DE_NOMBRES = "null eins zwei drei vier fünf sechs sieben acht neun zehn elf zwölf dreizehn vierzehn fünfzehn sechzehn siebzehn achtzehn neunzehn".split(" ");
const enAllemand = n => n < 20 ? DE_NOMBRES[n] : (n % 10 ? (n % 10 === 1 ? "ein" : DE_NOMBRES[n % 10]) + "und" : "") + ["", "", "zwanzig", "dreißig", "vierzig", "fünfzig"][Math.floor(n / 10)];
function heureAllemande(m){ const v = ((m % 1440) + 1440) % 1440, h = Math.floor(v / 60), r = v % 60, n = k => enAllemand((k + 11) % 12 + 1); return h < 13 && r === 15 ? "Viertel nach " + n(h) : h < 13 && r === 30 ? "halb " + n(h + 1) : h < 13 && r === 45 ? "Viertel vor " + n(h + 1) : (h === 1 ? "ein" : enAllemand(h)) + " Uhr" + (r ? " " + enAllemand(r) : ""); }
function ecritureHeure(){ const l = surBac(); return heureDite(POIDS.fixe) + l.map(p => (p.v < 0 ? " − " : " + ") + dureeDite(Math.abs(p.v))).join("") + (l.length ? " = " + heureDite(POIDS.fixe + sommePoids()) : ""); }
const surBac = () => POIDS.l.filter(p => p.sur).sort((a, b) => a.rang - b.rang), signeBac = v => (v < 0 ? "−" : "") + nombrePoids(Math.abs(v)), placeBac = v => Math.round((v - POIDS.ligne[0]) / POIDS.ligne[1]);
// ce que le panneau écrit : « 3 + 5 − 2 = 6 »
function ecritureBac(){ const l = surBac(); return signeBac(POIDS.fixe) + l.map(p => (p.v < 0 ? " − " : " + ") + nombrePoids(Math.abs(p.v))).join("") + (l.length ? " = " + signeBac(net10(POIDS.fixe + sommePoids())) : ""); }
// où se tient la plate-forme : le bac, à la place demandée
function monteDe(region){ const E = EPREUVES_POIDS[region]; if (!E.bac) return E.monte; const [a, , c, d] = E.monte, i = placeBac(POIDS.fixe + POIDS.but); return [a + i, a + i + 1, c, d]; }
// ce que le panneau de la balance écrit : [gauche, signe, droite]
function ecritureBalance(){
  const sur = POIDS.l.filter(p => p.sur).sort((a, b) => a.rang - b.rang).map(p => nombrePoids(p.v)), d = [...(POIDS.fixe ? [nombrePoids(POIDS.fixe)] : []), ...sur], n = sommePoids();
  return [POIDS.gauche.map(nombrePoids).join(" + "), !sur.length || n === POIDS.but ? "=" : n < POIDS.but ? ">" : "<", (sur.length ? d : [...d, "?"]).join(" + ")];
}
function nouveauPoids(region){ const s = suiviPoids(region), E = EPREUVES_POIDS[region], t = E.robot ? tirerRobot(s.niv) : E.parterre ? tirerParterre(s.niv) : E.horloge ? tirerHeure(s.niv) : E.bac ? tirerBac(s.niv) : E.balance ? tirerBalance(s.niv) : tirerPoids(s.niv); s.juste = false; Object.assign(POIDS, {region, but: t.but, gauche: t.gauche || [], fixe: t.fixe || 0, ligne: t.ligne || [0, 1], coups: 0, vers: 0, p: t.p || null, l: t.l.map((v, i) => ({v, i, sur: false, rang: 0}))}); }
// en entrant : un nombre neuf ; si le monte-charge marchait déjà, il marche encore (on peut être resté là-haut)
function preparerEpreuve(carte, region){
  const E = epreuveDe(region); if (!E) return; const s = suiviPoids(region), marche = s.juste; nouveauPoids(region);
  if (E.libre) for (let y = E.libre[2]; y < E.libre[3]; y++) for (let x = E.libre[0]; x < E.libre[1]; x++) { carte.bloque[y][x] = false; carte.sol[y][x] = "plancher"; }
  if (marche && E.bac) { const [b, p] = POIDS.ligne, x = s.x || 0, d = x > 2 ? 2 : -2; Object.assign(POIDS, {fixe: net10(b + (x - d) * p), but: net10(d * p)}); }      // le bac est resté à la même place
  if (marche && E.robot) { POIDS.p.arrive = s.juste = true; POIDS.p.prog = solutionRobot(POIDS.p); } else if (marche && E.parterre) { [POIDS.p.r, POIDS.p.c] = facons(POIDS.p)[0]; s.juste = true; } else if (marche) { s.juste = true; POIDS.l = [{v: POIDS.but, i: 0, sur: true, rang: 1}]; } POIDS.h = 0;
  for (let y = E.haut[2]; y < E.haut[3]; y++) for (let x = E.haut[0]; x < E.haut[1]; x++) { carte.bloque[y][x] = false; carte.sol[y][x] = "plancher"; }
  E.pris.forEach(([x, y]) => { carte.bloque[y][x] = true; }); barrerMonte(carte, region);
}
function barrerMonte(carte, region){ const E = EPREUVES_POIDS[region], [a, b, c, d] = monteDe(region); if (E.bac) for (let y = c; y < d; y++) for (let x = E.monte[0]; x < E.monte[0] + 11; x++) carte.bloque[y][x] = true; const non = !suiviPoids(region).juste; for (let y = c; y < d; y++) for (let x = a; x < b; x++) { carte.bloque[y][x] = non; carte.sol[y][x] = "plancher"; } }
const dansCases = (r, x, y) => x >= r[0] && x < r[1] && y >= r[2] && y < r[3];
// la hauteur du sol ici, ou null hors de l'épreuve
function hauteurEpreuve(region, x, y){ const E = epreuveDe(region); return !E ? null : dansCases(monteDe(region), x, y) ? POIDS.h : dansCases(E.haut, x, y) ? E.h : null; }

/* ---------- la plate-forme : le héros attend qu'elle soit à sa hauteur, puis il avance (js/jeu/monde.js, pas) ---------- */
function attendreMonte(m, suiv){
  const E = epreuveDe(m.interieur), a = m.case; if (!E || !suiv) return false;
  const M = monteDe(m.interieur), ici = dansCases(M, a.x, a.y), la = dansCases(M, ...suiv); if (ici === la) return false;
  const autre = ici ? suiv : [a.x, a.y], vers = dansCases(E.haut, ...autre) ? E.h : 0; if (Math.abs(POIDS.h - vers) < .01) return false;
  POIDS.vers = vers; m.enMarche = true; m.arreter(); if (typeof jouerSon === "function") jouerSon("porte");
  const suite = () => { if (!m.sys.isActive()) return; if (Math.abs(POIDS.h - vers) > .01) { POIDS.vers = vers; return m.time.delayedCall(60, suite); } m.pas(); };
  m.time.delayedCall(60, suite); return true;
}
// avancée à chaque image par le volume ; sans volume, d'un coup
function avancerMonte(dt){ const d = POIDS.vers - POIDS.h, v = 1.35 * dt; POIDS.h = (typeof TEST !== "undefined" && TEST) || Math.abs(d) <= v ? POIDS.vers : POIDS.h + Math.sign(d) * v; return d; }

/* ---------- toucher ---------- */
// ce qu'un toucher vise dans l'épreuve : {devant, agir}, ou null
function epreuveSous(region, x, y){
  const E = epreuveDe(region); if (!E) return null; const juste = suiviPoids(region).juste, i = E.places.findIndex(p => p[0] === x && p[1] === y);
  if (i >= 0 && POIDS.l[i] && !juste) return {devant: E.devantDalle, pres: E.pres, agir: () => bougerPoids(region, POIDS.l[i])};
  if (y === E.dalle[1] && (x === E.dalle[0] || x === E.dalle[0] + 1)) return {devant: E.devantDalle, pres: E.pres, agir: () => toucherDalle(region)};
  if (E.autre && y === E.autre[1] && (x === E.autre[0] || x === E.autre[0] + 1)) return {devant: E.devantDalle, pres: E.pres, agir: () => direPoids(region)};
  const c = E.cloche; if ((juste || E.bac) && x >= c[0] && x < c[0] + c[2] && y >= c[1] && y < c[1] + c[3]) return {devant: E.devantCloche, dir: E.balance || E.bac || E.horloge || E.parterre || E.robot ? "droite" : "gauche", agir: () => sonnerCloche(region)};
  if (E.bac) { const [a, , c0, c1] = E.monte; return !juste && dansCases([a, a + 11, c0, c1], x, y) ? {devant: E.devantDalle, agir: () => direPoids(region)} : null; }
  if (!juste && (dansCases(E.haut, x, y) || dansCases(E.monte, x, y))) return {devant: E.devantDalle, agir: () => direPoids(region)};
  return null;
}
const etFin = l => l.length > 1 ? l.slice(0, -1).join(", ") + " et " + l[l.length - 1] : l[0];
const direBalance = juste => { const g = etFin(POIDS.gauche.map(nombrePoids)); return juste ? "Les deux côtés sont égaux : les nénuphars mènent au roi des grenouilles !" : `À gauche, il y a ${g}. ` + (POIDS.fixe ? `À droite, il y a déjà ${nombrePoids(POIDS.fixe)}. ` : "") + "Ajoute des poids à droite, pour avoir pareil des deux côtés !"; };
const direBac = juste => juste ? "Le bac touche les deux quais : traverse, le phoque t'attend !" : `Le bac est au ${direNombre(POIDS.fixe + sommePoids())}. Mène-le au drapeau, au ${direNombre(POIDS.fixe + POIDS.but)} ! ` + (POIDS.l.some(p => p.v < 0) ? "Le bouton bleu avance, le bouton orange recule." : "Chaque bouton le fait avancer.");
const parlee = t => t.replace(/ min\b/g, " minutes").replace(/(\d+) h\b/g, (_, n) => n + (n === "1" ? " heure" : " heures")).replace(/ 0(\d)\b/g, " $1");
const direHeure = juste => juste ? "L'horloge est à l'heure : prends la cabine, la marmotte t'attend !" : `Le train part à ${parlee(heureDite(POIDS.fixe + POIDS.but))}. L'horloge marque ${parlee(heureDite(POIDS.fixe + sommePoids()))}. Mets-la à l'heure du départ ! ` + (POIDS.l.some(p => p.v < 0) ? "Le bouton bleu avance, le bouton orange recule." : "Chaque bouton fait tourner les aiguilles.");
const direNombre = v => (v < 0 ? "moins " : "") + nombrePoids(Math.abs(v));
const direPoids = region => annoncerPassage(EPREUVES_POIDS[region].robot ? direRobot(suiviPoids(region).juste) : EPREUVES_POIDS[region].parterre ? direParterre(suiviPoids(region).juste) : EPREUVES_POIDS[region].horloge ? direHeure(suiviPoids(region).juste) : EPREUVES_POIDS[region].bac ? direBac(suiviPoids(region).juste) : EPREUVES_POIDS[region].balance ? direBalance(suiviPoids(region).juste) : suiviPoids(region).juste ? "Le monte-charge marche : monte sur la plate-forme !" : `La dalle demande ${nombrePoids(POIDS.but)}. Touche des poids pour les poser dessus !`);
function toucherDalle(region){
  if (EPREUVES_POIDS[region].robot) return !suiviPoids(region).juste ? (POIDS.p.run ? null : direPoids(region)) : dialogue("Le robot de la Lune", "sage", ["Le robot a trouvé le cristal ! Veux-tu une autre mission ?"], [
    {texte: "🤖 Une autre mission", dit: "Touche Une autre mission,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🛸 Je prends la soucoupe", dit: "ou prends la soucoupe.", action: () => allerPlateforme()}], {quitter: true});
  if (EPREUVES_POIDS[region].parterre) return !suiviPoids(region).juste ? direPoids(region) : dialogue("Le parterre du hérisson", "sage", ["Le parterre est tout fleuri ! Veux-tu une autre commande ?"], [
    {texte: "🌼 Une autre commande", dit: "Touche Une autre commande,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🦔 Je vais voir le hérisson", dit: "ou va voir le hérisson.", action: () => allerPlateforme()}], {quitter: true});
  if (EPREUVES_POIDS[region].horloge && suiviPoids(region).juste) return dialogue("L'horloge de la gare", "sage", ["L'horloge est à l'heure ! Veux-tu un autre train ?"], [
    {texte: "🕰️ Un autre train", dit: "Touche Un autre train,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🚩 Je vais voir la marmotte", dit: "ou va voir la marmotte.", action: () => allerPlateforme()}], {quitter: true});
  if (EPREUVES_POIDS[region].bac && suiviPoids(region).juste) return dialogue("Le petit bac", "sage", ["Le bac est bien arrivé ! Veux-tu un autre trajet ?"], [
    {texte: "⛴️ Un autre trajet", dit: "Touche Un autre trajet,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🦭 Je vais voir le phoque", dit: "ou va voir le phoque.", action: () => { const s = JEU.scene.getScene("monde"), d = EPREUVES_POIDS[region].devantCloche; s.allerVers(d[0], d[1]); }}], {quitter: true});
  if (EPREUVES_POIDS[region].balance && suiviPoids(region).juste) return dialogue("La grande balance", "sage", ["Les deux côtés sont égaux ! Veux-tu une autre pesée ?"], [
    {texte: "⚖️ Une autre pesée", dit: "Touche Une autre pesée,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🐸 Je vais voir le roi", dit: "ou va voir le roi des grenouilles.", action: () => { const s = JEU.scene.getScene("monde"), d = EPREUVES_POIDS[region].devantCloche; s.allerVers(d[0], d[1]); }}], {quitter: true});
  if (suiviPoids(region).juste) return dialogue("Le monte-charge", "sage", ["Le monte-charge marche ! Veux-tu un autre nombre ?"], [
    {texte: "🔢 Un autre nombre", dit: "Touche Un autre nombre,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🔔 Je monte à la tour", dit: "ou monte à la tour.", action: () => allerPlateforme()}], {quitter: true});
  const p = POIDS.l.filter(q => q.sur).sort((a, b) => b.rang - a.rang)[0]; return p ? bougerPoids(region, p) : direPoids(region);
}
const allerPlateforme = () => { const s = JEU.scene.getScene("monde"), E = epreuveDe(s.interieur); if (E) s.allerVers(E.haut[1] - 2, E.haut[2] + 1); };
function nombreSuivant(region){ nouveauPoids(region); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); }
// trouvé : le niveau suit, l'étincelle, le journal, et ce qui monte est ouvert
function gagnerPoids(region, s){
  const niv = s.niv; if (s.suite >= 2) { s.niv = Math.min(6, s.niv + 1); s.suite = 0; } else if (s.suite <= -2) { s.niv = Math.max(0, s.niv - 1); s.suite = 0; }
  P().etincelles++; if (typeof noterJournal === "function") noterJournal("poids", {m: region, n: niv, c: POIDS.coups}); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); majBarre(); sfx.niveau();
}
function bougerPoids(region, p){
  if (EPREUVES_POIDS[region].robot) return bougerRobot(region, p.i);
  if (EPREUVES_POIDS[region].parterre) return bougerParterre(region, p.i);
  const s = suiviPoids(region); if (s.juste) return; p.sur = !p.sur; p.rang = p.sur ? ++POIDS.coups : 0; if (!p.sur) POIDS.coups++;
  if (EPREUVES_POIDS[region].bac) { const i = placeBac(POIDS.fixe + sommePoids()); if (i < 0 || i > 10) { p.sur = !p.sur; p.rang = p.sur ? POIDS.coups : 0; if (typeof jouerSon === "function") jouerSon("bouton"); return annoncerPassage(`Là, le bac cognerait le bord du bassin ! Il est au ${direNombre(net10(POIDS.fixe + sommePoids()))} : essaie un autre bouton.`); } }
  const n = sommePoids(), l = POIDS.l.filter(q => q.sur).sort((a, b) => a.rang - b.rang).map(q => nombrePoids(q.v)); if (typeof jouerSon === "function") jouerSon(p.sur ? "coup" : "bouton");
  if (n !== POIDS.but && EPREUVES_POIDS[region].bac) return annoncerPassage(!l.length ? direBac(false) : `Le bac est au ${direNombre(net10(POIDS.fixe + n))}. Le drapeau est au ${direNombre(net10(POIDS.fixe + POIDS.but))} : ${n < POIDS.but ? "il faut encore avancer" : "il est allé trop loin, il faut reculer"} !` + (n > POIDS.but && !POIDS.l.some(q => q.v < 0) ? " Touche un bouton enfoncé pour l'enlever." : ""));
  if (n !== POIDS.but && EPREUVES_POIDS[region].horloge) return annoncerPassage(!l.length ? direHeure(false) : `L'horloge marque ${parlee(heureDite(POIDS.fixe + n))}. Le train part à ${parlee(heureDite(POIDS.fixe + POIDS.but))} : ${n < POIDS.but ? "il faut encore avancer" : "c'est trop tard, il faut reculer"} !` + (n > POIDS.but && !POIDS.l.some(q => q.v < 0 && !q.sur) ? " Touche un bouton enfoncé pour l'enlever." : ""));
  if (n !== POIDS.but && EPREUVES_POIDS[region].balance) { const g = POIDS.gauche.reduce((a, b) => a + b, 0), d = n + POIDS.fixe; return annoncerPassage(!l.length ? direBalance(false) : `À gauche, ${nombrePoids(g)}. À droite, ${nombrePoids(d)}. ` + (d > g ? "C'est trop lourd à droite : enlève un poids !" : "Il en faut encore à droite !")); }
  if (n !== POIDS.but) return annoncerPassage(!l.length ? `La dalle est vide. Elle demande ${nombrePoids(POIDS.but)}.` : (l.length > 1 ? `${l.join(" et ")}, ça fait ${nombrePoids(n)}. ` : `${nombrePoids(n)}. `) + (n > POIDS.but ? "C'est trop lourd : enlève un poids !" : "Il en faut encore !"));
  const net = POIDS.coups <= l.length + 1; s.n++; s.juste = true; if (EPREUVES_POIDS[region].bac) s.x = placeBac(POIDS.fixe + POIDS.but); s.suite = net ? s.suite + 1 : POIDS.coups > l.length * 2 + 4 ? Math.min(0, s.suite) - 1 : 0;
  gagnerPoids(region, s);
  if (EPREUVES_POIDS[region].horloge) return annoncerPassage(`${parlee(ecritureHeure().replace("=", "égale").replace(/ − /g, " moins ").replace(/ \+ /g, " plus "))} ! L'horloge est à l'heure du train. Prends la cabine rouge : la marmotte t'attend sur son rocher !`);
  if (EPREUVES_POIDS[region].bac) return annoncerPassage(`${direNombre(POIDS.fixe)}${surBac().map(q => (q.v < 0 ? " moins " : " plus ") + nombrePoids(Math.abs(q.v))).join("")}, égale ${direNombre(net10(POIDS.fixe + n))} ! Le bac est arrivé : traverse dessus, le phoque t'attend !`);
  if (EPREUVES_POIDS[region].balance) return annoncerPassage(`Égal ! ${ecritureBalance().join(" ").replace(/\+/g, "plus").replace("=", "égale")}. Des nénuphars sortent de l'eau : va voir le roi des grenouilles !`);
  return annoncerPassage(`${l.join(" et ")}, ça fait ${nombrePoids(n)} ! Le monte-charge marche : monte dessus, il t'emmène à la tour !`);
}
// là-haut : la cloche sonne ; le nombre suivant attend en bas, quand on est redescendu
function sonnerCloche(region){ POIDS.dong = performance.now(); if (typeof jouerSon === "function") jouerSon("magie"); if (EPREUVES_POIDS[region].robot) return annoncerPassage("Bloup, bloup ! L'extraterrestre vient de très loin, et il adore ton programme ! Pour une autre mission, redescends et touche le champ de Lune."); if (EPREUVES_POIDS[region].parterre) return annoncerPassage("Snif, snif ! Le hérisson adore ton parterre : quel bon jardinage ! Pour une autre commande, redescends et touche les fleurs."); if (EPREUVES_POIDS[region].horloge) return annoncerPassage("Tuuut ! La marmotte est la cheffe de gare : le train part à l'heure, grâce à toi ! Pour un autre train, redescends et touche l'horloge."); if (EPREUVES_POIDS[region].bac) return annoncerPassage("Le phoque applaudit ! " + (suiviPoids(region).juste ? "Quel bon capitaine ! Pour un autre trajet, touche le panneau du bac." : "Il aimerait te voir conduire le petit bac.")); if (EPREUVES_POIDS[region].balance) return annoncerPassage("Coâ, coâ ! Le roi des grenouilles te salue : tu sais rendre les deux côtés égaux ! Pour une autre pesée, retourne toucher la balance."); return annoncerPassage("Dong ! On t'entend dans tout le jardin. Pour un autre nombre, redescends et touche la dalle !"); }
