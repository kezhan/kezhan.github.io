/* Académia : les épreuves des poids (ticket D6) : la dalle et son monte-charge devant le Dojo ; la grande balance devant le château du Duché.
   La balance (balance: true) : des sacs à gauche, un poids fixe à droite, et l'enfant ajoute à droite jusqu'à l'égalité (« 7 + 5 = 8 + ? ») ;
   des nénuphars (monte) mènent alors à l'îlot (haut) du roi des grenouilles (cloche). Son volume : js/jeu3d/batiment_balance.js. autre, le plateau des sacs.
   Au Dojo : Une dalle demande un nombre ; l'enfant y pose des poids, un par un. Quand la somme
   est juste, le monte-charge marche : il s'y tient, la plate-forme monte à la tour, et là-haut une cloche donne le nombre suivant.
   Rien n'est fermé pour autant : l'épreuve est à côté du chemin. On enlève un poids en touchant la dalle, ou sa place vide.
   Le niveau suit l'enfant : il part de son âge, monte après deux nombres faits sans tâtonner, redescend après deux longs essais.
   Gardé : P().maisons.grands[région].e = {niv, n (nombres trouvés), suite, juste}. Le volume : js/jeu3d/batiment_monte.js. Les lieux sont en cases :
   haut, la tour ; monte, la plate-forme ; dalle ; places, un poids chacune ; pres, d'où l'on touche sans marcher ; vue, ce que l'on regarde alors ; cloche ; pris, ce qui barre. */
const EPREUVES_POIDS = {dojo: {haut: [12, 17, 43, 45], monte: [17, 19, 43, 45], h: 2.4, dalle: [15, 46], devantDalle: [14, 48], places: [[9, 46], [10, 46], [11, 46], [12, 46], [13, 46]], pres: [9, 19, 47, 49], vue: [13.1], cloche: [12, 43, 1, 2], devantCloche: [13, 44],
  pris: [...[11, 12, 13, 14, 15, 16].flatMap(x => [[x, 42], [x, 45]]), [11, 43], [11, 44], [12, 43], [12, 44], [9, 46], [10, 46], [11, 46], [12, 46], [13, 46], [15, 46], [16, 46]]},
  duche: {balance: true, haut: [32, 35, 38, 40], monte: [33, 34, 40, 42], h: 0, dalle: [31, 44], autre: [27, 44], devantDalle: [33, 48], places: [[27, 46], [28, 46], [29, 46], [30, 46], [31, 46]], pres: [24, 35, 47, 49], vue: [29.5], cloche: [33, 38, 1, 1], devantCloche: [32, 38],
    libre: [24, 35, 42, 49], pris: [[33, 38], ...[26, 27, 28, 29, 30, 31, 32].flatMap(x => [[x, 43], [x, 44]]), [27, 46], [28, 46], [29, 46], [30, 46], [31, 46]]}};
// la balance : [le plus grand total, combien de sacs, un poids fixe à droite, combien de poids à ajouter, combien de poids donnés, le pas]
const NIVEAUX_BALANCE = [[5, 1, 0, 1, 3, 1], [10, 1, 0, 2, 4, 1], [10, 1, 1, 1, 4, 1], [20, 1, 1, 1, 5, 1], [20, 2, 1, 1, 5, 1], [100, 2, 1, 1, 5, 1], [1000, 2, 1, 2, 5, 10]];
// [le plus grand nombre demandé, combien de poids, en combien de poids la réponse se fait, le pas]
const NIVEAUX_POIDS = [[5, 3, 2, 1], [10, 4, 2, 1], [20, 5, 3, 1], [50, 5, 3, 1], [100, 5, 3, 1], [1000, 5, 3, 10], [10, 5, 3, .1]];
const POIDS = {region: null, but: 0, gauche: [], fixe: 0, l: [], coups: 0, h: 0, vers: 0, attend: null};
const epreuveDe = region => EPREUVES_POIDS[region] || null;
const nombrePoids = v => String(Math.round(v * 10) / 10).replace(".", ",");
const sommePoids = () => Math.round(POIDS.l.reduce((n, p) => n + (p.sur ? p.v : 0), 0) * 10) / 10;
const suiviPoids = region => { const g = grandDe(region); return g.e = g.e || {niv: Math.max(0, Math.min(6, [0, 0, 0, 0, 0, 1, 1, 2, 3, 4, 5][ageDuJour(P())] ?? 6)), n: 0, suite: 0, juste: false}; };
function reparerEpreuve(e){
  if (!e || typeof e !== "object") return null; const n = (v, m) => Math.max(0, Math.min(m, Math.floor(Number(v) || 0)));
  return {niv: n(e.niv, 6), n: n(e.n, 9999), suite: Math.max(-1, Math.min(1, Math.floor(Number(e.suite) || 0))), juste: !!e.juste};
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
// ce que le panneau de la balance écrit : [gauche, signe, droite]
function ecritureBalance(){
  const sur = POIDS.l.filter(p => p.sur).sort((a, b) => a.rang - b.rang).map(p => nombrePoids(p.v)), d = [...(POIDS.fixe ? [nombrePoids(POIDS.fixe)] : []), ...sur], n = sommePoids();
  return [POIDS.gauche.map(nombrePoids).join(" + "), !sur.length || n === POIDS.but ? "=" : n < POIDS.but ? ">" : "<", (sur.length ? d : [...d, "?"]).join(" + ")];
}
function nouveauPoids(region){ const s = suiviPoids(region), t = EPREUVES_POIDS[region].balance ? tirerBalance(s.niv) : tirerPoids(s.niv); s.juste = false; Object.assign(POIDS, {region, but: t.but, gauche: t.gauche || [], fixe: t.fixe || 0, coups: 0, vers: 0, l: t.l.map((v, i) => ({v, i, sur: false, rang: 0}))}); }
// en entrant : un nombre neuf ; si le monte-charge marchait déjà, il marche encore (on peut être resté là-haut)
function preparerEpreuve(carte, region){
  const E = epreuveDe(region); if (!E) return; const s = suiviPoids(region), marche = s.juste; nouveauPoids(region);
  if (E.libre) for (let y = E.libre[2]; y < E.libre[3]; y++) for (let x = E.libre[0]; x < E.libre[1]; x++) { carte.bloque[y][x] = false; carte.sol[y][x] = "plancher"; }
  if (marche) { s.juste = true; POIDS.l = [{v: POIDS.but, i: 0, sur: true, rang: 1}]; } POIDS.h = 0;
  for (let y = E.haut[2]; y < E.haut[3]; y++) for (let x = E.haut[0]; x < E.haut[1]; x++) { carte.bloque[y][x] = false; carte.sol[y][x] = "plancher"; }
  E.pris.forEach(([x, y]) => { carte.bloque[y][x] = true; }); barrerMonte(carte, region);
}
function barrerMonte(carte, region){ const [a, b, c, d] = EPREUVES_POIDS[region].monte, non = !suiviPoids(region).juste; for (let y = c; y < d; y++) for (let x = a; x < b; x++) { carte.bloque[y][x] = non; carte.sol[y][x] = "plancher"; } }
const dansCases = (r, x, y) => x >= r[0] && x < r[1] && y >= r[2] && y < r[3];
// la hauteur du sol ici, ou null hors de l'épreuve
function hauteurEpreuve(region, x, y){ const E = epreuveDe(region); return !E ? null : dansCases(E.monte, x, y) ? POIDS.h : dansCases(E.haut, x, y) ? E.h : null; }

/* ---------- la plate-forme : le héros attend qu'elle soit à sa hauteur, puis il avance (js/jeu/monde.js, pas) ---------- */
function attendreMonte(m, suiv){
  const E = epreuveDe(m.interieur), a = m.case; if (!E || !suiv) return false;
  const ici = dansCases(E.monte, a.x, a.y), la = dansCases(E.monte, ...suiv); if (ici === la) return false;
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
  const c = E.cloche; if (juste && x >= c[0] && x < c[0] + c[2] && y >= c[1] && y < c[1] + c[3]) return {devant: E.devantCloche, dir: E.balance ? "droite" : "gauche", agir: () => sonnerCloche(region)};
  if (!juste && (dansCases(E.haut, x, y) || dansCases(E.monte, x, y))) return {devant: E.devantDalle, agir: () => direPoids(region)};
  return null;
}
const etFin = l => l.length > 1 ? l.slice(0, -1).join(", ") + " et " + l[l.length - 1] : l[0];
const direBalance = juste => { const g = etFin(POIDS.gauche.map(nombrePoids)); return juste ? "Les deux côtés sont égaux : les nénuphars mènent au roi des grenouilles !" : `À gauche, il y a ${g}. ` + (POIDS.fixe ? `À droite, il y a déjà ${nombrePoids(POIDS.fixe)}. ` : "") + "Ajoute des poids à droite, pour avoir pareil des deux côtés !"; };
const direPoids = region => annoncerPassage(EPREUVES_POIDS[region].balance ? direBalance(suiviPoids(region).juste) : suiviPoids(region).juste ? "Le monte-charge marche : monte sur la plate-forme !" : `La dalle demande ${nombrePoids(POIDS.but)}. Touche des poids pour les poser dessus !`);
function toucherDalle(region){
  if (EPREUVES_POIDS[region].balance && suiviPoids(region).juste) return dialogue("La grande balance", "sage", ["Les deux côtés sont égaux ! Veux-tu une autre pesée ?"], [
    {texte: "⚖️ Une autre pesée", dit: "Touche Une autre pesée,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🐸 Je vais voir le roi", dit: "ou va voir le roi des grenouilles.", action: () => { const s = JEU.scene.getScene("monde"), d = EPREUVES_POIDS[region].devantCloche; s.allerVers(d[0], d[1]); }}], {quitter: true});
  if (suiviPoids(region).juste) return dialogue("Le monte-charge", "sage", ["Le monte-charge marche ! Veux-tu un autre nombre ?"], [
    {texte: "🔢 Un autre nombre", dit: "Touche Un autre nombre,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🔔 Je monte à la tour", dit: "ou monte à la tour.", action: () => allerPlateforme()}], {quitter: true});
  const p = POIDS.l.filter(q => q.sur).sort((a, b) => b.rang - a.rang)[0]; return p ? bougerPoids(region, p) : direPoids(region);
}
const allerPlateforme = () => { const s = JEU.scene.getScene("monde"), E = epreuveDe(s.interieur); if (E) s.allerVers(E.haut[1] - 2, E.haut[2] + 1); };
function nombreSuivant(region){ nouveauPoids(region); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); }
function bougerPoids(region, p){
  const s = suiviPoids(region); if (s.juste) return; p.sur = !p.sur; p.rang = p.sur ? ++POIDS.coups : 0; if (!p.sur) POIDS.coups++;
  const n = sommePoids(), l = POIDS.l.filter(q => q.sur).sort((a, b) => a.rang - b.rang).map(q => nombrePoids(q.v)); if (typeof jouerSon === "function") jouerSon(p.sur ? "coup" : "bouton");
  if (n !== POIDS.but && EPREUVES_POIDS[region].balance) { const g = POIDS.gauche.reduce((a, b) => a + b, 0), d = n + POIDS.fixe; return annoncerPassage(!l.length ? direBalance(false) : `À gauche, ${nombrePoids(g)}. À droite, ${nombrePoids(d)}. ` + (d > g ? "C'est trop lourd à droite : enlève un poids !" : "Il en faut encore à droite !")); }
  if (n !== POIDS.but) return annoncerPassage(!l.length ? `La dalle est vide. Elle demande ${nombrePoids(POIDS.but)}.` : (l.length > 1 ? `${l.join(" et ")}, ça fait ${nombrePoids(n)}. ` : `${nombrePoids(n)}. `) + (n > POIDS.but ? "C'est trop lourd : enlève un poids !" : "Il en faut encore !"));
  const net = POIDS.coups <= l.length + 1; s.n++; s.juste = true; s.suite = net ? s.suite + 1 : POIDS.coups > l.length * 2 + 4 ? Math.min(0, s.suite) - 1 : 0;
  if (s.suite >= 2) { s.niv = Math.min(6, s.niv + 1); s.suite = 0; } else if (s.suite <= -2) { s.niv = Math.max(0, s.niv - 1); s.suite = 0; }
  P().etincelles++; if (typeof noterJournal === "function") noterJournal("poids", {m: region, n: s.niv, c: POIDS.coups}); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); majBarre(); sfx.niveau();
  if (EPREUVES_POIDS[region].balance) return annoncerPassage(`Égal ! ${ecritureBalance().join(" ").replace(/\+/g, "plus").replace("=", "égale")}. Des nénuphars sortent de l'eau : va voir le roi des grenouilles !`);
  return annoncerPassage(`${l.join(" et ")}, ça fait ${nombrePoids(n)} ! Le monte-charge marche : monte dessus, il t'emmène à la tour !`);
}
// là-haut : la cloche sonne ; le nombre suivant attend en bas, quand on est redescendu
function sonnerCloche(region){ POIDS.dong = performance.now(); if (typeof jouerSon === "function") jouerSon("magie"); if (EPREUVES_POIDS[region].balance) return annoncerPassage("Coâ, coâ ! Le roi des grenouilles te salue : tu sais rendre les deux côtés égaux ! Pour une autre pesée, retourne toucher la balance."); return annoncerPassage("Dong ! On t'entend dans tout le jardin. Pour un autre nombre, redescends et touche la dalle !"); }
