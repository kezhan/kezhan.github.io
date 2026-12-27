/* Académia : l'épreuve des poids, devant le Dojo (ticket D6). Une dalle demande un nombre ; l'enfant y pose des poids, un par un. Quand la somme
   est juste, le monte-charge marche : il s'y tient, la plate-forme monte à la tour, et là-haut une cloche donne le nombre suivant.
   Rien n'est fermé pour autant : l'épreuve est à côté du chemin. On enlève un poids en touchant la dalle, ou sa place vide.
   Le niveau suit l'enfant : il part de son âge, monte après deux nombres faits sans tâtonner, redescend après deux longs essais.
   Gardé : P().maisons.grands[région].e = {niv, n (nombres trouvés), suite, juste}. Le volume : js/jeu3d/batiment_monte.js. Les lieux sont en cases :
   haut, la tour ; monte, la plate-forme ; dalle ; places, un poids chacune ; pres, d'où l'on touche sans marcher ; vue, ce que l'on regarde alors ; cloche ; pris, ce qui barre. */
const EPREUVES_POIDS = {dojo: {haut: [12, 17, 43, 45], monte: [17, 19, 43, 45], h: 2.4, dalle: [15, 46], devantDalle: [14, 48], places: [[9, 46], [10, 46], [11, 46], [12, 46], [13, 46]], pres: [9, 19, 47, 49], vue: [13.1], cloche: [12, 43, 1, 2], devantCloche: [13, 44],
  pris: [...[11, 12, 13, 14, 15, 16].flatMap(x => [[x, 42], [x, 45]]), [11, 43], [11, 44], [12, 43], [12, 44], [9, 46], [10, 46], [11, 46], [12, 46], [13, 46], [15, 46], [16, 46]]}};
// [le plus grand nombre demandé, combien de poids, en combien de poids la réponse se fait, le pas]
const NIVEAUX_POIDS = [[5, 3, 2, 1], [10, 4, 2, 1], [20, 5, 3, 1], [50, 5, 3, 1], [100, 5, 3, 1], [1000, 5, 3, 10], [10, 5, 3, .1]];
const POIDS = {region: null, but: 0, l: [], coups: 0, h: 0, vers: 0, attend: null};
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
function nouveauPoids(region){ const s = suiviPoids(region), t = tirerPoids(s.niv); s.juste = false; Object.assign(POIDS, {region, but: t.but, coups: 0, vers: 0, l: t.l.map((v, i) => ({v, i, sur: false, rang: 0}))}); }
// en entrant : un nombre neuf ; si le monte-charge marchait déjà, il marche encore (on peut être resté là-haut)
function preparerEpreuve(carte, region){
  const E = epreuveDe(region); if (!E) return; const s = suiviPoids(region), marche = s.juste; nouveauPoids(region);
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
  const c = E.cloche; if (juste && x >= c[0] && x < c[0] + c[2] && y >= c[1] && y < c[1] + c[3]) return {devant: E.devantCloche, dir: "gauche", agir: () => sonnerCloche(region)};
  if (!juste && (dansCases(E.haut, x, y) || dansCases(E.monte, x, y))) return {devant: E.devantDalle, agir: () => direPoids(region)};
  return null;
}
const direPoids = region => annoncerPassage(suiviPoids(region).juste ? "Le monte-charge marche : monte sur la plate-forme !" : `La dalle demande ${nombrePoids(POIDS.but)}. Touche des poids pour les poser dessus !`);
function toucherDalle(region){
  if (suiviPoids(region).juste) return dialogue("Le monte-charge", "sage", ["Le monte-charge marche ! Veux-tu un autre nombre ?"], [
    {texte: "🔢 Un autre nombre", dit: "Touche Un autre nombre,", action: () => { nombreSuivant(region); direPoids(region); }}, {texte: "🔔 Je monte à la tour", dit: "ou monte à la tour.", action: () => allerPlateforme()}], {quitter: true});
  const p = POIDS.l.filter(q => q.sur).sort((a, b) => b.rang - a.rang)[0]; return p ? bougerPoids(region, p) : direPoids(region);
}
const allerPlateforme = () => { const s = JEU.scene.getScene("monde"), E = epreuveDe(s.interieur); if (E) s.allerVers(E.haut[1] - 2, E.haut[2] + 1); };
function nombreSuivant(region){ nouveauPoids(region); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); }
function bougerPoids(region, p){
  const s = suiviPoids(region); if (s.juste) return; p.sur = !p.sur; p.rang = p.sur ? ++POIDS.coups : 0; if (!p.sur) POIDS.coups++;
  const n = sommePoids(), l = POIDS.l.filter(q => q.sur).sort((a, b) => a.rang - b.rang).map(q => nombrePoids(q.v)); if (typeof jouerSon === "function") jouerSon(p.sur ? "coup" : "bouton");
  if (n !== POIDS.but) return annoncerPassage(!l.length ? `La dalle est vide. Elle demande ${nombrePoids(POIDS.but)}.` : (l.length > 1 ? `${l.join(" et ")}, ça fait ${nombrePoids(n)}. ` : `${nombrePoids(n)}. `) + (n > POIDS.but ? "C'est trop lourd : enlève un poids !" : "Il en faut encore !"));
  const net = POIDS.coups <= l.length + 1; s.n++; s.juste = true; s.suite = net ? s.suite + 1 : POIDS.coups > l.length * 2 + 4 ? Math.min(0, s.suite) - 1 : 0;
  if (s.suite >= 2) { s.niv = Math.min(6, s.niv + 1); s.suite = 0; } else if (s.suite <= -2) { s.niv = Math.max(0, s.niv - 1); s.suite = 0; }
  P().etincelles++; if (typeof noterJournal === "function") noterJournal("poids", {m: region, n: s.niv, c: POIDS.coups}); barrerMonte(JEU.scene.getScene("monde").carte, region); sauver(); majBarre(); sfx.niveau();
  return annoncerPassage(`${l.join(" et ")}, ça fait ${nombrePoids(n)} ! Le monte-charge marche : monte dessus, il t'emmène à la tour !`);
}
// là-haut : la cloche sonne ; le nombre suivant attend en bas, quand on est redescendu
function sonnerCloche(region){ POIDS.dong = performance.now(); if (typeof jouerSon === "function") jouerSon("magie"); return annoncerPassage("Dong ! On t'entend dans tout le jardin. Pour un autre nombre, redescends et touche la dalle !"); }
