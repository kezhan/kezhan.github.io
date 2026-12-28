/* Académia : le robot de l'Observatoire, une épreuve à programmer (ticket D6 ; robot: true dans EPREUVES_POIDS, epreuve_poids.js).
   L'enfant écrit une suite de commandes (tourne à gauche, avance, tourne à droite), puis touche Départ : le robot les suit, une par une, sur le champ de Lune.
   Un cratère, le bord, un cristal manqué : il revient au départ, le programme reste, et l'on voit la commande où il s'est arrêté. On corrige, comme les programmeurs.
   Aux derniers niveaux, le programme se répète tout seul : une boucle.
   POIDS.p : {W, H, x, y, d (0 à droite, 1 au fond, 2 à gauche, 3 devant), bx, by (le cristal), trous, etoiles, max (commandes au plus), fois, mini, prog, run, echec, arrive}.
   Le volume, qui fait avancer le robot puis appelle finirRobot : js/jeu3d/batiment_robot.js. */
const NIVEAUX_ROBOT = [
  {W: 5, H: 2, tours: [0, 0], mini: [2, 4], max: 5, fois: 1, trous: 0, etoiles: 0},      // tout droit
  {W: 5, H: 3, tours: [1, 1], mini: [3, 6], max: 7, fois: 1, trous: 0, etoiles: 0},      // un virage
  {W: 6, H: 3, tours: [1, 3], mini: [5, 8], max: 10, fois: 1, trous: 0, etoiles: 0, tourne: true},      // il ne regarde pas toujours vers la droite
  {W: 7, H: 3, tours: [2, 5], mini: [6, 10], max: 12, fois: 1, trous: 4, etoiles: 0},      // contourner les cratères
  {W: 8, H: 4, tours: [2, 6], mini: [7, 11], max: 12, fois: 1, trous: 4, etoiles: 1},      // et ramasser une étoile
  {W: 8, H: 4, tours: [1, 9], mini: [3, 4], max: 5, fois: 2, trous: 3, etoiles: 0},      // le programme se répète
  {W: 9, H: 4, tours: [1, 9], mini: [3, 4], max: 5, fois: 3, trous: 4, etoiles: 0}];
const PAS_X = [1, 0, -1, 0], PAS_Y = [0, 1, 0, -1], COMMANDES_ROBOT = "GAD", surCase = (l, x, y) => l.findIndex(q => q[0] === x && q[1] === y);
// le chemin d'un programme : ses étapes, et comment il finit (cristal, trou, bord, fin, etoile : il est au cristal sans l'étoile)
function deroulerRobot(p, prog){
  let {x, y, d} = p; const pas = [{x, y, d, c: -1}], vus = new Set(); let issue = "fin";
  tout: for (let k = 0; k < p.fois; k++) for (let c = 0; c < prog.length; c++) {
    if (prog[c] === "G") d++; else if (prog[c] === "D") d--; else { const q = ((d % 4) + 4) % 4; x += PAS_X[q]; y += PAS_Y[q]; } pas.push({x, y, d, c, k});
    if (x < 0 || y < 0 || x >= p.W || y >= p.H) { issue = "bord"; break tout; } if (surCase(p.trous, x, y) >= 0) { issue = "trou"; break tout; }
    const e = surCase(p.etoiles, x, y); if (e >= 0) vus.add(e); if (x === p.bx && y === p.by && vus.size === p.etoiles.length) { issue = "cristal"; break tout; }
  }
  if (issue === "fin" && x === p.bx && y === p.by) issue = "etoile"; return {pas, issue};
}
// le plus court programme, ou null : tous les chemins s'il se lit une fois, tous les petits programmes s'il se répète
function solutionRobot(p){
  if (p.fois > 1) { let l = [""]; for (let n = 1; n <= p.max; n++) { l = l.flatMap(t => [...COMMANDES_ROBOT].map(c => t + c)); for (const t of l) if (deroulerRobot(p, t).issue === "cristal") return [...t]; } return null; }
  const vu = new Set(), file = [[p.x, p.y, p.d, 0, ""]], plein = (1 << p.etoiles.length) - 1;
  for (let i = 0; i < file.length; i++) {
    const [x, y, d, m, t] = file[i], cle = [x, y, d, m].join(); if (vu.has(cle)) continue; vu.add(cle); if (x === p.bx && y === p.by && m === plein) return [...t];
    const X = x + PAS_X[d], Y = y + PAS_Y[d]; if (X >= 0 && Y >= 0 && X < p.W && Y < p.H && surCase(p.trous, X, Y) < 0) { const e = surCase(p.etoiles, X, Y); file.push([X, Y, d, e < 0 ? m : m | 1 << e, t + "A"]); } file.push([x, y, (d + 1) % 4, m, t + "G"], [x, y, (d + 3) % 4, m, t + "D"]);
  }
  return null;
}
function tirerRobot(niv, hasard = Math.random){
  const N = NIVEAUX_ROBOT[niv], R = (a, b) => a + Math.floor(hasard() * (b - a + 1)), entre = (v, [a, b]) => v >= a && v <= b, fini = p => ({but: 0, l: [0, 1, 2, 3, 4], p: Object.assign(p, {prog: [], run: null, echec: null, arrive: false})});
  for (let essai = 0; essai < 3000; essai++) {
    const pris = [], place = () => { for (;;) { const q = [R(0, N.W - 1), R(0, N.H - 1)]; if (surCase(pris, ...q) < 0) { pris.push(q); return q; } } }, d = N.tourne || N.fois > 1 ? R(0, 3) : 0;
    const a = [N.tourne || N.fois > 1 ? R(0, N.W - 1) : 0, R(0, N.H - 1)]; pris.push(a); const b = place(), p = {W: N.W, H: N.H, x: a[0], y: a[1], d, bx: b[0], by: b[1], etoiles: Array.from({length: N.etoiles}, place), trous: [], max: N.max, fois: N.fois};
    if (Math.abs(b[0] - a[0]) + Math.abs(b[1] - a[1]) < 2) continue; for (let k = 0; k < N.trous; k++) p.trous.push(place());
    if (N.fois > 1) { const u = solutionRobot({...p, fois: 1}); if (!u || u.length <= N.max) continue; }      // sans la boucle, le programme serait trop long
    const s = solutionRobot(p); if (!s || !entre(s.length, N.mini) || !entre(s.filter(c => c !== "A").length, N.tours)) continue;
    if (N.trous && N.fois === 1 && solutionRobot({...p, trous: []}).length >= s.length) continue;      // les cratères comptent
    p.mini = s.length; return fini(p);
  }
  return fini({W: 5, H: 2, x: 0, y: 0, d: 0, bx: 3, by: 0, trous: [], etoiles: [], max: 5, fois: 1, mini: 3});
}
const DITES_ROBOT = {G: "Tourne à gauche", A: "Avance", D: "Tourne à droite"};
const direRobot = juste => { const p = POIDS.p; return juste ? "Le robot a trouvé le cristal ! La soucoupe est prête : monte dessus !" : (p.etoiles.length ? "Le robot doit passer par l'étoile, puis aller au cristal. " : "Mène le robot jusqu'au cristal ! ") + (p.trous.length ? "Attention aux cratères ! " : "") + "Donne-lui ses commandes, puis touche Départ." + (p.fois > 1 ? ` Il répète tout le programme ${p.fois} fois.` : ""); };
function bougerRobot(region, i){
  const s = suiviPoids(region), p = POIDS.p, son = n => { if (typeof jouerSon === "function") jouerSon(n); }; if (s.juste || p.run) return;
  POIDS.touche = {i, t: performance.now()}; p.echec = null;
  if (i === 4) {
    if (!p.prog.length) { son("bouton"); return annoncerPassage("Le programme est vide. Donne des commandes au robot : avance, tourne à gauche, tourne à droite !"); }
    POIDS.coups++; son("magie"); p.run = {...deroulerRobot(p, p.prog), t: 0}; return annoncerPassage("C'est parti !" + (p.fois > 1 ? ` Le robot lit le programme ${p.fois} fois.` : " Le robot suit le programme."));
  }
  if (i === 3) { son("bouton"); if (!p.prog.length) return annoncerPassage("Il n'y a rien à effacer : le programme est vide."); const c = p.prog.pop(); return annoncerPassage(`Effacé : ${DITES_ROBOT[c].toLowerCase()}.`); }
  if (p.prog.length >= p.max) { son("bouton"); return annoncerPassage(`Le programme est plein : ${p.max} commandes au plus ! Touche Départ, ou efface.`); }
  p.prog.push(COMMANDES_ROBOT[i]); son("coup"); return annoncerPassage(DITES_ROBOT[COMMANDES_ROBOT[i]] + ".");
}
// le robot s'est arrêté : le cristal, ou une commande à changer
function finirRobot(region){
  const s = suiviPoids(region), p = POIDS.p, r = p.run; if (!r) return; p.run = null; const der = r.pas[r.pas.length - 1], n = der.c + 1;
  if (r.issue !== "cristal") {
    p.echec = {c: r.issue === "fin" || r.issue === "etoile" ? -1 : der.c, quoi: r.issue}; if (typeof jouerSon === "function") jouerSon("bouton"); const tour = p.fois > 1 && der.k ? ` au tour ${der.k + 1}` : "";
    return annoncerPassage((r.issue === "trou" ? `Oups ! À la commande ${n}${tour}, le robot tombe dans un cratère.` : r.issue === "bord" ? `Oups ! À la commande ${n}${tour}, le robot sort du champ.` : r.issue === "etoile" ? "Le robot est au cristal, mais il n'a pas ramassé l'étoile !" : "Le programme est fini, et le robot n'est pas encore au cristal.") + " Il revient au départ : change son programme, et essaie encore !");
  }
  p.arrive = true; s.n++; s.juste = true; s.suite = POIDS.coups <= 1 && p.prog.length <= p.mini + 2 ? s.suite + 1 : POIDS.coups > 4 ? Math.min(0, s.suite) - 1 : 0; gagnerPoids(region, s);
  return annoncerPassage((POIDS.coups > 1 ? `Bravo ! Tu as corrigé ton programme, et ça marche !` : `Bravo ! ${p.prog.length} commande${p.prog.length > 1 ? "s" : ""}, et le robot est au cristal !`) + " La soucoupe est prête : monte dessus !");
}
