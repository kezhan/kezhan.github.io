/* Académia : l'archipel des jeux (ticket D8). Les dix îles de l'accueil du site sont aussi des lieux d'Académia, en 3D : le héros
   y marche, son équipe le suit, et chaque jeu est un bâtiment où l'on entre. Les îles se suivent en rond, un pont de chaque côté.
   Deux façons d'y aller, toujours les deux : à pied (les ponts, la barque), ou tout de suite par la carte (js/passages.js).
   Une seule liste : les îles et leurs jeux viennent de ../jeux/monde.js, les titres et les modèles de ../ile-des-jeux/jeux.js, ce que
   dit la voix de ../univers/carte.js. Un jeu ajouté là-bas a son bâtiment ici. Sans ces fichiers (le jeu emballé seul), rien ne paraît.
   P().lieu = "archipel_<île>" (js/etat.js). La scène est celle du village (js/jeu/monde.js) ; le volume : js/jeu3d/archipel3d.js.
   En 2D, il n'y a pas d'île où marcher : la carte seule. */
const ILES = typeof MONDE === "object" && typeof ILE_DES_JEUX === "object" ? MONDE.ilots : [];
const lieuArchipel = id => "archipel_" + id;
const archipelDuLieu = lieu => typeof lieu === "string" && lieu.startsWith("archipel_") && ILES.some(i => i.id === lieu.slice(9)) ? lieu.slice(9) : null;
const ileDe = id => ILES.find(i => i.id === id) || null;
const ileDuJeu = d => ILES.find(i => i.jeux.includes(d)) || null;
const ficheJeu = d => ILE_DES_JEUX.jeux.find(j => j.dossier === d);
const titreJeu = d => (ficheJeu(d) || {titre: d}).titre;
const MODELES_PRETES = {"jeu-karate": "olympiades", "jeu-danse": "kiosque", "jeu-spectacle": "kiosque"};      // lent, until these games have a place of their own on the island (ile-des-jeux/outils/lieux.py)
const modeleJeu = d => { const j = ficheJeu(d) || {}; return MONDE.lieux[d] || (j.lieu && j.lieu !== "?" ? j.lieu : MODELES_PRETES[d] || "ecole"); };
const motJeu = d => typeof UNIVERS === "object" && UNIVERS.lieux[d] ? UNIVERS.lieux[d][1] : "";
const voisine = (id, sens) => { const k = ILES.findIndex(i => i.id === id); return ILES[(k + sens + ILES.length) % ILES.length]; };
// an island is walked only where it is seen in volume
const archipelPossible = () => ILES.length > 0 && typeof VUE === "object" && VUE.possible && VUE.prete;

/* the map, in tiles. RANGS: how many buildings on each row, from the front one; the simplest games stand near the landing stage */
const ARCHIPEL = {
  taille: [48, 44], centre: [24, 20.5], rayons: [21.5, 17.5], pont: 20, quai: [23, 24], rangees: [29.5, 19, 8.5], pas: 10,
  rangs: {5: [2, 1, 2], 6: [2, 2, 2], 7: [2, 3, 2], 8: [3, 2, 3], 9: [3, 3, 3], 10: [3, 4, 3], 11: [4, 3, 4]}
};
// 0 in the middle of the island, 1 where the grass ends
const bordIle = (x, y) => { const [a, b] = ARCHIPEL.centre, [r, s] = ARCHIPEL.rayons; return Math.pow(Math.pow(Math.abs(x - a) / r, 3.4) + Math.pow(Math.abs(y - b) / s, 3.4), 1 / 3.4); };
function placesJeux(id){
  const l = ileDe(id).jeux, r = ARCHIPEL.rangs[l.length] || ARCHIPEL.rangs[11], places = []; let k = 0;
  r.forEach((n, i) => { const x = Array.from({length: n}, (_, j) => (j - (n - 1) / 2) * ARCHIPEL.pas).sort((a, b) => Math.abs(a) - Math.abs(b) || a - b);      // the first ones by the middle street
    for (let j = 0; j < n && k < l.length; j++, k++) places.push({jeu: l[k], x: ARCHIPEL.centre[0] + x[j], z: ARCHIPEL.rangees[i]}); });
  return places;
}
function construireCarteArchipel(id){
  taillerCarte(ARCHIPEL.taille);
  const grille = v => Array.from({length: HAUT}, () => Array(LARG).fill(v)), sol = grille("herbe"), bloque = grille(true), herbe = grille(null), maison = grille(null), portes = [], [cx] = ARCHIPEL.centre;
  for (let y = 0; y < HAUT; y++) for (let x = 0; x < LARG; x++) if (bordIle(x + .5, y + .5) < .97) bloque[y][x] = false;
  const p = ARCHIPEL.pont; [p, p + 1].forEach(y => { for (let x = 0; x < LARG; x++) if (x < 8 || x > LARG - 9) bloque[y][x] = false; portes.push({x: 0, y, region: "pont_g"}, {x: LARG - 1, y, region: "pont_d"}); });
  ARCHIPEL.quai.forEach(x => { for (let y = 34; y < HAUT; y++) bloque[y][x] = false; portes.push({x, y: HAUT - 1, region: "barque"}); });
  const batiments = placesJeux(id).map(b => {
    const x0 = Math.round(b.x - 3), y0 = Math.floor(b.z - 2);      // six tiles wide, five deep; one goes in by the two tiles in front
    for (let y = y0; y < y0 + 5; y++) for (let x = x0; x < x0 + 6; x++) { bloque[y][x] = true; maison[y][x] = b.jeu; }
    const devant = [x0 + 2, x0 + 3].map(x => ({x, y: y0 + 5})); devant.forEach(d => { portes.push({...d, region: b.jeu}); });
    return {...b, x0, y0, w: 6, h: 5, devant};
  });
  const pnj = [{x: 26, y: 36, cle: "passeur", nom: "Le passeur", dir: 0, dit: []}].filter(n => !bloque[n.y][n.x]); pnj.forEach(n => { bloque[n.y][n.x] = true; });
  return {sol, bloque, herbe, maison, portes, pnj, etiquettes: [], elements: [], choses: [], batiments, depart: {x: cx - 1, y: 35}, archipel: id, grand: true};
}
function dessinerArchipel(scene, carte){ scene.villageHD = {etiquettes: {}, maisons: [], ecrans: [], touffes: {}, lumieres: [], enseignes: {}, carte}; }      // in volume only

// ---- the two ways: on foot, or at once
function allerIle(id, par){
  const p = P(), m = JEU.scene.getScene("monde"); if (!p || !ileDe(id) || !archipelPossible()) return false;
  if (m && m.case && !m.interieur) garderPosition(p, m.lieu, m.case);
  const y = ARCHIPEL.pont, [L] = ARCHIPEL.taille;
  if (p.positions) delete p.positions[lieuArchipel(id)];
  if (par === "gauche") garderPosition(p, lieuArchipel(id), {x: 2, y}); else if (par === "droite") garderPosition(p, lieuArchipel(id), {x: L - 3, y});
  if (typeof noterJournal === "function") noterJournal("archipel", {i: id, par: par || "carte"});
  if (VUE.mode !== "3d") VUE.changer();
  franchirPorte(lieuArchipel(id)); return true;
}
// in front of a building of its island: where the child is when he comes back from the game
function poserDevant(d){ const i = ileDuJeu(d), p = P(); if (!i || !p) return; const b = (construireCarteArchipel(i.id), placesJeux(i.id)).find(q => q.jeu === d); garderPosition(p, lieuArchipel(i.id), {x: Math.round(b.x - 3) + 2, y: Math.floor(b.z - 2) + 5}); }

class ArchipelVillage {      // the same questions as a room's things (js/jeu/interieur_maison.js): touche, arrive, porte, maj
  constructor(scene){ this.s = scene; this.choses = []; this.centre = {x: 0, y: 0}; this.vise = null; }
  maj(){}
  ouverte(){ return true; }
  batiment(x, y){ return this.s.carte.batiments.find(b => x >= b.x0 && x < b.x0 + b.w && y >= b.y0 && y < b.y0 + b.h) || null; }
  touche(wx, wy){
    const s = this.s, b = this.batiment(Math.floor(wx / CASE), Math.floor(wy / CASE)); this.vise = null; if (!b) return false;
    const d = b.devant.reduce((a, c) => s.dist(c) < s.dist(a) ? c : a); s.marquer(d.x, d.y); direIci(titreJeu(b.jeu));
    if (s.case.x === d.x && s.case.y === d.y) { this.entrer(b.jeu); return true; }
    s.allerVers(d.x, d.y); this.vise = b.jeu; return true;
  }
  arrive(){ const j = this.vise; this.vise = null; if (j) { const b = this.s.carte.batiments.find(q => q.jeu === j); if (b.devant.some(d => d.x === this.s.case.x && d.y === this.s.case.y)) { this.entrer(j); return true; } } return this.contre(); }
  // with the arrows: right in front of a building, facing it
  contre(){ const s = this.s; if (s.dir !== "haut") return false; const b = this.batiment(s.case.x, s.case.y - 1); if (!b || !b.devant.some(d => d.x === s.case.x && d.y === s.case.y)) return false; this.entrer(b.jeu); return true; }
  entrer(jeu){ const s = this.s; s.dir = "haut"; reposHumain(s.heros, "haut"); garderPosition(P(), s.lieu, s.case); passer(jeu, "pied"); }
  porte(quoi){
    const id = this.s.archipel;
    if (quoi === "pont_g") return allerIle(voisine(id, -1).id, "droite");
    if (quoi === "pont_d") return allerIle(voisine(id, 1).id, "gauche");
    if (quoi === "barque") return this.s.parler(this.s.pnj[0]);
    if (this.s.dir === "haut" || this.vise === quoi) { this.vise = null; return this.entrer(quoi); }      // walked past, not toward it: nothing opens
  }
}
const direIci = t => bulleVillage("sage", "", t);

class HistoireArchipel extends HistoireMaison {
  parole(cle, texte, langue, note){ return bulleVillage(cle, "", texte, langue, note); }
  accueillir(){
    const i = ileDe(this.s.archipel), petit = P().age <= 5, neuf = !histoireDe().archipel; if (neuf) noterHistoire("archipel");
    return direIci(`${i.nom} ! ` + (!neuf ? "" : petit ? "Touche une maison pour y jouer. Les ponts mènent aux autres îles !" : "Chaque maison est un jeu : touche-la, et ton héros y va. Les ponts mènent aux autres îles. Pour aller plus vite, touche la carte, en haut."));
  }
  lignes(){
    const choix = [{texte: "🗺️ La carte des îles", dit: "Touche la carte pour choisir une île,", action: () => ouvrirPassages()}, {texte: "🏠 Le village", dit: "ou le village pour rentrer.", action: () => franchirPorte("village")}];
    return {lignes: ["Ma barque va partout. Où veux-tu aller ?"], choix};
  }
  // the first game of the island not opened yet, nearest first
  cibleGuide(){
    const s = this.s, b = s.carte.batiments.slice().sort((a, c) => s.dist(a.devant[0]) - s.dist(c.devant[0]))[0], x = (b.x0 + b.w / 2) * CASE, y = (b.y0 + b.h) * CASE;
    return {x, y: y - 8, haut: y - 40, dit: `Touche ${titreJeu(b.jeu)} pour y jouer !`};
  }
}
