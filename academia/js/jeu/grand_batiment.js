/* Académia : les grands bâtiments, quand le village est vu en 3D (ticket D6). La porte d'une maison ouvre alors sur quatre
   salles en volume qui montent l'une derrière l'autre, au lieu d'une seule pièce plate :
     le hall (les quatre choses de la maison, la porte du chef), la salle du pont (un bassin, deux coffres sur les côtés),
     la salle haute (deux leviers), puis la salle du trésor (le grand coffre et le gong).
   C'est la même scène que le village (js/jeu/monde.js) et la même grille de cases : on y marche pareil. En plus, chaque case
   a une hauteur (hauteurCase) et des passages sont fermés : la porte, le pont, l'escalier, la grille. Un passage s'ouvre
   quand l'enfant répond juste aux questions de la maison, à son niveau (js/maison_chose.js, questionChose).
   Ce qui est gagné reste gagné : P().maisons.grands[région] = {tour, p: {passage: bonnes réponses}, prix}. Le grand coffre
   donne une ceinture (une couleur par tour) ; le gong, si l'enfant le veut, referme les passages pour un tour plus long.
   Le volume lui-même : js/jeu3d/batiment3d.js. En 2D, la maison garde sa pièce (js/jeu/carte_maison.js). */
const GRANDS = {
  dojo: {notions: {
    porte: ["denombrer_10", "add_10", "add_20", "add_100"], coffre_g: ["doubles_moities", "partage", "fractions_parts"], coffre_d: ["complements_10", "tables_2_5_10", "tables_toutes"],
    pont: ["complements_10", "add_10", "add_20", "add_100"], escalier: ["comparer_quantites", "comparer_20", "comparer_100", "ranger_10000"],
    levier_g: ["doubles_moities", "tables_2_5_10", "tables_toutes"], levier_d: ["partage", "fractions_parts", "fraction_quantite"], tresor: []}}
};
// the building, in tiles of the grid; the floor of a row: its height in units (one unit = one tile)
const GB = {x: 13, y: 0, w: 18, h: 32, H2: 2, H4: 4,
  murs: [24, 5],                                                        // the inner walls (rows), each with its opening
  marches: [{y0: 21, y1: 24, h0: 0, h1: 2}, {y0: 9, y1: 12, h0: 2, h1: 4}],   // two stairs, x from 20 to 24
  pont: {x: 21, w: 2, y0: 15, y1: 19}};
const PASSAGES_3D = [
  {id: "porte", nom: "la grande porte", x: 21, y: 24, w: 2, h: 1, devant: [21, 25], besoin: 1, ferme: true, dit: "La porte est fermée. Réponds juste, et elle s'ouvre !", fait: "La porte s'ouvre !"},
  {id: "coffre_g", nom: "le petit coffre", x: 15, y: 22, w: 1, h: 1, devant: [16, 22], besoin: 1, prix: 2, dit: "Un petit coffre ! Réponds juste pour l'ouvrir.", fait: "Le coffre s'ouvre !"},
  {id: "coffre_d", nom: "le petit coffre", x: 28, y: 22, w: 1, h: 1, devant: [27, 22], besoin: 1, prix: 2, dit: "Encore un coffre ! Réponds juste pour l'ouvrir.", fait: "Le coffre s'ouvre !"},
  {id: "pont", nom: "le pont", x: 21, y: 15, w: 2, h: 4, devant: [21, 19], besoin: 2, ferme: true, dit: "Le pont n'a plus de planches. Chaque bonne réponse en pose !", encore: "Des planches sont posées ! Encore une réponse.", fait: "Le pont est entier, tu peux passer !"},
  {id: "escalier", nom: "l'escalier", x: 20, y: 9, w: 4, h: 3, devant: [21, 12], besoin: 2, ferme: true, dit: "Les marches sont rentrées dans le sol. Chaque bonne réponse les fait monter !", encore: "Les marches montent ! Encore une réponse.", fait: "L'escalier est monté !"},
  {id: "levier_g", nom: "le levier de gauche", x: 15, y: 9, w: 1, h: 1, devant: [16, 9], besoin: 1, dit: "Un levier ! Réponds juste pour l'abaisser.", fait: "Clac ! Le levier est baissé."},
  {id: "levier_d", nom: "le levier de droite", x: 28, y: 9, w: 1, h: 1, devant: [27, 9], besoin: 1, dit: "Un levier ! Réponds juste pour l'abaisser.", fait: "Clac ! Le levier est baissé."},
  {id: "grille", nom: "la grille", x: 21, y: 5, w: 2, h: 1, devant: [21, 6], ferme: true, apres: ["levier_g", "levier_d"], dit: "Deux leviers tiennent la grille, un de chaque côté de la salle."},
  {id: "tresor", nom: "le grand coffre", x: 21, y: 2, w: 2, h: 1, devant: [21, 3], besoin: 1, prix: 5, dit: "Le grand coffre du trésor ! Une dernière question.", fait: "Le trésor est à toi !"},
  {id: "gong", nom: "le gong", x: 26, y: 2, w: 2, h: 1, devant: [26, 3], gong: true}
];
const CEINTURES = [["blanche", "#F7F3EA"], ["jaune", "#F7CE46"], ["orange", "#F08A3C"], ["verte", "#4CB46A"], ["bleue", "#3F7FE0"], ["marron", "#7A4A2C"], ["noire", "#2B2733"]];

// a house has its great building only where it is seen in volume
const grandOuvert = region => !!GRANDS[region] && typeof VUE === "object" && VUE.mode === "3d" && VUE.possible && !VUE.panne;
function grandDe(region){
  const m = maisonsDe(); if (!m.grands || typeof m.grands !== "object") m.grands = {};
  return m.grands[region] = m.grands[region] || {tour: 0, p: {}};
}
function reparerGrands(lu){
  const objet = v => !!v && typeof v === "object" && !Array.isArray(v), r = {}; if (!objet(lu)) return r;
  for (const [k, g] of Object.entries(lu)) if (GRANDS[k] && objet(g)) {
    const p = {}; if (objet(g.p)) for (const [i, n] of Object.entries(g.p)) if (PASSAGES_3D.some(q => q.id === i) && Number(n) > 0) p[i] = Math.min(9, Math.floor(Number(n)));
    r[k] = {tour: Math.max(0, Math.min(99, Math.floor(Number(g.tour) || 0))), p};
  }
  return r;
}
// a longer way each time the gong is struck: one more answer for the bridge and the stairs, up to four
const besoinPassage = (q, region) => (q.besoin || 0) + (q.besoin > 1 ? Math.min(2, grandDe(region).tour) : 0);
const partPassage = (q, region) => q.apres ? q.apres.filter(i => passageOuvert(passage(i), region)).length / q.apres.length : q.gong ? 1 : Math.min(1, (grandDe(region).p[q.id] || 0) / besoinPassage(q, region));
const passageOuvert = (q, region) => partPassage(q, region) >= 1;
const passage = id => PASSAGES_3D.find(q => q.id === id);
const ceintures = region => { const g = grandDe(region); return g.tour + (passageOuvert(passage("tresor"), region) ? 1 : 0); };

// the height of the ground at a point of the map, in tiles; between two steps, the slope of the stairs
function hauteurCase(x, y){
  if (x >= 20 && x < 24) for (const m of GB.marches) if (y >= m.y0 && y < m.y1) return m.h0 + (m.h1 - m.h0) * Math.min(1, (m.y1 - y) / (m.y1 - m.y0) + .04);
  return y >= 24 ? 0 : y >= 12 ? GB.H2 : GB.H4;
}

function construireGrandeCarte(region){
  const M = MAISONS[region], grille = v => Array.from({length: HAUT}, () => Array(LARG).fill(v));
  const sol = grille("dehors"), bloque = grille(true), herbe = grille(null), maison = grille(null), portes = [];
  const libre = (x0, x1, y0, y1) => { for (let y = y0; y <= y1; y++) for (let x = x0; x <= x1; x++) { sol[y][x] = "plancher"; bloque[y][x] = false; } };
  libre(14, 29, 25, 30); libre(21, 22, 31, 31);                          // the hall, the doormat
  libre(20, 23, 21, 23); libre(14, 18, 21, 23); libre(25, 29, 21, 23);   // the first stairs, a balcony on each side
  libre(14, 29, 19, 20); libre(14, 29, 12, 14);                          // the two banks of the pool
  libre(14, 18, 9, 10); libre(25, 29, 9, 10); libre(14, 29, 6, 8);       // the high room
  libre(14, 29, 1, 4);                                                   // the treasure
  [[14, 20], [29, 20], [14, 12], [29, 12], [18, 12], [25, 12], [14, 6], [29, 6], [18, 6], [25, 6], [14, 1], [29, 1], [14, 30], [29, 30], [29, 25]].forEach(([x, y]) => { bloque[y][x] = true; });   // what stands on the floor (js/jeu3d/batiment3d.js)
  [21, 22].forEach(x => portes.push({x, y: 31, region: "sortie"}));
  const porteChef = {x: 26, y: 23, w: 2, h: 2}; [26, 27].forEach(x => { maison[24][x] = "chef"; portes.push({x, y: 25, region: "chef"}); });
  const choses = M.choses.map((c, i) => { const [x, y] = [[15, 25], [18, 25], [15, 28], [27, 28]][i]; bloque[y][x] = bloque[y][x + 1] = true; return {...c, region, x, y, w: 2, h: 1, devant: {x, y: y + 1}}; });
  const carte = {sol, bloque, herbe, maison, portes, pnj: [], etiquettes: [], elements: [], depart: {x: 21, y: 30}, interieur: region, salle: {x: GB.x, y: GB.y, w: GB.w, h: GB.h, mur: 0}, choses, porteChef, grand: true};
  poserPassages(carte);
  return carte;
}
// the tiles of each passage, as the game stands
function poserPassages(carte){
  PASSAGES_3D.forEach(q => { const o = q.ferme && passageOuvert(q, carte.interieur); for (let y = q.y; y < q.y + q.h; y++) for (let x = q.x; x < q.x + q.w; x++) { carte.bloque[y][x] = !o; if (q.ferme) carte.sol[y][x] = "plancher"; } });
}

/* ---------- a passage touched: the question over the room, then the passage opens before the child ---------- */
if (!ECRANS.includes("passage")) ECRANS.push("passage");
const PASSAGE = {q: null, region: null, occupe: false};
function direSalle(texte){ ecrireIcones($("bullePassage"), affiche(texte)); return dire(texte); }
function annoncerPassage(texte){ return bulleVillage("sage", "", texte); }
// the passage waited for next, for the star that floats over it and for the guide
function passageSuivant(region){ return ["porte", "pont", "escalier", "levier_g", "levier_d", "tresor"].map(passage).find(q => !passageOuvert(q, region)) || null; }

function toucherPassage(q, region){
  if (q.gong) return toucherGong(region);
  if (passageOuvert(q, region)) return q.id === "tresor" ? annoncerPassage("Le grand coffre est vide : le trésor est déjà à toi. Le gong commence un nouveau tour !") : null;
  if (q.apres) return annoncerPassage(q.dit);
  return ouvrirPassage(q, region);
}
async function ouvrirPassage(q, region){
  if (PASSAGE.occupe) return;
  const m = JEU.scene.getScene("monde"), panneau = $("panneauPassage"), g = grandDe(region), c = {region, id: q.id, nom: q.nom, notions: GRANDS[region].notions[q.id] || []};
  PASSAGE.q = q; PASSAGE.region = region; PASSAGE.occupe = true; PASSAGE.quitte = false;
  montrer("passage"); $("passageTitre").textContent = majuscule(q.nom);
  try {
    await direSalle(q.dit);
    while (!PASSAGE.quitte && !passageOuvert(q, region)) {
      const e = questionChose(c); if (!e) { direSalle("Pas de question pour l'instant : reviens dans un moment !"); break; }
      const r = await Promise.race([poserQuestion(panneau, e, {titre: majuscule(q.nom), jokers: false}), new Promise(ok => { PASSAGE.sortir = () => ok(null); })]);
      if (!r) break;
      noter(e, r.juste); panneau.classList.add("cache");
      if (!r.juste) { await apresPassage("Presque ! Rien n'est perdu : voici une autre question."); continue; }
      g.p[q.id] = (g.p[q.id] || 0) + 1;
      const ouvert = passageOuvert(q, region); if (ouvert) { P().etincelles += q.prix || 1; if (typeof noterJournal === "function") noterJournal("passage", {m: region, c: q.id, n: g.tour}); }
      sauver(); if (m && m.carte && m.carte.grand) poserPassages(m.carte);
      sfx.niveau(); if (typeof jouerSon === "function") jouerSon(ouvert ? "porte" : "scintille");
      if (!ouvert) await apresPassage(q.encore || "Bravo ! Encore une réponse.");
    }
  } finally {
    PASSAGE.occupe = false; PASSAGE.sortir = null; panneau.classList.add("cache"); panneau.innerHTML = ""; window.__calme = performance.now() + 250;
    if (ecranCourant === "passage") montrer("monde");
    majBarre();
  }
  if (!passageOuvert(q, region)) return;
  if (m && m.maison && m.maison.maj) m.maison.maj();
  if (q.id === "tresor") { const n = ceintures(region), k = CEINTURES[Math.min(n, 7) - 1][0]; return annoncerPassage(`${q.fait} Cinq étincelles, et la ceinture ${k} accrochée au mur !`); }
  return annoncerPassage(q.fait + (q.id.startsWith("levier") && passageOuvert(passage("grille"), region) ? " La grille se lève !" : ""));
}
const apresPassage = t => new Promise(ok => apresRedit(() => Promise.resolve(direSalle(t)).then(ok, ok)));
function fermerPassage(){ PASSAGE.quitte = true; taire(); if (PASSAGE.sortir) PASSAGE.sortir(); else montrer("monde"); }
if ($("btnFermerPassage")) $("btnFermerPassage").onclick = () => { sfx.tap(); fermerPassage(); };

// the gong: only once the treasure is won, and only if the child wants it
function toucherGong(region){
  if (typeof jouerSon === "function") jouerSon("scintille");
  if (!passageOuvert(passage("tresor"), region)) return annoncerPassage("Dong ! Le gong attend que tu ouvres le grand coffre.");
  const nom = regionDe(region).nom;
  return dialogue(nom, "sage", ["Tu as tout ouvert ! Veux-tu un nouveau tour, un peu plus long, pour une autre ceinture ?"], [
    {texte: "🥋 Nouveau tour", dit: "Touche Nouveau tour pour recommencer,", action: () => { const g = grandDe(region); g.tour++; g.p = {}; sauver(); const p = P(); if (p.positions) delete p.positions[lieuMaison(region)]; franchirPorte(lieuMaison(region)); }},
    {texte: "↩️ Pas maintenant", dit: "ou Pas maintenant pour te promener.", action: () => {}}], {quitter: true});
}
