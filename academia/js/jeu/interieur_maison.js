/* Académia : l'intérieur d'une maison dans la scène du village (js/jeu/monde.js, quand la partie est dans une maison ;
   carte : js/jeu/carte_maison.js).
   1. Le dessin : la salle entière est une image (son mur du fond, son plancher, son paillasson), posée au milieu de la
      grille ; par-dessus, les quatre choses à toucher (triées par ligne comme les personnages) et la porte de la salle
      du chef, fermée dans sa brume violette ou ouverte sur sa lumière dorée. Dessins : outils/village/scripts/
      interieurs.py et interieurs_choses.py (à nous), dans assets/<qualité>/interieurs.
   2. InterieurMaison (aussi pour les choses d'un quartier du village, js/jeu/quartier_village.js) : une chose touchée, le héros va devant elle, et son écran s'ouvre (js/maison_chose.js) ; la
      lunette de l'Observatoire ouvre la coupole. Une petite étincelle flotte sur chaque chose qui en a une à donner
      aujourd'hui. Devant la porte du fond : la salle du chef (js/jeu/lanceur.js, porteDuChef) ; sur le paillasson :
      la sortie, devant la maison (sortirMaison).
   3. HistoireMaison : ce que la salle dit d'elle-même. À l'entrée, l'habitant d'une maison de langue salue dans sa
      langue (js/jeu/langues_habitants.js) ; sans habitant, la voix nomme la maison à la première visite. Les missions
      du jour tenues ici y sont annoncées. La main du guide montre une chose qui a encore son étincelle (une basse
      d'abord), la flèche se pose sur cette étincelle, qui flotte juste au-dessus du dessin (bordsDessin) ; près du
      haut de l'écran, sous la barre, elle se pose à côté de la chose, du côté du milieu de la salle.
   Ce que le village a et que la salle n'a pas (la place, le jardin, le marchand, la barque, les petites bêtes) est
   absent : lieuAbsent() répond à leur place (js/jeu/ile_village.js). */
const dossierInterieurs = () => `${DOSSIER_HD}/interieurs/`;
const IMAGES_INTERIEUR = ["porte_chef_fermee", "porte_chef_ouverte"];
// where a drawing stops inside its box, in fractions of it (haut: its top; gauche, droite: its sides), read once from
// its pixels; an image the browser will not read back counts as filling its box
const BORDS_DESSIN = new Map();
function bordsDessin(scene, cle){
  if (!BORDS_DESSIN.has(cle)) {
    let b = {haut: 0, gauche: 0, droite: 1};
    try {
      const n = 64, toile = document.createElement("canvas"); toile.width = toile.height = n;
      const ctx = toile.getContext("2d", {willReadFrequently: true}); ctx.drawImage(scene.textures.get(cle).getSourceImage(), 0, 0, n, n);
      const a = ctx.getImageData(0, 0, n, n).data;
      let haut = n, gauche = n, droite = -1;
      for (let y = 0; y < n; y++) for (let x = 0; x < n; x++) if (a[(y * n + x) * 4 + 3] > 40) { haut = Math.min(haut, y); gauche = Math.min(gauche, x); droite = Math.max(droite, x); }
      if (droite >= 0) b = {haut: haut / n, gauche: gauche / n, droite: (droite + 1) / n};
    } catch (e) {}
    BORDS_DESSIN.set(cle, b);
  }
  return BORDS_DESSIN.get(cle);
}

function chargerMaisonHD(load, region){
  const charger = (cle, fichier) => { if (!load.textureManager.exists(cle)) load.image(cle, dossierInterieurs() + fichier + ".webp"); };
  charger("mi_salle_" + region, "salle_" + region);
  IMAGES_INTERIEUR.forEach(n => charger("mi_" + n, n));
  MAISONS[region].choses.forEach(c => charger(`mi_chose_${region}_${c.id}`, `chose_${region}_${c.id}`));
  if (!load.textureManager.exists("ico_etincelle")) load.image("ico_etincelle", iconeSrc("etincelle"));
}
// the room in world units, and what the village's own code expects of a drawn place (scene.villageHD)
function dessinerMaisonHD(scene, carte){
  const S = carte.salle, rendu = {etiquettes: {}, maisons: [], ecrans: [], touffes: {}, lumieres: [], enseignes: {}, carte};
  scene.add.rectangle(0, 0, LARG * CASE, HAUT * CASE, 0x1D1640).setOrigin(0).setDepth(0);
  if (carte.grand) { scene.villageHD = rendu; return rendu; }   // in volume only (js/jeu3d/batiment3d.js)
  const cle = "mi_salle_" + carte.interieur;
  if (scene.textures.exists(cle)) {
    scene.textures.get(cle).setFilter(Phaser.Textures.FilterMode.LINEAR);
    scene.add.image(S.x * CASE, S.y * CASE, cle).setOrigin(0).setDisplaySize(S.w * CASE, S.h * CASE).setDepth(1);
    bandesSalle(scene, cle, S.x * CASE, S.y * CASE, S.w * CASE, S.h * CASE);
  }
  scene.villageHD = rendu;
  return rendu;
}
// above and below a room or a quarter held whole on an upright screen (the view is taller than the grid): bands of the
// colours of its drawing's very edge rows (their median, a doormat or a flower does not count; half a percent in, the
// same row in both qualities: a beam stays a beam), as if the wall and the floor went on, never the empty grid's dark
// nor the game's violet (js/jeu/quartier_village.js too)
function bandesSalle(scene, cle, x, y, w, h){
  const t = scene.textures, src = t.get(cle).getSourceImage(), bord = Math.max(1, Math.round(src.height * .005)), loin = 4 * HAUT * CASE;
  const couleur = ligne => {
    const l = [...Array(9)].map((_, i) => t.getPixel(Math.floor((i + .5) * src.width / 9), ligne, cle)).filter(Boolean);
    const med = k => l.map(c => c[k]).sort((a, b) => a - b)[l.length >> 1] || 0;
    return Phaser.Display.Color.GetColor(med("red"), med("green"), med("blue"));
  };
  let haut, bas;
  try { haut = couleur(bord); bas = couleur(src.height - 1 - bord); } catch (e) { return; }   // a picture the browser will not read back: no bands
  scene.add.rectangle(x, y, w, loin, haut).setOrigin(0, 1).setDepth(.5);
  scene.add.rectangle(x, y + h, w, loin, bas).setOrigin(0).setDepth(.5);
}

class InterieurMaison {
  constructor(scene){
    this.s = scene; this.region = scene.carte.interieur; this.vise = null;
    const image = (cle, x, y, w, h, prof) => {
      if (!scene.textures.exists(cle)) return null;
      scene.textures.get(cle).setFilter(Phaser.Textures.FilterMode.LINEAR);
      return scene.add.image(x, y, cle).setOrigin(.5, 1).setDisplaySize(w, h).setDepth(prof);
    };
    // the four things, each 2 x 2 tiles over its two tiles of floor; a little étincelle floats over what is drawn (a
    // low thing, the book on its little table, stands at the bottom of its box: the étincelle comes down onto it)
    this.choses = scene.carte.choses.map(c => {
      const x = (c.x + 1) * CASE, y = (c.y + 1) * CASE, cle = `mi_chose_${c.region}_${c.id}`;
      const im = image(cle, x, y, 2 * CASE, 2 * CASE, profondeur(c.y, 0));
      if (im) { im.bornes = im.getBounds(); scene.villageHD.ecrans.push(im); }
      const b = im ? bordsDessin(scene, cle) : {haut: 0, gauche: 0, droite: 1}, dessus = y - 2 * CASE * (1 - b.haut);   // the top of the drawing
      const bulle = image("ico_etincelle", x, dessus + 4, 9, 9, 9000);
      if (bulle && !calme()) scene.tweens.add({targets: bulle, y: bulle.y - 2.5, duration: 700 + c.x * 20, yoyo: true, repeat: -1, ease: "Sine.easeInOut"});
      return {c, im, bulle, dessus, gauche: x - CASE + 2 * CASE * b.gauche, droite: x - CASE + 2 * CASE * b.droite,
        haut: bulle ? bulle.y - bulle.displayHeight : dessus};   // haut: the top of the étincelle at rest
    });
    // the door of the chief's room, in the back wall
    // (a quarter of the village has none: js/jeu/carte_quartier.js)
    const p = scene.carte.porteChef, px = p ? (p.x + p.w / 2) * CASE : 0, py = p ? (p.y + p.h) * CASE : 0;
    this.centre = {x: px, y: py - 16};
    this.porteFermee = p ? image("mi_porte_chef_fermee", px, py, 40, 40, 2) : null;
    this.porteOuverte = p ? image("mi_porte_chef_ouverte", px, py, 40, 40, 2) : null;
    if (this.porteOuverte && !calme()) scene.tweens.add({targets: this.porteOuverte, alpha: {from: 1, to: .82}, duration: 1300, yoyo: true, repeat: -1, ease: "Sine.easeInOut"});
    this.maj();
  }
  ouverte(){ return !!this.region; }      // the chief receives from the first visit
  // the room as the game stands: the étincelles still to win today, the chief's door
  maj(){
    this.choses.forEach(q => { if (q.bulle) q.bulle.setVisible(etincelleChose(q.c)); });
    const o = this.ouverte();
    if (this.porteFermee) this.porteFermee.setVisible(!o);
    if (this.porteOuverte) this.porteOuverte.setVisible(o);
  }
  sous(wx, wy){
    return this.choses.find(q => (q.im && q.im.getBounds().contains(wx, wy)) || (q.bulle && q.bulle.visible && Phaser.Math.Distance.Between(wx, wy, q.bulle.x, q.bulle.y - 4) < 8)) || null;
  }
  // a thing is touched: it shivers, the hero walks in front of it (already there: it opens at once)
  touche(wx, wy){
    const s = this.s, x = Math.floor(wx / CASE), y = Math.floor(wy / CASE);
    const g = s.carte.grand ? passagesDe(this.region).find(p => x >= p.x && x < p.x + p.w && y >= p.y && y < p.y + p.h && !(p.ferme && passageOuvert(p, this.region))) : null;
    const ep = !g && s.carte.grand ? epreuveSous(this.region, x, y) : null;
    const q = ep ? {c: {devant: {x: ep.devant[0], y: ep.devant[1]}}, epreuve: ep} : g ? {c: {devant: {x: Math.min(g.devant[0] + (g.w > 1 && s.case.x > g.devant[0] ? 1 : 0), g.x + g.w - 1 < g.devant[0] ? g.devant[0] : Math.max(g.devant[0], g.x + g.w - 1)), y: g.devant[1]}}, passage: g} : this.sous(wx, wy);
    this.vise = null;
    if (!q) return false;
    if (ep && ep.pres && !s.enMarche && s.case.x < ep.devant[0] + 1 && dansCases(ep.pres, s.case.x, s.case.y)) { ep.agir(); return true; }      // near enough, and not hiding the slab: the weight flies at once
    const d = q.c.devant;
    s.marquer(d.x, d.y);
    if (q.im && !calme()) s.tweens.add({targets: q.im, angle: {from: -3, to: 3}, duration: 90, yoyo: true, repeat: 1, onComplete: () => q.im.setAngle(0)});
    if (s.case.x === d.x && s.case.y === d.y) { this.ouvrir(q); return true; }
    s.allerVers(d.x, d.y);
    this.vise = q;
    return true;
  }
  // the hero has walked there (Monde.arrive)
  arrive(){
    const q = this.vise, s = this.s;
    this.vise = null;
    if (!q) return this.contre();
    if (s.case.x === q.c.devant.x && s.case.y === q.c.devant.y) this.ouvrir(q);
    return true;
  }
  // the hero walked with the arrows right up to a closed passage, facing it
  contre(){
    const s = this.s; if (!s.carte.grand) return false;
    const [a, b] = {haut: [0, -1], bas: [0, 1], gauche: [-1, 0], droite: [1, 0]}[s.dir] || [0, 0], x = s.case.x + a, y = s.case.y + b;
    const p = passagesDe(this.region).find(q => q.ferme && x >= q.x && x < q.x + q.w && y >= q.y && y < q.y + q.h && !passageOuvert(q, this.region)); if (!p) return false;
    toucherPassage(p, this.region); return true;
  }
  ouvrir(q){
    const s = this.s;
    if (q.epreuve) { s.dir = q.epreuve.dir || "haut"; reposHumain(s.heros, s.dir); return q.epreuve.agir(); }
    if (q.passage) { s.dir = q.passage.id.endsWith("_g") ? "gauche" : q.passage.id.endsWith("_d") ? "droite" : "haut"; reposHumain(s.heros, s.dir); return toucherPassage(q.passage, this.region); }
    s.dir = "haut"; reposHumain(s.heros, "haut");
    ouvrirChose(q.c);
  }
  // in front of a door of the room (Monde.devantPorte): the chief's room, or the way out
  // (a quarter's way out is its path back to the village, js/quartiers.js)
  porte(quoi){ return quoi !== "sortie" ? porteDuChef(this.region) : this.s.quartier ? sortirQuartier() : sortirMaison(); }
}

class HistoireMaison extends HistoireVillage {
  crepuscule(){}   // the lamps are lit inside: no dusk over the room
  parole(cle, texte, langue, note){ const h = MAISONS[this.s.interieur].habitant; return bulleVillage(cle, h && h.cle === cle ? h.nom : "", texte, langue, note); }
  update(){
    const s = this.s, now = performance.now();
    if (dialogueOuvert() && bulleVillageOuverte()) $("bulleVillage").hidden = true;
    if (now < this.prochain) return;
    this.prochain = now + 400;
    if (ecranCourant !== "monde" || this.occupee || s.moment || s.verrou || dialogueOuvert() || !P()) return;
    if (typeof voixEnCours === "function" && voixEnCours()) return;
    if (!this.accueilli) { this.accueilli = true; return this.raconter(() => this.accueillir()); }
    verifierMissions();   // a mission done in a house counts here, the same day
    const m = missionADire();
    if (m) return this.raconter(() => annoncerMission(m));
  }
  // on the way in: the resident's word in the house's language; without a resident, the house named at the first visit
  accueillir(){
    const s = this.s, r = regionDe(s.interieur), n = s.pnj[0], cle = (s.carte.grand ? "grand_" : "maison_") + r.id, petit = P().age <= 5;
    if (s.carte.grand) {
      if (histoireDe()[cle]) return null;
      noterHistoire(cle);
      return bulleVillage("sage", "", GRANDS[r.id].arrivee[petit ? 0 : 1]);
    }
    if (n) {
      const salut = typeof salutHabitant === "function" ? salutHabitant(n) : null;
      s.vie.saluer(n.s);
      return salut ? this.parole(n.cle, salut.ligne, salut.langue) : null;
    }
    if (histoireDe()[cle]) return null;
    noterHistoire(cle);
    return dire(petit ? "Touche les choses de la salle : elles ont des secrets pour toi !"
      : `Te voici dans ${{"du ": "le ", "de la ": "la ", "de l'": "l'"}[DE_REGION[r.id]] || ""}${r.nom} ! Touche les choses de la salle : chacune a un secret, et une étincelle pour toi.`);
  }
  // what the guide's hand shows here: a thing that still has its étincelle today. The arrow's tip comes down onto that
  // étincelle (the guide sets the tip 3.8 over haut), the hand taps the middle of the drawing: aimed at the top of its
  // 2 x 2 tiles box, the arrow floated a tile over a low drawing, in the gap between the two rows of things, against
  // the corner of the thing above. Under the top bar, the arrow points at its side (bord) from the room's middle
  // (cote: 1, from its right)
  cibleGuide(){
    const q = this.s.maison.choses.filter(x => x.im && etincelleChose(x.c)).sort((a, b) => b.c.y - a.c.y)[0];   // a low one first: clear of the top bar
    if (this.s.carte.grand) {
      const g = passageSuivant(this.s.interieur); if (!g) return null;
      const x = (g.x + g.w / 2) * CASE, y = (g.y + g.h) * CASE; return {x, y: y - 10, haut: y - 34, dit: `Touche ${g.nom} !`};
    }
    if (!q) return null;
    const S = this.s.carte.salle, cote = q.im.x < (S.x + S.w / 2) * CASE ? 1 : -1;
    return {x: q.im.x, y: (q.dessus + q.im.y) / 2, haut: q.haut + 3, cote, bord: cote > 0 ? q.droite : q.gauche, dit: `Touche ${q.c.nom} !`};
  }
}
