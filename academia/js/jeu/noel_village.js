/* Académia : Noël sur la place du village (js/fetes.js dit les dates ; l'écran du sapin : js/noel.js). Du 20 décembre au
   6 janvier, un sapin décoré se dresse au bas de la place, sur deux cases (lieuxDeFete, que js/jeu/carte.js ajoute à la
   carte) ; NoelVillage, un composant de la scène Monde comme les sorties, le dessine et le fait vivre :
   1. les boules que l'enfant y a accrochées, aux places dessinées pour elles (NOEL_BOULES) ; du 25 décembre jusqu'au
      cadeau pris, des paquets à son pied ;
   2. le soir (de 17 h à 8 h à l'horloge du jeu, ou quand le soleil se couche sur le village, js/jeu/histoire_village.js),
      ses ampoules et son étoile brillent ;
   3. une neige légère tombe sur le village (rien en mode calme, deux fois moins de flocons en images légères) ;
   4. touché, le héros va devant lui et l'écran du sapin s'ouvre ; une fois par jour, le Sage l'annonce dans la bulle du
      village (le nom du sapin, le jour de Noël et le cadeau en luxembourgeois, puis les vœux dans la langue du jour).
   Dessins : outils/village/scripts/place_noel.py, dans assets/<qualité>/place ; les points ci-dessous y sont aussi. */
const NOEL_CASES = {x: 17, y: 17, w: 2, h: 1}, NOEL_DEVANT = {x: 18, y: 18};
// in HD pixels of the tree's drawing (288 x 424, its foot at (144, 414)): the five balls, the bulbs, the star
const NOEL_PIED = [144, 414], NOEL_HAUTEUR = 424;
const NOEL_BOULES = [[62, 318], [226, 318], [100, 258], [194, 254], [144, 112]];
const NOEL_LUMIERES = [[41, 331], [78, 333], [116, 333], [149, 331], [186, 327], [224, 321], [68, 274], [106, 279], [144, 282], [182, 283],
  [221, 282], [90, 211], [124, 212], [158, 211], [192, 207], [118, 143], [146, 147], [174, 147]];
const NOEL_ETOILE = [144, 36];
const NOEL_TEINTES = [0xFF5A6A, 0xFFD84D, 0x5FB8FF, 0xFF8FD0, 0xFFF3B0];   // the bulbs' colours, in the drawing's order
const NOEL_ANCRES = {sapin_noel: [.5, NOEL_PIED[1] / NOEL_HAUTEUR], cadeaux_noel: [.5, 114 / 120], boule: [.5, 32 / 56]};
const HEURE_DU_MATIN = 8;   // the tree is lit from HEURE_DU_SOIR (js/surprises.js) to this hour

// the tree on the map, its two tiles blocked (js/jeu/carte.js)
const lieuxDeFete = () => typeof noelIci === "function" && noelIci() ? [{type: "sapin_noel", ...NOEL_CASES}] : [];
function chargerNoelHD(load){
  if (typeof noelIci !== "function" || !noelIci()) return;
  ["sapin_noel", "cadeaux_noel", "flocon", ...COULEURS_BOULES.map(c => "boule_" + c)]
    .forEach(n => { if (!load.textureManager.exists("pl_" + n)) load.image("pl_" + n, dossierPlace() + n + ".png"); });
}
// the evening, for the tree's lights: the game's clock, or the dusk the village has already seen today
const soirNoel = scene => { const h = heureSurprise(); return h >= HEURE_DU_SOIR || h < HEURE_DU_MATIN || !!(scene.histoire && scene.histoire.voile); };
// the wishes of the day: « bonne année » from the 1st of January, else « joyeux Noël », in the day's language (each by
// its recording), else the next language
function voeuNoel(){
  const cle = moisJourFete() <= NOEL.fin ? "bonne_annee" : "joyeux_noel", d = LANGUES_JOUR.indexOf(langueDuJour());
  for (let k = 0; k < LANGUES_JOUR.length; k++) { const m = motDuJeu(cle, LANGUES_JOUR[(d + k) % LANGUES_JOUR.length]); if (m) return m; }
  return null;
}

class NoelVillage {
  constructor(scene){
    this.s = scene; this.vise = false; this.anim = !calme(); this.boules = []; this.lueurs = []; this.cadeaux = null; this.sapin = null;
    const e = scene.carte.elements.find(x => x.type === "sapin_noel");
    if (!e || !scene.textures.exists("pl_sapin_noel")) return;
    this.pied = {x: (e.x + e.w / 2) * CASE, y: (e.y + e.h) * CASE};
    this.sapin = this.image("sapin_noel", this.pied.x, this.pied.y, profondeur(e.y + e.h - 1, 0));
    this.sapin.bornes = this.sapin.getBounds();
    if (scene.villageHD && scene.villageHD.ecrans) scene.villageHD.ecrans.push(this.sapin);   // the hero behind it shows through
    this.maj();
    this.soir = null; this.eclairer();
    this.neige();
    const minute = scene.time.addEvent({delay: 1000, loop: true, callback: () => this.eclairer()});
    const retour = ev => { if (ev.detail === "monde" && scene.sys.isActive()) this.maj(); };   // back from the tree's screen
    document.addEventListener("ecran", retour);
    scene.events.once("shutdown", () => { document.removeEventListener("ecran", retour); minute.remove(); });
    this.annoncer();
  }
  // a drawing of the square, by its anchor
  image(nom, x, y, prof){
    const cle = "pl_" + nom; if (!this.s.textures.exists(cle)) return null;
    this.s.textures.get(cle).setFilter(Phaser.Textures.FilterMode.LINEAR);
    const a = NOEL_ANCRES[nom.startsWith("boule_") ? "boule" : nom] || [.5, .5];
    return this.s.add.image(x, y, cle).setOrigin(a[0], a[1]).setDepth(prof).setScale(unitePlace());
  }
  // a point of the tree's drawing (HD pixels), in world units
  point([hx, hy]){ return {x: this.pied.x + (hx - NOEL_PIED[0]) / 8, y: this.pied.y + (hy - NOEL_PIED[1]) / 8}; }
  // the balls hung and the presents at the foot, as the child's game has them
  maj(){
    if (!this.sapin || !P()) return;
    this.boules.forEach(b => b.destroy()); this.boules = [];
    boulesNoel().forEach((b, i) => {
      if (!b.accrochee) return;
      const q = this.point(NOEL_BOULES[i]), im = this.image("boule_" + b.couleur, q.x, q.y, this.sapin.depth + .2);
      if (im) this.boules.push(im);
    });
    const cadeau = momentNoel() === "cadeau";
    if (cadeau && !this.cadeaux) {
      this.cadeaux = this.image("cadeaux_noel", this.pied.x, this.pied.y + 2, this.sapin.depth + .3);
      if (this.cadeaux && this.anim) this.s.tweens.add({targets: this.cadeaux, scaleY: this.cadeaux.scaleY * 1.06, duration: 420, yoyo: true, repeat: -1, repeatDelay: 2200, ease: "Sine.easeInOut"});
    } else if (!cadeau && this.cadeaux) { this.s.tweens.killTweensOf(this.cadeaux); this.cadeaux.destroy(); this.cadeaux = null; }
  }
  // the bulbs and the star shine in the evening (over the dusk, like the lanterns), each bulb in its colour
  eclairer(){
    const soir = soirNoel(this.s);
    if (soir === this.soir || !this.sapin) return;
    this.soir = soir;
    this.lueurs.forEach(g => { this.s.tweens.killTweensOf(g); g.destroy(); }); this.lueurs = [];
    if (!soir) return;
    const s = this.s, poser = (hp, echelle, teinte, alpha, i) => {
      const q = this.point(hp), g = VILLAGE_HD.poser(s, "lueur", q.x, q.y, 9991, {echelle});
      if (!g) return;
      g.setBlendMode(Phaser.BlendModes.ADD).setTint(teinte).setAlpha(alpha);
      if (this.anim) s.tweens.add({targets: g, alpha: alpha * .35, duration: 700 + (i % 5) * 170, delay: (i * 230) % 900, yoyo: true, repeat: -1, ease: "Sine.easeInOut"});
      this.lueurs.push(g);
    };
    NOEL_LUMIERES.forEach((hp, i) => poser(hp, .34, NOEL_TEINTES[i % NOEL_TEINTES.length], .9, i));
    poser(NOEL_ETOILE, 1.1, 0xFFE27A, .8, 3);
  }
  // a light snow over the whole view, behind the menus; started again when the view changes size
  neige(){
    const s = this.s;
    if (!this.anim || !s.textures.exists("pl_flocon")) return;
    const lancer = () => {
      if (this.flocons) this.flocons.destroy();
      const c = s.cameras.main, w = c.width / c.zoom, h = c.height / c.zoom, x0 = c.width / 2 - w / 2, y0 = c.height / 2 - h / 2;
      const vie = (h + 12) / 7 * 1000, combien = QUALITE === "leger" ? 16 : 30, u = unitePlace();
      this.flocons = s.add.particles(0, 0, "pl_flocon", {
        emitZone: {type: "random", source: new Phaser.Geom.Rectangle(x0 - 8, y0 - 6, w + 16, 2)},
        lifespan: vie, speedY: {min: 7, max: 12}, speedX: {min: -2.5, max: 2.5}, rotate: {min: 0, max: 360},
        scale: {min: u * .7, max: u * 1.25}, alpha: {min: .7, max: .95}, frequency: vie / combien, quantity: 1
      }).setScrollFactor(0).setDepth(9992);
      if (typeof this.flocons.fastForward === "function") this.flocons.fastForward(vie);   // already snowing when the village opens
    };
    lancer();
    const taille = () => lancer();
    s.scale.on("resize", taille);
    s.events.once("shutdown", () => s.scale.off("resize", taille));
  }
  // the tree, its balls or the presents touched: the hero goes in front of it, and its screen opens
  touche(wx, wy){
    this.vise = false;
    if (!this.sapin) return false;
    const s = this.s, x = Math.floor(wx / CASE), y = Math.floor(wy / CASE);
    if (![this.sapin, this.cadeaux, ...this.boules].some(im => im && sousLeDoigt(s, im, wx, wy))) return false;
    if (s.pnj.some(q => q.x === x && (q.y === y || q.y === y + 1))) return false;   // a villager in front of it: him first
    const d = NOEL_DEVANT;
    s.marquer(d.x, d.y);
    if (s.case.x === d.x && s.case.y === d.y) { this.ouvrir(); return true; }
    s.allerVers(d.x, d.y);
    this.vise = true;
    return true;
  }
  // the hero has stopped (Monde.arrive): in front of the tree, its screen opens
  arrive(){
    if (!this.vise) return false;
    this.vise = false;
    const c = this.s.case;
    if (c.x !== NOEL_DEVANT.x || c.y !== NOEL_DEVANT.y) return false;
    this.ouvrir();
    return true;
  }
  ouvrir(){
    const s = this.s;
    s.dir = "haut"; reposHumain(s.heros, "haut");
    ouvrirNoel();
  }
  // once a day, when the village opens: the Sage tells about the tree (never over another bubble, a dialogue, a moment)
  annoncer(){
    const s = this.s, p = P(), m = p && momentNoel(p);
    if (!m || (m === "boules" && bouleDuJourAccrochee(p))) return;
    const n = etatNoel(p);
    if (n.annonce === jourFete()) return;
    const appeler = (delai, reste) => s.time.delayedCall(delai, () => {
      if (!s.sys.isActive() || n.annonce === jourFete()) return;
      if (s.occupe() || bulleVillageOuverte()) { if (reste > 0) appeler(1500, reste - 1); return; }
      // what the tree waits for now: the child may have hung the ball or opened the gift meanwhile
      const m2 = momentNoel(p);
      n.annonce = jourFete(); sauver();
      if (!m2 || (m2 === "boules" && bouleDuJourAccrochee(p))) return;
      if (m2 === "fete") { const v = voeuNoel(); if (v) bulleMotVillage("sage", "Le Sage", v); return; }
      bulleVillage("sage", "Le Sage", m2 === "boules" ? "« Chrëschtbeemchen » ! Un sapin de Noël est sur la place. Viens y accrocher ta boule d'aujourd'hui !"
        : moisJourFete() === NOEL.jour ? "« Chrëschtdag » ! C'est Noël : le sapin de la place a un cadeau pour toi. Viens voir !"
          : "Le sapin de la place a encore un cadeau pour toi, un « Kaddo » ! Viens voir !", "lb");
    });
    appeler(TEST ? 400 : 2600, 20);
  }
}
