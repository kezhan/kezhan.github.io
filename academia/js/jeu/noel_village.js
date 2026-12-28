/* Académia : Noël sur la place du village (js/fetes.js dit les dates ; l'écran du sapin : js/noel.js). Du 20 décembre au
   6 janvier, un sapin décoré se dresse au bas de la place, sur deux cases (lieuxDeFete, que js/jeu/carte.js ajoute à la
   carte) ; NoelVillage, un composant de la scène Monde comme les sorties, le dessine et le fait vivre :
   1. les boules que l'enfant y a accrochées, aux places dessinées pour elles (NOEL_BOULES) ; du 25 décembre jusqu'au
      cadeau pris, des paquets à son pied ;
   2. le soir (de 17 h à 8 h à l'horloge du jeu, ou quand le soleil se couche sur le village, js/jeu/histoire_village.js),
      ses ampoules et son étoile brillent ;
   3. la neige tombe sur le village, sur trois plans (rien en mode calme, moitié moins de flocons en images légères) ;
   4. touché, le héros va devant lui et l'écran du sapin s'ouvre ; une fois par jour, le Sage l'annonce dans la bulle du
      village (le nom du sapin, le jour de Noël et le cadeau en luxembourgeois, puis les vœux dans la langue du jour).
   Dessins : outils/village/scripts/place_noel.py, dans assets/<qualité>/place ; les points ci-dessous y sont aussi. */
const NOEL_CASES = {x: 23, y: 22, w: 2, h: 1}, NOEL_DEVANT = {x: 24, y: 23};
// in HD pixels of the tree's drawing (288 x 424, its foot at (144, 414)): the five balls, the bulbs, the star
const NOEL_PIED = [144, 414], NOEL_HAUTEUR = 424;
const NOEL_BOULES = [[62, 318], [226, 318], [100, 258], [194, 254], [144, 112]];
const NOEL_LUMIERES = [[41, 331], [78, 333], [116, 333], [149, 331], [186, 327], [224, 321], [68, 274], [106, 279], [144, 282], [182, 283],
  [221, 282], [90, 211], [124, 212], [158, 211], [192, 207], [118, 143], [146, 147], [174, 147]];
const NOEL_ETOILE = [144, 36];
const NOEL_TEINTES = [0xFF5A6A, 0xFFD84D, 0x5FB8FF, 0xFF8FD0, 0xFFF3B0];   // the bulbs' colours, in the drawing's order
const NOEL_ANCRES = {sapin_noel: [.5, NOEL_PIED[1] / NOEL_HAUTEUR], cadeaux_noel: [.5, 114 / 120], boule: [.5, 32 / 56]};
const CIEL_NOEL = {soir: 0xC2CDF7};   // the blue hour: the tint of the snow on the ground in the evening
const HEURE_DU_MATIN = 8;   // the tree is lit from HEURE_DU_SOIR (js/surprises.js) to this hour

// the tree on the map, its two tiles blocked (js/jeu/carte.js)
const lieuxDeFete = () => typeof noelIci === "function" && noelIci() ? [{type: "sapin_noel", ...NOEL_CASES}] : [];
function chargerNoelHD(load){
  if (typeof noelIci !== "function" || !noelIci()) return;
  ["sapin_noel", "cadeaux_noel", ...COULEURS_BOULES.map(c => "boule_" + c)]
    .forEach(n => { if (!load.textureManager.exists("pl_" + n)) load.image("pl_" + n, dossierPlace() + n + ".webp"); });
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

/* ---------- the snow lying on the village ----------
   Drawn by the game itself from the village's own drawings, once per visit (no picture to load):
   1. on the ground, a white mantle in place of the grass, under the paths and the square, which stay clear;
   2. on the roofs, the trees, the forest, the well, the rocks and the Christmas tree, a thick rounded cap of snow
      wherever a drawing has an edge open to the sky: white, a pale blue line under it, uneven like fallen snow.
      Thin things (a pole, a mast) get none. A drift lies at the foot of the trees, the well and the rocks. The caps of a sheet are one picture laid out like the sheet, at 4 pixels
      per world unit in both qualities; each cap is posed over its drawing and fades with it. */
const NEIGE_POSEE = (() => {
  const PX = 4;   // pixels of the caps per world unit
  // pieces capped (js/jeu/decor_village_hd_pieces.js); haut: nothing above this line of the drawing (HD pixels)
  const PIECES = {maison_dojo: {}, maison_albion: {}, maison_duche: {}, maison_jardin: {}, maison_observatoire: {}, puits: {}, tonneaux: {}, rochers: {}, panneau_dojo: {},
    arbre_rond: {}, arbre_pommier: {}, arbre_fleuri: {}, arbre_oranger: {}, grand_arbre: {}, grand_cerisier: {}, sapin: {}, sapin_haut: {}, sapin_sombre: {},
    foret_sapin: {}, foret_sapin_sombre: {}, foret_rond: {}, foret_rond_sombre: {}, foret_cerisier: {}, foret_cerisier_vif: {}, foret_bas: {}, foret_bas_sombre: {},
    foret_buisson: {}, foret_buisson_sombre: {}};
  // the caps of one drawing, in place in its pixels (d: ImageData); graine: makes each drawing's snow its own
  function coiffer(d, graine, haut = 0){
    const w = d.width, h = d.height, p = d.data, plein = (x, y) => p[(y * w + x) * 4 + 3] > 120, neige = new Uint8Array(w * h);
    for (let x = 0; x < w; x++) {
      const epais = Math.round(10 + 2.4 * Math.sin(x * .17 + graine) + 1.6 * Math.sin(x * .47 + 2.3 * graine));
      let vide = 9;
      for (let y = 0; y < h; y++) {
        if (!plein(x, y)) { vide++; continue; }
        if (vide >= 3 && y >= haut) {   // an edge open to the sky: the wide enough part of the drawing under it gets its snow
          let x0 = x, x1 = x; const yl = Math.min(h - 1, y + 4);
          while (x0 > 0 && plein(x0 - 1, yl)) x0--; while (x1 < w - 1 && plein(x1 + 1, yl)) x1++;
          if (plein(x, yl) && x1 - x0 >= 9) {
            const bord = Math.min(x - x0, x1 - x), e = Math.max(3, Math.min(epais, Math.round(3 + bord * 1.1)));   // rounded at its ends
            for (let k = 0; k < e && y + k < h && plein(x, y + k); k++) neige[(y + k) * w + x] = k >= e - 2 ? 2 : 1;
            const dessus = Math.min(3, bord >> 1);   // heaped a little above the edge
            for (let k = 1; k <= dessus && y - k >= 0; k++) neige[(y - k) * w + x] = 1;
            if (y - dessus - 1 >= 0) neige[(y - dessus - 1) * w + x] = neige[(y - dessus - 1) * w + x] || 3;
          }
        }
        vide = 0;
      }
    }
    for (let i = 0; i < w * h; i++) {
      const n = neige[i], j = i * 4;
      if (!n) { p[j + 3] = 0; continue; }
      const bleu = n === 2; p[j] = bleu ? 200 : 255; p[j + 1] = bleu ? 217 : 255; p[j + 2] = bleu ? 243 : 255;
      p[j + 3] = n === 3 ? 130 : 255;
    }
    return d;
  }
  // the caps of a sheet's pieces ("vh_nature" -> "neige_nature"), frames named like the pieces
  function planche(scene, nom){
    const cle = "neige_" + nom, src = scene.textures.exists("vh_" + nom) && scene.textures.get("vh_" + nom).getSourceImage();
    if (scene.textures.exists(cle) || !src) return;
    const k = PX / 8, hd = src.width / PLANCHES_VILLAGE[nom], c = document.createElement("canvas");
    c.width = Math.ceil(PLANCHES_VILLAGE[nom] * k); c.height = Math.ceil(src.height / hd * k);
    const g = c.getContext("2d", {willReadFrequently: true}), t = scene.textures.addCanvas(cle, c);
    Object.entries(PIECES).forEach(([piece, o], i) => {
      const q = PIECES_VILLAGE[piece]; if (!q || q[0] !== nom) return;
      const x = Math.round(q[1] * k), y = Math.round(q[2] * k), w = Math.round(q[3] * k), h = Math.round(q[4] * k);
      g.drawImage(src, q[1] * hd, q[2] * hd, q[3] * hd, q[4] * hd, x, y, w, h);
      g.putImageData(coiffer(g.getImageData(x, y, w, h), i * 1.7 + 1, (o.haut || 0) * k), x, y);
      t.add(piece, 0, x, y, w, h);
    });
    t.refresh(); t.setFilter(Phaser.Textures.FilterMode.LINEAR);
  }
  // the caps of a picture of its own (the Christmas tree): "pl_sapin_noel" -> "neige_pl_sapin_noel"
  function image(scene, cleImage, pxParUnite, haut){
    const cle = "neige_" + cleImage;
    if (scene.textures.exists(cle) || !scene.textures.exists(cleImage)) return cle;
    const src = scene.textures.get(cleImage).getSourceImage(), k = PX / pxParUnite, c = document.createElement("canvas");
    c.width = Math.round(src.width * k); c.height = Math.round(src.height * k);
    const g = c.getContext("2d", {willReadFrequently: true});
    g.drawImage(src, 0, 0, c.width, c.height);
    g.putImageData(coiffer(g.getImageData(0, 0, c.width, c.height), 4.2, haut * k), 0, 0);
    scene.textures.addCanvas(cle, c).setFilter(Phaser.Textures.FilterMode.LINEAR);
    return cle;
  }
  // the snow on the ground: a white mantle with soft blue hollows, painted once and put in place of the grass's wash
  // of greens (vh_herbe_fond, js/jeu/decor_village_hd.js) under the paths and the square, which stay clear: nothing
  // more to draw each frame. The tufts, the clover and the flowers of the meadow show through it. In the evening the
  // same picture takes the blue of the hour (a tint costs nothing)
  function sol(scene){
    const herbe = scene.children.list.find(o => o.texture && o.texture.key === "vh_herbe_fond");
    if (!herbe) return null;
    if (!scene.textures.exists("neige_sol")) {
      const k = 16, c = document.createElement("canvas"); c.width = LARG * k; c.height = HAUT * k;
      const g = c.getContext("2d"), hasard = VILLAGE_HD.hasard;
      g.fillStyle = "#F6F9FF"; g.fillRect(0, 0, c.width, c.height);
      const tache = (i, n, couleur, a, rmin, rmax) => {
        const x = hasard(i, n) * c.width, y = hasard(i, n + 1) * c.height, r = (rmin + hasard(i, n + 2) * (rmax - rmin)) * k, d = g.createRadialGradient(0, 0, 0, 0, 0, r);
        d.addColorStop(0, `rgba(${couleur},${a})`); d.addColorStop(.55, `rgba(${couleur},${a * .6})`); d.addColorStop(1, `rgba(${couleur},0)`);
        g.save(); g.translate(x, y); g.scale(1, .6); g.fillStyle = d; g.fillRect(-r, -r, 2 * r, 2 * r); g.restore();
      };
      for (let i = 0; i < 110; i++) tache(i, 41, "205,221,246", .55, 1.2, 3.4);   // hollows in the snow
      for (let i = 0; i < 70; i++) tache(i, 51, "255,255,255", .9, .8, 2.2);      // and brighter mounds
      // the forest's shade along the edges
      const bord = (x0, y0, x1, y1) => { const d = g.createLinearGradient(x0, y0, x1, y1); d.addColorStop(0, "rgba(126,150,200,.8)"); d.addColorStop(1, "rgba(126,150,200,0)"); return d; };
      const e = 3.2 * k;
      g.fillStyle = bord(0, 0, 0, e); g.fillRect(0, 0, c.width, e);
      g.fillStyle = bord(0, c.height, 0, c.height - e); g.fillRect(0, c.height - e, c.width, e);
      g.fillStyle = bord(0, 0, e, 0); g.fillRect(0, 0, e, c.height);
      g.fillStyle = bord(c.width, 0, c.width - e, 0); g.fillRect(c.width - e, 0, e, c.height);
      scene.textures.addCanvas("neige_sol", c).setFilter(Phaser.Textures.FilterMode.LINEAR);
    }
    return herbe.setTexture("neige_sol").setDisplaySize(LARG * CASE, HAUT * CASE);
  }
  // a drift at the foot of a tree: a low white mound, a pale blue rim around it
  function congere(scene){
    if (scene.textures.exists("neige_congere")) return;
    const c = document.createElement("canvas"); c.width = 96; c.height = 30;
    const g = c.getContext("2d");
    g.fillStyle = "#C3D5F2"; g.beginPath(); g.ellipse(48, 30, 47, 29, 0, Math.PI, 0); g.fill();
    g.fillStyle = "#FFFFFF"; g.beginPath(); g.ellipse(48, 30, 43, 24, 0, Math.PI, 0); g.fill();
    scene.textures.addCanvas("neige_congere", c).setFilter(Phaser.Textures.FilterMode.LINEAR);
  }
  // everything posed over the village as it is drawn now; returns the caps, each with its drawing (cap.dessous)
  const CONGERES = /^(arbre_|grand_|sapin|foret_sapin|foret_rond|foret_cerisier|puits$|rochers$)/;
  function poser(scene){
    const caps = [];
    if (typeof PIECES_VILLAGE !== "object" || !scene.villageHD) return {caps, sol: null};
    const herbe = sol(scene);
    ["nature", "maisons"].forEach(n => planche(scene, n));
    congere(scene);
    scene.children.list.slice().forEach(im => {
      const t = im.texture && im.texture.key, n = im.frame && im.frame.name;
      if ((t !== "vh_nature" && t !== "vh_maisons") || !PIECES[n] || !scene.textures.get("neige_" + t.slice(3)).has(n)) return;
      const cap = scene.add.image(im.x, im.y, "neige_" + t.slice(3), n).setOrigin(im.originX, im.originY).setFlipX(im.flipX).setDepth(im.depth + .05);
      cap.setScale(im.displayWidth / cap.width, im.displayHeight / cap.height); cap.dessous = im;
      caps.push(cap);
      if (CONGERES.test(n)) {   // its drift, just in front of its foot
        const l = im.displayWidth * (n.startsWith("sapin") || n.startsWith("foret_sapin") ? .5 : n === "rochers" || n === "puits" ? .8 : .42);
        const d = scene.add.image(im.x, im.y + 1.5, "neige_congere").setOrigin(.5, 1).setDepth(im.depth + .06);
        d.setDisplaySize(l, l * .22); d.dessous = im; caps.push(d);
      }
    });
    return {caps, sol: herbe};
  }
  return {poser, image, PX};
})();

// a snowflake of the village: a picture drawn where it is to the fraction of a pixel. The village's view rounds its
// drawings to whole pixels (sharp tiles and people); a slow flake moved pixel by pixel would fall in jerks
class FloconNoel extends Phaser.GameObjects.Image {
  renderWebGL(moteur, objet, camera, parent){
    const r = camera.renderRoundPixels; camera.renderRoundPixels = false;
    super.renderWebGL(moteur, objet, camera, parent);
    camera.renderRoundPixels = r;
  }
  renderCanvas(moteur, objet, camera, parent){
    const r = camera.renderRoundPixels, p = camera.roundPixels; camera.renderRoundPixels = camera.roundPixels = false;
    super.renderCanvas(moteur, objet, camera, parent);
    camera.renderRoundPixels = r; camera.roundPixels = p;
  }
}

class NoelVillage {
  constructor(scene){
    this.s = scene; this.vise = false; this.anim = !calme(); this.boules = []; this.lueurs = []; this.cadeaux = null; this.sapin = null; this.sol = null; this.champ = null;
    const e = scene.carte.elements.find(x => x.type === "sapin_noel");
    if (!e || !scene.textures.exists("pl_sapin_noel")) return;
    this.pied = {x: (e.x + e.w / 2) * CASE, y: (e.y + e.h) * CASE};
    this.sapin = this.image("sapin_noel", this.pied.x, this.pied.y, profondeur(e.y + e.h - 1, 0));
    this.sapin.bornes = this.sapin.getBounds();
    if (scene.villageHD && scene.villageHD.ecrans) scene.villageHD.ecrans.push(this.sapin);   // the hero behind it shows through
    this.maj();
    this.soir = null; this.eclairer();
    this.poserNeige();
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
  // the evening: the snow on the ground turns blue (teinterSol), a warm halo around the tree and on the ground at its foot, each bulb glowing softly in its colour, the star and
  // its sparkle; all of it over the dusk, like the lanterns
  eclairer(){
    const s = this.s, soir = soirNoel(s), bleu = soir && !(s.histoire && s.histoire.voile), cle = soir + "|" + bleu;
    if (cle === this.soir || !this.sapin) return;
    const avant = this.soir; this.soir = cle;
    this.teinterSol();
    if (avant !== null && avant.startsWith(String(soir))) return;   // only the dusk changed: the lights stay as they are
    this.lueurs.forEach(g => { s.tweens.killTweensOf(g); g.destroy(); }); this.lueurs = [];
    if (!soir) return;
    const poser = (q, echelle, teinte, alpha, prof = 9991) => {
      const g = VILLAGE_HD.poser(s, "lueur", q.x, q.y, prof, {echelle});
      if (!g) return null;
      g.setBlendMode(Phaser.BlendModes.ADD).setTint(teinte).setAlpha(alpha);
      this.lueurs.push(g);
      return g;
    };
    const battre = (g, vers, duree, delai = 0) => { if (g && this.anim) s.tweens.add({targets: g, alpha: vers, duration: duree, delay: delai, yoyo: true, repeat: -1, ease: "Sine.easeInOut"}); };
    const coeur = this.point([144, 250]), sol = poser({x: this.pied.x, y: this.pied.y - 1}, 4.2, 0xFFC56E, .36);
    if (sol) sol.setScale(sol.scaleX, sol.scaleY * .36);   // the light it throws on the ground
    battre(sol, .2, 2600);
    battre(poser(coeur, 3, 0xFFB95E, .34), .22, 3100, 400);
    NOEL_LUMIERES.forEach((hp, i) => battre(poser(this.point(hp), .42, NOEL_TEINTES[i % NOEL_TEINTES.length], .95), .4, 1500 + (i * 7 % 5) * 260, (i * 370) % 1900));
    const e = this.point(NOEL_ETOILE);
    battre(poser(e, 1.5, 0xFFE27A, .85), .55, 1900);
    const eclat = VILLAGE_HD.poser(s, "eclat", e.x, e.y, 9991, {echelle: 1.5});   // the star's sparkle, turning slowly
    if (eclat) {
      eclat.setBlendMode(Phaser.BlendModes.ADD).setAlpha(.9); this.lueurs.push(eclat);
      if (this.anim) {
        s.tweens.add({targets: eclat, angle: 90, duration: 9000, repeat: -1});
        s.tweens.add({targets: eclat, scale: eclat.scale * .6, alpha: .45, duration: 1300, yoyo: true, repeat: -1, ease: "Sine.easeInOut"});
      }
    }
  }
  // in the evening the snow on the ground takes the blue of the hour (under the day's own dusk it stays white: the
  // dusk colours everything already)
  teinterSol(){
    const s = this.s, soir = soirNoel(s) && !(s.histoire && s.histoire.voile);
    if (this.sol && this.sol.active) this.sol.setTint(soir ? CIEL_NOEL.soir : 0xFFFFFF);
  }
  // the snow lying on the grass, the roofs, the trees and the Christmas tree (NEIGE_POSEE); a cap fades with its
  // drawing when the hero walks behind it (js/jeu/decor_village_hd_jeu.js)
  poserNeige(){
    const s = this.s, {caps, sol} = NEIGE_POSEE.poser(s), cle = NEIGE_POSEE.image(s, "pl_sapin_noel", 8 / (QUALITE === "leger" ? 2 : 1), 70);
    this.sol = sol; this.teinterSol();
    if (s.textures.exists(cle)) {
      const cap = s.add.image(this.sapin.x, this.sapin.y, cle).setOrigin(this.sapin.originX, this.sapin.originY).setDepth(this.sapin.depth + .05);
      cap.setScale(this.sapin.displayWidth / cap.width, this.sapin.displayHeight / cap.height); cap.dessous = this.sapin;
      caps.push(cap);
    }
    if (!caps.length) return;
    caps.forEach(c => { c.bornes = c.getBounds(); });
    // only the caps in view are drawn (looked at five times a second, a tile of margin: the hero walks a tile in 170 ms)
    const trier = () => { const v = s.cameras.main.worldView, m = 2 * CASE; for (const c of caps) c.setVisible(c.bornes.right > v.x - m && c.bornes.x < v.right + m && c.bornes.bottom > v.y - m && c.bornes.y < v.bottom + m); };
    const suivre = () => { for (const c of caps) if (c.visible && c.alpha !== c.dessous.alpha) c.setAlpha(c.dessous.alpha); };
    const tri = s.time.addEvent({delay: 200, loop: true, callback: trier});
    s.events.once("postupdate", trier); s.scale.on("resize", trier);
    s.events.on("update", suivre);
    s.events.once("shutdown", () => { s.events.off("update", suivre); s.scale.off("resize", trier); tri.remove(); });
  }
  // the snow over the whole view (js/noel.js, NEIGE): the far flakes come down on the ground, behind the houses, the
  // trees and the people; the others pass in front of everything, under the menus. Each flake is a little picture
  // moved every frame; the view sliding (the hero walks) moves them like the ground, the nearest ones a bit more;
  // a view that changes size keeps them where they are. Nothing in calm mode, about half the flakes in light pictures
  neige(){
    const s = this.s, CLE = "neige_flocons";
    if (!this.anim || typeof NEIGE !== "object") return;
    if (!s.textures.exists(CLE)) {   // the three planes' flakes side by side, drawn once at the canvas's density
      const ds = NEIGE.PLANS.map(p => NEIGE.dessin(p, RATIO)), c = document.createElement("canvas");
      c.width = ds.reduce((n, d) => n + d.width + 2, 0); c.height = Math.max(...ds.map(d => d.height));
      const g = c.getContext("2d"), t = s.textures.addCanvas(CLE, c);
      let x = 0;
      ds.forEach((d, i) => { g.drawImage(d, x, 0); t.add(NEIGE.PLANS[i].nom, 0, x, 0, d.width, d.height); x += d.width + 2; });
      t.refresh(); t.setFilter(Phaser.Textures.FilterMode.LINEAR);
    }
    const cam = s.cameras.main, loin = NEIGE.PLANS[0];
    const champ = this.champ = new NEIGE.Champ(cam.width / RATIO, cam.height / RATIO, {densite: QUALITE === "leger" ? .55 : 1, pose: true});
    champ.retire = f => { if (f.im) f.im.destroy(); };
    let sx = cam.scrollX, sy = cam.scrollY;
    const tomber = (temps, delta) => {
      const z = cam.zoom, k = RATIO / z, x0 = cam.width / 2 - cam.width / z / 2, y0 = cam.height / 2 - cam.height / z / 2;
      champ.avancer(delta / 1000, (cam.scrollX - sx) / k, (cam.scrollY - sy) / k); sx = cam.scrollX; sy = cam.scrollY;
      for (const f of champ.flocons) {
        if (!f.im) { f.im = new FloconNoel(s, 0, 0, CLE, f.plan.nom).setScrollFactor(0).setDepth(f.plan === loin ? 50 : 9992).setAlpha(f.a); s.add.existing(f.im); f.z = 0; }
        const im = f.im;
        im.x = x0 + f.px * k; im.y = y0 + f.py * k;
        if (f.z !== z) { f.z = z; im.setScale(f.d / f.plan.taille[1] / z); }   // the view's zoom changed (the window's size)
        if (f.vie) im.setAlpha(f.a);   // a far flake fades as it lands
      }
    };
    const taille = () => champ.taille(cam.width / RATIO, cam.height / RATIO);
    tomber(0, 0);
    s.events.on("update", tomber); s.scale.on("resize", taille);
    s.events.once("shutdown", () => { s.events.off("update", tomber); s.scale.off("resize", taille); });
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
