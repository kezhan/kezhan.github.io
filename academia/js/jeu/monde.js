/* Académia : le village. Le héros marche case par case jusqu'à l'endroit touché (chemin trouvé en contournant
   les obstacles) ou avec les flèches ; son compagnon le suit ; les habitants parlent (js/jeu/vie_village.js) ; toucher
   une maison mène à sa porte (js/jeu/portes_village.js) ; dans les hautes herbes, des Ombres aux couleurs de leur maison
   (js/jeu/ombres_village.js) : en toucher une, ou juste à côté, lance le combat (jamais en passant). Une main et une flèche guident l'enfant
   qui ne sait plus quoi faire (js/jeu/guide_village.js). Au milieu de la place, l'Arbre-Monde, les cadeaux des chefs et le
   panneau des missions (js/jeu/arbre_monde.js) ; ce que le village raconte (js/jeu/histoire_village.js). Les petites bêtes
   et les cadeaux de la place se nomment dans une langue quand on les touche (js/jeu/betes_village.js).
   La même scène montre l'Île des Bâtisseurs quand la partie y est (P().lieu, js/etat.js) : sa carte (js/jeu/carte_ile.js),
   ses terrains et sa cheffe de chantier (js/jeu/ile_village.js) ; ce que l'île n'a pas (la place, le jardin, le
   marchand, les portes des maisons) y est absent. La barque et son passeur mènent d'un village à l'autre
   (js/jeu/voyage.js) ; le héros revient, dans chaque village, sur la case où il s'était arrêté.
   Et l'intérieur d'une maison (P().lieu = "maison_<région>") : sa salle (js/jeu/carte_maison.js), ses choses à toucher,
   la porte de la salle du chef et la sortie (js/jeu/interieur_maison.js) ; la vue y reste fixe, sur toute la salle.
   Et un quartier du village (P().lieu = "quartier_<id>", js/quartiers.js) : sa carte (js/jeu/carte_quartier.js), ses
   choses, son habitant, ses hautes herbes et le chemin du retour (js/jeu/quartier_village.js), tenu entier à l'écran. */
const PAS_MS = 170, PAS_MS_3D = 205;      // in 3D the feet are really seen: a run they can follow

const PAS_4 = [[0, 1], [1, 0], [0, -1], [-1, 0]], PAS_8 = [...PAS_4, [1, 1], [1, -1], [-1, 1], [-1, -1]];
class Monde extends Phaser.Scene {
  constructor(){ super("monde"); }
  // the high-definition drawings this village needs: hero, villagers, companion, every Ombre, the effects
  preload(){
    reessayerImages(this);
    if (archipelDuLieu(lieuDe(P())) && (!archipelPossible() || VUE.mode !== "3d")) P().lieu = "village";   // an island of games is walked in volume only (js/jeu/archipel.js)
    const a = actif(), ile = lieuDe(P()) === "ile", dedans = maisonDuLieu(lieuDe(P())), quartier = quartierDuLieu(lieuDe(P())), archipel = archipelDuLieu(lieuDe(P()));
    const h = dedans ? MAISONS[dedans].habitant : quartier ? QUARTIERS[quartier].habitant : null;
    chargerAtlas(this, [herosHD(P()), ...(archipel ? ["passeur"] : dedans || quartier ? (h ? [h.cle] : []) : ile ? ["passeur", "cheffe"] : ["sage", "hugo", "paco", ...(typeof habitantsDeFete === "function" ? habitantsDeFete().map(n => n.cle) : [])]), a && cleDe(a), ...Object.values(CLES_OMBRES)]);
    chargerEffetsHD(this.load, QUALITE);
    chargerGuideHD(this.load, QUALITE);
    chargerVillageHD(this.load, QUALITE);
    if (archipel) { /* everything is in volume */ }
    else if (dedans) chargerMaisonHD(this.load, dedans);   // the room and its things (js/jeu/interieur_maison.js)
    else if (quartier) { chargerQuartierHD(this.load, quartier); chargerSurprisesHD(this.load, quartier); }   // a quarter of the village and its things (js/jeu/quartier_village.js)
    else if (ile) { chargerIleHD(this.load, QUALITE); chargerChantiersHD(this.load); chargerLieuxHD(this.load); }   // the island's ground and pieces, the child's buildings (js/jeu/chantiers_ile.js)
    else { chargerPlaceHD(this.load); chargerSortiesHD(this.load); chargerSurprisesHD(this.load, "village"); }   // the square of the Arbre-Monde (js/jeu/arbre_monde.js), the signs of the quarters
    if (!dedans && !quartier && !ile && !archipel && typeof chargerNoelHD === "function") chargerNoelHD(this.load);   // the Christmas tree of the square, in its days (js/jeu/noel_village.js)
    // the medals and the open padlock drawn after a house's name (js/icones.js)
    ["cadenas_ouvert", ...REGIONS.map(r => "medaille_" + r.id)].forEach(n => this.load.image("ico_" + n, iconeSrc(n)));
  }
  create(){
    this.naissance = (Monde.naissances = (Monde.naissances || 0) + 1);   // each opening of a place, for its view in 3D (js/jeu3d/monde3d.js)
    this.cameras.main.setVisible(true);
    this.lieu = lieuDe(P()); this.ile = this.lieu === "ile"; this.interieur = maisonDuLieu(this.lieu);   // a house's room: its region
    this.quartier = quartierDuLieu(this.lieu);   // a quarter of the village (js/quartiers.js): held whole on screen, like a room
    this.archipel = archipelDuLieu(this.lieu);   // an island of games (js/jeu/archipel.js)
    const dedans = !!this.interieur || !!this.quartier || !!this.archipel, absent = this.ile || dedans;   // what only the first village has is absent elsewhere
    this.carte = this.archipel ? construireCarteArchipel(this.archipel) : this.quartier ? construireCarteQuartier(this.quartier) : dedans ? construireCarteMaison(this.interieur) : this.ile ? construireCarteIle() : construireCarte();
    if (this.archipel) dessinerArchipel(this, this.carte);
    else if (this.quartier) dessinerQuartierHD(this, this.carte);   // js/jeu/quartier_village.js
    else if (dedans) dessinerMaisonHD(this, this.carte);   // js/jeu/interieur_maison.js
    else dessinerVillageHD(this, this.carte);   // js/jeu/decor_village_hd.js
    this.cameras.main.setBounds(0, 0, LARG * CASE, HAUT * CASE).setRoundPixels(true);
    // each house's name, crisp at any zoom on a rounded pill, over the sign planted in front of it: it shows when the
    // hero comes near; the sign's stars count the Ombres beaten before the door opens (js/jeu/decor_village_hd_jeu.js)
    this.panneaux = this.carte.etiquettes.map(e => panneauVillageHD(this, e.region, e.x * CASE, e.y * CASE));
    this.majPanneaux();
    this.vie = new VieVillage(this);   // villagers who breathe, wave and talk
    this.pnj = this.carte.pnj.map(n => ({...n, s: this.vie.habitant(n)}));
    const p = P();
    let pos = positionDe(p, this.lieu) || this.carte.depart;   // where the hero stopped in this village (js/etat.js)
    // saved on a tile taken since (the Arbre-Monde, the fountain… on the square): the nearest free tile
    for (let r = 1; !this.libre(pos.x, pos.y) && r <= 4; r++) pos = [[0, r], [-r, 0], [r, 0], [0, -r], [-r, r], [r, r], [-r, -r], [r, -r]]
      .map(([a, b]) => ({x: pos.x + a, y: pos.y + b})).find(v => this.libre(v.x, v.y)) || pos;
    if (!this.libre(pos.x, pos.y)) pos = this.carte.depart;
    this.case = {x: pos.x, y: pos.y};
    this.heros = spriteHumain(this, herosHD(p), pos.x, pos.y).setDepth(profondeur(pos.y, 6));
    ombreAuSolHD(this, this.heros);
    this.dir = "bas"; this.chemin = []; this.enMarche = false; this.verrou = false; this.moment = false;
    // the companion beside the hero (on the island, to his right first: on the pier, never hidden by the moored boat)
    const autour = this.ile ? [[1, 0], [0, -1], [-1, 0], [0, 1]] : [[0, 1], [-1, 0], [1, 0], [0, -1]];
    const voisin = autour.map(([a, b]) => ({x: pos.x + a, y: pos.y + b})).find(v => this.libre(v.x, v.y));
    this.traces = [voisin || {...this.case}];
    this.compagnon = null; this.cleCompagnon = null; this.majCompagnon();
    this.suivreHeros();
    this.cameras.main.on("followupdate", () => cadrerPanneauxHD(this, this.panneaux));   // the signs once the camera has moved
    const zoom = () => this.ajusterZoom();
    zoom(); this.scale.on("resize", zoom); this.events.once("shutdown", () => this.scale.off("resize", zoom));
    this.ombres = new OmbresVillage(this);
    this.portes = new PortesVillage(this);   // closed doors in violet mist, open doors in golden light
    this.guide = new GuideVillage(this);     // the arrow before the first fight, the hand when nothing happens
    this.silhouettes = new SilhouettesHD(this);   // the hero and the companion seen through what hides them
    this.cameraDialogue = new CameraDialogue(this);   // the hero lifted above an open dialogue box (js/jeu/camera_dialogue.js)
    // the first village's places; on the island they are absent and answer nothing (js/jeu/ile_village.js)
    this.jardin = absent ? lieuAbsent() : new JardinVillage(this);   // the vegetable garden opens the child's garden
    this.place = absent ? lieuAbsent() : new ArbreMonde(this);       // the Arbre-Monde, the chiefs' gifts, the missions' board
    this.maison = this.archipel ? new ArchipelVillage(this) : dedans ? new InterieurMaison(this) : lieuAbsent();   // a room's things, its chief's door, its way out
    this.sorties = absent ? lieuAbsent() : new SortiesVillage(this);   // the paths to the quarters, the map of the village (js/jeu/sorties_village.js)
    this.histoire = this.archipel ? new HistoireArchipel(this) : this.quartier ? new HistoireQuartier(this) : dedans ? new HistoireMaison(this) : this.ile ? new HistoireIle(this) : new HistoireVillage(this);   // the goal, the gifts, the words, the evening
    this.marchand = absent ? lieuAbsent() : new MarchandVillage(this);   // the merchant's stall opens his shop
    this.betes = this.interieur || this.archipel ? {touche: () => null, cible: () => null} : new BetesVillage(this);   // the little animals and the square's gifts name themselves (js/jeu/betes_village.js)
    this.surprises = this.ile || this.interieur || this.archipel ? lieuAbsent() : new SurprisesVillage(this);   // the day's treasure and visitor, at the village and in its quarters (js/jeu/surprises_village.js)
    this.noel = absent || typeof NoelVillage !== "function" ? lieuAbsent() : new NoelVillage(this);   // the Christmas tree of the square, in its days (js/jeu/noel_village.js)
    this.passage = dedans ? lieuAbsent() : new Passage(this);   // the boat and its ferryman, to the other village (js/jeu/voyage.js)
    this.chantiers = this.ile ? new ChantiersIle(this) : lieuAbsent();   // the island's lots and their signs
    if (VOYAGE.arrivee === this.lieu) {   // just landed: the ferryman greets the child
      VOYAGE.arrivee = null;
      this.time.delayedCall(TEST ? 0 : 450, () => { if (this.sys.isActive()) this.passage.accueillir(); });
    }
    window.__calme = performance.now() + 300;
    // touch: walk where the child taps (a villager: go and talk; a house, its roof or its sign: go to its door; an Ombre
    // or right next to it: go and fight; the companion: it jumps for joy)
    this.input.on("pointerdown", () => this.guide.toucher());
    this.input.on("pointerup", ptr => this.toucher(ptr));
    // arrows only, without capturing them for the whole page (the first-name field keeps its space and arrows)
    this.touches = this.input.keyboard.addKeys({up: "UP", down: "DOWN", left: "LEFT", right: "RIGHT"}, false);
    if (typeof jouerAmbiance === "function") jouerAmbiance("village");
    if (PORTE.franchie) { PORTE.franchie = false; if (!TEST) this.cameras.main.fadeIn(220, 20, 48, 74); }   // through a house's door (js/jeu/lanceur.js)
    if (dedans) return;
    if (typeof annoncerRecoltes === "function") annoncerRecoltes(this);   // things wait on the island: a bubble over the boat (js/jeu/recoltes_ile.js)
    if (typeof annoncerFete === "function") annoncerFete(this);   // the Kleeschen calls the child, in December (js/jeu/fetes_village.js)
  }
  // the village answers unless another screen, a dialogue, a fight starting or a door opening is in front of it
  occupe(){ return ecranCourant !== "monde" || dialogueOuvert() || this.verrou || this.moment || performance.now() < (window.__calme || 0); }
  suivreHeros(){
    const S = this.carte.salle;   // a room: the whole of it in view, the camera still
    if (S) return this.cameras.main.stopFollow().centerOn((S.x + S.w / 2) * CASE, (S.y + S.h / 2) * CASE);
    this.cameras.main.startFollow(this.heros, true, .2, .2, 0, this.heros.dy - 8);   // centred on the hero's tile
  }
  ajusterZoom(){
    const w = this.scale.width / RATIO, h = this.scale.height / RATIO, S = this.carte.salle;   // in CSS pixels
    if (S) { this.cameras.main.setZoom(Math.min(6, w / (S.w * CASE), h / (S.h * CASE)) * RATIO); return this.suivreHeros(); }
    const z = Math.min(6, Math.max(2, Math.round(Math.min(w / (20 * CASE), h / (14 * CASE)))));   // whole pixels only
    this.cameras.main.setZoom(z * RATIO);
  }
  toucher(ptr){
    this.tenu = false; this.doigtSur = null;
    // what each touch did, for the game journal (js/journal.js): « rien » is a drawing the child did not understand
    const note = (q, plus) => { if (typeof noterJournal === "function") noterJournal("village", {x: Math.floor(ptr.worldX / CASE), y: Math.floor(ptr.worldY / CASE), q, l: this.lieu, ...plus}); };   // l: village or ile
    if (dialogueFermable()) fermerDialogue(true);   // the last line of a dialogue: the touch closes it and goes on
    else if ((!ptr.upElement || ptr.upElement === this.game.canvas) && avancerDialogue()) return note("dialogue");   // another line: the next one
    if (this.occupe()) return note("occupe");
    const wx = ptr.worldX, wy = ptr.worldY;
    // in a room the companion often sits on the doormat: the way out goes before the cuddle
    const sortie = (!!this.interieur || !!this.quartier) && this.carte.portes.some(p => p.region === "sortie" && p.x === Math.floor(wx / CASE) && p.y === Math.floor(wy / CASE));
    // a weight or its slab too, when he sits in front of it (js/jeu/epreuve_poids.js)
    if (!sortie && !(this.carte.grand && epreuveSous(this.interieur, Math.floor(wx / CASE), Math.floor(wy / CASE))) && this.vie.toucherCompagnon(wx, wy)) return note("compagnon");
    const vises = [this.jardin.vise, this.place.vise, this.marchand.vise, this.passage.vise, this.chantiers.vise];   // where the walk going on was headed
    this.jardin.vise = false; this.place.vise = null;
    if (this.maison.touche(wx, wy)) return note("chose");   // a thing of a house's room (js/jeu/interieur_maison.js)
    if (this.surprises.touche(wx, wy)) return note("surprise");   // what shines in the grass, the day's visitor (js/jeu/surprises_village.js)
    if (this.noel.touche(wx, wy)) return note("sapin");   // the Christmas tree of the square (js/jeu/noel_village.js)
    this.marchand.vise = false;   // the shop is opened only by the walk the stall itself started
    this.passage.vise = false; this.chantiers.vise = null;
    const o = this.ombres.touchee(wx, wy);
    if (o) { note("ombre"); return this.allerVers(o.x, o.y); }
    if (this.marchand.touche(wx, wy)) return note("marchand");   // the merchant or his stall (js/jeu/marchand_village.js)
    if (this.passage.touche(wx, wy)) return note("barque");      // the ferryman's boat (js/jeu/voyage.js)
    if (this.chantiers.touche(wx, wy)) return note("chantier");  // a lot of the island, its building or its sign (js/jeu/chantiers_ile.js)
    if (this.sorties.touche(wx, wy)) return note("quartier");    // a quarter's sign, the map of the village (js/jeu/sorties_village.js)
    if (this.jardin.touche(wx, wy)) return note("jardin");
    // a butterfly, the duckling, a bird, the fountain, a star: it answers, and the walk going on keeps where it was
    // headed (the vegetable garden, the stall, the tree or the board still open on arrival)
    const bete = this.betes.touche(wx, wy);
    if (bete) { [this.jardin.vise, this.place.vise, this.marchand.vise, this.passage.vise, this.chantiers.vise] = vises; return note("bete", {b: bete.quoi, dit: bete.dit ? 1 : 0}); }
    if (this.place.touche(wx, wy)) return note("place");   // the Arbre-Monde, the board of the missions
    let x = Math.floor(wx / CASE), y = Math.floor(wy / CASE);
    const r = maisonToucheeHD(this, wx, wy), m = this.carte.maison;
    if (r && !(m[y] && m[y][x] === r)) for (let b = 0; b < HAUT; b++) { const a = m[b].indexOf(r); if (a >= 0) { x = a; y = b; break; } }
    const n = this.pnj.find(q => q.x === x && (q.y === y || q.y === y + 1));
    if (n) this.vie.saluer(n.s);   // the villager waves at once, the hero walks to talk
    this.allerVers(x, y, n);
    note(n ? "habitant" : r ? "maison" : this.enMarche || this.chemin.length || ecranCourant !== "monde" ? "marche" : "rien");
  }
  // the name of a house, its badges; without its drawn sign, also the Ombres beaten
  texteEtiquette(regionId){
    const r = regionDe(regionId), st = regionEtat(regionId), n = Math.min(st.etape, ETAPES);
    const signe = !!(this.villageHD && this.villageHD.enseignes && this.villageHD.enseignes[regionId]);
    const nom = signe ? r.nom : `${r.icone} ${r.nom.replace(/^(Le |La |Les |L')/, "")}`;
    return nom + (st.badges ? " " + "🏅".repeat(Math.min(3, st.badges)) : "")
      + (signe ? "" : "  " + "●".repeat(n) + "○".repeat(ETAPES - n));
  }
  majPanneaux(){
    this.carte.etiquettes.forEach((e, i) => {
      ecrirePanneauHD(this.panneaux[i], this.texteEtiquette(e.region));
      etoilesPanneauHD(this, e.region, Math.min(regionEtat(e.region).etape, ETAPES));
    });
  }
  // the companion following the hero, drawn again only when it changed (chosen in the bag, evolved): its drawing is
  // loaded first if it is new, and the old one stops breathing before it goes
  majCompagnon(){
    const c = actif(), cle = c ? cleDe(c) : null;
    if (cle === this.cleCompagnon && (this.compagnon ? this.compagnon.active : !cle)) return;
    this.cleCompagnon = cle;
    chargerPuis(this, [cle], () => {
      if (cle !== this.cleCompagnon) return;   // changed again meanwhile
      if (this.compagnon) { arreterSouffle(this.compagnon); this.compagnon.destroy(); this.compagnon = null; }
      if (!cle) return;
      const t = this.traces[0] || this.case;
      this.compagnon = spriteCreature(this, cle, t.x, t.y).setDepth(profondeur(t.y, 4));
      ombreAuSolHD(this, this.compagnon);
      porterAccessoire(this, this.compagnon, c);   // what it wears (js/jeu/accessoires.js)
    });
  }
  libre(x, y){ return x >= 0 && y >= 0 && x < LARG && y < HAUT && !this.carte.bloque[y][x]; }
  dist(c){ return Math.abs(c.x - this.case.x) + Math.abs(c.y - this.case.y); }
  // shortest path on the grid (breadth first), to the tile or, if it is blocked, to the nearest free tiles around it
  chercher(x, y){
    const cibles = this.libre(x, y) ? [[x, y]] : [];
    for (let r = 1; !cibles.length && r <= 3; r++)
      for (let b = y - r; b <= y + r; b++) for (let a = x - r; a <= x + r; a++)
        if (Math.max(Math.abs(a - x), Math.abs(b - y)) === r && this.libre(a, b)) cibles.push([a, b]);
    if (!cibles.length) return null;
    const cle = (a, b) => a + "," + b, vu = new Map([[cle(this.case.x, this.case.y), null]]), file = [[this.case.x, this.case.y]];
    while (file.length) {
      const [a, b] = file.shift();
      if (cibles.some(([u, v]) => u === a && v === b)) {
        const ch = []; let k = cle(a, b);
        while (vu.get(k)) { ch.unshift(k.split(",").map(Number)); k = vu.get(k); }
        return ch;
      }
      for (const [da, db] of this.enBiais() ? PAS_8 : PAS_4) {
        const na = a + da, nb = b + db, k2 = cle(na, nb);
        if (!vu.has(k2) && this.libre(na, nb) && (!da || !db || this.libre(na, b) && this.libre(a, nb))) { vu.set(k2, cle(a, b)); file.push([na, nb]); }
      }
    }
    return null;
  }
  allerVers(x, y, pnj){
    const maison = this.carte.maison[y] && this.carte.maison[y][x];
    if (maison) {   // a house: to its door; already in front of it, the door answers at once
      const ps = this.carte.portes.filter(q => q.region === maison);
      if (ps.some(q => q.x === this.case.x && q.y === this.case.y)) { this.marquer(x, y); return this.devantPorte(maison); }
      ({x, y} = ps.reduce((a, b) => this.dist(b) < this.dist(a) ? b : a));
    }
    const o = this.ombres.a(x, y);
    if (this.ombreVisee && this.ombreVisee !== o) this.ombreVisee.fige = false;
    this.marquer(x, y);
    if (o && aUnPas(o, this.case)) return this.rencontre(o);
    const ch = this.chercher(x, y);
    if (!ch) return;
    if (o) this.ombres.viser(o);
    this.chemin = ch; this.pnjVise = pnj || null; this.ombreVisee = o || null;
    if (!ch.length) {
      if (pnj) return this.parler(pnj);
      const porte = this.carte.portes.find(q => q.x === this.case.x && q.y === this.case.y);
      return porte ? this.devantPorte(porte.region) : undefined;
    }
    if (!this.enMarche) this.pas();
  }
  // in volume (js/jeu3d/monde3d.js) the hero also walks slantwise, never cutting a corner
  enBiais(){ return typeof VUE === "object" && VUE.en3d(); }
  // the finger stays on the ground: the hero follows it, tile by tile (a door is not opened, nobody is spoken to, on the way)
  suivreDoigt(wx, wy){
    if (this.occupe()) return;
    const x = Math.floor(wx / CASE), y = Math.floor(wy / CASE), k = x + "," + y; this.tenu = true;
    if (k === this.doigtSur && (this.enMarche || this.dist({x, y}) < 1)) return;
    const ch = this.chercher(x, y); if (!ch) return;
    if (this.ombreVisee) { this.ombreVisee.fige = false; this.ombreVisee = null; }
    this.doigtSur = k; this.jardin.vise = false; this.place.vise = null; this.marchand.vise = false; this.passage.vise = false; this.chantiers.vise = null;
    this.pnjVise = null; this.chemin = ch; if (ch.length && !this.enMarche) this.pas();
  }
  // the arrows held (keyboard, or the pad drawn on the screen in 3D): the next tile that way; along a wall, it slides
  tuileTenue(){
    const t = this.touches, b = k => t && t[k].isDown ? 1 : 0, v = window.PAVE_DIR || [b("right") - b("left"), b("down") - b("up")], c = this.case; let [dx, dy] = v;
    if (!window.PAVE_DIR && window.VUE_LACET && (dx || dy)) { const a = Math.round((Math.atan2(dy, dx) - window.VUE_LACET) / (Math.PI / 4)) * Math.PI / 4; dx = Math.round(Math.cos(a)); dy = Math.round(Math.sin(a)); }   // in 3D the view turns: « up » is away from us
    if (!dx && !dy) return null; if (!this.enBiais() && dx && dy) dy = 0;
    const ok = (a, o) => (a || o) && this.libre(c.x + a, c.y + o) && (!a || !o || this.libre(c.x + a, c.y) && this.libre(c.x, c.y + o));
    const d = [[dx, dy], [dx, 0], [0, dy]].find(([a, o]) => ok(a, o)); return d ? [c.x + d[0], c.y + d[1]] : null;
  }
  marquer(x, y){ effetHD(this, "toucher", x * CASE + 8, y * CASE + 8, CASE, profondeur(y, 9)); }   // every touch gets an answer
  pas(){
    if (this.carte.grand && attendreMonte(this, this.chemin[0])) return;      // the lift comes to his height first (js/jeu/epreuve_poids.js)
    const suiv = this.chemin.shift();
    if (!suiv) { this.enMarche = false; this.arreter(); this.arrive(); return; }
    const pasMs = this.enBiais() ? PAS_MS_3D : PAS_MS, [x, y] = suiv, dx = x - this.case.x, dy = y - this.case.y;
    this.dir = dx > 0 ? "droite" : dx < 0 ? "gauche" : dy > 0 ? "bas" : "haut";
    this.enMarche = true;
    marcherHumain(this.heros, this.dir);
    if (typeof jouerSon === "function") jouerSon("pas");
    this.traces.unshift({...this.case}); this.traces.length = 3;
    this.case = {x, y};
    this.tweens.add({targets: this.heros, x: x * CASE + 8, y: y * CASE + this.heros.dy, duration: TEST ? 1 : pasMs * (dx && dy ? 1.35 : 1), onComplete: () => this.apresPas()});
    this.heros.setDepth(profondeur(y, 6));
    if (this.compagnon) {   // the companion walks into the hero's previous tile
      this.vie.arreterSaut();
      const k = this.compagnon, t = this.traces[0], cdx = t.x * CASE + 8 - k.x, cdy = t.y * CASE + k.dy - k.y;
      const d = Math.abs(cdx) > Math.abs(cdy) ? (cdx > 0 ? "droite" : "gauche") : (cdy > 0 ? "bas" : "haut");
      if (cdx || cdy) marcherCreature(k, d, pasMs);
      this.tweens.add({targets: k, x: t.x * CASE + 8, y: t.y * CASE + k.dy, duration: TEST ? 1 : pasMs * (dx && dy ? 1.35 : 1)});
      this.compagnon.setDepth(profondeur(t.y, 4));
      secouerHerbeHD(this, t.x, t.y);
    }
  }
  apresPas(){
    const {x, y} = this.case;
    if (ecranCourant !== "monde" || this.verrou) { this.chemin = []; this.pnjVise = null; return this.pas(); }   // a menu opened while walking: stop here
    if (this.carte.herbe[y][x]) { effetHD(this, "herbe", this.heros.x, this.heros.y, CASE, this.heros.depth + 3); secouerHerbeHD(this, x, y); }   // tall grass rustles
    // only the Ombre the child touched starts a fight (Kezhan, 13/10/2026: never by accident while walking past);
    // another one next to the path looks up and hops
    const o = this.ombreVisee && !this.ombreVisee.combat && aUnPas(this.ombreVisee, this.case) ? this.ombreVisee : null;
    if (o) { this.enMarche = false; this.arreter(); return this.rencontre(o); }
    const frolee = this.ombres.pres(x, y);
    if (frolee) this.ombres.coucou(frolee);
    const porte = this.carte.portes.find(p => p.x === x && p.y === y);
    if (porte && !this.chemin.length && !this.tenu) { this.enMarche = false; this.arreter(); return this.devantPorte(porte.region); }
    if (!this.chemin.length && !this.tenu && !this.occupe()) { const s = this.tuileTenue(); if (s) this.chemin = [s]; }   // an arrow still held: no stop between two tiles
    this.pas();
  }
  arreter(){ reposHumain(this.heros, this.dir); if (this.compagnon) reposCreature(this.compagnon); }
  arrive(){
    const p = P(); garderPosition(p, this.lieu, this.case); sauver();   // a reloaded page comes back here (js/etat.js)
    if (this.jardin.arrive() || this.place.arrive()) return;
    if (this.marchand.arrive() || this.passage.arrive() || this.chantiers.arrive() || this.maison.arrive() || this.sorties.arrive() || this.surprises.arrive()) return;
    if (this.noel.arrive()) return;   // in front of the Christmas tree: its screen (js/jeu/noel_village.js)
    if (this.pnjVise) { const n = this.pnjVise; this.pnjVise = null; this.parler(n); }
  }
  update(time){
    devoilerHD(this, [this.heros, this.compagnon], this.panneaux);   // a sign in front of the hero turns see-through
    this.silhouettes.suivre([this.heros, this.compagnon]);           // what hides them: their silhouette shows through
    cadrerPanneauxHD(this, this.panneaux);   // signs never under the top bar nor cut by an edge
    this.portes.update(time); this.guide.update(time); this.histoire.update(time);
    this.cameraDialogue.update();   // the hero above an open dialogue box (js/jeu/camera_dialogue.js)
    if (this.enMarche || this.occupe() || !this.touches) return;
    const s = this.tuileTenue(); if (s) { this.guide.toucher(); this.tenu = false; this.pnjVise = null; this.chemin = [s]; this.pas(); }
    else if (window.PAVE_DIR) {   // a wall that way: the hero turns toward it, so the arrow always answers
      const [a, b] = window.PAVE_DIR, dir = a > 0 ? "droite" : a < 0 ? "gauche" : b > 0 ? "bas" : "haut"; if (dir !== this.dir) { this.dir = dir; reposHumain(this.heros, dir); }
    }
  }
  parler(n){
    this.vie.parler(n.s);
    // what they say depends on the game (js/jeu/histoire_village.js, js/jeu/ile_village.js); the ferryman, the trip
    const h = n.passeur ? lignesPasseur(this, n) : n.fete ? lignesFete(this, n) : this.histoire.lignes(n);
    dialogue(n.nom, n.cle, h.lignes, h.choix || null, {quitter: !!h.choix, langue: h.langue, choixApresVoix: !!h.choixApresVoix, ligne: (i, voix) => { this.vie.mains(n.s, voix); if (h.ligne) h.ligne(i); },
      fin: () => { this.vie.repos(n.s); if (h.fin) h.fin(); }});
  }
  // in front of a door: a house of the village (its room opens), or a door of the room (the chief's, the way out)
  devantPorte(regionId){ this.chemin = []; this.pnjVise = null; if (this.interieur || this.quartier || this.archipel) this.maison.porte(regionId); else entrerMaison(regionId); }
  // a point of the world on the screen, in CSS pixels (the camera's view as it is drawn at this frame)
  ecranDe(wx, wy){
    const e3 = typeof VUE === "object" && VUE.en3d() && VUE.moteur.ecranDe(wx, wy); if (e3) return e3;
    const c = this.cameras.main, k = c.zoom / RATIO;
    return [(wx - c.scrollX - c.width * c.originX * (1 - 1 / c.zoom)) * k, (wy - c.scrollY - c.height * c.originY * (1 - 1 / c.zoom)) * k];
  }
  // an Ombre is touched: the village holds still, the Ombre jumps, and the screen closes in a star on it
  // (js/transition.js, when the fights have it) before the fight
  rencontre(o){
    this.verrou = true; this.chemin = []; this.pnjVise = null; this.ombreVisee = null;
    o.combat = true; this.ombreEnCombat = o;
    sfx.critique();
    if (!calme()) this.tweens.add({targets: o.s, y: o.s.y - 6, duration: 140, yoyo: true, ease: "Quad.easeOut"});
    const lancer = () => commencerCombat(o.region, false);
    if (typeof fermerEtoile === "function") {
      const [x, y] = this.ecranDe(o.s.x, o.s.y - o.s.displayHeight / 2);
      this.time.delayedCall(TEST ? 0 : 200, () => fermerEtoile(x, y).then(lancer));
    } else {
      this.cameras.main.flash(250, 255, 255, 255);
      this.time.delayedCall(TEST ? 0 : 350, lancer);
    }
  }
  // back from a fight (js/jeu/lanceur.js, retourMonde): the beaten Ombre vanishes, signs, doors and companion are
  // redrawn
  apresCombat({gagne}){
    this.verrou = false; this.chemin = []; this.pnjVise = null;
    window.__calme = performance.now() + 400;   // the second tap of a double tap on « Continuer » does not walk
    const o = this.ombreEnCombat;
    this.ombres.apres(o, gagne); this.ombreEnCombat = null;
    this.majCompagnon(); this.majPanneaux(); this.portes.maj(); this.jardin.maj(); this.maison.maj();
    cadrerPanneauxHD(this, this.panneaux, true);   // the bar is back, its pill a little wider: the signs at once
    this.guide.retour();
    if (typeof jouerAmbiance === "function") jouerAmbiance("village");
    if (this.interieur && gagne) sortirMaison();   // the chief consoled: out in front of the house, where the village celebrates
  }
}
