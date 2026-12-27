/* Académia : les habitants des bâtiments finis, sur l'Île des Bâtisseurs (qui ils sont, ce qu'ils disent, l'état :
   js/habitants_ile.js). Tenus par js/jeu/chantiers_ile.js, qui leur passe le toucher et l'arrivée du héros comme pour
   un terrain.
   1. Chaque bâtiment fini a son habitant debout devant lui (HABITANTS_ILE, case), qui respire et salue de temps en
      temps comme les habitants du village (js/jeu/vie_village.js) ; sa case est bloquée, et il est l'un des habitants
      de la scène (Monde.pnj : il souhaite « Bless you! » au compagnon qui éternue près de lui).
   2. La dernière étape bâtie, au retour de l'écran du chantier : l'habitant arrive en marchant sur le chemin qui vient
      du ponton (ses derniers pas), lève les bras dans des étincelles, puis se présente dans la bulle du village : son
      bonjour par l'enregistrement, puis qui il est. Pendant ce temps, l'île ne raconte rien d'autre.
   3. Toucher l'habitant (son dessin, sa case ou celle de sa tête) : le héros va à côté de lui, puis, selon le jour
      (visiteHabitantIle), un dialogue (un mot de sa langue d'abord, js/jeu/ile_village.js, salutIle) ou sa petite
      question, sur l'écran d'une chose (js/maison_chose.js, ouvrirChose).
   Rien ne bouge quand l'enfant demande le calme : il est là, et se présente. */
const PAS_HABITANT_MS = 260, PAS_ARRIVEE = 7;   // the arrival: how long a step lasts, how many of the last steps are walked

class HabitantsIle {
  constructor(chantiers){
    this.ch = chantiers; this.s = chantiers.s; this.n = {};   // building -> its islander (a villager of the scene: cle, nom, x, y, dir, s)
    // the drawings of the islanders who are there, and of the next ones (a building at its last step), early
    const cles = Object.keys(HABITANTS_ILE).filter(id => etapeChantier(id) >= CHANTIER_FINI - 1).map(id => HABITANTS_ILE[id].cle);
    if (chargerAtlas(this.s, cles).length && !this.s.load.isLoading()) this.s.load.start();
    batimentsFinis().forEach(id => this.maj(id, false));
    this.s.events.once("shutdown", () => { if (this.s.histoire && this.arrivees) this.s.histoire.occupee = false; });
  }
  // the islander of a building as the game has it: there once it is finished; `arrive`: it was just finished before
  // the child's eyes, he walks in and introduces himself
  maj(id, arrive){
    const h = HABITANTS_ILE[id], s = this.s;
    if (!h || this.n[id] || !chantierFini(id)) return;
    const n = this.n[id] = {cle: h.cle, nom: h.nom, x: h.case.x, y: h.case.y, dir: 0, batiment: id, dit: [presentationHabitantIle(id)], arrive: !arrive};
    s.carte.bloque[n.y][n.x] = true;   // nobody walks through him
    this.degager(n);
    if (arrive) return this.arriver(n);
    n.s = s.vie.habitant(n);
    s.pnj.push(n);   // a villager of the scene (the sneeze's « Bless you! »); a walking one only once on his tile
  }
  // a game saved with the hero (or his companion) on the islander's tile: they step onto the first free tile beside it
  degager(n){
    const s = this.s, sur = c => !!c && c.x === n.x && c.y === n.y;
    const libre = (o = {}) => [[0, 1], [1, 0], [-1, 0], [0, -1], [1, 1], [-1, 1], [1, -1], [-1, -1]].map(([a, b]) => ({x: n.x + a, y: n.y + b}))
      .find(v => s.libre(v.x, v.y) && !(v.x === o.x && v.y === o.y));
    if (sur(s.case)) {
      const v = libre();
      if (v) { s.case = v; poserSprite(s.heros, v.x, v.y).setDepth(profondeur(v.y, 6)); }
    }
    const t = s.traces && s.traces[0];
    if (sur(t)) {
      const v = libre(s.case) || {...s.case};
      s.traces[0] = v;
      if (s.compagnon) poserSprite(s.compagnon, v.x, v.y).setDepth(profondeur(v.y, 4));
    }
  }
  // the way from the pier to his tile (the shortest, on the free tiles), its last steps only: [[x, y], ...]
  chemin(n){
    const c = this.s.carte, a = c.arrivee || c.depart, cle = (x, y) => x + "," + y, vu = new Map([[cle(a.x, a.y), null]]), file = [[a.x, a.y]];
    while (file.length) {
      const [x, y] = file.shift();
      if (x === n.x && y === n.y) {
        const l = [];
        for (let k = cle(x, y); k; k = vu.get(k)) l.unshift(k.split(",").map(Number));
        return l.slice(-PAS_ARRIVEE - 1);
      }
      for (const [dx, dy] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) {
        const u = x + dx, v = y + dy, k = cle(u, v);
        if (vu.has(k) || u < 0 || v < 0 || u >= LARG || v >= HAUT || (c.bloque[v][u] && !(u === n.x && v === n.y))) continue;
        vu.set(k, cle(x, y)); file.push([u, v]);
      }
    }
    return [[n.x, n.y]];   // no way from the pier: he is just there
  }
  // he walks in (at once when the child asks for calm), then introduces himself; the island tells nothing else meanwhile
  arriver(n){
    const s = this.s, l = calme() ? [[n.x, n.y]] : this.chemin(n), [x0, y0] = l[0];
    const sp = n.s = spriteHumain(s, n.cle, x0, y0, true).setDepth(profondeur(y0));
    sp.dirRepos = DIRS[n.dir]; ombreAuSolHD(s, sp);
    if (!calme()) { sp.setAlpha(0); s.tweens.add({targets: sp, alpha: 1, duration: 300}); }
    quandAtlas(s, n.cle, () => { this.taire(true); this.marcher(n, l.slice(1)); });
  }
  // the island tells nothing else while an islander walks in and introduces himself (30 s at most, whatever happens)
  taire(oui){
    const s = this.s;
    this.arrivees = Math.max(0, (this.arrivees || 0) + (oui ? 1 : -1));
    if (s.histoire) s.histoire.occupee = this.arrivees > 0;
    if (oui) s.time.delayedCall(30000, () => { if (this.arrivees > 0) { this.arrivees = 0; if (s.histoire) s.histoire.occupee = false; } });
  }
  marcher(n, reste){
    const s = this.s, sp = n.s, suiv = reste.shift();
    if (!sp || !sp.active) return;
    if (!suiv) return this.arrivee(n);
    const [x, y] = suiv, dx = x * CASE + 8 - sp.x, dy = y * CASE + sp.dy - sp.y;
    marcherHumain(sp, Math.abs(dx) > Math.abs(dy) ? (dx > 0 ? "droite" : "gauche") : dy > 0 ? "bas" : "haut", PAS_HABITANT_MS);
    sp.setDepth(profondeur(y));
    s.tweens.add({targets: sp, x: x * CASE + 8, y: y * CASE + sp.dy, duration: TEST ? 1 : PAS_HABITANT_MS, onComplete: () => this.marcher(n, reste)});
  }
  // on his tile: he faces the child and raises his arms in sparkles, joins the villagers who wave, and says who he is
  arrivee(n){
    const s = this.s, sp = n.s;
    reposHumain(sp, sp.dirRepos); sp.setAlpha(1);
    s.vie.habitants.push(sp); s.pnj.push(n);
    n.arrive = true;
    if (typeof jouerSon === "function") jouerSon("scintille");
    if (!calme()) {
      effetHD(s, "apparition", sp.x, sp.y - 12, 26, sp.depth + 1);
      for (let i = 0; i < 5; i++) effetHD(s, "toucher", sp.x + (Math.random() - .5) * 22, sp.y - 4 - Math.random() * 24, 10, sp.depth + 1);
    }
    s.vie.saluer(sp, 1800);
    this.presenter(n).catch(e => console.error(e)).then(() => this.taire(false));
  }
  // once: his hello by its recording (its meaning for the little one, the first times), then who he is, in French.
  // Never over what the child asked for meanwhile (a building touched, a villager, a dialogue), never twice: his
  // arrival is noted only once he has said who he is, whole, with nothing said in between; otherwise he says it at the
  // first touch (js/habitants_ile.js, visiteHabitantIle)
  async presenter(n){
    const id = n.batiment, m = bonjourHabitantIle(id), venu = () => !!habitantsIleDe().venus[id];
    const libre = () => this.s.sys.isActive() && ecranCourant === "monde" && !dialogueOuvert() && !venu();
    const parle = () => typeof voixEnCours === "function" && voixEnCours();
    // a voice without a bubble nor a dialogue (the guide's hint, the companion's name): he waits for its end, 8 s at most
    for (let k = 0; k < 16 && libre() && !bulleVillageOuverte() && parle(); k++) await wait(500);
    if (!libre() || bulleVillageOuverte() || parle()) return;
    if (m) {
      const fin = bulleMotVillage(n.cle, n.nom, m), moi = bulleVillage.n;
      if (VISITES_HABITANTS[n.cle] === undefined) VISITES_HABITANTS[n.cle] = 0;   // his first touch says his next word
      await fin;
      if (bulleVillage.n !== moi) return;   // another bubble took its place: the child is busy elsewhere
    }
    if (!libre()) return;
    const g = generation, fin = bulleVillage(n.cle, n.nom, `${presentationHabitantIle(id)} Touche-moi pour me parler !`), moi = bulleVillage.n;
    await fin;
    if (bulleVillage.n === moi && generation === g + 1 && ecranCourant === "monde" && !venu()) noterVisiteHabitantIle(id, "arrivee");
  }

  // the islander under a touch: his drawing (a finger is wide), his tile or the one of his head; with the tile beside
  // him where the hero stands to talk (null: he cannot be reached)
  sous(wx, wy){
    const s = this.s, x = Math.floor(wx / CASE), y = Math.floor(wy / CASE);
    const n = Object.values(this.n).find(q => q.arrive && q.s && q.s.active && ((q.x === x && (q.y === y || q.y === y + 1))
      || (dessine(q.s) && Phaser.Geom.Rectangle.Contains(Phaser.Geom.Rectangle.Inflate(q.s.getBounds(), 2, 2), wx, wy))));
    if (!n) return null;
    const ch = s.chercher(n.x, n.y);
    if (!ch) return null;
    const devant = ch.length ? {x: ch[ch.length - 1][0], y: ch[ch.length - 1][1]} : {...s.case};
    return {id: n.batiment, habitant: n, devant};
  }
  // touched: he waves at once
  fremir(t){ this.s.vie.saluer(t.habitant.s); }
  // the hero is beside him: he talks (a dialogue), or asks his question (the screen of a thing)
  parler(t){
    const s = this.s, n = t.habitant, id = n.batiment, dx = n.x - s.case.x, dy = n.y - s.case.y;
    s.chemin = []; s.pnjVise = null; s.arreter();
    reposHumain(s.heros, Math.abs(dx) > Math.abs(dy) ? (dx > 0 ? "droite" : "gauche") : dy < 0 ? "haut" : "bas");
    const visite = visiteHabitantIle(id);
    noterVisiteHabitantIle(id, visite);
    if (visite === "question") {
      s.vie.saluer(n.s, 900);
      if (typeof jouerSon === "function") jouerSon("scintille");
      ouvrirChose(choseHabitantIle(id));
      if (id === "moulin") this.ailes();
      return;
    }
    n.dit = lignesHabitantIle(id, visite);
    s.parler(n);   // his word first (js/jeu/ile_village.js, HistoireIle.lignes), then his lines
  }
  // the mill on the question's screen has its sails, turning on its hub, as on its building site (js/chantier_vue.js)
  ailes(){
    const d = $("choseDessin"), im = d.querySelector("img"), nom = `moulin_${CHANTIER_FINI}`, [w, h] = IMAGES_CHANTIERS[nom], [x, y] = POINTS_CHANTIERS.moulin.moyeu;
    if (!im) return;
    const boite = el("div", "chantier-dessin"), a = imgChantier("moulin_ailes", "ailes");
    boite.style.aspectRatio = `${w} / ${h}`; im.classList.add("batiment");
    a.style.left = `${50 + x * 8 / w * 100}%`; a.style.top = `${100 + y * 8 / h * 100}%`; a.style.width = `${IMAGES_CHANTIERS.moulin_ailes[0] / w * 100}%`;
    boite.append(im, a); d.replaceChildren(boite);
  }
}
