/* Académia : le moteur Phaser et les passages entre l'accueil, le village, les maisons et les combats.
   La boîte de dialogue est dans js/dialogue.js. */
// the canvas has RATIO pixels per CSS pixel (js/jeu/qualite.js) and is shown at the window's size: sharp drawings on a tablet
const tailleToile = () => [Math.round(innerWidth * RATIO), Math.round(innerHeight * RATIO)];
// a picture that never came is drawn as nothing, never as the engine's black square with a green cross
const TRANSPARENT = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAC0lEQVR4nGNgQAcAABIAAXfx+gAAAAAASUVORK5CYII=";
const JEU = new Phaser.Game({
  type: Phaser.AUTO, parent: "jeu", backgroundColor: "#14304A", images: {missing: TRANSPARENT},
  audio: {noAudio: true},   // the game's voice and sounds do not go through Phaser (no idle audio context)
  scale: {mode: Phaser.Scale.NONE, width: tailleToile()[0], height: tailleToile()[1], zoom: 1 / RATIO},
  scene: [Chargement, Monde, SceneCombat, Vitrine, Traversee]   // Traversee: the boat between the villages (js/jeu/traversee.js)
});
// the canvas follows the window and a turned tablet (each scene redraws itself on the resize event)
let minuteurToile = null;
const recaler = () => {
  if (!JEU.isBooted) return;
  const [w, h] = tailleToile();
  if (w !== JEU.scale.width || h !== JEU.scale.height) { JEU.scale.resize(w, h); JEU.scale.setZoom(1 / RATIO); }
};
addEventListener("resize", () => { clearTimeout(minuteurToile); minuteurToile = setTimeout(recaler, 80); });
if (screen.orientation) screen.orientation.addEventListener("change", () => setTimeout(recaler, 150));

// the village, whatever the way in (new Guardian, a profile touched, a known first name): it always answers the child
function entrerMonde(apres){
  if (!window.__jeuPret) {   // slow network: the images are not loaded yet, the village waits for them
    if (!entrerMonde.attente) {
      entrerMonde.attente = true; toast("⏳ Le village se prépare…", 60000); iconiser($("toast"));
      document.addEventListener("jeu-pret", () => { entrerMonde.attente = false; $("toast").hidden = true; entrerMonde(apres); }, {once: true});
    }
    return;
  }
  fermerDialogue();
  montrer("monde");
  if (JEU.scene.isActive("vitrine")) JEU.scene.stop("vitrine");
  if (JEU.scene.isActive("monde") || JEU.scene.isSleeping("monde")) JEU.scene.stop("monde");
  if (apres) JEU.scene.getScene("monde").events.once("create", apres);
  JEU.scene.start("monde");
  majBarre();
}
// the fight is against the very Ombre touched in the grass: its kind, shining or not (js/jeu/ombres_village.js)
function commencerCombat(regionId, boss){
  const m = JEU.scene.getScene("monde"), o = !boss && m && m.ombreEnCombat;
  JEU.scene.sleep("monde");
  lancerCombat(regionId, boss, o && o.region === regionId ? {cle: o.cle, brillante: o.brillante} : null);
}
// to the boss, through the open door of his room: the scene holds still and the screen closes in a star on the door
// (js/transition.js, when the fights have it); the door is the one at the back of the house's room
// (js/jeu/interieur_maison.js), or the house's own when the fight is asked from the village
function entrerChezLeChef(regionId){
  const m = JEU.scene.getScene("monde"), p = m && (m.interieur ? m.maison.centre : m.portes && m.portes.portes[regionId]);
  if (typeof fermerEtoile !== "function" || !p || !m.sys.isActive()) return commencerCombat(regionId, true);
  m.verrou = true; m.chemin = [];
  const [x, y] = m.ecranDe(p.x, p.y);
  fermerEtoile(x, y).then(() => commencerCombat(regionId, true));
}
// back from a fight; `resultat` ({gagne}) tells the village whether the Ombre that was touched is beaten
function retourMonde(resultat){
  if (JEU.scene.isActive("combat")) JEU.scene.stop("combat");
  montrer("monde"); majBarre();
  const m = JEU.scene.getScene("monde");
  if (JEU.scene.isSleeping("monde")) JEU.scene.wake("monde");
  if (m && m.apresCombat) m.apresCombat(resultat || {gagne: false});
}
// a face in the interface: asked again twice (slow network) under a new address; its waiting drawing until it comes
// (.dessin-attente, style.css)
function imageReessayee(img, url){
  let n = 0;
  img.classList.add("dessin-attente"); img.onload = () => img.classList.remove("dessin-attente");
  img.onerror = () => { if (++n < ESSAIS_MAX) img.src = `${url}?essai=${n}`; else { img.onerror = null; img.classList.remove("dessin-attente"); ECHECS.add(url.split("/").pop()); } };
  img.src = url;
  if (img.complete && img.naturalWidth) img.classList.remove("dessin-attente");
}
function majBarre(){
  const p = P(); if (!p) return;
  $("gNom").textContent = p.nom; $("gEtincelles").textContent = p.etincelles;
  imageReessayee($("gPortrait"), `${DOSSIER_HD}/portraits/${herosHD(p)}.webp`);
}

// through a house's door, one way or the other: the place changes (P().lieu, js/etat.js) and the scene starts again
// there, after a short fade
const PORTE = {franchie: false};
function franchirPorte(lieu){
  const p = P(), m = JEU.scene.getScene("monde"); if (!p) return;
  if (typeof jouerSon === "function") jouerSon("porte");
  p.lieu = lieu; sauver();
  PORTE.franchie = true;
  if (TEST || !m || !m.sys.isActive()) return entrerMonde();
  m.verrou = true; m.chemin = [];
  m.cameras.main.fadeOut(180, 20, 48, 74);
  m.time.delayedCall(190, () => entrerMonde());
}
// a house of the village: its door opens at once, from the first visit, on its room (js/jeu/carte_maison.js), where
// the hero walks with his companion. He comes in on the doormat every time, and will come back in front of the house
function entrerMaison(regionId){
  const p = P(), m = JEU.scene.getScene("monde");
  if (typeof MAISONS !== "object" || !MAISONS[regionId]) return porteDuChef(regionId);
  if (m && m.case && !m.interieur) garderPosition(p, m.lieu, m.case);
  if (p.positions) delete p.positions[lieuMaison(regionId)];
  if (typeof noterJournal === "function") noterJournal("maison", {m: regionId});
  franchirPorte(lieuMaison(regionId));
}
// out by the doormat: back in the village, in front of the house
function sortirMaison(){ franchirPorte("village"); }

// the door at the back of a house's room: the chief's, open from the first visit (nothing has to be done before). The buttons are said aloud; up to 5 years old, one big button with the
// swords, named by the voice; walking away (a touch on the room) is « not now »
function porteDuChef(regionId){
  const r = regionDe(regionId);
  const nom = `${r.icone} ${r.nom}`;   // the house's drawn symbol before its name (js/icones.js)
  if (typeof jouerSon === "function") jouerSon("porte");
  const entrer = () => entrerChezLeChef(regionId), boss = CLES_BOSS[regionId];
  // a language house: the chief welcomes the child in its language first, written and said by its own recording
  // (« Welcome! », « Willkommen! », « Wëllkomm »; its meaning for the little one, the first times)
  const w = LANGUE_MAISON[regionId] && typeof motDuJeu === "function" ? motDuJeu("bienvenue", LANGUE_MAISON[regionId]) : null;
  const accueil = w ? `« ${w.mot} »${sensADire(w) ? ` : c'est « ${w.sens} », en ${w.nom} !` : ""} ` : "", langue = w ? {langue: w.langue} : {};
  const Le = (/^[AEIOUYÉ]/.test(r.boss) ? "L'" : "Le ") + r.boss;      // « L'Esprit des Traditions »
  if (P().age <= 5) return dialogue(nom, boss, [`${accueil}🔓 La porte est ouverte : ${Le.replace("L", "l")} t'attend !`],
    [{texte: "⚔️", classe: "epees", aide: "Entrer", dit: "Touche les épées pour entrer !", action: entrer}], {quitter: true, ...langue});
  // one chief can be listened to first (js/jeu/parler_chef.js): one more button, after the usual two
  const parler = typeof peutParlerAuChef === "function" && peutParlerAuChef(regionId), doux = typeof chefAdouci === "function" && chefAdouci(regionId);
  const revenu = !doux && typeof chefCompris === "function" && chefCompris(regionId);
  dialogue(nom, boss, [`${accueil}🔓 La porte s'ouvre… ` + (doux ? `${Le} t'a écouté : il se battra moins fort.` : revenu ? "« Tu es revenu, comme promis ! »" : `${Le} t'attend derrière !`)], [
    {texte: "⚔️ Entrer", dit: "Touche Entrer pour le combattre,", action: entrer},
    {texte: "↩️ Pas maintenant", dit: parler ? "Pas maintenant pour rester ici," : "ou Pas maintenant pour rester ici.", action: () => {}},
    ...(parler ? [{texte: "Lui parler", dit: "ou Lui parler, pour comprendre.", action: () => parlerAuChef(regionId, entrer)}] : [])], {quitter: true, ...langue});
}
