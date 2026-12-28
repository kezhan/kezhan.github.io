/* Académia : une chose d'une maison ou du village qui a sa carte dans les objets en volume du site (../cartes/objets.html).
   La toucher fait gagner sa carte ; sous la chose, un bouton montre la carte, et mène à l'objet, que l'on essaie en 3D.
   1. CARTES_OBJETS : "région:chose" -> [l'objet de ../cartes/objets/donnees.js, son nom]. L'objet n'est pas toujours la chose
      elle-même : l'aimant mène à la boussole. Le nom est celui de la carte (node cartes/outils/objets.js le contrôle).
   2. La carte se range dans l'album du même enfant (album.trouves, ../joueurs/joueurs.js) : une seule fois, sans rien enlever
      ni compter comme un essai réussi. Les choses touchées avant ce jour sont rangées aussi, à la première occasion.
   Sans les joueurs (la page ouverte sans le site), la chose reste comme avant. */
const CARTES_OBJETS = {
  "dojo:boulier": ["boulier", "Le boulier"], "dojo:balance": ["plateaux", "La balance à plateaux"],
  "albion:livre": ["plume", "La plume et l’encre"], "germania:contes": ["presse", "Les lettres mobiles"],
  "observatoire:lunette": ["lunette", "La lunette"], "observatoire:aimant": ["boussole", "La boussole"], "observatoire:globe": ["sextant", "Le sextant"],
  "plage:manche": ["cerfvolant", "Le cerf-volant"]
};
const joueurAcademia = (p = P()) => { const J = window.Joueurs; if (!J || !p) return null; const id = (J.lire("joueurs-liens", {}) || {})["academia:" + p.id]; return id && J.un(id) || null; };
// every card its touched things have won, put away in the child's album; the ones that are new
function rangerCartesObjets(){
  const J = window.Joueurs, j = joueurAcademia(); if (!j) return null;
  const vues = maisonsDe().vues, a = J.lire(J.album(j), {}), objet = v => !!v && typeof v === "object" && !Array.isArray(v), album = objet(a) ? a : {}, neuves = [];
  if (!objet(album.trouves)) album.trouves = {};
  Object.keys(CARTES_OBJETS).forEach(k => { const o = CARTES_OBJETS[k][0]; if (vues[k] > 0 && !album.trouves[o]) { album.trouves[o] = 1; neuves.push(o); } });
  if (neuves.length) J.ecrire(J.album(j), album);
  return neuves;
}
// the button under a thing seen close; true when its card has just been won
function montrerCarteObjet(c, place){
  document.querySelectorAll(".carte-objet").forEach(b => b.remove());
  const o = CARTES_OBJETS[cleChose(c)], neuves = o ? rangerCartesObjets() : null; if (!neuves) return false;
  const neuve = neuves.includes(o[0]), b = el("button", "carte-objet" + (neuve ? " neuve" : "")), im = document.createElement("img"), t = el("span");
  im.alt = ""; im.draggable = false; im.onerror = () => im.remove(); im.src = `../cartes/images/objet-${o[0]}.webp`;
  t.append(el("small", "", neuve ? "Nouvelle carte !" : "Ta carte"), el("b", "", affiche(o[1])));
  b.type = "button"; b.append(im, t); b.setAttribute("aria-label", `${o[1]} : l'essayer en 3D`); b.onclick = () => essayerObjet(o[0]);
  place.append(b);
  if (neuve && !calme()) b.animate([{transform: "translateY(30px) scale(.6) rotate(-8deg)", opacity: 0}, {transform: "scale(1.08) rotate(2deg)", opacity: 1, offset: .7}, {transform: "none"}], {duration: 700, delay: 300, fill: "backwards", easing: "ease-out"});
  return neuve;
}
// to the object, with the same child; its arrow comes back here (../cartes/commun.js, origine ; js/passages.js, reprendreVillage)
function essayerObjet(id){
  const J = window.Joueurs, j = joueurAcademia(), m = JEU.scene.getScene("monde");
  sfx.tap(); sauver(); taire(); if (m) m.verrou = true;
  if (j && (!J.actif() || J.actif().id !== j.id)) J.choisir(j.id);
  fermerEtoile(innerWidth / 2, innerHeight / 2).then(() => { location.href = `../cartes/objets.html#${id}`; });
}
