/* Académia : l'écran du sapin de Noël, ouvert en touchant le sapin de la place (js/jeu/noel_village.js). Le sapin en
   grand et les places de ses cinq boules, une par jour du 20 au 24 décembre : accrochée (de sa couleur), vide, celle
   d'aujourd'hui qui bat. Le Sage parle dans sa bulle (les mots luxembourgeois par les enregistrements de lod.lu), et un
   gros bouton :
   1. du 20 au 24 : une question à la hauteur de l'enfant (js/adaptatif.js, une matière par jour) ; juste, la boule du
      jour est accrochée (une par jour) et sa couleur est dite dans une langue ; fausse, rien n'est perdu, une autre
      question ;
   2. à partir du 25 et jusqu'au 6 janvier : le cadeau s'ouvre, des étincelles selon les boules et l'autocollant du
      sapin dans l'album, une seule fois par Noël ; ensuite, les vœux.
   Toucher une boule accrochée dit sa couleur (une langue après l'autre), le sapin et son étoile disent leur nom. Les
   règles et les dates sont dans js/fetes.js. */
if (!ECRANS.includes("noel")) ECRANS.push("noel");
const ECRAN_NOEL = {occupe: false, ouvert: false, tours: {}};
const BOULE_FEMININ = {rouge: "rouge", bleu: "bleue", jaune: "jaune", violet: "violette", blanc: "blanche"};

function annoncerNoel(texte, langue = "lb"){
  ecrireIcones($("bulleNoel"), affiche(texte));
  return direMixte(texte, {langue});
}
function ouvrirNoel(){
  const p = P(); if (!p || !momentNoel(p)) return;
  montrer("noel");
  imageReessayee($("noelPortrait"), `${DOSSIER_HD}/portraits/sage.png`);
  imageReessayee($("noelSapinImage"), `${dossierPlace()}sapin_noel.png`);
  $("panneauNoel").classList.add("cache");
  $("noelCadeau").hidden = true; ECRAN_NOEL.ouvert = false;
  dessinerNoel();
  const m = momentNoel(p), n = etatNoel(p).boules.length, petit = p.age <= 5;
  if (m === "cadeau") {
    const brille = n > 1 ? `Tes ${n} boules brillent sur le sapin, et il a` : n ? "Ta boule brille sur le sapin, et il a" : "Le sapin a";
    annoncerNoel(`${moisJourFete() === NOEL.jour ? "« Chrëschtdag » ! C'est Noël. " : ""}${brille} un cadeau pour toi. Touche le bouton pour l'ouvrir !`);
  } else if (m === "fete") direVoeux(p);
  else if (bouleDuJourAccrochee(p)) annoncerNoel(moisJourFete() === NOEL.veille ? "Ta dernière boule est accrochée, bravo ! Demain, c'est Noël : reviens voir le sapin."
    : "Ta boule d'aujourd'hui est accrochée, bravo ! Reviens demain pour la suivante.");
  else annoncerNoel(petit ? "Voici le sapin de Noël, « Chrëschtbeemchen » ! Touche le gros bouton : une bonne réponse accroche la boule d'aujourd'hui."
    : "Voici le sapin de Noël : en luxembourgeois, « Chrëschtbeemchen ». Chaque jour jusqu'au 24 décembre, une bonne réponse y accroche une boule, une « Kugel » !");
}
function fermerNoel(){
  if (ECRAN_NOEL.occupe) return;
  taire(); window.__calme = performance.now() + 250;
  montrer("monde");
  if (typeof majBarre === "function") majBarre();
}
// the wishes, once the gift is taken: « joyeux Noël », « bonne année » from the 1st of January, in the day's language
function direVoeux(p = P()){
  const v = voeuNoel(), suite = etatNoel(p).boules.length ? "Touche une boule : elle te dit sa couleur." : "Touche le sapin : il te dit son nom.";
  if (!v) return annoncerNoel(`Joyeux Noël ! ${suite}`);
  return annoncerNoel(`« ${v.mot.replace(/[!?.]+$/, "")} » ! ${v.cle === "bonne_annee" ? "Bonne année" : "Joyeux Noël"} ! ${suite}`, v.langue);
}

function dessinerNoel(){
  const p = P(), m = momentNoel(p), cadeau = m === "cadeau";
  $("noelEtincelles").textContent = p.etincelles;
  $("noel").dataset.moment = m || "";
  $("noelBoules").replaceChildren(...boulesNoel(p).map((b, i) => {
    const v = el("button", "boule-noel"), [hx, hy] = NOEL_BOULES[i];
    v.type = "button";
    v.dataset.etat = b.accrochee ? "accrochee" : b.aujourdhui ? "jour" : b.passe ? "passe" : "avenir";
    v.dataset.jour = b.jour; v.dataset.couleur = b.couleur;
    v.style.left = `${hx / 288 * 100}%`; v.style.top = `${hy / NOEL_HAUTEUR * 100}%`;
    v.setAttribute("aria-label", b.accrochee ? `La boule ${BOULE_FEMININ[b.couleur]}` : `La boule du ${b.jour} décembre`);
    if (b.accrochee) { const im = el("img"); im.alt = ""; im.src = `${dossierPlace()}boule_${b.couleur}.png`; v.append(im); }
    v.onclick = () => toucherBoule(i);
    return v;
  }));
  const b = $("btnNoel");
  b.replaceChildren(); b.className = "gros vert";
  if (ECRAN_NOEL.ouvert || !m || m === "fete") { b.dataset.etat = "fini"; b.append("Continuer ", iconeDom("suivant")); b.setAttribute("aria-label", "Continuer"); }
  else if (cadeau) { b.dataset.etat = "cadeau"; b.append(iconeDom("cadeau"), " Ouvrir"); b.setAttribute("aria-label", "Ouvrir le cadeau"); }
  else if (bouleDuJourAccrochee(p)) { b.dataset.etat = "demain"; b.classList.add("attente"); b.append(iconeDom("boule"), " Demain"); b.setAttribute("aria-label", "Reviens demain"); }
  else { b.dataset.etat = "question"; b.append(iconeDom("boule"), " Question"); b.setAttribute("aria-label", "Une question pour la boule du jour"); }
}

// a ball's colour in a language, by its recording: the day's language first, then each touch the next one
function couleurBoule(couleur, tour){
  const d = LANGUES_JOUR.indexOf(langueDuJour()) + (tour || 0);
  for (let k = 0; k < LANGUES_JOUR.length; k++) { const m = motDuJeu(couleur, LANGUES_JOUR[(d + k) % LANGUES_JOUR.length]); if (m) return m; }
  return null;
}
const boutonBoule = i => $("noelBoules").children[i] || null;
function toucherBoule(i){
  if (ECRAN_NOEL.occupe) return;
  const b = boulesNoel()[i], v = boutonBoule(i);
  if (!b) return;
  sfx.tap();
  if (b.accrochee) {
    const t = ECRAN_NOEL.tours[b.couleur] = (ECRAN_NOEL.tours[b.couleur] ?? -1) + 1, m = couleurBoule(b.couleur, t);
    if (v && !calme()) v.animate([{transform: "translate(-50%, -57%) rotate(0)"}, {transform: "translate(-50%, -57%) rotate(12deg)"},
      {transform: "translate(-50%, -57%) rotate(-10deg)"}, {transform: "translate(-50%, -57%) rotate(0)"}], {duration: 700});
    if (!m) return;
    taire(); bulleMot(v, m); direMot(m);
    return;
  }
  if (b.aujourdhui && $("btnNoel").dataset.etat === "question") return boutonNoel();
  annoncerNoel(!b.passe ? "Celle-là, c'est pour un autre jour !" : bouleDuJourAccrochee() ? "Une boule par jour : reviens demain pour la suivante !"
    : "Une boule par jour : accroche celle d'aujourd'hui !");
}
// the tree or its star touched: its name in Luxembourgish, by its recording
function toucherSapin(cle, ancre){
  if (ECRAN_NOEL.occupe) return;
  const m = motDuJeu(cle, "lb");
  sfx.tap();
  if (!m) return;
  taire(); bulleMot(ancre, m); direMot(m);
}

// a question of the child's level; the subject changes with the day
function questionNoel(){
  const ms = REGIONS.map(r => r.matiere), d = Number(moisJourFete().slice(3)) || 0;
  for (let k = 0; k < ms.length; k++) { const q = tirer(ms[(d + k) % ms.length], "rapide"); if (q) return q; }
  return null;
}
async function boutonNoel(){
  if (ECRAN_NOEL.occupe) return;
  sfx.tap();
  const etat = $("btnNoel").dataset.etat, p = P();
  if (etat === "fini") return fermerNoel();
  if (etat === "cadeau") return ouvrirCadeauNoel();
  if (etat === "demain") return annoncerNoel("Ta boule d'aujourd'hui est déjà accrochée. Reviens demain !");
  const q = questionNoel();
  if (!q) return annoncerNoel("Pas de question pour l'instant : reviens dans un moment !");
  ECRAN_NOEL.occupe = true;
  const panneau = $("panneauNoel"), ecran = $("noel");
  ecran.classList.add("question");
  try {
    const r = await poserQuestion(panneau, q, {titre: "La boule du jour", jokers: false});
    noter(q, r.juste);
    panneau.classList.add("cache"); ecran.classList.remove("question");
    if (!r.juste) return annoncerNoel("Presque ! Rien n'est perdu : touche le bouton pour une autre question.");
    const b = bouleDuJour();
    if (!b || !accrocherBoule(p)) { dessinerNoel(); return annoncerNoel("Bravo, c'est juste !"); }   // the day changed during the question
    dessinerNoel();
    sfx.niveau(); if (typeof jouerSon === "function") jouerSon("scintille");
    const v = boutonBoule(b.index);
    if (v && !calme()) { const r2 = v.getBoundingClientRect(); jaillir(r2.left + r2.width / 2, r2.top + r2.height / 2, {pieces: ["etoile_p", "etincelle_p"], n: 12}); }
    const fin = moisJourFete() === NOEL.veille ? " Demain, c'est Noël : reviens voir le sapin !" : " Reviens demain pour la suivante !";
    apresRedit(() => $("noel").hidden ? null : direBouleAccrochee(b, v, fin));
  } finally {
    ECRAN_NOEL.occupe = false; panneau.classList.add("cache"); ecran.classList.remove("question");
  }
}
// « Bravo ! Ta boule bleue est accrochée. En anglais, bleu se dit « blue » ! », the colour by its recording
function direBouleAccrochee(b, v, fin){
  const m = couleurBoule(b.couleur, 0), debut = `Bravo ! Ta boule ${BOULE_FEMININ[b.couleur]} est accrochée.`;
  if (!m) return annoncerNoel(debut + fin);
  ECRAN_NOEL.tours[b.couleur] = 0;
  if (v) bulleMot(v, m, {ms: 4500});
  return annoncerNoel(`${debut} En ${m.nom}, ${b.couleur} se dit « ${m.mot} » !${fin}`, m.langue);
}
// the tree's gift: the étincelles and the sticker, shown and said
function ouvrirCadeauNoel(){
  const g = donnerCadeauNoel();
  if (!g) return fermerNoel();
  ECRAN_NOEL.ouvert = true;
  const z = $("noelCadeau"), im = el("img"), t = el("b");
  im.alt = ""; im.src = AUTOCOLLANTS[NOEL.autocollant].image;
  t.append("+" + g.etincelles + " ", iconeDom("etincelle"));
  z.replaceChildren(im, t); z.hidden = false;
  dessinerNoel();
  sfx.victoire();
  if (!calme()) { const r = z.getBoundingClientRect(); jaillir(r.left + r.width / 2, r.top + r.height / 2, {pieces: ["etoile", "etincelle", "etoile_p"], n: 24}); }
  annoncerNoel(P().age <= 5 ? `${g.etincelles} étincelles et l'autocollant du sapin pour toi ! « Schéi Chrëschtdeeg » !`
    : `${g.etincelles} étincelles pour toi, et l'autocollant du sapin dans ton album ! Un cadeau, en luxembourgeois, c'est un « Kaddo ». « Schéi Chrëschtdeeg » !`);
}

// the screen's buttons; Escape on a PC and the back button of the Android app close it through FERMETURES (js/demarrage.js)
$("btnFermerNoel").onclick = () => { sfx.tap(); fermerNoel(); };
$("btnNoel").onclick = () => boutonNoel();
$("noelSapinImage").onclick = () => toucherSapin("sapin", $("noelSapinImage"));
$("noelEtoile").onclick = () => toucherSapin("etoile_sapin", $("noelEtoile"));
