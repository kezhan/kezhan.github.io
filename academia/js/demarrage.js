/* Académia : lancement. Charge la partie et les questions, branche les boutons des menus, puis reprend là où l'enfant
   s'était arrêté. Ouvert comme un fichier, ou arrivé sans un de ses scripts, il ne démarre pas : l'écran de secours
   d'index.html le dit. */
async function demarrer(){
  if (location.protocol === "file:" || (window.__scriptsManquants || []).length) return;
  // installable app, playable offline (GitHub Pages is https): the worker starts keeping the game from the first visit
  if ("serviceWorker" in navigator && location.protocol === "https:") navigator.serviceWorker.register("sw.js").catch(() => {});
  charger();
  suivreJoueur();   // the child chosen on the site is the one who plays here (js/etat.js)
  $("btnNouveau").onclick = () => { sfx.tap(); if (joueurActif() && partieDuJoueur(joueurActif())) changerJoueur(); else ouvrirCreation(); };
  $("btnNouveau").disabled = false;
  $("version").textContent = `version ${VERSION} · images ${QUALITE === "hd" ? "haute définition" : "légères"}`;
  $("btnCreer").onclick = () => { sfx.tap(); creer(); };
  $("nomGardien").onkeydown = e => { if (e.key === "Enter") creer(); };
  document.querySelector("[data-retour]").onclick = () => { sfx.tap(); taire(); ouvrirAccueil(); };
  // the bag, and the grown-ups' corner that opens from it by a long press (js/parents.js)
  $("btnEquipe").onclick = () => { sfx.tap(); taire(); ouvrirEquipe(); };
  $("btnFermerEquipe").onclick = () => { sfx.tap(); fermerEquipe(); };
  $("equipe").onclick = e => { if (e.target === e.currentTarget) { sfx.tap(); fermerEquipe(); } };
  appuiLong($("btnParents"), APPUI_PARENTS_MS, () => { sfx.juste(); ouvrirParents(); });
  $("btnFermerJardin").onclick = () => { sfx.tap(); fermerJardin(); };   // the garden (js/jardin_vue.js)
  $("btnFermerChantier").onclick = () => { sfx.tap(); fermerChantier(); };   // a building site of the island (js/chantier_vue.js)
  $("btnConstruire").onclick = () => construireEtape();
  $("btnFermerReserve").onclick = () => { sfx.tap(); fermerLieu(); };   // a place kept for a companion (js/lieu_vue.js)
  $("btnReserve").onclick = () => boutonLieu();
  $("btnFermerCoupole").onclick = () => { sfx.tap(); fermerCoupole(); };   // the dome of the Observatoire (js/coupole.js)
  $("btnVue_planetes").onclick = () => { sfx.tap(); vueCoupole("planetes"); };
  $("btnVue_terre").onclick = () => { sfx.tap(); vueCoupole("terre"); };
  $("btnExerciceCoupole").onclick = () => exerciceCoupole();
  $("btnFermerChose").onclick = () => { sfx.tap(); fermerChose(); };   // a thing of a house's room (js/maison_chose.js)
  $("btnExerciceChose").onclick = () => exerciceChose();
  $("btnFermerPlan").onclick = () => { sfx.tap(); fermerPlan(); };
  $("btnFermerKleeschen").onclick = () => { sfx.tap(); fermerKleeschen(); };   // the Kleeschen's slippers (js/kleeschen.js)
  $("btnKleeschen").onclick = () => boutonKleeschen();
  $("btnFermerBoutique").onclick = () => { sfx.tap(); fermerBoutique(); };   // the merchant's shop (js/marchand.js)
  $("boutique").onclick = e => { if (e.target === e.currentTarget) { sfx.tap(); fermerBoutique(); } };
  $("btnFermerParents").onclick = () => { sfx.tap(); fermerParents(); };
  $("parents").onclick = e => { if (e.target === e.currentTarget) { sfx.tap(); fermerParents(); } };
  document.querySelectorAll("#ongletsParents button").forEach(b => { b.onclick = () => { sfx.tap(); ongletParents(b.dataset.onglet); }; });
  $("btnChanger").onclick = () => { sfx.tap(); taire(); fermerDialogue(); JEU.scene.stop("monde"); ouvrirAccueil(); };
  // on a PC: Escape closes what is open on top (fermerOuvert; not from the first-name field), Enter or Space moves a
  // dialogue on (never through its choice buttons)
  document.addEventListener("keydown", e => {
    if (e.key === "Escape" && !e.repeat && e.target.id !== "nomGardien" && fermerOuvert()) return sfx.tap();
    const d = $("dialogue");
    if ((e.key === "Enter" || e.key === " ") && !e.repeat && !d.hidden && d.onclick && !e.target.closest("button, input")) { e.preventDefault(); d.onclick(); }
  });
  ouvrirAccueil();
  await chargerQuestions();
  chargerLexiqueLb();   // the Luxembourgish recordings' lexicon, ready before the first correction (js/voix.js)
  if (!window.__jeuPret) await new Promise(r => document.addEventListener("jeu-pret", r, {once: true}));
  window.__pret = true;
}
// what Escape (on a PC) and the Android app's back button close, the one on top first: a dialogue (its next line, the
// last one closed as if the child walked away, no choice made), the garden's seeds, then the screen open over the
// village; every screen of ECRANS (js/outils.js) is here, or has nothing to close (the village, a fight, its end card,
// the crossing, the home screen; the new Guardian's two screens go back home), as tests/recette_clavier.py checks
const FERMETURES = [["dialogue", () => { if (!avancerDialogue()) fermerDialogue(); }], ["grainesJardin", () => { $("grainesJardin").hidden = true; }], ["noel", () => fermerNoel()],
  ["jardin", () => fermerJardin()], ["chantier", () => fermerChantier()], ["reserve", () => fermerLieu()], ["coupole", () => fermerCoupole()],
  ["chose", () => fermerChose()], ["passages", () => fermerPassages()], ["plan", () => fermerPlan()], ["kleeschen", () => fermerKleeschen()], ["missions", () => fermerMissions()],
  ["boutique", () => fermerBoutique()], ["parents", () => fermerParents()], ["equipe", () => fermerEquipe()]];
// true when something was open (a screen busy with its exercise stays, the key or the button does nothing more)
function fermerOuvert(){
  const f = FERMETURES.find(([id]) => $(id) && !$(id).closest("[hidden]"));
  if (f) { f[1](); return true; }
  if (ecranCourant === "choix" && P() && P().compagnons.length) return true;   // the companion just chosen: the village comes
  if (ecranCourant === "creation" || ecranCourant === "choix") { ouvrirAccueil(); return true; }
  return false;
}
// the Android app's back button (android/): closes what is open, else the app steps aside
window.retourAndroid = () => fermerOuvert();
demarrer().catch(e => { console.error(e); if (typeof ecranIncomplet === "function") ecranIncomplet(); });
