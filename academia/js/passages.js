/* Académia : les passages vers les autres jeux du site. Un seul monde : le héros entre dans un lieu par un passage, joue, et
   revient au village au même endroit. Ouverts depuis le plan du village (js/plan_village.js). Quelle région mène à quel jeu,
   et ce que dit son guide : ../univers/carte.js ; titres et images : ../ile-des-jeux/jeux.js. Là où ces fichiers n'existent
   pas (le jeu emballé seul), le bouton ne paraît pas : rien ne casse. */
if (!ECRANS.includes("passages")) ECRANS.push("passages");
const PASSAGES = {pret: null, region: "", passe: ""};
function charger1(src){ return new Promise((ok, non) => { const s = document.createElement("script"); s.src = src; s.onload = ok; s.onerror = non; document.head.append(s); }); }
function preparerPassages(){
  return PASSAGES.pret = PASSAGES.pret || Promise.all([charger1("../univers/carte.js"), charger1("../ile-des-jeux/jeux.js")]).then(() => {
    PASSAGES.titres = {}; window.ILE_DES_JEUX.jeux.forEach(j => { PASSAGES.titres[j.dossier] = j.titre; });
    PASSAGES.regions = Object.keys(UNIVERS.regions).map(id => ({id, ...UNIVERS.regions[id], lieux: Object.keys(UNIVERS.lieux).filter(d => UNIVERS.lieux[d][0] === id && PASSAGES.titres[d])})).filter(r => r.lieux.length);
    $("btnPassages").hidden = false; return true;
  }).catch(() => false);
}
function direPassage(t){ ecrireIcones($("bullePassages"), affiche(t)); return dire(t); }
async function ouvrirPassages(){
  if (!P() || !await preparerPassages()) return;
  sfx.tap(); montrer("passages"); PASSAGES.passe = "";
  $("passagesRegions").replaceChildren(...PASSAGES.regions.map(r => {
    const b = el("button", "passage-region"), i = document.createElement("img"); b.type = "button"; b.dataset.region = r.id; i.alt = "";
    imageReessayee(i, `${DOSSIER_HD}/portraits/${r.guide}.png`); b.append(i, el("span", "", r.nom)); b.onclick = () => { sfx.tap(); montrerRegion(r.id, true); }; return b;
  }));
  montrerRegion(PASSAGES.region || PASSAGES.regions[0].id);
  direPassage("Où veux-tu partir à l'aventure ? Choisis un lieu, puis un passage.");
}
function montrerRegion(id, voix){
  const r = PASSAGES.regions.find(x => x.id === id); if (!r) return; PASSAGES.region = id; PASSAGES.passe = "";
  $("passagesRegions").querySelectorAll("button").forEach(b => { const ici = b.dataset.region === id; b.setAttribute("aria-pressed", ici); if (ici) b.scrollIntoView({block: "nearest", inline: "center"}); });
  imageReessayee($("passagesPortrait"), `${DOSSIER_HD}/portraits/${r.guide}.png`); $("btnPasser").hidden = true;
  $("passagesLieux").replaceChildren(...r.lieux.map(d => {
    const b = el("button", "passage"), i = document.createElement("img"); b.type = "button"; b.dataset.jeu = d; i.alt = ""; i.loading = "lazy";
    i.onerror = () => { i.onerror = null; i.src = `../${d}/apercu.jpg`; }; i.src = `../jeux/apercus/${d}.jpg`; b.append(i, el("span", "", PASSAGES.titres[d])); b.onclick = () => choisirPassage(d); return b;
  }));
  $("passagesLieux").scrollTop = 0; if (voix) direPassage(`${r.nom}. Choisis un passage !`);
}
// first touch: the guide says what waits there; the button (or a second touch) goes
function choisirPassage(d){
  if (PASSAGES.passe === d) return passer(d);
  sfx.tap(); PASSAGES.passe = d; $("passagesLieux").querySelectorAll("button").forEach(b => b.setAttribute("aria-pressed", b.dataset.jeu === d));
  $("btnPasser").hidden = false; $("btnPasser").onclick = () => passer(d); direPassage(UNIVERS.lieux[d][1]);
}
function passer(d){
  const p = P(), J = window.Joueurs; sauver(); taire();
  try {      // the same child on the other side (joueurs/ailleurs.js keeps who is who), and the way back (jeux/retour.js)
    const id = J && J.lire && J.lire("joueurs-liens", {})["academia:" + p.id]; if (id && J.un(id) && (!J.actif() || J.actif().id !== id)) J.choisir(id);
    sessionStorage.setItem("jeux-venu-de", JSON.stringify({de: "academia", dossier: d}));
  } catch (e) { console.warn(e); }
  fermerEtoile(innerWidth / 2, innerHeight / 2).then(() => { location.href = `../${d}/`; });
}
function fermerPassages(){ taire(); window.__calme = performance.now() + 250; montrer("monde"); }
$("btnPassages").addEventListener("click", ouvrirPassages);
$("btnFermerPassages").addEventListener("click", () => { sfx.tap(); fermerPassages(); });
// the page kept by the browser and shown again (its back button): the star opens
addEventListener("pageshow", e => { if (e.persisted) { ouvrirEtoile(); if (ecranCourant === "passages") fermerPassages(); } });
// back from a game: straight to the village, with the same child
async function reprendreVillage(){
  if (!/[?&]retour\b/.test(location.search)) return; history.replaceState(null, "", location.pathname + location.hash);
  while (!window.__pret) await new Promise(r => setTimeout(r, 100));
  const p = P(); if (p && p.compagnons.length && ecranCourant === "accueil") entrerMonde();
}
if (/^http/.test(location.protocol)) { addEventListener("load", preparerPassages); reprendreVillage(); }
