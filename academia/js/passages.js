/* Académia : la carte des îles, pour aller vite (ticket D8). Ouverte de partout (bouton de la carte, en haut ; le plan du village ;
   le passeur) : on touche une île, puis un jeu, et l'on y est. « S'y promener » débarque sur l'île, où le héros marche d'un jeu à
   l'autre (js/jeu/archipel.js). Les deux façons restent toujours possibles. De retour d'un jeu, l'enfant retrouve l'endroit d'où il
   était parti : devant le bâtiment s'il y était venu à pied, sur la carte s'il était venu par elle.
   Îles, titres, images et mots du guide viennent de ../jeux/monde.js, ../ile-des-jeux/jeux.js et ../univers/carte.js. Là où ces
   fichiers n'existent pas (le jeu emballé seul), les boutons ne paraissent pas : rien ne casse. */
if (!ECRANS.includes("passages")) ECRANS.push("passages");
const PASSAGES = {ile: "", passe: ""}, PASSAGES_LIEU = "academia-carte";
function direPassage(t){ ecrireIcones($("bullePassages"), affiche(t)); return dire(t); }
const vueIle = i => `../jeux/monde/ilot-${i.id}.webp`;
function ouvrirPassages(ile){
  if (!P() || !ILES.length) return;
  sfx.tap(); montrer("passages"); PASSAGES.passe = ""; $("toast").hidden = true;
  if (ileDe(ile)) return montrerIle(ile, false);
  const ici = archipelDuLieu(lieuDe(P()));
  PASSAGES.ile = ""; $("passages").classList.remove("une"); $("passagesTitre").textContent = "La carte des îles"; $("btnIles").hidden = $("btnPasser").hidden = $("btnPromener").hidden = true;
  $("passagesLieux").replaceChildren(...ILES.map(i => {
    const b = el("button", "passage-ile"), im = document.createElement("img"); b.type = "button"; b.dataset.ile = i.id; b.style.setProperty("--ile", i.couleur); im.alt = ""; im.src = vueIle(i);
    b.append(im, el("span", "", i.nom)); if (i.id === ici) { b.classList.add("ici"); b.append(el("em", "", "Tu es ici")); } b.onclick = () => { sfx.tap(); montrerIle(i.id, true); }; return b;
  }));
  $("passagesLieux").scrollTop = 0; direPassage("Sur quelle île veux-tu aller ?");
}
function montrerIle(id, voix){
  const i = ileDe(id); if (!i) return; PASSAGES.ile = id; PASSAGES.passe = "";
  $("passages").classList.add("une"); $("passagesTitre").textContent = i.nom; $("btnIles").hidden = false; $("btnPasser").hidden = true; $("btnPromener").hidden = !archipelPossible();
  $("btnPromener").onclick = () => { sfx.tap(); taire(); montrer("monde"); if (archipelDuLieu(lieuDe(P())) !== id) allerIle(id); };
  $("passagesLieux").replaceChildren(...i.jeux.map(d => {
    const b = el("button", "passage"), im = document.createElement("img"); b.type = "button"; b.dataset.jeu = d; im.alt = ""; im.loading = "lazy";
    im.onerror = () => { im.onerror = null; im.src = `../jeux/apercus/${d}.jpg`; }; im.src = `../jeux/monde/${d}.webp`; b.append(im, el("span", "", titreJeu(d))); b.onclick = () => choisirPassage(d); return b;
  }));
  $("passagesLieux").scrollTop = 0; direPassage(`${voix ? i.nom + ". " : ""}Choisis un jeu${$("btnPromener").hidden ? " !" : ", ou promène-toi sur l'île !"}`);
}
// first touch: the guide says what waits there; the button (or a second touch) goes
function choisirPassage(d){
  if (PASSAGES.passe === d) return passer(d);
  sfx.tap(); PASSAGES.passe = d; $("passagesLieux").querySelectorAll("button").forEach(b => b.setAttribute("aria-pressed", b.dataset.jeu === d));
  $("btnPasser").hidden = false; $("btnPromener").hidden = true; $("btnPasser").onclick = () => passer(d); direPassage(motJeu(d) || titreJeu(d) + " !");
}
function passer(d, par){
  const p = P(), J = window.Joueurs, m = JEU.scene.getScene("monde"); sauver(); taire(); if (m) m.verrou = true;
  try {      // the same child on the other side (joueurs/ailleurs.js keeps who is who), and the way back (jeux/retour.js)
    const id = J && J.lire && J.lire("joueurs-liens", {})["academia:" + p.id]; if (id && J.un(id) && (!J.actif() || J.actif().id !== id)) J.choisir(id);
    sessionStorage.setItem("jeux-venu-de", JSON.stringify({de: "academia", dossier: d}));
    if (par === "pied") sessionStorage.removeItem(PASSAGES_LIEU); else sessionStorage.setItem(PASSAGES_LIEU, PASSAGES.ile);
  } catch (e) { console.warn(e); }
  fermerEtoile(innerWidth / 2, innerHeight / 2).then(() => { location.href = `../${d}/`; });
}
function fermerPassages(){ taire(); window.__calme = performance.now() + 250; montrer("monde"); }
$("btnPassages").addEventListener("click", () => ouvrirPassages());
$("btnCarte").addEventListener("click", () => ouvrirPassages());
$("btnIles").addEventListener("click", () => ouvrirPassages());
$("btnFermerPassages").addEventListener("click", () => { sfx.tap(); fermerPassages(); });
$("btnPassages").hidden = $("btnCarte").hidden = !ILES.length;
// the page kept by the browser and shown again (its back button): the star opens
addEventListener("pageshow", e => { if (e.persisted) { const m = JEU.scene.getScene("monde"); if (m) m.verrou = false; ouvrirEtoile(); } });
// back from a game: straight to where the child was, with the same child; on the map again if he had left by it
async function reprendreVillage(){
  if (!/[?&]retour\b/.test(location.search)) return; history.replaceState(null, "", location.pathname + location.hash);
  while (!window.__pret) await new Promise(r => setTimeout(r, 100));
  const p = P(); if (!p || !p.compagnons.length || ecranCourant !== "accueil") return;
  let ile = null; try { ile = sessionStorage.getItem(PASSAGES_LIEU); sessionStorage.removeItem(PASSAGES_LIEU); } catch (e) { /* no memory: the village */ }
  entrerMonde(() => { if (ileDe(ile)) setTimeout(() => ouvrirPassages(ile), 0); });
}
if (/^http/.test(location.protocol)) reprendreVillage();
