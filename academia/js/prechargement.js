/* Académia : les dessins des menus préparés d'avance, en temps libre, pour qu'un menu montre les siens dès qu'il
   s'ouvre (la planche d'un personnage : js/sprite_dom.js ; un portrait, les ronds du plan : imageReessayee,
   js/jeu/lanceur.js). Phaser charge ses dessins à lui par XHR : les images de l'interface ne les retrouvent pas et
   les redemandent. Rien ne part avant que le lieu réponde (la scène Monde créée), puis deux images à la fois (une
   seule sur un appareil de quatre cœurs ou moins), quand le navigateur est libre, qu'aucune scène ne charge et que le
   village ne montre rien (un moment de son histoire, une porte), hors des combats ; une image qui ne vient pas en
   10 s est laissée :
   1. à l'arrivée dans un lieu : au village l'Arbre-Monde d'abord (il parle à l'arrivée quand un badge est à fêter),
      les portraits de ceux qui parlent là, le chef derrière la porte du fond d'une maison (ou l'Ombre qui la garde),
      l'équipe du sac (chaque compagnon à son stade, les silhouettes de ceux à libérer), les trois formes du
      compagnon qui suit le héros, puis le plan du village (on y va à pied : il vient après le sac) ;
   2. le sac ouvert, en images légères : les trois formes des autres compagnons libérés (leur fiche) ; en haute
      définition, dont les planches sont grandes, seulement celles de la carte que le doigt touche (celles de la
      carte touchée avant sont rendues) ;
   3. à l'accueil d'un jeu qui n'a encore aucune partie : les sept héros de la création.
   Jamais tout le jeu : une image est tenue tant qu'elle sert au lieu, 24 au plus (la plus ancienne est rendue) ; son
   fichier reste en mémoire ; son décodage, fait d'avance, peut être jeté par le navigateur. À l'arrivée dans un autre
   lieu, les autres sont rendues, et ce qui était encore en route pour l'ancien n'est plus tenu. Ce qui n'est pas prêt
   à temps a son dessin d'attente (classe `dessin-attente`, style.css). */
const PRECHARGE = {file: [], tenues: new Map(), enCours: false, lieu: 0, duLieu: new Set(), carte: []};
const TENUES_MAX = 24, DECODE_MAX_MS = 10000;
const BOUCLES = (navigator.hardwareConcurrency || 4) <= 4 ? 1 : 2;

// a promise that ends at the latest after `ms` (a request that never answers does not stop the preparation)
const auPlusTard = (promesse, ms) => Promise.race([promesse, new Promise(ok => setTimeout(ok, ms))]);
// one picture asked and decoded, then held (moved to the end of the held ones when it is asked again; the oldest
// given back beyond TENUES_MAX); one that fails or does not come in time is not held
function tenirImage(src){
  const t = PRECHARGE.tenues;
  if (t.has(src)) { const i = t.get(src); t.delete(src); t.set(src, i); return Promise.resolve(); }
  const i = new Image(); i.decoding = "async"; i.src = src;
  t.set(src, i);
  while (t.size > TENUES_MAX) t.delete(t.keys().next().value);
  const lacher = () => { if (t.get(src) === i) t.delete(src); };
  const delai = new Promise((ok, non) => setTimeout(non, DECODE_MAX_MS));
  return Promise.race([i.decode(), delai]).catch(lacher);
}
const pngAtlas = cle => `${DOSSIER_HD}/${typeAtlas(cle)}/${cle}.png`;
// a character's sheet as the menus show it (imageHD): its frames, then its picture, unless the child has left the
// place meanwhile
const tenirAtlas = cle => {
  const lieu = PRECHARGE.lieu;
  return atlasJSON(cle, typeAtlas(cle)).then(a => a && lieu === PRECHARGE.lieu ? tenirImage(pngAtlas(cle)) : null);
};
const srcPrecharge = x => x.atlas ? pngAtlas(x.atlas) : x.src;

// the game is busy: a scene loads its own drawings (in its preload too), a fight is on, the page is not seen, the
// village shows something (a moment of its story, a door passed: it does not answer the child then)
const preparationOccupee = () => {
  const m = JEU.scene.getScene("monde");
  return document.hidden || ecranCourant === "combat" || (!!m && m.sys.isActive() && (!!m.moment || !!m.verrou))
    || JEU.scene.getScenes(false).some(s => s.load && s.load.isLoading());
};
// a free moment of the page (the village draws every frame: never more than 300 ms of waiting); the file and its
// decoding go on outside the page's thread
const tempsLibre = () => new Promise(ok => "requestIdleCallback" in window ? requestIdleCallback(() => ok(), {timeout: 300}) : setTimeout(ok, 100));
async function preparerSuivant(){
  PRECHARGE.enCours = true;
  const suite = async () => {
    while (PRECHARGE.file.length) {
      await tempsLibre();
      if (preparationOccupee()) { await new Promise(ok => setTimeout(ok, 400)); continue; }
      const x = PRECHARGE.file.shift();
      if (x) await auPlusTard(x.atlas ? tenirAtlas(x.atlas) : tenirImage(x.src), DECODE_MAX_MS);
    }
  };
  try { await Promise.all(Array.from({length: BOUCLES}, suite)); } finally { PRECHARGE.enCours = false; }
}
// what a screen will show ({atlas: key} or {src}), after what is already asked, or before it (`devant`)
function preparer(liste, devant){
  const vus = new Set(), neufs = [];
  liste.forEach(x => {
    const s = x && srcPrecharge(x);
    if (!s || vus.has(s)) return;
    vus.add(s);
    if (PRECHARGE.tenues.has(s) && (!x.atlas || ATLAS[x.atlas])) tenirImage(s);   // already there: kept a little longer
    else neufs.push(x);
  });
  const reste = PRECHARGE.file.filter(x => !vus.has(srcPrecharge(x)));
  PRECHARGE.file = devant ? [...neufs, ...reste] : [...reste, ...neufs];
  if (!PRECHARGE.enCours) preparerSuivant();
}

// the team of the bag: each companion at its stage, the ones still to free in silhouette (the first stage)
function dessinsEquipe(p){
  const a = actif(), l = a ? [{atlas: cleDe(a)}] : [];
  Object.keys(FAMILLES).forEach(f => { const c = p.compagnons.find(x => x.famille === f); l.push({atlas: c ? cleDe(c) : f + "1"}); });
  return a ? [...l, ...stadesDe(a.famille).map(k => ({atlas: a.famille + k}))] : l;   // and the card of the one who follows the hero
}
// the map of the village: its background and its five rounds (js/plan_village.js)
const dessinsPlan = () => typeof PLAN_LIEUX === "object"
  ? ["plan_fond", ...Object.keys(PLAN_LIEUX).map(id => "picto_" + id)].map(n => ({src: `${dossierQuartiers()}${n}.png`})) : [];
// a place answers: what its menus will show, first; what was held for the place before is given back
function arriveeLieu(){
  const m = JEU.scene.getScene("monde"), p = P();
  if (!m || !m.carte || !p) return;
  PRECHARGE.lieu++;
  const village = !m.interieur && !m.quartier && !m.ile;
  const parlent = [...(m.carte.pnj || []).map(n => n.cle), ...(village ? ["passeur"] : []), "sage"].filter(k => typeAtlas(k) === "humains");
  const porte = m.interieur && ((p.regions[m.interieur] || {}).etape || 0) >= ETAPES ? CLES_BOSS[m.interieur] : CLES_OMBRES["Néantik"];
  const liste = [
    village && typeof etatArbre === "function" ? {src: `${dossierPlace()}arbre_monde_${Math.max(0, etatArbre())}.png`} : null,
    ...parlent.map(k => ({src: `${DOSSIER_HD}/portraits/${k}.png`})),
    m.interieur ? {atlas: porte} : null,
    ...dessinsEquipe(p), ...(village ? dessinsPlan() : [])];
  const gardees = new Set(liste.filter(Boolean).map(srcPrecharge));
  [...PRECHARGE.tenues.keys()].forEach(s => { if (!gardees.has(s)) PRECHARGE.tenues.delete(s); });
  Object.assign(PRECHARGE, {file: [], duLieu: gardees, carte: []});
  preparer(liste, true);
}
// the order of the bag's cards, as js/equipe.js draws them (dessinerEquipe): the one who follows the hero, the other
// freed companions, then the ones to free
function ordreEquipe(p){
  const rang = f => { const c = p.compagnons.find(x => x.famille === f); return c ? (c.id === p.actif ? 0 : 1) : 2; };
  return Object.keys(FAMILLES).sort((a, b) => rang(a) - rang(b));
}
const formesCarte = f => stadesDe(f).map(k => ({atlas: f + k}));
// the bag is open, light pictures: the cards of the companions freed (their three forms), the one who follows the hero first
function sacOuvert(){
  const p = P(); if (!p || QUALITE === "hd") return;
  preparer(ordreEquipe(p).filter(f => p.compagnons.some(c => c.famille === f)).flatMap(formesCarte), true);
}
// high definition: the finger comes down on a card of a freed companion, its card opens at the touch: its three
// forms, and those of the card touched before are given back (but what the place itself holds: the team, the follower)
function carteTouchee(e){
  const p = P(), l = $("listeEquipe"), carte = e.target.closest && e.target.closest(".fiche, .vignette");
  if (!p || QUALITE !== "hd" || !carte || carte.parentElement !== l) return;
  const f = carte.dataset.famille || ordreEquipe(p)[[...l.children].indexOf(carte)];
  if (!f || !p.compagnons.some(c => c.famille === f)) return;
  const avant = PRECHARGE.carte.filter(s => !PRECHARGE.duLieu.has(s));
  avant.forEach(s => PRECHARGE.tenues.delete(s));
  PRECHARGE.file = PRECHARGE.file.filter(x => !avant.includes(srcPrecharge(x)));
  PRECHARGE.carte = formesCarte(f).map(srcPrecharge);
  preparer(formesCarte(f), true);
}
// the home screen of a game that has no Guardian yet: the child will choose a hero
function accueilSansPartie(){
  if (ecranCourant === "accueil" && !Object.keys(E.profils).length) preparer(HEROS_HD.map(cle => ({atlas: cle})));
}
document.addEventListener("ecran", e => { if (e.detail === "equipe") sacOuvert(); });
if ($("listeEquipe")) $("listeEquipe").addEventListener("pointerdown", carteTouchee);
function brancherPreparation(){
  const m = JEU.scene.getScene("monde");
  m.events.on("create", () => setTimeout(arriveeLieu, 300));
  m.events.on("shutdown", () => { PRECHARGE.file = []; PRECHARGE.lieu++; });   // the place is left: nothing more for it
  setTimeout(accueilSansPartie, 1500);   // after the village photographed for the home screens (js/jeu/vitrine.js)
}
if (window.__jeuPret) brancherPreparation(); else document.addEventListener("jeu-pret", brancherPreparation, {once: true});
