/* Académia : l'état du jeu, une partie par enfant retrouvée par son prénom, sauvegardée à chaque étape
   dans le navigateur (localStorage, l'équivalent moderne des cookies). Kezhan : « demander au début le nom
   de l'enfant, et save l'historique en fonction du nom ». Une copie de secours est gardée ; une partie abîmée ou
   d'une version plus ancienne est réparée ; deux onglets ouverts ne s'effacent pas la partie l'un de l'autre. */
const VERSION = "0.39";
const CLE = "academia.v1", CLE_COPIE = "academia.v1.copie";
const E = {profils: {}, courant: null};
const P = () => E.profils[E.courant] || null;

function nouveauProfil(nom, age){
  return {id: uid(), nom, age, cree: new Date().toISOString(), vu: new Date().toISOString(),
    etincelles: 0, jokers: {potion: 2, indice: 2, sablier: 1},
    compagnons: [], actif: null,          // {id, famille, niveau, xp, pv}
    regions: {},                          // id -> {niveau, etape, badges}
    maitrise: {},                         // notion -> {ok, ko, hist}  (hist: "1101…", the latest answers)
    erreurs: [],                          // missed questions, replayed by the next boss (revanche)
    hist: [],                             // fights: {t, region, gagne, xp, bonnes, total}
    // the album in the bag: Ombres consoled by kind {cle: count}, shiny ones met {cle: true}, stickers [{id, jour}],
    // mistakes repaired [{question, reponse, matiere, t}] (the latest 50)
    album: {ombres: {}, brillantes: {}, autocollants: [], reparees: []},
    missions: {jour: "", liste: []},      // the day's missions from the Sage: {id, texte, but, fait, autocollant}
    // the village's story: moments already seen (id -> ISO date; visite_<villager>, a visit of the day); mots: the
    // foreign words whose meaning the little one heard ("de:merci" -> times, js/mots_du_jeu.js)
    histoire: {mots: {}},
    // the foreign words met in the questions, for the album's picture book (js/mots_appris.js): "en:cat" -> {mot, sens,
    // image, vu, ok, jour, t}, vu the times asked, ok the times found (silhouette before, a star from three), t when
    // last met (ms)
    mots: {},
    accessoires: {possedes: [], porte: {}},   // bought from the merchant; porte: famille -> accessory worn
    temps: {},                            // time really played, per day ("2026-10-12" -> ms)
    // the village the child is in (LIEUX: the first village, the Île des Bâtisseurs) and where the hero stood in each
    // one ({x, y} in tiles; js/jeu/monde.js); the first village's is also kept in `position`, as the older versions read it
    lieu: "village", positions: {},
    plan: 2};                             // the map of the village the positions belong to (2: the large one of December 2026)
}
// the two villages, then the room of each house of the first one (js/jeu/carte_maison.js: "maison_<région>")
// and the quarters around the first village (js/quartiers.js: "quartier_<id>")
const LIEUX = ["village", "ile", ...["dojo", "albion", "germania", "duche", "jardin", "observatoire"].map(r => "maison_" + r),
  ...["ecole", "marche", "ferme", "foret", "plage"].map(q => "quartier_" + q),
  ...(typeof MONDE === "object" ? MONDE.ilots.map(i => "archipel_" + i.id) : [])];   // the islands of games (js/jeu/archipel.js)
const lieuDe = p => p && LIEUX.includes(p.lieu) ? p.lieu : "village";
const positionValide = c => !!c && typeof c === "object" && Number.isInteger(c.x) && Number.isInteger(c.y) && c.x >= 0 && c.y >= 0 && c.x < 200 && c.y < 200;
// where the hero stood in this village (null: never been there, the map's start then)
function positionDe(p, lieu){
  const c = p && p.positions && p.positions[lieu];
  return positionValide(c) ? c : null;
}
// the hero's tile in this village, kept with the game (sauver() is the caller's)
function garderPosition(p, lieu, c){
  if (!p || !LIEUX.includes(lieu) || !positionValide(c)) return;
  if (!p.positions || typeof p.positions !== "object" || Array.isArray(p.positions)) p.positions = {};
  p.positions[lieu] = {x: c.x, y: c.y};
  if (lieu === "village") p.position = {x: c.x, y: c.y};   // read by the older versions
}
const normNom = s => s.trim().toLowerCase().normalize("NFD").replace(/[̀-ͯ]/g, "");
function profilParNom(nom){ return Object.values(E.profils).find(p => normNom(p.nom) === normNom(nom)) || null; }

function lireSauvegarde(cle){
  try { const d = JSON.parse(localStorage.getItem(cle) || "null"); return d && d.profils && typeof d.profils === "object" ? d : null; }
  catch (e) { return null; }
}
// a game saved by an older version, or damaged: what is missing comes back with its starting value; unusable: left out
function reparer(p){
  if (!p || typeof p !== "object" || !p.id || !p.nom) return null;
  const base = nouveauProfil(String(p.nom), Number(p.age) || 6), q = {...base, ...p};
  const objet = v => !!v && typeof v === "object" && !Array.isArray(v);
  ["regions", "maitrise", "histoire", "temps"].forEach(k => { if (!objet(q[k])) q[k] = base[k]; });
  ["compagnons", "erreurs", "hist"].forEach(k => { if (!Array.isArray(q[k])) q[k] = []; });
  // the newer parts (0.11): each field back to its starting shape when it is missing or damaged
  const forme = (k, objets, listes) => {
    q[k] = objet(q[k]) ? {...base[k], ...q[k]} : base[k];
    objets.forEach(c => { if (!objet(q[k][c])) q[k][c] = {}; });
    listes.forEach(c => { if (!Array.isArray(q[k][c])) q[k][c] = []; });
  };
  forme("album", ["ombres", "brillantes"], ["autocollants", "reparees"]);
  forme("missions", [], ["liste"]); if (typeof q.missions.jour !== "string") q.missions.jour = "";
  forme("accessoires", ["porte"], ["possedes"]);
  // the words' meanings heard (js/mots_du_jeu.js): an older story has none, a damaged one starts again
  if (!objet(q.histoire.mots)) q.histoire = {...q.histoire, mots: {}};
  // the words met (the album's picture book): a damaged word is left out, its counts back to whole numbers, a damaged
  // meaning or picture dropped (a picture is six drawings at most, a number or a colour #RRGGBB)
  const image = v => typeof v === "string" && (/^#[0-9a-f]{6}$/i.test(v) || /^\d{1,3}$/.test(v)
    || (/^[\p{Extended_Pictographic}\p{Emoji_Modifier}‍️]+$/u.test(v) && (v.match(/\p{Extended_Pictographic}/gu) || []).length <= 6));
  q.mots = Object.fromEntries(Object.entries(objet(q.mots) ? q.mots : {}).filter(([, v]) => objet(v) && typeof v.mot === "string" && v.mot)
    .map(([k, v]) => { const w = {...v, vu: Math.max(0, Math.floor(Number(v.vu) || 0)), ok: Math.max(0, Math.floor(Number(v.ok) || 0))};
      if (!image(w.image)) delete w.image;
      if (typeof w.sens !== "string") delete w.sens;
      return [k, w]; }));
  q.jokers = {...base.jokers, ...(q.jokers && typeof q.jokers === "object" ? q.jokers : {})};
  q.compagnons = q.compagnons.filter(c => c && c.id && FAMILLES[c.famille]);
  if (!q.compagnons.some(c => c.id === q.actif)) q.actif = q.compagnons[0] ? q.compagnons[0].id : null;
  if (typeof reparerJardin === "function") q.jardin = reparerJardin(q.jardin);   // the child's garden (js/jardin.js)
  if (typeof reparerMaisons === "function") q.maisons = reparerMaisons(q.maisons);   // the things seen in the houses (js/maison_chose.js)
  if (typeof reparerChantiers === "function") q.chantiers = reparerChantiers(q.chantiers);   // the island's buildings (js/chantiers.js)
  if (typeof reparerQuartiers === "function") q.quartiers = reparerQuartiers(q.quartiers);   // the visits to the quarters (js/quartiers.js)
  if (typeof reparerSurprises === "function") q.surprises = reparerSurprises(q.surprises);   // the finds and the visitors (js/surprises.js)
  if (typeof reparerReserves === "function") q.reserves = reparerReserves(q.reserves);   // the places kept for the companions (js/lieux.js)
  if (typeof reparerHabitantsIle === "function") q.habitantsIle = reparerHabitantsIle(q.habitantsIle);   // the islanders come to the finished buildings (js/habitants_ile.js)
  // the village where the child is and the hero's tile in each one (the Île des Bâtisseurs): an older game is in the
  // first village, where its old `position` is; a damaged one starts again where each map starts
  q.lieu = lieuDe(q);
  const positions = objet(q.positions) ? q.positions : {};
  q.positions = {};
  LIEUX.forEach(l => { if (positionValide(positions[l])) q.positions[l] = {x: positions[l].x, y: positions[l].y}; });
  if (positionValide(q.position)) q.positions.village = {x: q.position.x, y: q.position.y};   // an older version may have walked since
  else delete q.position;
  // the small village of before (44 x 32): its square is six tiles further right and five further down now
  if (p.plan !== 2 && q.positions.village) q.position = q.positions.village = {x: q.positions.village.x + 6, y: q.positions.village.y + 5};
  q.plan = 2;
  return q;
}
function prendre(d){
  E.profils = {};
  Object.entries(d.profils).forEach(([id, p]) => { const q = reparer(p && {...p, id: p.id || id}); if (q) E.profils[q.id] = q; });
  E.courant = E.profils[d.courant] ? d.courant : null;
}
function charger(){
  const d = lireSauvegarde(CLE) || lireSauvegarde(CLE_COPIE);   // the main save unreadable: its copy
  if (d) prendre(d);
  // ask the browser not to evict a child's progress when space runs low
  try { if (navigator.storage && navigator.storage.persist) navigator.storage.persist(); } catch (e) {}
}
let pleinDit = false;
const supprimes = new Set();   // games removed in this tab: never brought back from another tab's save
function sauver(){
  const p = P(); if (p) p.vu = new Date().toISOString();
  // another tab may have saved another child meanwhile: the latest of each other game is kept, this one is written
  const ailleurs = lireSauvegarde(CLE);
  if (ailleurs) Object.entries(ailleurs.profils).forEach(([id, q]) => {
    if (id === E.courant || !q || supprimes.has(id)) return;
    const moi = E.profils[id];
    if (!moi || String(q.vu || "") > String(moi.vu || "")) { const r = reparer({...q, id}); if (r) E.profils[id] = r; }
  });
  try { const t = JSON.stringify(E); localStorage.setItem(CLE, t); localStorage.setItem(CLE_COPIE, t); }
  catch (e) { if (!pleinDit) { pleinDit = true; toast("La mémoire du navigateur est pleine : prévenez un parent"); } }
}
// another tab saved: the other children's games are refreshed here (never the one played in this tab)
if (typeof addEventListener === "function") addEventListener("storage", ev => {   // (not in the engine's simulation, tests/moteur.js)
  if (ev.key !== CLE || !ev.newValue) return;
  try {
    const d = JSON.parse(ev.newValue);
    Object.entries(d.profils || {}).forEach(([id, q]) => { if (id !== E.courant && !supprimes.has(id)) { const r = reparer(q && {...q, id}); if (r) E.profils[id] = r; } });
  } catch (x) {}
});
function choisirProfil(id){ E.courant = id; sauver(); }
function creerProfil(nom, age){
  const deja = profilParNom(nom);
  if (deja) { deja.age = age; choisirProfil(deja.id); return deja; }   // same name: the same child, same game
  const p = nouveauProfil(nom.trim(), age);
  E.profils[p.id] = p; choisirProfil(p.id);
  return p;
}
function supprimerProfil(id){ supprimes.add(id); delete E.profils[id]; if (typeof effacerJournal === "function") effacerJournal(id); if (E.courant === id) E.courant = null; sauver(); }

/* The site's players (../joueurs/joueurs.js, loaded after the game): read straight from the browser, so that the home
   screen shows the chosen child at once. A game belongs to the player it is linked to (joueurs-liens), else to the one
   of the same first name; without any player (the game packed alone), everything stays as before. */
function lireCle(cle){ try { const v = JSON.parse(localStorage.getItem(cle) || "null"); return v && typeof v === "object" ? v : {}; } catch (e) { return {}; } }
function joueursDuSite(){ const l = lireCle("joueurs-v1").liste; return Array.isArray(l) ? l.filter(j => j && j.id && j.nom) : []; }
function joueurActif(){ const id = lireCle("joueurs-v1").actif; return id && joueursDuSite().find(j => j.id === id) || null; }
function joueurDe(p){      // the player of this game, or null
  const l = joueursDuSite(), id = lireCle("joueurs-liens")["academia:" + p.id];
  return l.find(j => j.id === id) || l.find(j => j.academia === p.id) || l.find(j => normNom(j.nom) === normNom(p.nom)) || null;
}
// the game of the chosen player: the latest one if there are several
function partieDuJoueur(j){ return j && Object.values(E.profils).filter(p => (joueurDe(p) || {}).id === j.id).sort((a, b) => (b.vu || "").localeCompare(a.vu || ""))[0] || null; }
function suivreJoueur(){ const j = joueurActif(); if (j) { const p = partieDuJoueur(j); E.courant = p ? p.id : null; } }
function creerPourJoueur(j, age){
  const p = nouveauProfil(j.nom, age); E.profils[p.id] = p;
  try { localStorage.setItem("joueurs-liens", JSON.stringify({...lireCle("joueurs-liens"), ["academia:" + p.id]: j.id})); } catch (e) {}
  choisirProfil(p.id); return p;
}

/* companions of the current child */
const actif = () => { const p = P(); return p && p.compagnons.find(c => c.id === p.actif) || null; };
function ajouterCompagnon(famille, niveau = 1){
  const p = P(); if (p.compagnons.some(c => c.famille === famille)) return null;
  const c = {id: uid(), famille, niveau, xp: 0, pv: null};
  p.compagnons.push(c); if (!p.actif) p.actif = c.id;
  sauver(); return c;
}
function regionEtat(id){
  const p = P(); p.regions[id] = p.regions[id] || {niveau: 1, etape: 0, badges: 0};
  return p.regions[id];
}
function noterCombat(entree){
  const p = P(); p.hist.push({t: new Date().toISOString(), ...entree});
  if (typeof noterJournal === "function") noterJournal("combat", entree);   // the game journal (js/journal.js)
  if (p.hist.length > 300) p.hist.splice(0, p.hist.length - 300);
  sauver();
}
