/* Académia : la page « Maisons » de l'album du sac (js/album.js), les choses des salles des six maisons
   (js/jeu/carte_maison.js, MAISONS) que l'enfant a touchées, gardées dans P().maisons.vues (js/maison_chose.js).
   1. Une ligne par maison : son petit dessin, son nom et le compte de ses choses trouvées (« 3 sur 4 »), puis ses
      quatre choses, en couleur une fois touchées dans la salle, en silhouette avant, sans nom (« ??? »).
   2. Toucher une chose trouvée la fait redire comme dans la salle : dans une maison de langue, d'abord son nom dans la
      langue de la maison par son enregistrement (motChose), puis une de ses choses vraies, à la hauteur de l'enfant
      (le grand : dits, la petite : petit), la dernière entendue d'abord, puis tour à tour. Une silhouette dit
      seulement qu'elle n'est pas encore trouvée, et dans quelle maison ; le nom d'une maison dit son compte.
   La page se range après les autres (PAGES_ALBUM) ; trop pleine pour l'écran, elle se tourne avec les flèches de
   l'album (paginer). Elle lit la partie sans rien y écrire. */
// the houses in the order of the map, each with its four things and whether each was touched
function maisonsAlbum(p = P()){
  const m = p && p.maisons && typeof p.maisons === "object" ? p.maisons : {}, vues = m.vues && typeof m.vues === "object" ? m.vues : {};
  return REGIONS.filter(r => MAISONS[r.id]).map(r => {
    const choses = MAISONS[r.id].choses.map(c => ({...c, region: r.id, vues: Math.max(0, Math.floor(Number(vues[`${r.id}:${c.id}`]) || 0))}));
    return {r, choses, trouvees: choses.filter(c => c.vues > 0).length};
  });
}
const comptesMaisonsAlbum = () => { const l = maisonsAlbum(); return {trouvees: l.reduce((n, m) => n + m.trouvees, 0), total: l.reduce((n, m) => n + m.choses.length, 0)}; };
// the album's last page; its tab shows the abacus of the Dojo, the first thing of the first house
function dessinPageMaisons(){
  const i = document.createElement("img");
  i.alt = ""; i.draggable = false; imageReessayee(i, srcChose({region: "dojo", id: "boulier"}));
  return i;
}
if (!PAGES_ALBUM.some(pg => pg.id === "maisons")) PAGES_ALBUM.push({id: "maisons", titre: "Maisons", dessin: dessinPageMaisons,
  dit: "Les choses des six maisons ! Celles que tu as touchées sont en couleur : touche-les, elles te redisent leur secret.",
  compte: () => (m => `${m.trouvees}/${m.total}`)(comptesMaisonsAlbum())});
const enLettresMaison = n => ["zéro", "une", "deux", "trois", "quatre"][n] || String(n);   // things are feminine: « une chose »
const nomMaisonAlbum = r => majuscule(({"du ": "le ", "de la ": "la ", "de l'": "l'"}[DE_REGION[r.id]] || "") + r.nom);   // « Le Dojo des Nombres »

// a house's row: its picture, its name and its count, then its four things
function ligneMaisonAlbum(m){
  const l = el("div", "ligne-maison"), tete = el("button", "tete-maison"), nom = el("b"), choses = el("div", "choses-maison");
  l.dataset.region = m.r.id;
  nom.textContent = affiche(m.r.nom);
  tete.append(iconeDom(`maison_${m.r.id}`), nom, el("span", "compte-page", `${m.trouvees} sur ${m.choses.length}`));
  tete.setAttribute("aria-label", `${m.r.nom} : ${m.trouvees} sur ${m.choses.length}`);
  tete.onclick = () => {
    sfx.tap(); sauterDessin(tete.firstChild);
    const n = m.trouvees, total = enLettresMaison(m.choses.length), reste = m.choses.length - n;
    dire(!n ? `${nomMaisonAlbum(m.r)} : ses ${total} choses t'attendent dans sa salle. Va les toucher !`
      : !reste ? `${nomMaisonAlbum(m.r)} : tu as trouvé ses ${total} choses, bravo !`
      : `${nomMaisonAlbum(m.r)} : tu as trouvé ${enLettresMaison(n)} chose${n > 1 ? "s" : ""} sur ${total}. ${reste === 1 ? "La dernière t'attend" : "Les autres t'attendent"} dans sa salle !`);
  };
  m.choses.forEach(c => choses.append(caseChoseAlbum(c)));
  l.append(tete, choses);
  return l;
}

// a thing's place: its drawing in colour once touched (its name, and in a house of a language its word there), else
// its silhouette and « ??? »; a case of a house of a language always has the line of its word (empty before), so that a
// row keeps its height when a thing is found (the album's leaves are measured once, js/album.js, paginer)
const TOURS_CHOSES_ALBUM = {};   // in this sitting, per child and thing: the true thing said last, and the looks it counted
function caseChoseAlbum(c){
  const vue = c.vues > 0, b = el("button", "case-chose" + (vue ? " vue" : "")), cadre = el("span", "cadre"), nom = el("b"), fig = document.createElement("img");
  fig.alt = ""; fig.draggable = false; imageReessayee(fig, srcChose(c));
  b.dataset.chose = cleChose(c);
  cadre.append(fig);
  nom.textContent = vue ? affiche(majuscule(c.nom.replace(/^(le |la |les |l')/, ""))) : "???";   // « Chat du bord », as the finds
  b.append(cadre, nom);
  const m = vue ? motChose(c) : null;
  if (m || LANGUE_MAISON[c.region]) { const w = el("small", "mot-chose"); if (m) w.lang = m.langue; w.textContent = m ? m.mot : " "; b.append(w); }
  b.setAttribute("aria-label", vue ? c.nom : "Pas encore trouvée");
  b.onclick = () => { sfx.tap(); sauterDessin(fig); redireChoseAlbum(c); };
  return b;
}
// what a touched thing says again: its name (in the house's language first, by its recording), then one of its true
// things for this child; a silhouette, only that it waits in its house
function redireChoseAlbum(c){
  const r = regionDe(c.region), petit = !!P() && P().age <= 5;
  if (!(c.vues > 0)) return dire(`Pas encore trouvée ! Elle t'attend dans la salle ${DE_REGION[r.id] || "de "}${r.nom}.`);
  // the last one heard in the room first, then in turn; touched again in the room since: from its last one again
  const dits = (petit && c.petit) || c.dits, k = `${P().id}|${cleChose(c)}`, t = TOURS_CHOSES_ALBUM[k];
  const n = (TOURS_CHOSES_ALBUM[k] = t && t.vues === c.vues ? {vues: c.vues, n: t.n + 1} : {vues: c.vues, n: c.vues - 1}).n;
  const m = motChose(c), nom = m ? `« ${m.mot} » : c'est « ${m.sens} », en ${m.nom} ! ` : `${majuscule(c.nom)} ! `;
  const texte = nom + dits[n % dits.length];
  return m ? direMixte(texte, {langue: m.langue}) : dire(texte);
}
