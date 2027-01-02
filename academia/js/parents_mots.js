/* Académia : l'onglet « Mots » du coin des parents (Kezhan, 13/10/2026 : « revoir tout et donner des opportunités pour
   apprendre » ; lot D du ticket apprendre-partout, conception/audit_apprendre.md, proposition 24). De quoi prolonger
   le jeu à la maison, à table ou dans la voiture :
   1. Par langue (anglais, allemand, luxembourgeois), les mots et petites phrases que ce Gardien a rencontrés dans ses
      questions de langue ces sept derniers jours, les réussis d'abord, le plus récent en tête : ce que garde déjà
      js/mots_appris.js (P().mots, motsRencontres), rien de nouveau n'est noté ici. Chacun écrit, avec son sens en
      français, combien de fois il a été trouvé, le jour où il a été vu, et un bouton qui fait entendre son
      enregistrement.
   2. Les phrases de tous les jours à redire à la maison (bonjour, merci, bon appétit, à tes souhaits, bonne nuit…),
      dans les trois langues, seulement celles qui ont leur enregistrement (js/mots_du_jeu.js, motDuJeu).
   Le bouton ne joue que l'enregistrement, revérifié au moment de jouer (un index réécrit par les outils des voix peut
   l'avoir perdu : le bouton s'efface et le mot reste écrit), jamais une voix du navigateur, même quand le fichier ne
   vient pas (hors ligne, pas encore gardé par le service worker : ecouterEnregistrement se tait et le dit, là où
   dire() prendrait la voix du navigateur) ; il ne dit pas le sens et ne compte rien pour la petite (ce qu'elle entend
   en jouant, sensADire, reste à elle). Un Gardien qui n'a encore rien rencontré, ou rien cette semaine, lit une
   phrase qui le dit. */
const JOURS_MOTS_PARENTS = 7;
// the everyday phrases, in the order of a day
const PHRASES_MAISON = ["bonjour", "bonjour_matin", "comment_vas_tu", "je_vais_bien", "merci", "bon_appetit", "a_tes_souhaits",
  "bravo", "bonne_chance", "bonne_journee", "au_revoir", "bonsoir", "bonne_nuit", "je_t_aime"];

// the recordings of a word, piece after piece as js/voix.js cuts it (a piece that does not play is asked once more),
// and nothing else: where dire() would fall back on the browser's voice, the button stays silent and says so.
// Luxembourgish never falls back (direLb)
async function ecouterEnregistrement(mot, langue){
  if (langue === "lb" || TEST) return dire(mot, langue);
  taire(); const moi = generation;
  await chargerVoixEtrangeres();
  if (moi !== generation) return;
  signalerVoix(true);   // the music steps back (js/sons.js)
  for (const m of morceauxEtrangers(sansEmoji(mot))) {
    const f = fichierVoix(m, langue);
    if (moi !== generation) return;
    if (!f || !((await jouerEnregistrement(f)) || (moi === generation && await jouerEnregistrement(f + "?essai=1")))) {
      if (moi === generation) { signalerVoix(false); toast("Enregistrement pas encore disponible (réseau ?)"); }
      return;
    }
  }
  if (moi === generation) signalerVoix(false);
}
// a word written in its language, after the button that plays its recording (shown once the recordings' indexes say
// it has one)
function motEcoute(mot, langue){
  const s = el("span", "mot-parents"), b = el("button", "ecouter-mot"), m = el("b", "mot-etranger");
  b.append(iconeDom("haut_parleur"));
  b.setAttribute("aria-label", `Écouter « ${mot} »`); b.title = "Écouter";
  b.dataset.mot = mot; b.dataset.langue = langue;
  m.lang = langue; m.textContent = mot;
  b.onclick = () => {
    sfx.tap(); sauterDessin(b.firstChild);
    motsPrets().then(() => {
      if (motEnregistre(mot, langue)) return ecouterEnregistrement(mot, langue);
      b.hidden = true; toast("Pas d'enregistrement pour ce mot dans le jeu");
    });
  };
  motsPrets().then(() => { if (!motEnregistre(mot, langue)) b.hidden = true; });
  s.append(b, m);
  return s;
}
// « aujourd'hui », « hier », or the day (« mer. 25 nov. »)
function jourParents(j){
  if (!/^\d{4}-\d\d-\d\d$/.test(String(j || ""))) return "";
  if (j === jour()) return "aujourd'hui";
  if (j === jour(Date.now() - 864e5)) return "hier";
  const [a, m, d] = j.split("-").map(Number);
  return new Date(a, m - 1, d).toLocaleDateString(window.Langues && Langues.active ? (Langues.langue === "en" ? "en-GB" : Langues.langue) : "fr-FR", {weekday: "short", day: "numeric", month: "short"});
}
const plurielParents = (n, mot) => `${n} ${mot}${n > 1 ? "s" : ""}`;
// French typography: no line break before « ? », « ! » or « : », nor between a number and its word
const insecParents = t => String(t || "").replace(/ ([?!:;])/g, "\u00A0$1").replace(/(\d) /g, "$1\u00A0");

function vueMots(v){
  const p = P(), depuis = jour(Date.now() - (JOURS_MOTS_PARENTS - 1) * 864e5);
  const tous = motsRencontres(p), semaine = tous.filter(w => /^\d{4}-\d\d-\d\d$/.test(w.jour || "") && w.jour >= depuis);
  if (!tous.length) videParents(v, "Pas encore de mot de langue : ils arrivent ici dès que l'enfant répond à des questions d'anglais, "
    + "d'allemand ou de luxembourgeois, dans les combats d'Albion, de Germania et du Grand-Duché.");
  else if (!semaine.length) videParents(v, `Pas de mot de langue ces sept derniers jours. Depuis le début : ${plurielParents(tous.length, "mot")}`
    + ` rencontré${tous.length > 1 ? "s" : ""}, que l'enfant retrouve dans l'imagier « Mots » de l'album, au sac.`);
  else {
    noteParents(v, "Les mots des questions de langue de ces sept derniers jours, les réussis d'abord. Le haut-parleur fait entendre "
      + "l'enregistrement du jeu : à redire avec l'enfant.");
    ORDRE_LANGUES.forEach(l => {
      const ws = semaine.filter(w => w.langue === l);
      if (!ws.length) return;
      const reussis = ws.filter(w => w.ok > 0).length, h = el("h3", "titre-parents titre-langue");
      h.dataset.langue = l;
      h.append(iconeDom(`maison_${MAISON_LANGUE[l]}`), `${majuscule(NOMS_LANGUES[l])} · ${plurielParents(ws.length, "mot")}, `
        + `${reussis} réussi${reussis > 1 ? "s" : ""}`);
      const t = tableauParents(["Mot ou phrase", "En français", "Réussi, en tout", "Vu"], [], [3]);
      t.classList.add("mots-parents"); t.dataset.langue = l;
      ws.forEach(w => t.ligne([motEcoute(w.mot, l), insecParents(w.sens), insecParents(w.ok > 0 ? `${w.ok} fois sur ${w.vu}` : `pas encore (${w.vu} fois)`),
        jourParents(w.jour)]).dataset.mot = w.cle);
      v.append(h, t);
    });
  }
  // the everyday phrases: those with their recording, once the recordings' indexes are there (a tab changed meanwhile
  // leaves this part out of sight)
  const maison = el("div", "phrases-maison");
  v.append(maison);
  motsPrets().then(() => {
    const lignes = PHRASES_MAISON.map(k => ({k, ms: ORDRE_LANGUES.map(l => motDuJeu(k, l))})).filter(x => x.ms.some(Boolean));
    if (!lignes.length) return;
    titreParents(maison, "Les phrases de tous les jours, à redire à la maison");
    const t = tableauParents(["En français", ...ORDRE_LANGUES.map(l => majuscule(NOMS_LANGUES[l]))]);
    t.classList.add("phrases-parents");
    lignes.forEach(({k, ms}) => { t.ligne([insecParents(MOTS_DU_JEU[k].fr), ...ms.map(m => m ? motEcoute(m.mot, m.langue) : "")]).dataset.phrase = k; });
    maison.append(t);
    noteParents(maison, "Une langue qui manque à une phrase : le jeu n'a pas son enregistrement.");
  });
}
