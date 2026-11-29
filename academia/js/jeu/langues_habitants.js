/* Académia : les habitants parlent leurs langues (Kezhan, 13/10/2026 : « les personnages aussi, ils peuvent parler
   d'autres langues »). Chacun a la sienne : le Sage le luxembourgeois (la langue du pays où vivent les enfants), Hugo
   l'anglais, Paco l'allemand. À chaque visite, il commence par un mot ou une petite phrase de sa langue, dite par sa
   voix enregistrée (l'anglais et l'allemand : donnees/voix_etrangeres.json ; le luxembourgeois : lod.lu), puis le sens
   en français, pour que la petite comprenne : « « Hello! » : c'est « bonjour », en anglais ! ». Le mot change d'une
   visite à l'autre. Un mot sans enregistrement n'est jamais pris (pas de voix approximative). Les mots sont ceux de la
   liste du jeu (js/mots_du_jeu.js), que les outils des voix relisent.
   Chaque visite du jour est notée dans P().histoire (visite_sage, visite_hugo, visite_paco : la mission « Dis bonjour »,
   js/missions.js). Juste après un éternuement du compagnon, l'habitant qui a dit « Gesundheit! » le redit quand on le
   touche, avec son sens (js/jeu/vie_village.js). « How are you? » et « Wie geht's? » ne sont plus des mots de
   bienvenue de Hugo et de Paco : ils posent la question pour de bon, une visite sur deux (js/jeu/conversations.js). */
const LANGUES_HABITANTS = {
  sage: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bonjour_matin", "merci", "au_revoir"]},
  hugo: {langue: "en", nom: "anglais", mots: ["bonjour", "bonne_journee", "bravo", "merci", "au_revoir"]},
  paco: {langue: "de", nom: "allemand", mots: ["bonjour", "bonne_journee", "bravo", "merci", "au_revoir"]},
  // the Île des Bâtisseurs (js/jeu/carte_ile.js): the cheffe de chantier speaks English, the ferryman Luxembourgish
  cheffe: {langue: "en", nom: "anglais", mots: ["bonjour", "bienvenue", "bonne_chance", "bravo", "merci", "au_revoir"]},
  passeur: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bienvenue", "eau", "bonne_journee", "bonne_chance", "au_revoir"]},
  // the islanders the finished buildings bring (js/habitants_ile.js): the first word is the hello of their arrival
  boulanger: {langue: "de", nom: "allemand", mots: ["bonjour", "bonjour_matin", "pain", "bon_appetit", "merci", "au_revoir"]},
  gardienne: {langue: "en", nom: "anglais", mots: ["bonjour", "bienvenue", "eau", "bonsoir", "bonne_nuit", "au_revoir"]},
  meunier: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bonjour_matin", "vent", "bonne_journee", "merci", "au_revoir"]},
  bibliothecaire: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bienvenue", "livre", "bonne_chance", "merci", "au_revoir"]},
  jardiniere: {langue: "de", nom: "allemand", mots: ["bonjour", "bienvenue", "tomate", "soleil", "merci", "au_revoir"]},
  musicien: {langue: "en", nom: "anglais", mots: ["bonjour", "bienvenue", "bravo", "bonne_journee", "merci", "au_revoir"]},
  // the residents of the three language houses (js/jeu/carte_maison.js): each greets in the house's language
  marin: {langue: "en", nom: "anglais", mots: ["bienvenue", "bonjour", "bonne_journee", "bonne_chance", "bravo", "merci"]},
  horlogere: {langue: "de", nom: "allemand", mots: ["bienvenue", "bonjour", "bonne_journee", "bonne_chance", "bravo", "merci"]},
  boulangere: {langue: "lb", nom: "luxembourgeois", mots: ["bienvenue", "bonjour", "bonjour_matin", "bonne_journee", "bonne_chance", "merci"]},
  // the residents of the quarters of the village (js/quartiers.js): each greets in the quarter's language
  maitresse: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bienvenue", "bonjour_matin", "bonne_journee", "merci", "au_revoir"]},
  maraicher: {langue: "de", nom: "allemand", mots: ["bonjour", "bienvenue", "bon_appetit", "bonne_journee", "merci", "au_revoir"]},
  fermiere: {langue: "en", nom: "anglais", mots: ["bonjour", "bienvenue", "bonne_journee", "bravo", "merci", "au_revoir"]},
  forestier: {langue: "lb", nom: "luxembourgeois", mots: ["bonjour", "bienvenue", "bonne_journee", "bonne_chance", "merci", "au_revoir"]},
  pecheur: {langue: "en", nom: "anglais", mots: ["bonjour", "bienvenue", "bonne_journee", "bonne_chance", "merci", "au_revoir"]}
};
const VISITES_HABITANTS = {};   // in this sitting: the next word of each villager
const MOT_EN_ATTENTE = {};      // a word just said by a villager (« Gesundheit! » after a sneeze): said again at the visit

// the words of a villager that have their recording here, as [word, meaning] (the Luxembourgish lexicon loads with
// the game)
function motsDits(L){
  return (typeof motsDuJeu === "function" ? motsDuJeu(L.mots, L.langue) : []).map(m => [m.mot, m.sens]);
}
// the first line of a villager: a word of their language and its meaning; null when they have none (or none recorded)
function salutHabitant(n){
  const L = LANGUES_HABITANTS[n.cle]; if (!L) return null;
  const attente = MOT_EN_ATTENTE[n.cle]; delete MOT_EN_ATTENTE[n.cle];
  let mot, sens;
  if (attente) ({mot, sens} = attente);
  else {
    const mots = motsDits(L); if (!mots.length) return null;
    const i = VISITES_HABITANTS[n.cle] = ((VISITES_HABITANTS[n.cle] ?? -1) + 1) % mots.length;
    [mot, sens] = mots[i];
  }
  if (typeof noterHistoire === "function") noterHistoire("visite_" + n.cle);   // the day's visit (the « Dis bonjour » mission)
  return {langue: L.langue, ligne: `« ${mot} » : c'est « ${sens} », en ${L.nom} !`};
}
