/* Académia : les habitants des bâtiments finis de l'Île des Bâtisseurs (tickets plusieurs-villages et
   construire-et-collectionner). Chaque bâtiment fini fait venir le sien, qui habite devant lui et parle sa langue :
   le boulanger (allemand), la gardienne du phare (anglais), le meunier (luxembourgeois), la bibliothécaire
   (luxembourgeois), la jardinière de la serre (allemand) et le musicien du kiosque (anglais). Leurs mots sont ceux de
   la table des habitants (js/jeu/langues_habitants.js), dits seulement par leurs enregistrements ; ce qu'ils disent en
   français parle de leur bâtiment et de ce qu'il fabrique (js/chantiers.js, RECOLTES_CHANTIER, que rien ici ne change).
   1. L'arrivée : la dernière étape bâtie, l'habitant arrive en marchant depuis le ponton et se présente une fois (son
      bonjour par l'enregistrement, puis qui il est). P().habitantsIle.venus garde le jour de sa présentation. Une
      partie dont le bâtiment était déjà fini le trouve là tout de suite, et il se présente au premier toucher.
   2. Le premier toucher du jour : un mot de sa langue (un autre à chaque visite), une phrase sur son bâtiment (ce
      qu'il fabrique et quand revenir le chercher, ou son métier), et ce qui l'attend s'il le touche encore.
      P().habitantsIle.salues garde le jour de cette visite.
   3. Le toucher encore le même jour : une petite question de la matière du bâtiment, par l'écran d'une chose
      (js/maison_chose.js : poserQuestion, noter, une étincelle au plus par habitant et par jour, gardée dans
      P().maisons sous « ile:<habitant> »), qui commence par un mot du bâtiment dans sa langue, par son enregistrement.
      L'étincelle gagnée, il redit bonjour et dit de revenir demain.
   Le jour est celui de l'horloge du jeu (jourMaison, js/maison_chose.js). Sur l'île : js/jeu/habitants_ile.js.
   Dessins : outils/personnages/scripts/humains_habitants_ile.py. */
// each finished building's islander: his drawing (cle), his name, his tile in front of the building, the word of his
// building in his language (a key of js/mots_du_jeu.js), how he introduces himself, what his building makes ({h}: the
// hours of RECOLTES_CHANTIER), what it has ready now, his job, and the true things the question screen opens with
const HABITANTS_ILE = {
  boulangerie: {cle: "boulanger", nom: "Le boulanger", case: {x: 13, y: 10}, mot: "pain",
    presente: "Je suis le boulanger ! Je viens habiter ta boulangerie : avec la farine du moulin, je cuirai des brioches pour ton compagnon.",
    presentePetit: "Je suis le boulanger ! Je cuis des brioches pour ton compagnon.",
    fabrique: "Toutes les {h} heures, je cuis une brioche pour ton compagnon. Quand elle flotte dans sa bulle au-dessus de la boulangerie, touche-la !",
    fabriquePetit: "Je cuis des brioches pour ton compagnon. Reviens souvent les chercher !",
    pret: "Justement, une brioche est prête !",
    metier: ["Pour faire le pain, je mélange de la farine, de l'eau, du sel et de la levure, puis je le cuis dans un four très chaud."],
    metierPetit: ["Je fais le pain et les brioches !"],
    question: ["Pour partager une brioche entre quatre amis, je la coupe en quatre parts égales.", "Je range mes petits pains par dix : une dizaine, deux dizaines, trois dizaines !"],
    questionPetit: ["Je compte mes petits pains : un, deux, trois !", "Une brioche pour toi, une pour moi : ça fait deux !"]},
  phare: {cle: "gardienne", nom: "La gardienne du phare", case: {x: 36, y: 15}, mot: "eau",
    presente: "Je suis la gardienne du phare ! Chaque soir, j'allume sa lampe pour guider les bateaux, et la mer pose des coquillages au pied du phare.",
    presentePetit: "Je suis la gardienne du phare ! J'allume sa lampe pour les bateaux.",
    fabrique: "Toutes les {h} heures, la mer pose un coquillage au pied du phare. Quand il flotte dans sa bulle, touche le phare pour le prendre !",
    fabriquePetit: "La mer pose des coquillages au pied du phare. Reviens souvent les chercher !",
    pret: "Justement, un coquillage t'attend !",
    metier: ["La nuit, les marins voient la lumière du phare de très loin : elle leur montre où sont les rochers."],
    metierPetit: ["La lumière du phare aide les bateaux, la nuit !"],
    question: ["La Terre tourne sur elle-même : c'est pour cela qu'il fait jour, puis nuit.", "L'eau de la mer est salée : on ne peut pas la boire."],
    questionPetit: ["La nuit, j'allume la lampe du phare.", "La mer est pleine d'eau salée !"]},
  moulin: {cle: "meunier", nom: "Le meunier", case: {x: 27, y: 10}, mot: "vent",
    presente: "Je suis le meunier ! J'habite ton moulin : le vent fait tourner ses ailes, et je fais de la farine pour la boulangerie.",
    presentePetit: "Je suis le meunier ! Le vent fait tourner les ailes, et je fais de la farine.",
    fabrique: "Toutes les {h} heures, mon moulin moud un sac de farine. Quand il flotte dans sa bulle au-dessus du moulin, touche le moulin : il est pour toi !",
    fabriquePetit: "Mon moulin fait de la farine pour toi. Reviens souvent la chercher !",
    pret: "Justement, un sac de farine est prêt !",
    metier: ["Les ailes font tourner la meule, une grosse pierre qui écrase les grains de blé : c'est ainsi qu'on fait la farine."],
    metierPetit: ["Les ailes tournent quand le vent souffle !"],
    question: ["Quand le vent souffle fort, les ailes tournent vite ; sans vent, elles s'arrêtent.", "Il y a aussi des moulins à eau : c'est la rivière qui fait tourner leur roue."],
    questionPetit: ["Le vent pousse les ailes du moulin.", "Le blé devient de la farine dans mon moulin."]},
  bibliotheque: {cle: "bibliothecaire", nom: "La bibliothécaire", case: {x: 14, y: 24}, mot: "livre",
    presente: "Je suis la bibliothécaire ! J'habite ta bibliothèque, pleine de livres et de mots de toutes les langues.",
    presentePetit: "Je suis la bibliothécaire ! J'ai plein de livres pour toi.",
    fabrique: "Toutes les {h} heures, un nouveau livre arrive à la bibliothèque. Quand il flotte dans sa bulle, touche la bibliothèque pour le prendre !",
    fabriquePetit: "De nouveaux livres arrivent ici. Reviens souvent les chercher !",
    pret: "Justement, un nouveau livre t'attend !",
    metier: ["Dans mes livres, on lit le luxembourgeois, l'allemand, l'anglais et le français : chaque langue a ses mots pour dire la même chose."],
    metierPetit: ["J'ai des livres dans toutes les langues !"],
    question: ["Chaque langue a ses mots à elle : le même livre peut se lire en luxembourgeois, en allemand ou en anglais.", "Pour retrouver vite un livre, je range mes livres dans l'ordre de l'alphabet : A, B, C !"],
    questionPetit: ["J'aime lire des histoires !", "Mes livres parlent toutes les langues !"]},
  serre: {cle: "jardiniere", nom: "La jardinière", case: {x: 26, y: 24}, mot: "tomate",
    presente: "Je suis la jardinière ! J'habite ta serre : il y fait chaud même en hiver, et les tomates y mûrissent.",
    presentePetit: "Je suis la jardinière ! Je fais pousser des tomates dans la serre.",
    fabrique: "Toutes les {h} heures, une tomate mûrit dans ma serre. Quand elle flotte dans sa bulle au-dessus de la serre, touche-la pour la cueillir !",
    fabriquePetit: "Des tomates mûrissent dans ma serre. Reviens souvent les cueillir !",
    pret: "Justement, une tomate est mûre !",
    metier: ["J'arrose mes plantes chaque matin : sans eau, une plante fane et sèche."],
    metierPetit: ["J'arrose mes plantes chaque matin !"],
    question: ["Une graine a besoin d'eau et de chaleur pour germer.", "La tomate est un fruit : elle a des graines à l'intérieur."],
    questionPetit: ["Les plantes boivent de l'eau.", "Le soleil aide les plantes à grandir."]},
  kiosque: {cle: "musicien", nom: "Le musicien", case: {x: 12, y: 15}, mot: "bravo",
    presente: "Je suis le musicien ! J'habite ton kiosque à musique : j'y joue des airs pour toute l'île.",
    presentePetit: "Je suis le musicien ! Je joue de la musique au kiosque.",
    fabrique: "Toutes les {h} heures, le kiosque t'offre une note de musique. Quand elle flotte dans sa bulle, touche le kiosque pour l'attraper !",
    fabriquePetit: "Le kiosque t'offre des notes de musique. Reviens souvent les chercher !",
    pret: "Justement, une note de musique t'attend !",
    metier: ["Une musique, ce sont des notes qui se suivent en rythme : un, deux, trois, un, deux, trois !"],
    metierPetit: ["Écoute : la musique a un rythme, un, deux, un, deux !"],
    question: ["Une suite, c'est ce qui revient toujours dans le même ordre : rouge, bleu, rouge, bleu.", "Dans un air de musique, certaines notes reviennent : on les reconnaît."],
    questionPetit: ["Tape dans tes mains : un, deux, un, deux !", "Rouge, bleu, rouge, bleu : ça recommence !"]}
};
const HABITANTS_SEANCE = {lignes: {}, sujets: {}};   // in this sitting: each islander's next line, his building's next subject

// a damaged or older game: only the days that are well formed are kept (js/etat.js, reparer)
function reparerHabitantsIle(lu){
  const objet = v => !!v && typeof v === "object" && !Array.isArray(v), h = {venus: {}, salues: {}};
  if (!objet(lu)) return h;
  ["venus", "salues"].forEach(k => Object.keys(HABITANTS_ILE).forEach(id => {
    const v = objet(lu[k]) ? lu[k][id] : null;
    if (typeof v === "string" && /^\d{4}-\d\d-\d\d$/.test(v)) h[k][id] = v;
  }));
  return h;
}
function habitantsIleDe(p = P()){
  if (!p) return null;
  const h = p.habitantsIle, objet = v => !!v && typeof v === "object" && !Array.isArray(v);
  if (!objet(h) || !objet(h.venus) || !objet(h.salues)) p.habitantsIle = reparerHabitantsIle(h);
  return p.habitantsIle;
}
const langueHabitantIle = id => LANGUES_HABITANTS[HABITANTS_ILE[id].cle];
// his first word, the one he says when he arrives (his hello), when it has its recording
const bonjourHabitantIle = id => { const L = langueHabitantIle(id); return typeof motDuJeu === "function" ? motDuJeu(L.mots[0], L.langue) : null; };
const presentationHabitantIle = (id, p = P()) => { const h = HABITANTS_ILE[id]; return p && p.age <= 5 ? h.presentePetit : h.presente; };
// his question today is still to win (one étincelle a day, the rule of the things in the houses)
const etincelleHabitantIle = (id, p = P()) => etincelleChose({region: "ile", id: HABITANTS_ILE[id].cle}, p);

// what touching him does now: he introduces himself (never done yet), says hello (the first touch of the day), asks
// his question (touched again the same day, its étincelle still to win), or says hello and to come back tomorrow
function visiteHabitantIle(id, p = P()){
  const h = habitantsIleDe(p), j = jourMaison();
  if (!h.venus[id]) return "presentation";
  if (h.salues[id] !== j) return "salut";
  return etincelleHabitantIle(id, p) ? "question" : "revoir";
}
// a visit, kept in the save and in the game journal
function noterVisiteHabitantIle(id, visite){
  const h = habitantsIleDe(), j = jourMaison();
  if (visite === "presentation" || visite === "arrivee") h.venus[id] = h.venus[id] || j;
  if (visite === "presentation" || visite === "salut") h.salues[id] = j;
  sauver();
  if (typeof noterJournal === "function") noterJournal("habitant_ile", {b: id, v: visite});
}
// what the cheffe adds when the building is finished (js/chantier_vue.js, feterChantier): who comes to live there
const annonceHabitantIle = id => HABITANTS_ILE[id] ? ` Et quelqu'un arrive sur l'île pour y habiter : ${HABITANTS_ILE[id].nom.charAt(0).toLowerCase() + HABITANTS_ILE[id].nom.slice(1)} ! Va vite l'accueillir.` : "";
// what he says after his word (the dialogue of js/jeu/ile_village.js puts the word first): who he is, or a line on his
// building (what it makes and when to come back for it, then his job, in turn), then what a touch more gives
function lignesHabitantIle(id, visite, p = P()){
  const h = HABITANTS_ILE[id], petit = p.age <= 5, r = RECOLTES_CHANTIER[id];
  const fabrique = (petit ? h.fabriquePetit : h.fabrique.replace("{h}", r ? r.heures : "")) + (typeof recoltePrete === "function" && recoltePrete(id) ? " " + h.pret : "");
  const tour = [fabrique, ...(petit ? h.metierPetit : h.metier)];
  if (visite === "salut") HABITANTS_SEANCE.lignes[id] = ((HABITANTS_SEANCE.lignes[id] ?? -1) + 1) % tour.length;   // a new line each day's visit
  const k = (HABITANTS_SEANCE.lignes[id] ?? 0) % tour.length;
  const encore = visite === "revoir" ? (petit ? "Tu as gagné mon étincelle ! Reviens demain jouer avec moi."
      : "Tu as déjà gagné mon étincelle aujourd'hui : reviens demain, j'aurai une autre question pour toi !")
    : etincelleHabitantIle(id, p) ? (petit ? "Touche-moi encore pour jouer !" : "Touche-moi encore : j'ai une petite question pour toi !") : "";
  const milieu = visite === "presentation" ? presentationHabitantIle(id, p) : tour[k];
  return [milieu, ...(encore ? [encore] : [])];
}
// his question, by the screen of a thing (js/maison_chose.js): the building's drawing, his portrait, the word of his
// building in his language first, a true thing of the building's subject, then the big button; the building's
// subjects in turn (the library's three languages), its own notions two times out of three when the child has them
function choseHabitantIle(id){
  const h = HABITANTS_ILE[id], L = langueHabitantIle(id), s = SUJETS_CHANTIER[id];
  const m = typeof motDuJeu === "function" ? motDuJeu(h.mot, L.langue) : null;
  const matieres = s.matieres.filter(x => notionsDe(x).length), k = HABITANTS_SEANCE.sujets[id] = (HABITANTS_SEANCE.sujets[id] || 0) + 1;
  return {region: "ile", id: h.cle, nom: h.nom.charAt(0).toLowerCase() + h.nom.slice(1), image: `${DOSSIER_HD}/chantiers/${id}_${CHANTIER_FINI}.webp`,
    matiere: matieres.length ? matieres[k % matieres.length] : s.matieres[0], notions: s.notions || [], habitant: {cle: h.cle},
    dits: h.question, petit: h.questionPetit, langue: L.langue, ...(m ? {mot: m.mot, sens: m.sens} : {}),
    intro: P() && P().age <= 5 ? "Une question pour toi ! " : "J'ai une petite question pour toi ! "};
}
