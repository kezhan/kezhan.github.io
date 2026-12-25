/* Académia : les familles de compagnons (une par matière, trois stades, noms du document de conception)
   et les régions du village. Leurs dessins : assets/hd/creatures ; on libère un compagnon d'une Ombre. */
const FAMILLES = {
  matty:    {matiere: "maths", noms: ["Matty", "Calculor", "Titan-Maths", "Dodécamat"], element: "géométrie",
             couleurs: ["#4FA3F7", "#2C6FC9", "#C9E8FF"], attaques: ["Coup de cube", "Pluie de nombres", "Tempête fractale"],
             nouvelles: ["Bras géométriques", "Colosse d'énergie", "Ronde des solides"],
             desc: "Un petit golem cubique, joyeux et malin."},
  plumix:   {matiere: "anglais", noms: ["Plumix", "Plumator", "Plumo-Céleste", "Plumoon"], element: "vent",
             couleurs: ["#9B6BF2", "#6A3FC4", "#FFD45C"], attaques: ["Bourrasque", "Plumes filantes", "Vol céleste"],
             nouvelles: ["Glyphes lumineux", "Tornade de plumes", "Clair de lune"],
             desc: "Un louveteau à plumes qui aime voyager."},
  barli:    {matiere: "allemand", noms: ["Bärli", "Bärfurst", "Kaiserbär", "Sternbär"], element: "pierre",
             couleurs: ["#B07A4A", "#7D5130", "#7EE0A0"], attaques: ["Patte de pierre", "Rune qui roule", "Avalanche"],
             nouvelles: ["Armure de runes", "Montagne qui gronde", "Aurore boréale"],
             desc: "Un ourson aux runes douces comme la pierre."},
  leiwchen: {matiere: "luxembourgeois", noms: ["Léiwchen", "Léiwor", "Melusino", "Sonneléiw"], element: "lumière",
             couleurs: ["#F7B733", "#E07A1F", "#EF3340"], attaques: ["Rugissement", "Crinière dorée", "Ailes de Mélusine"],
             nouvelles: ["Rugissement royal", "Soleil royal", "Aurore dorée"],
             desc: "Un lionceau doré, fier et gentil."},
  cavalin:  {matiere: "logique", noms: ["Cavalin", "Taktik", "Roi-Tactik", "Pégastral"], element: "stratégie",
             couleurs: ["#F4EBD9", "#2B2B3A", "#C9A227"], attaques: ["Saut en L", "Tour de garde", "Échec et mat"],
             nouvelles: ["Fourchette", "Grand roque", "Mat du berger"],
             desc: "Un petit poney-pion, rapide et espiègle."},
  poussik:  {matiere: "sciences", noms: ["Poussik", "Floradrag", "Sylvanor", "Saisonor"], element: "nature",
             couleurs: ["#5CCB6B", "#2F8F45", "#FF8FB8"], attaques: ["Graine éclair", "Souffle de feuilles", "Forêt éternelle"],
             nouvelles: ["Feuilles lumineuses", "Racines géantes", "Ronde des saisons"],
             desc: "Une pousse sautillante qui deviendra dragon des bois."},
  // il n'habite aucune maison : son œuf éclot quand l'équipe compte trois amis (js/dragon.js), et il a quatre formes
  long:     {matiere: null, noms: ["Xiaolong", "Yulong", "Feilong", "Tianlong"], element: "eau",
             couleurs: ["#2FA37C", "#1C6E58", "#FFD45C"], attaques: ["Goutte de jade", "Pluie de perles", "Danse du dragon"],
             nouvelles: ["Vague de jade", "Nuage qui vole", "Perle du ciel"],
             desc: "Un petit dragon de jade venu de Chine."}
};
// stages at levels 1, 15 and 30 (GDD §3), 45 for the families with a fourth form (as many forms as names)
const PALIERS = [1, 15, 30, 45];
const stadesDe = f => FAMILLES[f].noms.map((_, i) => i + 1);
const stade = c => stadesDe(c.famille).filter(k => k === 1 || c.niveau >= PALIERS[k - 1]).length;
const prochainPalier = c => stade(c) < FAMILLES[c.famille].noms.length ? PALIERS[stade(c)] : null;   // null: its last form
const famillesMaisons = () => Object.keys(FAMILLES).filter(f => FAMILLES[f].matiere);   // the six with a house and a subject
const nomCompagnon = c => FAMILLES[c.famille].noms[stade(c) - 1];
const cleDe = c => c.famille + stade(c);   // the high-definition drawing of a companion at its stage (assets/hd/creatures)
// its three attacks: quick, massive (a new one is learnt at each evolution, GDD §9) and the ultimate combo
function attaquesDe(c, st = stade(c)){
  const F = FAMILLES[c.famille];
  return [F.attaques[0], st > 1 ? F.nouvelles[st - 2] : F.attaques[1], F.attaques[2]];
}
// ce que veut dire le nom d'une forme : dit à l'évolution et dans sa fiche (js/evolution.js, js/equipe.js)
const NOMS_DITS = {leiwchen4: "Sonneléiw, c'est le lion du soleil, en luxembourgeois.",
  plumix4: "Dans Plumoon, il y a « moon » : la lune, en anglais.",
  matty4: "Dans Dodécamat, il y a « dodéca » : douze ! Le dodécaèdre a douze faces.",
  barli4: "Dans Sternbär, il y a « Stern » : l'étoile, en allemand. Il porte la Grande Ourse !",
  cavalin4: "Dans Pégastral, il y a Pégase, le cheval ailé des anciens Grecs.",
  poussik4: "Saisonor porte les quatre saisons : les fleurs du printemps, les feuilles de l'été, le roux de l'automne et la neige de l'hiver."};
const pvMax = c => 24 + 4 * c.niveau;
const force = c => 6 + c.niveau;
// XP needed to go from level n to n+1: quick at first, slower later
const xpPour = n => 10 + 6 * n;

// the houses; `icone` is written in the texts and shown as the house's drawn symbol (js/icones.js, EMOJI_ICONES).
// `desc` is said by the French voice, so always in French; `devise`, the same in the house's language, is written with
// its capital letters and said only by its own recording (js/accueil.js)
const REGIONS = [
  {id: "dojo", herbes: "à droite du chemin du Dojo", nom: "Dojo des Nombres", icone: "🥋", matiere: "maths", famille: "matty", desc: "Compter et calculer",
   boss: "Grand Vizir des Nombres", chef: "le Vizir", badge: "Badge de Pythagore"},
  {id: "albion", herbes: "sous le port, près de la mare", nom: "Port d'Albion", icone: "⛵", matiere: "anglais", famille: "plumix", desc: "Parler anglais",
   boss: "Roi du Quotidien", chef: "le Roi", badge: "Badge de la Boussole"},
  {id: "germania", herbes: "en bas, près des rochers", nom: "Montagne de Germania", icone: "⛰️", matiere: "allemand", famille: "barli", desc: "Parler allemand",
   devise: {langue: "de", texte: "Deutsch sprechen"},
   boss: "Dragon du Temps", chef: "le Dragon", badge: "Badge des Runes"},
  {id: "duche", herbes: "à droite de la maison rouge", nom: "Vallée du Grand-Duché", icone: "🏰", matiere: "luxembourgeois", famille: "leiwchen", desc: "Parler luxembourgeois",
   devise: {langue: "lb", texte: "Lëtzebuergesch schwätzen"},
   boss: "Esprit des Traditions", chef: "l'Esprit", badge: "Badge du Lion rouge"},
  {id: "jardin", herbes: "à gauche du pavillon", nom: "Jardin des Éclats", icone: "🌸", matiere: "logique", famille: "cavalin", desc: "Formes, couleurs, suites",
   boss: "Gardien des Énigmes", chef: "le Gardien", badge: "Badge du Cristal"},
  {id: "observatoire", herbes: "à droite de l'observatoire", nom: "Observatoire", icone: "🔭", matiere: "sciences", famille: "poussik", desc: "Le monde qui nous entoure",
   boss: "Maître des Astres", chef: "le Maître", badge: "Badge de l'Étoile"}
];
const ETAPES = 4;   // fights before the region boss
const regionDe = id => REGIONS.find(r => r.id === id);
// the Ombres: grumpy but never frightening for a 4-year-old
const OMBRES = ["Néantik", "Ombre-Chagrin", "Grisouille", "Brumichon", "Ronchonnet"];
const CLES_OMBRES = {"Néantik": "neantik", "Ombre-Chagrin": "ombre", "Grisouille": "grisouille", "Brumichon": "brumichon", "Ronchonnet": "ronchonnet"};
const CLES_BOSS = {dojo: "vizir", albion: "roi", germania: "dragon", duche: "esprit", jardin: "gardien", observatoire: "maitre"};
// life counted in right answers, whatever the level, the attack or a lucky critical hit: an Ombre falls after 3 right
// answers (2 before 6 years), a boss after 5 (3 before 6). Each right answer takes off one `coup`, the companion's force
// (the number seen on screen); the Ombre's own blows still grow with the companion
const VIES = {ombre: [2, 3], boss: [3, 5]};
// `vue`: the Ombre met in the grass ({cle, brillante}, js/jeu/ombres_village.js), the same one in the fight. `espece`
// stays the drawing's own key (the album counts it) when `cle` becomes its region's tinted drawing (js/jeu/ombres_regions.js)
function ombre(region, boss, vue = null){
  const r = regionDe(region.id), st = regionEtat(region.id), k = st.niveau, a = actif(), p = P();
  const base = a ? a.niveau : 1, coup = force(a || {niveau: 1}), petit = !!p && p.age <= 5;
  const coups = VIES[boss ? "boss" : "ombre"][petit ? 0 : 1];
  if (boss) return {nom: r.boss, cle: CLES_BOSS[r.id], espece: CLES_BOSS[r.id], niveau: base + 1, coups, coup, pvMax: coups * coup,
                    force: 3 + Math.ceil(base * .5) + k, boss: true, brillante: false};
  const n = st.etape + REGIONS.indexOf(r);   // each region has its own Ombre, and the next one changes
  const vu = vue && OMBRES.find(x => CLES_OMBRES[x] === vue.cle);
  const nom = vu || OMBRES[(n + k) % OMBRES.length];
  return {nom, cle: CLES_OMBRES[nom], espece: CLES_OMBRES[nom], niveau: base, coups, coup, pvMax: coups * coup,
          force: 3 + Math.ceil(base * .5) + Math.floor(k / 2), boss: false, brillante: !!(vue && vue.brillante)};
}
// the region's own family hits with more sparkle there (GDD §4: weaknesses): an effect and XP, never a shorter fight
const superEfficace = (c, region) => c && FAMILLES[c.famille].matiere === regionDe(region.id).matiere;
// its element in a sentence: « le vent de Plumix »
const ELEMENTS = {"géométrie": "la géométrie", vent: "le vent", pierre: "la pierre", "lumière": "la lumière", "stratégie": "la stratégie",
  nature: "la force des plantes", eau: "l'eau"};
const elementDe = c => `${ELEMENTS[FAMILLES[c.famille].element] || FAMILLES[c.famille].element} de ${nomCompagnon(c)}`;
const DANS_REGION = {dojo: "au Dojo des Nombres", albion: "au Port d'Albion", germania: "à la Montagne de Germania",
  duche: "dans la Vallée du Grand-Duché", jardin: "au Jardin des Éclats", observatoire: "à l'Observatoire"};
// the Sage's tip at the start of a fight: the region's companion is in the bag but not chosen. Said at the first such
// fight of a region, then one in four (never at every fight), for each child; null otherwise. The companion of a fight
// is chosen in the bag, before it: the tip says so
const ASTUCES_FAIBLESSE = {};
function astuceFaiblesse(c, region){
  const p = P(), r = regionDe(region.id);
  const bon = p && c && c.famille !== r.famille && p.compagnons.find(x => x.famille === r.famille);
  if (!bon) return null;
  const k = `${p.id}:${r.id}`, n = ASTUCES_FAIBLESSE[k] = (ASTUCES_FAIBLESSE[k] == null ? -1 : ASTUCES_FAIBLESSE[k]) + 1;
  if (n % 4) return null;
  const ici = DANS_REGION[r.id] || "ici", nom = nomCompagnon(bon);
  // up to 5 years, two short sentences without the element's word (« la géométrie » means nothing at 4)
  if (p.age <= 5) return {compagnon: bon, texte: `${nom} est super fort ${ici} ! Prends-le la prochaine fois : il t'attend dans ton sac.`};
  return {compagnon: bon, texte: `Astuce : ${elementDe(bon)} est super efficace ${ici} ! `
    + `La prochaine fois, prends ${nom} avec toi : il t'attend dans ton sac.`};
}

// text shown on screen: a name never breaks at its hyphen (« Ombre- / Chagrin »: a word joiner after it), a number
// stays with its word, and « ! ? : ; » keep their French space without ever starting a line (a no-break space: the
// thin one is nearly invisible in Fredoka and Nunito). The voice reads the plain text (js/voix.js: spaces are spaces)
function affiche(t){
  return String(t == null ? "" : t)
    .replace(/(\p{L})-(\p{L})/gu, "$1-\u2060$2")
    .replace(/\b(niveau|Niv\.|sur)\s+(?=\d)/g, "$1\u00A0")
    .replace(/[ \u00A0\u202F]*([!?:;»])/g, (m, p, i) => i ? "\u00A0" + p : p)
    .replace(/«[ \u00A0\u202F]*/g, "«\u00A0");
}
