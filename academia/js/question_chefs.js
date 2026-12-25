/* Académia : l'épreuve du chef, le troisième temps de son combat (js/combat.js, plus simple jusqu'à 5 ans : epreuvePetit). Le premier temps montre ce que l'on sait (les
   erreurs gardées reviennent d'abord), au deuxième le chef se fâche, et le dernier coup est cette épreuve, une grande idée de sa maison :
     cible     le Vizir : fabriquer un nombre avec d'autres nombres et des opérations ;
     commande  le Roi et l'Esprit : écouter plusieurs mots à la suite, et ranger leurs images dans l'ordre ;
     semaine   le Dragon du Temps : remettre les jours allemands dans l'ordre ;
     code      le Gardien : trouver un code secret, en déduisant de chaque essai ;
     planetes  le Maître des Astres : ranger les planètes à partir du Soleil.
   Une épreuve ne compte dans aucune notion (genere) ; manquée, elle se montre, et le chef en propose une autre. */
const JOURS_DE = ["Montag", "Dienstag", "Mittwoch", "Donnerstag", "Freitag", "Samstag", "Sonntag"], JOURS_FR = ["lundi", "mardi", "mercredi", "jeudi", "vendredi", "samedi", "dimanche"];
const PLANETES_RANG = [["Mercure", "#A9A29A", 16], ["Vénus", "#E8C07A", 24], ["Terre", "#3E8FE0", 25], ["Mars", "#D8603C", 19], ["Jupiter", "#D9A877", 40], ["Saturne", "#E9D08A", 34], ["Uranus", "#8FDDE3", 29], ["Neptune", "#3C62D6", 29]];
const hasardEntre = (a, b) => a + Math.floor(Math.random() * (b - a + 1));
const calcule = (l, ops) => ops[0] === "×" ? ops[1] === "+" ? l[0] * l[1] + l[2] : l[0] * l[1] - l[2] : l[0] + l[1] + l[2];
const EPREUVES = {
  dojo(p){
    const a10 = p.age >= 10, ops = p.age < 8 ? ["+", "+"] : ["×", Math.random() < .5 ? "+" : "−"]; let l, cible;
    do { l = shuffle(p.age < 8 ? [1, 2, 3, 4, 5, 6, 7, 8, 9] : a10 ? [3, 4, 6, 7, 8, 9, 11, 12] : [2, 3, 4, 5, 6, 7, 8]).slice(0, 5); cible = calcule(l, ops); } while (cible < 6 || (p.age < 8 && cible > 20) || (ops[0] === "×" && (cible <= l[0] || cible === l[0] * l[1])));
    return {type: "cible", ops, sol: l.slice(0, 3), l: shuffle(l), cible, texte: `Fabrique le nombre ${cible} !`, explication: `${ecrireCalcul(l.slice(0, 3), ops)} = ${cible}.`};
  },
  albion: p => commande(p, "anglais", "Le Roi passe sa commande"), duche: p => commande(p, "luxembourgeois", "L'Esprit passe sa commande"),
  germania(p){
    const vus = ((p.maitrise.de_jours || {}).ok || 0) >= 1; if (!vus) { const c = commande(p, "allemand", "Le Dragon passe sa commande"); if (c) return c; }
    const n = p.age >= 9 ? 7 : 4, d = p.age >= 9 ? 0 : hasardEntre(0, 3), l = JOURS_DE.slice(d, d + n);
    return {type: "semaine", l, d, texte: "Le Dragon a mélangé la semaine. Remets les jours dans l'ordre !", explication: `${l.join(", ")} : ${JOURS_FR.slice(d, d + n).join(", ")}.`};
  },
  jardin(p){ const s = ["🔴", "🔵", "🟢", "🟡", "🟣"].slice(0, p.age >= 9 ? 5 : 4); return {type: "code", s, code: shuffle([...s]).slice(0, 3), texte: "Trouve le code secret du Gardien !", explication: "Chaque essai apprend quelque chose : ce qui est bien placé, ce qui est mal placé, et ce qui n'y est pas."}; },
  observatoire(p){ const n = p.age >= 9 ? 8 : 4; return {type: "planetes", n, texte: `Range les ${n === 8 ? "huit" : "quatre premières"} planètes en partant du Soleil !`, explication: PLANETES_RANG.slice(0, n).map(x => x[0]).join(", ") + (n === 8 ? "." : " : la Terre est la troisième.")}; }
};
const ecrireCalcul = (l, ops) => `${l[0]} ${ops[0]} ${l[1]} ${ops[1]} ${l[2]}`;
// des mots déjà rencontrés dans cette langue (les animaux sinon), chacun avec sa voix et son image
function commande(p, matiere, debut){
  const ns = notionsDe(matiere), vus = ns.filter(n => ((p.maitrise[n.id] || {}).ok || 0) >= 1), n = p.age >= 9 ? 4 : p.age >= 6 ? 3 : 2, images = new Set();
  const faire = l => plusieurs(n, () => { const x = affirmation(pick(l, 1)[0]); if (!x || !x.vraie || images.has(x.vraie) || !(x.dire[1] === "lb" ? couvertLb(x.t) : aSaVoix(...x.dire))) return null; images.add(x.vraie); return {mot: x.t, image: x.vraie, lang: x.dire[1]}; }, x => x.mot, 90);
  const l = (vus.length ? faire(vus) : null) || (images.clear(), faire(ns.filter(x => /_animaux$/.test(x.id)))); if (!l) return null; let autre = null; const base = vus.length ? vus : ns.filter(x => /_animaux$/.test(x.id));
  for (let k = 0; k < 40 && !autre; k++) { const x = affirmation(pick(base, 1)[0]); if (x && x.vraie && !images.has(x.vraie)) autre = x.vraie; }
  return {type: "commande", l, autre, langue: l[0].lang, texte: `${debut} : écoute, et sers-la dans l'ordre !`, explication: l.map(x => `${x.mot} ${x.image}`).join(", ") + "."};
}
const derniereEpreuve = {};
function epreuveDuChef(region){
  const f = EPREUVES[region.id], p = P(); if (TEST || !f || !p) return null; if (p.age < 6 && !LANGUES_ETRANGERES.includes(region.matiere)) return epreuvePetit(region); const k = derniereEpreuve[region.id] = region.id in derniereEpreuve ? !derniereEpreuve[region.id] : Math.random() < .5;   // les deux épreuves du chef, l'une après l'autre
  const exp = (k && p.age >= 6 && EPREUVES2[region.id](p)) || f(p);
  return exp && {genere: true, defi: true, epreuve: true, matiere: region.matiere, notion: "", mecaniques: ["massive"], langue: "fr", visuel: "", question: exp.texte, dire: exp.texte, reponse: "", distracteurs: [], explication: exp.explication, exp};
}

// jusqu'à 5 ans, rien à lire : donner des cubes, continuer une suite, ranger du plus petit au plus grand
const GRANDIR = [["🥚", "🐣", "🐔"], ["🌰", "🌱", "🌳"], ["🐛", "🦋"], ["👶", "👧", "👵"]];
function epreuvePetit(region){
  const base = {genere: true, defi: true, epreuve: true, matiere: region.matiere, mecaniques: ["massive"], langue: "fr", visuel: "", distracteurs: [], notion: ""};
  if (region.id === "dojo") { const n = hasardEntre(4, 9), t = `Le Vizir veut ${n} cubes. Donne-lui ${n} cubes !`; return {...base, question: t, dire: t, reponse: String(n), explication: `Voilà ${n} cubes.`}; }
  if (region.id === "jardin") { const [a, b, c] = shuffle([..."🔴🔵🟢🟡"]), s = Math.random() < .5 ? [a, b, a, b, a] : [a, b, c, a, b, c, a]; return {...base, notion: "lo_suites", question: "Continue la suite du Gardien !", dire: "Continue la suite du Gardien !", visuel: [...s, "❓"].join(" "), reponse: b, explication: "La suite recommence toujours pareil."}; }
  const l = pick(GRANDIR, 1)[0], t = "Range du plus jeune au plus grand !"; return {...base, question: t, dire: t, reponse: "", explication: "En grandissant, tout change !", exp: {type: "grandir", l, texte: t}};
}
function gGrandir(J){
  const {l} = J.q.exp, C = casesOrdre(J, shuffle([...l]).map(v => ({v, dom: texteDom(v)})), l.length, {entre: Array(l.length - 1).fill("➜"), classe: "images"});
  return {consigne: "Qui vient en premier ?", valeur: C.lire, juste: v => premierFaux(v, l) < 0, cible: () => C.rang, boule: () => l[l.length - 1], montrer: () => C.mettre(l), bonne: () => "Voilà le bon ordre !", indice: () => "Presque ! Cherche d'abord le plus petit, le bébé.", bravo: () => "Bravo, il a bien grandi !"};
}

// des cases à remplir dans l'ordre avec des tuiles ; toucher une case la vide. items : [{v, dom()}] ; entre : ce qui s'écrit entre les cases
function casesOrdre(J, items, n, {entre = [], avant = null, classe = ""} = {}){
  const pose = Array(n).fill(null), rang = el("div", "g-cases " + classe), choix = el("div", "g-tuiles " + classe); if (avant) rang.append(avant);
  const trous = pose.map((_, i) => { const b = el("button", "g-case"); b.setAttribute("aria-label", `Case ${i + 1}`); b.onclick = () => { if (pose[i] === null) return; J.touche(); pose[i] = null; ton([260], .07); maj(); }; rang.append(b); if (entre[i]) { const s = el("b", "g-entre"); s.textContent = entre[i]; rang.append(s); } return b; });
  const boutons = items.map((x, i) => { const b = el("button", "g-tuile"); b.append(x.dom()); b.onclick = () => { const k = pose.indexOf(i), libre = pose.indexOf(null); J.touche(); if (k >= 0) pose[k] = null; else if (libre >= 0) pose[libre] = i; ton([k >= 0 ? 260 : 392 + 40 * Math.max(0, libre)], .08); maj(); }; choix.append(b); return b; });
  const maj = () => { trous.forEach((b, i) => { b.replaceChildren(...(pose[i] === null ? [] : [items[pose[i]].dom()])); b.classList.toggle("pleine", pose[i] !== null); }); boutons.forEach((b, i) => b.classList.toggle("pris", pose.includes(i))); J.pret(!pose.includes(null)); };
  J.zone.append(rang, choix); J.bas.append(J.lancer); maj();
  return {rang, choix, lire: () => pose.map(i => i === null ? null : items[i].v), mettre: l => { pose.fill(null); l.forEach((v, k) => { pose[k] = items.findIndex((x, i) => x.v === v && !pose.includes(i)); }); maj(); }};
}
const texteDom = t => () => { const s = el("span"); s.textContent = t; iconiser(s); return s; };
const premierFaux = (l, bon) => l.findIndex((x, i) => x !== bon[i]);

function gCible(J){
  const {l, ops, cible, sol} = J.q.exp, but = el("b", "g-but"); but.textContent = `= ${cible}`;
  const C = casesOrdre(J, l.map(v => ({v, dom: texteDom(String(v))})), 3, {entre: ops, classe: "nombres"}); C.rang.append(but);
  return {consigne: ops[0] === "×" ? "La multiplication se fait d'abord. Choisis trois nombres !" : `Choisis trois nombres qui font ${cible} ensemble !`, valeur: C.lire, juste: v => calcule(v, ops) === cible, cible: () => but, boule: () => String(cible), montrer: () => C.mettre(sol), bonne: () => "Voici une solution :",
    indice: v => `${ecrireCalcul(v, ops)} = ${calcule(v, ops)}. C'est trop ${calcule(v, ops) > cible ? "grand" : "petit"} !`, bravo: () => `${ecrireCalcul(C.lire(), ops)} = ${cible}. Bravo !`};
}
function gCommande(J){
  const {l, autre} = J.q.exp, im = l.map(x => x.image), C = casesOrdre(J, shuffle([...im, ...(autre ? [autre] : [])]).map(v => ({v, dom: texteDom(v)})), l.length, {classe: "images"});
  const mots = () => l.map(x => () => malgreSilence(dire(x.mot, x.lang, {lent: true})));
  return {consigne: "Touche le haut-parleur pour réécouter. Puis lance !", dits: () => [() => dire(J.q.question), ...mots()], valeur: C.lire, juste: v => premierFaux(v, im) < 0, cible: () => C.rang, boule: () => im.join(" "), montrer: () => C.mettre(im), bonne: () => "Voici la commande :",
    indice: v => { const i = premierFaux(v, im); return i ? `Le début est bon. La suite : « ${l.slice(i).map(x => x.mot).join(" », « ")} ».` : `Regarde les mots : « ${l.map(x => x.mot).join(" », « ")} ».`; }, bravo: () => "Tu as tout compris à l'oreille !"};
}
function gSemaine(J){
  const {l, d, noms = JOURS_FR.slice(d, d + l.length)} = J.q.exp, C = casesOrdre(J, shuffle([...l]).map(v => ({v, dom: texteDom(v)})), l.length, {classe: "jours"});
  return {consigne: `Commence par ${noms[0]}, puis lance !`, valeur: C.lire, juste: v => premierFaux(v, l) < 0, cible: () => C.rang, boule: () => l[l.length - 1], montrer: () => C.mettre(l), bonne: () => "Voici le bon ordre :",
    indice: v => { const i = premierFaux(v, l); return `${majuscule(noms[i])}, ce n'est pas « ${v[i]} ». Cherche encore !`; }, bravo: () => l.length === 7 ? "Toute la semaine en allemand !" : "Tout est dans l'ordre !"};
}
const laTerre = x => x === "Terre" ? "la Terre" : x;
function gPlanetes(J){
  const {n} = J.q.exp, bon = PLANETES_RANG.slice(0, n).map(x => x[0]), soleil = el("span", "g-soleil"); soleil.setAttribute("aria-label", "le Soleil");
  const dom = x => () => { const s = el("span", "g-planete" + (x[0] === "Saturne" ? " anneau" : "")), r = el("i"), t = el("small"); r.style.cssText = `width:${x[2]}px; height:${x[2]}px; background:radial-gradient(circle at 35% 30%, #fff8, transparent 45%), ${x[1]}`; t.textContent = x[0]; s.append(r, t); return s; };
  const C = casesOrdre(J, shuffle(PLANETES_RANG.slice(0, n)).map(x => ({v: x[0], dom: dom(x)})), n, {avant: soleil, classe: "astres" + (n === 8 ? " huit" : "")});
  return {consigne: "La première case est la plus proche du Soleil.", valeur: C.lire, juste: v => premierFaux(v, bon) < 0, cible: () => C.rang, boule: () => "🪐", montrer: () => C.mettre(bon), bonne: () => "En partant du Soleil :",
    indice: v => { const i = premierFaux(v, bon); return i ? `${i === 1 ? "La première est bonne" : `Les ${i} premières sont bonnes`}. Après ${laTerre(bon[i - 1])}, ce n'est pas ${laTerre(v[i])}.` : `La plus proche du Soleil n'est pas ${laTerre(v[0])} : elle est toute petite et très chaude.`; }, bravo: () => "Tu connais la route des planètes !"};
}
function gCode(J){
  const {s, code} = J.q.exp, C = casesOrdre(J, s.map(v => ({v, dom: texteDom(v)})), 3, {classe: "images"}), journal = el("div", "g-journal"); J.zone.prepend(journal);
  const bilan = v => { const b = v.filter((x, i) => x === code[i]).length; return [b, v.filter(x => code.includes(x)).length - b]; };
  return {essais: 7, consigne: "Essaie trois couleurs. Le Gardien te dira combien sont bien placées !", valeur: C.lire, juste: v => premierFaux(v, code) < 0, cible: () => C.rang, boule: () => code.join(""), montrer: () => C.mettre(code), bonne: () => "Voici le code :", bravo: () => "Code trouvé : quel raisonnement !",
    indice: v => { const [b, m] = bilan(v), l = el("span", "g-essai"), t = el("span"), r = el("b"); t.textContent = v.join(""); iconiser(t); r.textContent = `${b} ✔ ${m} ↔`; l.append(t, r); journal.append(l); J.ajuster(); const h = s.length - 3 && b + m === 3 ? " Ce sont les bonnes couleurs : change l'ordre !" : ""; return `${b} bien placée${b > 1 ? "s" : ""}, ${m} mal placée${m > 1 ? "s" : ""}.${h}`; }};
}
Object.assign(GESTES_PLUS, {grandir: gGrandir, cible: gCible, commande: gCommande, semaine: gSemaine, planetes: gPlanetes, code: gCode});
