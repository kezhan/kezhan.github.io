/* Académia : la deuxième épreuve de chaque chef (dès 6 ans), tirée une fois sur deux par epreuveDuChef (js/question_chefs.js) :
     calculs   le Vizir : ranger des calculs du plus petit au plus grand ;
     coffre    les chefs des langues : écouter des nombres et ouvrir le coffre (le geste de la commande) ;
     mois      le Dragon du Temps, une fois les jours connus : quatre mois allemands qui se suivent (le geste de la semaine) ;
     robot     le Gardien : programmer un robot, flèche après flèche, puis le regarder faire ;
     tailles   le Maître des Astres : de la fourmi au Soleil, ranger du plus petit au plus grand. */
const NOMBRES_DITS = {en: ["one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve"], de: ["eins", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht", "neun", "zehn", "elf", "zwölf"],
  lb: ["eent", "zwee", "dräi", "véier", "fënnef", "sechs", "siwen", "aacht", "néng", "zéng", "eelef", "zwielef"]};
const MOIS_DE = ["Januar", "Februar", "März", "April", "Mai", "Juni", "Juli", "August", "September", "Oktober", "November", "Dezember"], MOIS_FR = ["janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre", "octobre", "novembre", "décembre"];
const TAILLES = [["🐜", "la fourmi"], ["🐈", "le chat"], ["🐘", "l'éléphant"], ["🗻", "la montagne"], ["🌙", "la Lune"], ["🌍", "la Terre"], ["☀️", "le Soleil"]];
const FLECHES = {"→": [1, 0], "←": [-1, 0], "↑": [0, -1], "↓": [0, 1]};
function coffre(p, lang, qui){
  const max = p.age >= 9 ? 12 : 10, n = p.age >= 9 ? 4 : 3, t = shuffle(NOMBRES_DITS[lang].slice(0, max).map((mot, i) => ({mot, image: String(i + 1), lang})).filter(x => lang === "lb" ? couvertLb(x.mot) : aSaVoix(x.mot, lang)));
  if (t.length <= n) return null; const l = t.slice(0, n);
  return {type: "commande", l, autre: t[n].image, langue: lang, texte: `${qui} a fermé son coffre : écoute les nombres, et compose le code !`, explication: l.map(x => `${x.mot} : ${x.image}`).join(", ") + "."};
}
const EPREUVES2 = {
  dojo(p){
    const f = p.age < 8 ? () => { const a = hasardEntre(2, 9), b = hasardEntre(1, 9); return Math.random() < .5 ? [`${a} + ${b}`, a + b] : [`${10 + a} − ${b}`, 10 + a - b]; }
      : () => { const a = hasardEntre(2, 9), b = hasardEntre(3, 9), c = hasardEntre(12, 60), d = hasardEntre(4, 11); return [[`${a} × ${b}`, a * b], [`${c} − ${d}`, c - d], [`${a * b} : ${a}`, b]][hasardEntre(0, 2)]; };
    const l = plusieurs(p.age >= 9 ? 4 : 3, () => { const [v, n] = f(); return {v, n, cle: String(n)}; }, x => x.cle).sort((a, b) => a.n - b.n);
    return {type: "ranger", l, classe: "calculs", consigne: "Le plus petit résultat d'abord !", dit: x => `${x.v} = ${x.n}`, bravo: "Chaque calcul est à sa place !", texte: "Range ces calculs du plus petit au plus grand !", explication: l.map(x => `${x.v} = ${x.n}`).join(", ") + "."};
  },
  albion: p => coffre(p, "en", "Le Roi"), duche: p => coffre(p, "lb", "L'Esprit"),
  germania(p){
    if (((p.maitrise.de_jours || {}).ok || 0) < 1 || Math.random() < .5) return coffre(p, "de", "Le Dragon");
    const d = hasardEntre(0, 8), l = MOIS_DE.slice(d, d + 4), noms = MOIS_FR.slice(d, d + 4);
    return {type: "semaine", l, d: 0, noms, texte: "Le Dragon a mélangé les mois. Remets-les dans l'ordre !", explication: `${l.join(", ")} : ${noms.join(", ")}.`};
  },
  jardin(p){
    // le programme demandé est toujours le chemin le plus court ; la flèche en trop ne sert à rien
    const n = p.age >= 9 ? 6 : 4, W = 5, H = 3, tout = Array.from({length: W * H}, (_, i) => i), vers = (i, f) => { const x = i % W + FLECHES[f][0], y = (i / W | 0) + FLECHES[f][1]; return x < 0 || y < 0 || x >= W || y >= H ? -1 : y * W + x; };
    let rochers, depart, but, prog;
    for (;;) {
      const l = shuffle(tout), k = p.age >= 9 ? 5 : 3; rochers = l.slice(0, k); depart = l[k];
      const chemins = {[depart]: []}, file = [depart];
      for (const i of file) for (const f of shuffle(Object.keys(FLECHES))) { const j = vers(i, f); if (j >= 0 && !rochers.includes(j) && !chemins[j]) { chemins[j] = [...chemins[i], f]; file.push(j); } }
      but = file.find(i => chemins[i].length === n && new Set(chemins[i]).size > 1); if (but !== undefined) { prog = chemins[but]; break; }
    }
    const xy = i => [i % W, i / W | 0];
    return {type: "robot", W, H, depart: xy(depart), but: xy(but), prog, trop: pick(Object.keys(FLECHES), 1)[0], rochers: rochers.map(xy), texte: "Programme le robot : amène-le jusqu'à l'étoile !", explication: `Le programme : ${prog.join(" ")}.`};
  },
  observatoire(p){
    const l = shuffle(TAILLES.map((x, i) => ({v: x[0], nom: x[1], n: i}))).slice(0, p.age >= 9 ? 6 : 4).sort((a, b) => a.n - b.n);
    return {type: "ranger", l, classe: "images", consigne: "Le plus petit d'abord ! Pense à leur vraie taille.", dit: null, bravo: "Du plus petit au plus grand : quel voyage !", texte: "En vrai, qui est le plus grand ? Range du plus petit au plus grand !", explication: l.map(x => x.nom).join(", ") + "."};
  }
};
function gRanger(J){
  const X = J.q.exp, bon = X.l.map(x => x.v), de = v => X.l.find(x => x.v === v), C = casesOrdre(J, shuffle([...bon]).map(v => ({v, dom: texteDom(v)})), bon.length, {entre: Array(bon.length - 1).fill("<"), classe: X.classe});
  return {consigne: X.consigne, valeur: C.lire, juste: v => premierFaux(v, bon) < 0, cible: () => C.rang, boule: () => bon[bon.length - 1], montrer: () => C.mettre(bon), bonne: () => "Voici le bon ordre :", bravo: () => X.bravo,
    indice: v => { const i = v.findIndex((x, k) => k && de(x).n < de(v[k - 1]).n), a = de(v[i - 1]), b = de(v[i]); return X.dit ? `${X.dit(a)} et ${X.dit(b)}. Lequel est le plus petit ?` : `En vrai, ${b.nom} est plus petit${/^la /.test(b.nom) ? "e" : ""} que ${a.nom} !`; }};
}
function gRobot(J){
  const X = J.q.exp, g = el("div", "g-terrain"), n = X.prog.length; g.style.setProperty("--w", X.W);
  for (let y = 0; y < X.H; y++) for (let x = 0; x < X.W; x++) { const c = el("span", "g-sol"), est = q => q[0] === x && q[1] === y; if (X.rochers.some(est)) { c.textContent = "🪨"; c.classList.add("roc"); } else if (est(X.but)) c.textContent = "⭐"; if (c.textContent) iconiser(c); g.append(c); }
  const robot = el("span", "g-bonhomme"); robot.textContent = "🤖"; iconiser(robot); g.append(robot); J.zone.append(g);
  const C = casesOrdre(J, shuffle([...X.prog, X.trop]).map(v => ({v, dom: texteDom(v)})), n, {classe: "fleches"}), aller = q => { robot.style.left = `${(q[0] + .5) / X.W * 100}%`; robot.style.top = `${(q[1] + .5) / X.H * 100}%`; }; aller(X.depart);
  // le trajet : les cases parcourues, et ce qui l'arrête (bord ou rocher)
  const suivre = v => { let [x, y] = X.depart; const pas = [[x, y]]; for (let k = 0; k < v.length; k++) { const a = x + FLECHES[v[k]][0], b = y + FLECHES[v[k]][1]; if (a < 0 || b < 0 || a >= X.W || b >= X.H) return {pas, k, mur: "le bord"}; if (X.rochers.some(q => q[0] === a && q[1] === b)) return {pas, k, mur: "un rocher"}; x = a; y = b; pas.push([x, y]); } return {pas, fin: x === X.but[0] && y === X.but[1]}; };
  let marche = 0; const jouer = v => { const m = ++marche, {pas} = suivre(v); aller(X.depart); if (calme()) return aller(pas[pas.length - 1]); pas.forEach((q, k) => setTimeout(() => { if (m === marche && robot.isConnected) aller(q); }, 60 + k * 130)); };
  return {consigne: "Pose les flèches dans l'ordre, puis lance !", valeur: C.lire, juste: v => !!suivre(v).fin, essayer: jouer, essais: 4, cible: () => g, boule: () => "⭐", bonne: () => "Voici un bon programme :", montrer: () => { C.mettre(X.prog); jouer(X.prog); }, bravo: () => "Le robot a suivi ton programme jusqu'à l'étoile !",
    indice: v => { const r = suivre(v); return r.mur ? `À la flèche ${r.k + 1}, le robot touche ${r.mur}. Change cette flèche !` : "Le robot ne finit pas sur l'étoile. Suis son chemin avec le doigt !"; }};
}
Object.assign(GESTES_PLUS, {ranger: gRanger, robot: gRobot});
