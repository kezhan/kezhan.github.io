/* Académia : les gestes des sciences et de la logique (suite de js/question_gestes.js). L'enfant prévoit, essaie, et voit ce qui arrive :
     levier    poser le compagnon sur la planche pour soulever le rocher : plus il est loin du pivot, plus il est fort ;
     balance   (dès 9 ans) trouver l'équilibre : poids × distance, pareil des deux côtés ;
     ombre     déplacer le soleil pour obtenir l'ombre demandée ;
     eau       régler la température : glace, eau liquide, vapeur ;
     circuit   fermer un circuit avec des objets qui laissent passer le courant ;
     flotte    prévoir ce qui flotte et ce qui coule, puis tout lâcher dans l'eau ;
     chaine    qui mange qui : ranger une chaîne alimentaire ;
     lune      placer la Lune autour de la Terre pour voir la Lune demandée ;
     podium    ranger des amis d'après des indices ;
     suite     continuer une suite, plusieurs éléments à la fois (la question du moteur, sans changement).
   Une expérience remplace parfois la question tirée, sur la même notion (experiencePour). Elle porte aussi une question à boutons complète :
   manquée, elle est gardée et revient comme les autres. q.exp : {type, ...réglages}, des données simples. */
const auHasard = l => l[Math.floor(Math.random() * l.length)];
const EXPERIENCES = {
  sc_machines(p){
    if (p.age >= 9 && Math.random() < .6) {      // 3 × 4 = 2 × 6
      const [a, da, b] = auHasard([[3, 4, 2], [2, 3, 1], [4, 2, 2], [3, 2, 1], [2, 4, 4], [1, 6, 2], [3, 2, 2], [4, 3, 2], [2, 6, 3], [5, 2, 2]]), r = a * da / b;
      return {exp: {type: "balance", a, da, b}, niveau: 3, question: `Une caisse de ${a} kg est à ${da} pas du pivot. À combien de pas faut-il poser une caisse de ${b} kg pour faire l'équilibre ?`, reponse: String(r), distracteurs: [r + 1, r - 1, r + 2].filter(x => x > 0).map(String),
        explication: `${a} × ${da} = ${a * da}, et ${b} × ${r} = ${a * da} : c'est pareil des deux côtés, la planche reste droite.`, indice: `Multiplie le poids par la distance : ${a} × ${da}.`};
    }
    const d = auHasard([1, 2]), poids = d === 1 ? auHasard([3, 4, 5]) : auHasard([2, 2.5]);
    return {exp: {type: "levier", d, poids}, niveau: 2, question: "On soulève un rocher avec une planche posée sur un pivot. Où faut-il appuyer pour que ce soit le plus facile ?", reponse: "loin du pivot", distracteurs: ["tout près du pivot", "sur le pivot"],
      explication: "Plus on appuie loin du pivot, plus on est fort : c'est le secret du levier.", indice: "Pense à une balançoire : où s'assoit-on pour soulever quelqu'un de lourd ?"};
  },
  sc_jour_nuit(){
    const v = auHasard(["courte", "gauche", "droite"]), T = {courte: ["toute courte", "tout en haut du ciel", ["à droite, à l'est", "à gauche, à l'ouest"]], gauche: ["longue, vers la gauche", "à droite, à l'est", ["à gauche, à l'ouest", "tout en haut du ciel"]], droite: ["longue, vers la droite", "à gauche, à l'ouest", ["à droite, à l'est", "tout en haut du ciel"]]}[v];
    return {exp: {type: "ombre", v}, niveau: 2, question: `L'ombre de l'arbre est ${T[0]}. Où est le Soleil ?`, reponse: T[1], distracteurs: T[2], explication: v === "courte" ? "À midi, le Soleil est haut : l'ombre est toute courte." : "L'ombre part toujours du côté opposé au Soleil. Quand il est bas, elle est longue.", indice: "L'ombre part du côté opposé au Soleil."};
  },
  sc_eau(){
    const v = auHasard(["glace", "liquide", "vapeur"]), T = {glace: ["Change l'eau en glace !", "à −5 degrés", ["à 20 degrés", "à 100 degrés"]], liquide: ["Fais fondre la glace, sans faire bouillir l'eau !", "à 20 degrés", ["à −5 degrés", "à 100 degrés"]], vapeur: ["Fais bouillir l'eau !", "à 100 degrés", ["à 20 degrés", "à 50 degrés"]]}[v];
    return {exp: {type: "eau", v, depart: v === "liquide" ? -15 : 20, texte: T[0]}, niveau: 2, question: {glace: "À quelle température l'eau est-elle gelée ?", liquide: "À quelle température l'eau est-elle liquide ?", vapeur: "À quelle température l'eau bout-elle ?"}[v], reponse: T[1], distracteurs: T[2],
      explication: "L'eau gèle à 0 degré et bout à 100 degrés. Entre les deux, elle est liquide.", indice: {glace: "L'eau gèle à 0 degré.", liquide: "La glace fond au-dessus de 0 degré.", vapeur: "L'eau bout à 100 degrés."}[v]};
  },
  sc_matiere(){
    if (Math.random() < .5) {
      const h = shuffle(FLOTTE).slice(0, 2), b = shuffle(COULE).slice(0, 2), l = shuffle([...h, ...b]);
      return {exp: {type: "flotte", l, texte: "Flotte ou coule ? Prévois, puis lâche tout dans l'eau !"}, niveau: 2, question: "Lequel flotte sur l'eau ?", reponse: h[0], distracteurs: b, legendes: Object.fromEntries(l.map(o => [o, NOMS_EAU[o]])),
        explication: `${majuscule(NOMS_EAU[h[0]])} et ${NOMS_EAU[h[1]]} flottent. ${majuscule(NOMS_EAU[b[0]])} et ${NOMS_EAU[b[1]]} coulent : c'est du métal.`, indice: "Un objet plein en métal coule."};
    }
    const oui = shuffle([...CONDUIT]).slice(0, 2), non = shuffle([...ISOLE]).slice(0, 3);
    return {exp: {type: "circuit", objets: shuffle([...oui, ...non]), texte: "Allume la lampe !"}, niveau: 2, question: "Quel objet laisse passer le courant ?", reponse: oui[0], distracteurs: non, legendes: Object.fromEntries([...oui, ...non].map(o => [o, NOMS_CIRCUIT[o]])),
      explication: "Les métaux laissent passer le courant. Le tissu, le papier, le carton et le caoutchouc l'arrêtent. Attention : on ne touche jamais à une prise !", indice: "Cherche ce qui est en métal."};
  },
  sc_milieux: () => chaineAlimentaire(), sc_vivant: () => chaineAlimentaire(),
  sc_espace(){
    const v = auHasard(["nouvelle", "pleine", "demi", "croissant"]), T = {nouvelle: ["la nouvelle Lune", "entre la Terre et le Soleil"], pleine: ["la pleine Lune", "de l'autre côté de la Terre, loin du Soleil"], demi: ["une demi-Lune", "sur le côté de la Terre"], croissant: ["un croissant de Lune", "presque entre la Terre et le Soleil"]};
    return {exp: {type: "lune", v, texte: v === "nouvelle" ? "Fais disparaître la Lune : la nouvelle Lune !" : `Fais apparaître ${T[v][0]} !`}, niveau: 3, question: `Où est la Lune quand on voit ${T[v][0]} ?`, reponse: T[v][1], distracteurs: Object.keys(T).filter(k => k !== v).map(k => T[k][1]).slice(0, 3),
      explication: "Le Soleil éclaire toujours une moitié de la Lune. Selon sa place autour de la Terre, on en voit un morceau plus ou moins grand.", indice: "On ne voit que le côté éclairé par le Soleil."};
  },
  lo_deduction(p){
    const n = p.age >= 9 ? 4 : 3, [plus, moins] = auHasard([["rapide", "lent"], ["grand", "petit"], ["lourd", "léger"]]), l = shuffle([..."🐱🐶🐰🐻🦊🐸🐼"]).slice(0, n), nom = o => NOMS_PODIUM[o];
    const indices = shuffle(l.slice(1).map((o, i) => Math.random() < .5 ? `${nom(l[i])} est plus ${plus} que ${nom(o)}.` : `${nom(o)} est plus ${moins} que ${nom(l[i])}.`)).map(s => s[0].toUpperCase() + s.slice(1)).join(" ");
    return {exp: {type: "podium", l, plus, texte: indices}, niveau: n - 1, question: `${indices} Qui est le plus ${plus} ?`, reponse: l[0], distracteurs: l.slice(1), explication: `Du plus ${plus} au plus ${moins} : ${l.map(nom).join(", ")}.`, indice: "Prends un indice à la fois, et place les amis deux par deux."};
  }
};
const FLOTTE = ["🍎", "⚽", "🧊", "🦆"], COULE = ["🔑", "🥄", "📎", "⚓"], NOMS_EAU = {"🍎": "la pomme", "⚽": "le ballon", "🧊": "le glaçon", "🦆": "le canard", "🔑": "la clé", "🥄": "la cuillère", "📎": "le trombone", "⚓": "l'ancre"};
const CHAINES_ALIM = [[["🌿", "la feuille"], ["🐛", "la chenille"], ["🐦", "l'oiseau"], ["🦊", "le renard"]], [["🌾", "le blé"], ["🐭", "la souris"], ["🦉", "la chouette"]], [["🌿", "l'herbe"], ["🐰", "le lapin"], ["🦊", "le renard"]], [["🌿", "la salade"], ["🐌", "l'escargot"], ["🐸", "la grenouille"], ["🐍", "le serpent"]], [["🦐", "la crevette"], ["🐟", "le poisson"], ["🦈", "le requin"]]];
function chaineAlimentaire(){
  const l = auHasard(CHAINES_ALIM), i = 1 + Math.floor(Math.random() * (l.length - 1)), autres = CHAINES_ALIM.flat().map(x => x[0]).filter(x => !l.some(y => y[0] === x));
  return {exp: {type: "chaine", l, texte: "Qui mange qui ? Range la chaîne !"}, niveau: 2, question: `Qui mange ${l[i - 1][1]} ?`, reponse: l[i][0], distracteurs: shuffle([...new Set(autres)].filter(x => /🌿|🌾|🦐|🐌/.test(x))).slice(0, 2), legendes: Object.fromEntries(CHAINES_ALIM.flat()),
    explication: l.slice(1).map((x, k) => `${majuscule(x[1])} mange ${l[k][1]}`).join(". ") + ".", indice: "Commence par celui qui ne mange personne ici."};
}
const CONDUIT = ["📎", "🔑", "🥄"], ISOLE = ["📦", "🎈", "🧦", "🧸", "📄"];
const NOMS_CIRCUIT = {"📎": "le trombone", "🔑": "la clé", "🥄": "la cuillère", "📦": "le carton", "🎈": "le ballon", "🧦": "la chaussette", "🧸": "la peluche", "📄": "le papier"};
const NOMS_PODIUM = {"🐱": "le chat", "🐶": "le chien", "🐰": "le lapin", "🐻": "l'ours", "🦊": "le renard", "🐸": "le crapaud", "🐼": "le panda"};
let tourExp = 0, derniereExp = "";
// une expérience à la place de la question tirée, sur la même notion : une frappe massive sur deux, une attaque rapide sur trois
function experiencePour(q, action){
  const p = P(); if (TEST || !p || p.age < 7 || !q || q.revanche || q.defi || q.exp || !EXPERIENCES[q.notion]) return q;
  if (tourExp++ % (action === "massive" ? 2 : 3)) return q;
  let e; for (let k = 0; k < 6; k++) { e = EXPERIENCES[q.notion](p); if (JSON.stringify(e.exp) !== derniereExp) break; } derniereExp = JSON.stringify(e.exp);
  return {matiere: q.matiere, notion: q.notion, mecaniques: ["rapide", "massive"], langue: "fr", visuel: "", ...(q.saut ? {saut: true} : {}), ...e, dire: e.question};
}

/* la suite que montre la question : {vus, apres} (les éléments qui viennent), ou null */
function suiteAContinuer(q){
  if (!/^lo_suites/.test(q.notion || "") || typeof q.visuel !== "string") return null;
  const t = q.visuel.trim().split(/\s+/); if (t.pop() !== "❓" || t.length < 3 || t.includes("❓")) return null; const n = P().age <= 5 ? 2 : 3;
  if (t.every(x => /^\d+$/.test(x))) { const v = t.map(Number), d = v[1] - v[0]; if (!d || v.some((x, i) => i && x - v[i - 1] !== d) || v[v.length - 1] + d !== +q.reponse) return null; const a = Array.from({length: n}, (_, i) => v[v.length - 1] + d * (i + 1)); return a.some(x => x < 0) ? null : {vus: t, apres: a.map(String), nombres: true, d}; }
  for (let k = 1; k <= t.length * .67; k++) if (t.every((x, i) => i < k || x === t[i - k]) && t[t.length - k] === q.reponse) return {vus: t, apres: Array.from({length: n}, (_, i) => t[t.length - k + i % k]), k};
  return null;
}

// un curseur dans une scène : le doigt, les flèches, deux boutons ; aller(v) change la valeur
function curseur(J, scene, {min, max, v, pas = 1, nom, dit = x => String(x), lire, maj, moins, plus}){
  const C = {v}; scene.classList.add("g-scene"); scene.tabIndex = 0; for (const [k, x] of [["role", "slider"], ["aria-label", nom], ["aria-valuemin", min], ["aria-valuemax", max]]) scene.setAttribute(k, x);
  C.poser = n => { C.v = n; scene.setAttribute("aria-valuenow", n); scene.setAttribute("aria-valuetext", dit(n)); maj(n); };
  const aller = n => { n = Math.max(min, Math.min(max, Math.round(n / pas) * pas)); if (n === C.v) return; J.touche(); C.poser(n); ton([300 + 400 * (n - min) / (max - min)], .05); J.pret(true); };
  let tient = false; const suivre = e => { const c = scene.getBoundingClientRect(); aller(lire((e.clientX - c.left) / c.width, (e.clientY - c.top) / c.height)); };
  scene.addEventListener("pointerdown", e => { tient = true; try { scene.setPointerCapture(e.pointerId); } catch (_) { /* déjà levé */ } suivre(e); }); scene.addEventListener("pointermove", e => { if (tient) suivre(e); });
  for (const n of ["pointerup", "pointercancel"]) scene.addEventListener(n, () => { tient = false; });
  scene.addEventListener("keydown", e => { const k = {ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1}[e.key]; if (k) { e.preventDefault(); aller(C.v + k * pas); } });
  const b = el("div", "g-boutons"); for (const [t, k] of [[moins, -1], [plus, 1]]) { const x = el("button", "g-plus pas"); x.textContent = t; x.onclick = () => aller(C.v + k * pas); b.append(x); }
  J.zone.append(scene); J.bas.append(b, J.lancer); C.poser(v); return C;
}
const svgScene = (w, h, dedans) => `<svg viewBox="0 0 ${w} ${h}" aria-hidden="true">${dedans}</svg>`;
const T_ = 'stroke="#14304A" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"';

/* ---------- le levier et la balance : une planche sur un pivot ---------- */
function planche(J, {gauche, dg, droite, max, v, nom}){
  const s = el("div", "g-planche"), W = 700, cx = max > 6 ? 300 : 320, pas = max > 6 ? 42 : 52, Y = 118; let g = "";
  for (let i = 1; i <= max; i++) g += `<path d="M${cx + i * pas} ${Y - 9}v18" ${T_}/><text x="${cx + i * pas}" y="${Y + 34}" class="t">${i}</text>`;
  for (let i = 1; i <= Math.max(dg, 2); i++) g += `<path d="M${cx - i * pas} ${Y - 9}v18" ${T_}/><text x="${cx - i * pas}" y="${Y + 34}" class="t">${i}</text>`;
  s.innerHTML = svgScene(W, 190, `<path d="M${cx} ${Y + 8}l-24 58h48z" fill="#8C6BE8" ${T_}/><path d="M20 ${Y + 66}H680" ${T_}/><g class="bras" style="transform-origin:${cx}px ${Y}px"><rect x="${cx - Math.max(dg, 2) * pas - 34}" y="${Y - 8}" width="${(max + Math.max(dg, 2)) * pas + 68}" height="16" rx="8" fill="#E9A85C" ${T_}/>${g}<g transform="translate(${cx - dg * pas} ${Y - 8})">${gauche}</g><g class="mobile">${droite}</g></g>`);
  const bras = s.querySelector(".bras"), mobile = s.querySelector(".mobile"), pencher = a => { bras.style.transform = `rotate(${a}deg)`; };
  const C = curseur(J, s, {min: 1, max, v, nom, dit: n => `${n} pas du pivot`, moins: "◀ plus près", plus: "plus loin ▶", lire: x => (x * W - cx) / pas, maj: n => { mobile.setAttribute("transform", `translate(${cx + n * pas} ${Y - 8})`); pencher(C0.repos); }});
  return {C, s, pencher, mobile};
}
const C0 = {repos: 0};
const caissePoids = (kg, f) => `<rect x="-24" y="-44" width="48" height="44" rx="7" fill="${f}" ${T_}/><text y="-14" class="t kg">${kg} kg</text>`;
function gLevier(J){
  const {d, poids} = J.q.exp, force = 1, assez = Math.ceil(poids * d / force); C0.repos = -9;
  const {C, pencher} = planche(J, {gauche: `<path d="M-40 0q-8-34 14-52q26-16 48 6q22 20 14 46z" fill="#9AA7B5" ${T_}/><path d="M-14-34l10 10M10-20l8-8" ${T_} fill="none"/>`, dg: d, max: 6, v: 1, nom: "La planche", droite: `<foreignObject x="-34" y="-66" width="68" height="68"><div xmlns="http://www.w3.org/1999/xhtml" class="g-porteur"></div></foreignObject>`});
  J.zone.querySelector(".g-porteur").append(spriteCompagnon(actif(), 60)); J.pret(true); const nom = nomCompagnon(actif());
  return {consigne: `Pose ${nom} au bon endroit pour soulever le rocher, puis lance !`, valeur: () => C.v, juste: v => v >= assez, essayer: (v, ok) => pencher(ok ? 7 : -9), cible: () => J.zone, boule: () => "💪", bonne: () => `Il fallait se mettre à ${assez} pas du pivot, ou plus loin.`,
    indice: () => `Le rocher ne bouge pas : ${nom} n'est pas assez fort ici. Essaie plus loin du pivot !`, bravo: () => "Loin du pivot, on est plus fort : c'est un levier !", montrer: () => { C.poser(assez); pencher(7); }};
}
function gBalance(J){
  const {a, da, b} = J.q.exp, r = a * da / b; C0.repos = -7;
  const {C, pencher} = planche(J, {gauche: caissePoids(a, "#6FB6FF"), dg: da, max: 8, v: 1, nom: "La planche", droite: caissePoids(b, "#FFC94D")}); J.pret(true);
  const pente = v => Math.max(-9, Math.min(9, (b * v - a * da) * 2.2));
  return {consigne: "Pose la caisse jaune au bon endroit pour que la planche reste droite, puis lance !", valeur: () => C.v, juste: v => v === r, essayer: v => pencher(pente(v)), cible: () => J.zone, boule: () => `${b} × ${r}`, bonne: () => `La bonne réponse est ${r} pas.`,
    indice: v => `${a} × ${da} = ${a * da} à gauche, mais ${b} × ${v} = ${b * v} à droite. Il faut que ce soit pareil !`, bravo: () => `${a} × ${da} = ${b} × ${r} : c'est l'équilibre !`, montrer: () => { C.poser(r); pencher(0); }};
}

/* ---------- le soleil et l'ombre ---------- */
function gOmbre(J){
  const but = J.q.exp.v, s = el("div", "g-ciel"), W = 700, sol = 172, cx = 350;   // angle : 0 à droite (est), 90 en haut, 180 à gauche (ouest)
  s.innerHTML = svgScene(W, 200, `<rect width="700" height="${sol}" fill="#BFE6FA"/><rect y="${sol}" width="700" height="28" fill="#8ED081"/><path class="ombre" fill="#14304A" opacity=".45"/><path d="M${cx - 8} ${sol + 4}v-46h16v46z" fill="#A8713A" ${T_}/><circle cx="${cx}" cy="${sol - 62}" r="30" fill="#3DB46D" ${T_}/><g class="soleil"><circle r="22" fill="#FFD23F" stroke="#F08A24" stroke-width="5"/></g><text x="42" y="194" class="t">ouest</text><text x="664" y="194" class="t">est</text>`);
  const soleil = s.querySelector(".soleil"), ombre = s.querySelector(".ombre");
  const long = a => Math.min(260, 74 / Math.tan(Math.max(.02, Math.min(a, 180 - a) * Math.PI / 180))), cote = a => a < 90 ? -1 : 1;
  const voir = a => { const l = Math.max(10, long(a)) * cote(a); ombre.setAttribute("d", `M${cx - 9} ${sol + 6}h18l${l} 9q${l > 0 ? 16 : -16} 4 0 9l${-l - 18} -4z`); ombre.style.visibility = "visible"; };
  const C = curseur(J, s, {min: 10, max: 170, pas: 5, v: but === "courte" ? 20 : 90, nom: "Le Soleil dans le ciel", dit: a => a < 60 ? "à l'est" : a > 120 ? "à l'ouest" : "en haut du ciel", moins: "◀ ouest", plus: "est ▶", lire: (x, y) => Math.atan2(Math.max(4, sol - y * 200), (x * W - cx) * .46) * 180 / Math.PI, maj: a => { soleil.setAttribute("transform", `translate(${cx + Math.cos(a * Math.PI / 180) * 310} ${sol - 8 - Math.sin(a * Math.PI / 180) * 138})`); ombre.style.visibility = "hidden"; }});
  const [bO, bE] = J.bas.querySelectorAll(".pas"), o = bO.onclick; bO.onclick = bE.onclick; bE.onclick = o;   // à droite : l'est, un angle plus petit
  J.pret(true); const texte = {courte: "Fais une ombre toute courte", gauche: "Fais une longue ombre vers la gauche", droite: "Fais une longue ombre vers la droite"}[but];
  return {consigne: "Déplace le Soleil avec le doigt, puis lance : l'ombre apparaîtra !", valeur: () => C.v, juste: a => but === "courte" ? a >= 70 && a <= 110 : but === "gauche" ? a <= 45 : a >= 135, essayer: voir, cible: () => J.zone, boule: () => "☀️", bonne: () => `${texte} : le Soleil devait être ${J.q.reponse}.`,
    indice: a => but === "courte" ? "Le Soleil est trop bas, l'ombre est longue. Monte-le plus haut !" : a > 45 && a < 135 ? "Le Soleil est trop haut, l'ombre est courte. Descends-le !" : "L'ombre part du côté opposé au Soleil !", bravo: () => J.q.explication.split(". ")[0].replace(/\.$/, "") + ".", montrer: () => { const a = {courte: 90, gauche: 25, droite: 155}[but]; C.poser(a); voir(a); }};
}

/* ---------- l'eau et la température ---------- */
function gEau(J){
  const {v: but, depart} = J.q.exp, s = el("div", "g-labo"), etat = t => t <= 0 ? "glace" : t < 100 ? "liquide" : "vapeur", X = t => 60 + (t + 20) / 140 * 580;
  let g = ""; for (let t = -20; t <= 120; t += 10) g += `<path d="M${X(t)} 158v${t % 20 ? 8 : 14}" ${T_}/>${t % 20 ? "" : `<text x="${X(t)}" y="194" class="t">${t < 0 ? "−" + -t : t}°</text>`}`;
  s.innerHTML = svgScene(700, 200, `<g class="verre"><path class="fond" d="M302 44h96l-8 74h-80z"/><path class="dessus"/><path d="M296 26l12 96h84l12-96" fill="none" ${T_}/></g><rect x="42" y="138" width="616" height="20" rx="10" fill="#fff" ${T_}/><rect class="jus" x="46" y="142" height="12" rx="6"/>${g}<circle class="bouton" cy="148" r="15" fill="#fff" ${T_}/><text class="t deg" x="560" y="80"></text>`);
  const verre = s.querySelector(".verre"), fond = s.querySelector(".fond"), dessus = s.querySelector(".dessus"), ecrit = t => (t < 0 ? "−" + -t : t) + " °C";
  const montrerEtat = t => { const e = etat(t); verre.setAttribute("class", "verre " + e); fond.setAttribute("fill", {glace: "#D8F2FF", liquide: "#6FC3F2", vapeur: "#8FD0F5"}[e]); dessus.setAttribute("d", {glace: "M322 60l16 18M352 56l-10 40M372 70l-14 26", liquide: "M304 44q12-8 24 0t24 0t24 0t20 0", vapeur: "M326 32q-10-10 0-18t0-14M350 32q-10-10 0-18t0-14M374 32q-10-10 0-18t0-14M330 98h.1M348 76h.1M366 92h.1"}[e]); dessus.setAttribute("fill", "none"); dessus.setAttribute("stroke", {glace: "#5AA9D6", liquide: "#2B7FB8", vapeur: "#7C97A8"}[e]); dessus.setAttribute("stroke-width", "5"); dessus.setAttribute("stroke-linecap", "round"); };
  const C = curseur(J, s, {min: -20, max: 120, pas: 5, v: depart, nom: "La température", dit: ecrit, moins: "− froid", plus: "+ chaud", lire: x => (x * 700 - 60) / 580 * 140 - 20, maj: t => { s.querySelector(".jus").setAttribute("width", Math.max(6, X(t) - 46)); s.querySelector(".jus").setAttribute("fill", t <= 0 ? "#5AA9F2" : t < 60 ? "#FFB52E" : "#EF4F3A"); s.querySelector(".bouton").setAttribute("cx", X(t)); s.querySelector(".deg").textContent = ecrit(t); }});
  montrerEtat(depart); J.pret(false); const mot = {glace: "de la glace", liquide: "liquide", vapeur: "en train de bouillir"};
  return {consigne: "Règle la température, puis lance pour voir ce que devient l'eau !", valeur: () => C.v, juste: t => etat(t) === but, essayer: montrerEtat, cible: () => J.zone, boule: () => ecrit(C.v), bonne: () => `La bonne réponse est ${{glace: "0 degré ou moins", liquide: "entre 0 et 100 degrés", vapeur: "100 degrés ou plus"}[but]}.`,
    indice: t => `À ${t < 0 ? "moins " + -t : t} degrés, l'eau est ${mot[etat(t)]}. ${J.q.indice}`, bravo: () => ({glace: "À 0 degré et en dessous, l'eau gèle : elle est solide.", liquide: "Entre 0 et 100 degrés, l'eau est liquide.", vapeur: "À 100 degrés, l'eau bout et devient de la vapeur."})[but], montrer: () => { const t = {glace: -10, liquide: 20, vapeur: 100}[but]; C.poser(t); montrerEtat(t); }};
}

/* ---------- le circuit ---------- */
function gCircuit(J){
  const objets = J.q.exp.objets, s = el("div", "g-fils"), pose = [null, null];
  s.innerHTML = svgScene(700, 200, `<path class="fil" d="M120 100V34H210M310 34H390M490 34H580V72M580 142V172H120V126" fill="none" stroke-width="9" stroke-linecap="round"/><g><rect x="92" y="82" width="56" height="50" rx="8" fill="#FFD23F" ${T_}/><text x="120" y="118" class="t">pile</text></g><g class="lampe"><circle cx="580" cy="96" r="34" ${T_}/><path d="M566 102l8-16 8 16 8-16" fill="none" ${T_}/><rect x="564" y="126" width="32" height="20" rx="5" fill="#9AA7B5" ${T_}/></g>`);
  const trous = [0, 1].map(i => { const t = el("button", "g-borne b" + i); t.setAttribute("aria-label", `Place ${i + 1} du circuit`); t.onclick = () => { if (pose[i]) { J.touche(); pose[i] = null; maj(); } }; s.append(t); return t; });
  const image = o => { const x = el("span", "g-objet"); x.append(contenuReponse(o, J.q, false).contenu); return x; }, choix = el("div", "g-tuiles");
  const boutons = objets.map(o => { const b = el("button", "g-tuile objet"), n = el("small"); n.textContent = NOMS_CIRCUIT[o]; const x = el("span"); x.textContent = o; iconiser(x); b.append(x, n); b.onclick = () => { const i = pose.indexOf(o), k = pose.indexOf(null); if (i >= 0) pose[i] = null; else if (k >= 0) pose[k] = o; else return; J.touche(); ton([420], .07); maj(); }; choix.append(b); return b; });
  const maj = () => { s.classList.remove("allume"); trous.forEach((t, i) => { t.replaceChildren(); if (pose[i]) { const x = el("span"); x.textContent = pose[i]; iconiser(x); t.append(x); } }); boutons.forEach((b, i) => b.classList.toggle("pris", pose.includes(objets[i]))); J.pret(!pose.includes(null)); };
  J.zone.append(s, choix); J.bas.append(J.lancer); maj(); const bons = objets.filter(o => CONDUIT.includes(o));
  return {consigne: "Pose deux objets qui laissent passer le courant, puis lance !", valeur: () => pose.join(" "), juste: () => pose.every(o => CONDUIT.includes(o)), essayer: (v, ok) => s.classList.toggle("allume", ok), cible: () => s.querySelector(".lampe"), boule: () => "⚡", bonne: () => `La bonne réponse : ${bons.map(o => NOMS_CIRCUIT[o]).join(" et ")}.`,
    indice: () => { const m = pose.find(o => !CONDUIT.includes(o)), n = NOMS_CIRCUIT[m]; return `La lampe reste éteinte : ${n} ne laisse pas passer le courant. Cherche du métal !`; }, bravo: () => "Le métal laisse passer le courant : la lampe s'allume !", montrer: () => { pose[0] = bons[0]; pose[1] = bons[1]; maj(); s.classList.add("allume"); }};
}

/* ---------- des tuiles d'images à poser dans l'ordre : le podium, la suite ---------- */
function gPodium(J){
  const {l, plus} = J.q.exp, T = tuiles(J, l, [], ok => J.pret(ok)), but = {rapide: "du plus rapide au plus lent", grand: "du plus grand au plus petit", lourd: "du plus lourd au plus léger"}[plus], rang = el("div", "g-rang");
  const sens = el("span", "g-fixe petit"); sens.textContent = `le plus ${plus} ➜`; rang.append(sens, T.place); J.zone.append(rang, T.choix); J.bas.append(J.lancer); T.maj(); J.zone.querySelectorAll(".g-tuile").forEach(habiller);
  return {consigne: `Range-les ${but}, puis lance !`, valeur: () => T.lire().join(" "), juste: v => v === l.join(" "), cible: () => T.place, boule: () => l[0], montrer: T.montrer, bonne: () => "Regarde le bon ordre.",
    indice: () => { const v = T.lire(); for (let i = 1; i < l.length; i++) if (v.indexOf(l[i - 1]) > v.indexOf(l[i])) return `Relis bien : ${NOMS_PODIUM[l[i - 1]]} est plus ${plus} que ${NOMS_PODIUM[l[i]]}.`; return J.q.indice; }};
}
// l'image du site à la place du signe ; la valeur reste dans data-v (tuiles.lire)
function habiller(b){ b.dataset.v = b.textContent; b.classList.add("image"); iconiser(b); }
function gSuite(J){
  const {vus, apres, nombres, d} = suiteAContinuer(J.q), rang = el("div", "g-serie"), sortes = [...new Set(vus)];
  const plus = nombres ? [+apres[0] + (d > 0 ? 1 : -1), +apres[apres.length - 1] + (Math.abs(d) > 1 ? 1 : 2)].filter(x => x >= 0 && !apres.includes(String(x))).map(String) : sortes.filter(x => !apres.includes(x)).slice(0, 1).concat(J.petit ? [] : sortes.slice(0, 1));
  const T = tuiles(J, apres, plus, ok => J.pret(ok)); for (const x of vus) { const s = el("span", "g-vu" + (nombres ? " nombre" : "")); s.textContent = x; if (!nombres) iconiser(s); rang.append(s); } rang.append(T.place); J.zone.append(rang, T.choix); J.bas.append(J.lancer); T.maj(); if (!nombres) J.zone.querySelectorAll(".g-tuile").forEach(habiller);
  return {consigne: "Continue la suite, puis lance !", valeur: () => T.lire().join(" "), juste: v => v === apres.join(" "), cible: () => T.place, boule: () => nombres ? apres.join(" ") : apres[0], montrer: T.montrer, bonne: () => nombres ? `La suite, c'est ${apres.join(", ")}.` : "Regarde comment la suite continue.",
    indice: () => nombres ? `De ${vus[0]} à ${vus[1]}, on ${d > 0 ? "ajoute" : "enlève"} ${Math.abs(d)}. Fais pareil à chaque fois !` : "Reprends la suite depuis le début : qu'est-ce qui revient ?", bravo: () => nombres ? `Oui, de ${Math.abs(d)} en ${Math.abs(d)} !` : ""};
}
/* ---------- flotte ou coule ---------- */
function gFlotte(J){
  const {l} = J.q.exp, s = el("div", "g-bassin"), choix = l.map(() => null); s.append(el("div", "g-eau-bleue"));
  const boutons = l.map((o, i) => { const c = el("div", "g-flotteur"), im = el("span"), n = el("small"), d = el("div", "g-choix"); im.textContent = o; iconiser(im); n.textContent = NOMS_EAU[o];
    const b = [["▲ flotte", true], ["▼ coule", false]].map(([t, v]) => { const x = el("button", "g-plus mini"); x.textContent = t; x.setAttribute("aria-label", `${NOMS_EAU[o]} : ${t.slice(2)}`); x.onclick = () => { J.touche(); choix[i] = v; ton([v ? 523 : 262], .08); maj(); }; d.append(x); return x; }); c.append(im, n, d); s.append(c); return {c, b}; });
  const maj = () => { boutons.forEach(({c, b}, i) => { c.classList.remove("haut", "bas"); b[0].classList.toggle("choisi", choix[i] === true); b[1].classList.toggle("choisi", choix[i] === false); }); J.pret(!choix.includes(null)); }, lacher = () => boutons.forEach(({c}, i) => c.classList.add(FLOTTE.includes(l[i]) ? "haut" : "bas")), faux = () => l.findIndex((o, i) => choix[i] !== FLOTTE.includes(o));
  J.zone.append(s); J.bas.append(J.lancer); maj();
  return {consigne: "Pour chaque objet, choisis : flotte ou coule ?", valeur: () => choix.join(" "), juste: () => faux() < 0, essayer: lacher, cible: () => J.zone, boule: () => l.find(o => !FLOTTE.includes(o)), bonne: () => "Regarde qui flotte et qui coule.", montrer: () => { l.forEach((o, i) => { choix[i] = FLOTTE.includes(o); }); maj(); lacher(); },
    indice: () => { const o = l[faux()]; return `Surprise : ${NOMS_EAU[o]} ${FLOTTE.includes(o) ? "flotte" : "coule"} ! Corrige, puis relance.`; }, bravo: () => J.q.explication};
}
/* ---------- la chaîne alimentaire ---------- */
function gChaine(J){
  const {l} = J.q.exp, bon = l.map(x => x[0]), C = casesOrdre(J, shuffle(bon).map(v => ({v, dom: texteDom(v)})), l.length, {entre: Array(l.length - 1).fill("➜"), classe: "images"}), nom = v => l.find(x => x[0] === v)[1];
  return {consigne: "La flèche veut dire « est mangé par ».", valeur: C.lire, juste: v => premierFaux(v, bon) < 0, cible: () => C.rang, boule: () => bon[bon.length - 1], montrer: () => C.mettre(bon), bonne: () => "Voici la chaîne :",
    indice: v => { const i = premierFaux(v, bon); return i ? `${majuscule(nom(bon[i - 1]))} n'est pas mangé${/^la /.test(nom(bon[i - 1])) ? "e" : ""} par ${nom(v[i])}. Change la suite !` : `La chaîne ne commence pas par ${nom(v[0])}. ${J.q.indice}`; }, bravo: () => J.q.explication};
}
/* ---------- la Lune autour de la Terre ---------- */
function gLune(J){
  const but = J.q.exp.v, s = el("div", "g-orbite"), cx = 330, cy = 100, R = 74, phase = k => ["nouvelle", "croissant", "demi", "gibbeuse", "pleine", "gibbeuse", "demi", "croissant"][k];
  s.innerHTML = svgScene(700, 200, `<rect width="700" height="200" rx="16" fill="#14304A"/><circle cx="14" cy="100" r="62" fill="#FFD23F"/><path d="M96 60h70M96 100h90M96 140h70" stroke="#FFE99A" stroke-width="5" stroke-linecap="round" stroke-dasharray="14 12"/><circle cx="${cx}" cy="${cy}" r="${R}" fill="none" stroke="#7C97A8" stroke-width="3" stroke-dasharray="6 8"/><circle cx="${cx}" cy="${cy}" r="28" fill="#3E8FE0"/><path d="M${cx - 14} ${cy - 12}q12-10 20 0t-6 14q-14 2-14-14zM${cx + 2} ${cy + 10}q10-4 12 4t-10 8z" fill="#5FCB8A"/><g class="astre"><circle r="15" fill="#5B6B7A"/><path d="M0-15a15 15 0 0 0 0 30z" fill="#FFF6D6"/></g><g transform="translate(580 92)"><circle r="56" fill="#33506B"/><path class="face" fill="#FFF6D6"/><text class="t blanc qui" y="6"></text><text class="t blanc" y="92">vue de la Terre</text></g>`);
  const astre = s.querySelector(".astre"), face = s.querySelector(".face"), qui = s.querySelector(".qui"), angle = k => Math.PI + k * Math.PI / 4;   // 0 : du côté du Soleil, puis dans le sens de la vraie Lune
  const cacher = () => { face.setAttribute("d", ""); qui.textContent = "?"; }, voir = k => { const c = Math.cos(k * Math.PI / 4), r = 56, d = k <= 4 ? 1 : 0; qui.textContent = ""; face.setAttribute("d", k ? `M0-${r}A${r} ${r} 0 0 ${d} 0 ${r}A${Math.abs(c) * r} ${r} 0 0 ${(c > 0) === (d === 1) ? 0 : 1} 0-${r}z` : ""); };
  const C = curseur(J, s, {min: 0, max: 7, v: but === "demi" ? 4 : 2, nom: "La Lune autour de la Terre", moins: "↺ reculer", plus: "avancer ↻", lire: (x, y) => ((Math.round((Math.atan2(-(y * 200 - cy), x * 700 - cx) - Math.PI) / (Math.PI / 4)) % 8) + 8) % 8, maj: k => { astre.setAttribute("transform", `translate(${cx + Math.cos(angle(k)) * R} ${cy - Math.sin(angle(k)) * R})`); cacher(); }});
  const [m, p] = J.bas.querySelectorAll(".pas"); m.textContent = "◀ la Lune"; p.textContent = "la Lune ▶"; m.onclick = () => tourner(7); p.onclick = () => tourner(1); const tourner = d => { J.touche(); C.poser((C.v + d) % 8); ton([400], .05); J.pret(true); };
  return {consigne: "Fais tourner la Lune, puis lance pour la voir depuis la Terre !", valeur: () => C.v, juste: k => phase(k) === but, essayer: voir, cible: () => J.zone, boule: () => ({nouvelle: "🌑", pleine: "🌕", demi: "🌓", croissant: "🌙"})[but], bonne: () => `La Lune devait être ${J.q.reponse}.`,
    indice: k => `Ici, on voit ${{nouvelle: "le côté sombre", croissant: "un croissant", demi: "une demi-Lune", gibbeuse: "une Lune presque pleine", pleine: "la pleine Lune"}[phase(k)]}. ${{pleine: "Éloigne la Lune du Soleil !", nouvelle: "Mets la Lune du côté du Soleil !", demi: "Cherche à mi-chemin !", croissant: "Reste près du Soleil, un peu de côté !"}[but]}`,
    bravo: () => ({nouvelle: "Son côté éclairé nous tourne le dos : c'est la nouvelle Lune !", pleine: "On voit tout son côté éclairé : c'est la pleine Lune !", demi: "On voit la moitié de son côté éclairé !", croissant: "On ne voit qu'un petit bord éclairé !"})[but], montrer: () => { const k = {nouvelle: 0, pleine: 4, demi: 2, croissant: 1}[but]; C.poser(k); voir(k); }};
}
const GESTES_PLUS = {flotte: gFlotte, chaine: gChaine, lune: gLune, levier: gLevier, balance: gBalance, ombre: gOmbre, eau: gEau, circuit: gCircuit, podium: gPodium, suite: gSuite};
