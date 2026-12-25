/* Académia : le combo est une chaîne (js/combat.js, dès 6 ans). Trois questions d'une même famille, où chaque réponse aide à trouver la
   suivante : 3 × 6, puis 4 × 6 (un 6 de plus), puis 6 × 6 (le double du début). En dehors du calcul, trois questions différentes de la même
   notion. comboDe(q) rend les trois questions autour de celle que le moteur a tirée, ou null (l'ancien tirage). q.lien : ce qui relie à la
   question d'avant, écrit à côté du titre et repris dans l'explication. */
function comboDe(q){
  const p = P(); if (TEST || !p || p.age < 6 || !q || q.revanche || q.defi || q.saut) return null;
  const n = Q.notions.find(x => x.id === q.notion), f = n && CHAINES[n.id], h = (a, b) => a + Math.floor(Math.random() * (b - a + 1));
  if (f) return f(h).map(([question, r, lien, aide, base], k, l) => { r = String(r); const d = k ? l[base === undefined ? k - 1 : base] : null; const v = +r, ecarts = shuffle([1, -1, 2, -2, 10, -10]).map(e => v + e).filter(x => x >= 0);
    return {matiere: q.matiere, notion: n.id, niveau: q.niveau || 1, mecaniques: ["rapide"], langue: "fr", visuel: "", question: `${question} = ?`, dire: `${lien ? lien.charAt(0).toUpperCase() + lien.slice(1) + " ! " : ""}${question} = ?`, reponse: r, distracteurs: [...new Set(ecarts)].slice(0, 3).map(String), lien: lien || "",
      explication: k ? `${d[0]} = ${d[1]}. ${aide}, donc ${question} = ${r}.` : `${question} = ${r}.`, indice: k ? `Sers-toi de ${d[0]} = ${d[1]}.` : ""}; });
  if (!n) return null; const l = plusieurs(3, () => { const x = questionPour(n, "rapide"); return x && !estVraiFaux(x) && !estForme(x) ? x : null; }, x => x.question + x.reponse); return l;
}
const chaineTable = (a, b) => [[`${a} × ${b}`, a * b], [`${a + 1} × ${b}`, (a + 1) * b, `un ${b} de plus`, `Un ${b} de plus`], [`${2 * a} × ${b}`, 2 * a * b, `le double de ${a} × ${b}`, `Le double de ${a * b}, c'est ${2 * a * b}`, 0]];
const chaineEnvers = h => { const a = h(3, 9); let b = h(2, 9); if (b === a) b = a === 9 ? 8 : a + 1; return [[`${a} × ${b}`, a * b], [`${a * b} : ${b}`, a, "à l'envers", "On fait le chemin à l'envers"], [`${a * b} : ${a}`, b, "de l'autre côté", "C'est la même famille", 0]]; };
const chaineSomme = (a, b) => [[`${a} + ${b}`, a + b], [`${a} + ${b + 1}`, a + b + 1, "un de plus", "Un de plus"], [`${a + 1} + ${b + 1}`, a + b + 2, "encore un de plus", "Encore un de plus"]];
const chaineReste = (a, b) => [[`${a} − ${b}`, a - b], [`${a} − ${b + 1}`, a - b - 1, "on enlève un de plus", "On enlève un de plus, il reste un de moins"], [`${a + 1} − ${b + 1}`, a - b, "un de plus au départ", "On part d'un de plus, il reste un de plus"]];
const CHAINES = {
  add_10: h => { const a = h(1, 4); return chaineSomme(a, h(1, 8 - a)); }, add_20: h => { const a = h(5, 8); return chaineSomme(a, h(4, 18 - a - 1 > 8 ? 8 : 17 - a)); },
  sous_10: h => { const a = h(5, 9); return chaineReste(a, h(1, a - 2)); }, sous_20: h => chaineReste(h(11, 17), h(3, 8)),
  add_100: h => { const a = h(4, 9), b = h(3, 9), d = 10 * h(1, 4), e = 10 * h(1, 3); return [[`${a} + ${b}`, a + b], [`${d + a} + ${b}`, d + a + b, `${d} de plus`, `${d} de plus`], [`${d + a} + ${e + b}`, d + e + a + b, `encore ${e} de plus`, `Encore ${e} de plus`]]; },
  sous_100: h => { const b = h(4, 9), a = 10 + h(0, b - 1), d = 10 * h(2, 6); return [[`${a} − ${b}`, a - b], [`${d + a} − ${b}`, d + a - b, `${d} de plus au départ`, `${d} de plus au départ`], [`${d + a} − ${10 + b}`, d + a - b - 10, "on enlève 10 de plus", "On enlève 10 de plus"]]; },
  tables_2_5_10: h => chaineTable(h(2, 5), [2, 5, 10][h(0, 2)]), tables_toutes: h => chaineTable(h(2, 5), h(3, 9)), mult_trous: chaineEnvers, division: chaineEnvers,
  mult_2chiffres: h => { const a = h(2, 6), b = h(3, 9); return [[`${a} × ${b}`, a * b], [`${10 * a} × ${b}`, 10 * a * b, "dix fois plus", "Dix fois plus"], [`${11 * a} × ${b}`, 11 * a * b, "les deux ensemble", `${10 * a} et ${a}, ensemble : ${10 * a * b} + ${a * b}`]]; }
};
