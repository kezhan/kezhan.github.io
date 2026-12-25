/* Académia : le bouclier qui apprend (suite de js/question_gestes.js, posé par js/combat.js au tour de l'Ombre, dès 6 ans).
     parade    l'Ombre lance plusieurs affirmations d'une même notion ; l'enfant renvoie les fausses et garde les justes :
               calculs (7 × 8 = 54), mots étrangers et leur image, courtes phrases de sciences ou de logique ;
     estimer   dire à peu près combien fait un calcul, sans le poser, en réglant le bouclier sur la droite.
   Sinon le vrai ou faux d'avant reste. Comme les expériences, une parade porte une question à boutons complète pour revenir si elle est manquée. */
let tourParade = 0;
const sansNon = t => { const s = String(t || "").replace(/^Non\s*[:,]\s*/, ""); return s.charAt(0).toUpperCase() + s.slice(1); };
const plusieurs = (n, faire, cle, essais = 60) => { const l = [], vus = new Set(); for (let k = 0; k < essais && l.length < n; k++) { const x = faire(); if (x && !vus.has(cle(x))) { vus.add(cle(x)); l.push(x); } } return l.length === n ? l : null; };
const versNombre = s => +String(s).replace(/\s/g, "");
// une affirmation fausse, tirée d'une question de la notion : {t (dit et lu), image, dire: [mot, langue], v: juste ?, bon}
function affirmation(notion){
  const q = questionPour(notion, "rapide"); if (!q || estForme(q) || estVraiFaux(q) || !q.distracteurs || !q.distracteurs.length) return null; const r = String(q.reponse), faux = String(pick(q.distracteurs, 1)[0]);
  if (q.matiere === "maths") { const e = String(q.question).trim(); if (!/^[\d?\s+−×:=-]+$/.test(e) || !e.includes("=") || e.split("?").length !== 2 || versNombre(faux) === versNombre(r)) return null; return {cle: e, t: e.replace("?", faux), v: false, bon: e.replace("?", r)}; }
  const m = motEtranger(q); if (!m || !m.dans || !/^(Où est|Quel nombre est|Quelle image va avec|Quelle couleur est)\b/.test(q.question)) return null;
  return {cle: m.mot, t: m.mot, image: faux, vraie: r, dire: [m.mot, m.lang], v: false, bon: `${m.mot} = ${r}`, expl: q.explication || ""};
}
const rendreJuste = x => x.vraie ? {...x, image: x.vraie, v: true} : {...x, t: x.bon, v: true};
function paradePour(q){
  const p = P(); if (TEST || !p || p.age < 6 || !q || q.revanche || q.defi || q.exp || tourParade++ % 3 === 2) return q;
  const notion = Q.notions.find(n => n.id === q.notion); if (!notion) return q;
  const fini = e => e ? {matiere: q.matiere, notion: q.notion, niveau: q.niveau || 1, mecaniques: ["bouclier"], langue: "fr", visuel: "", ...e, dire: e.question} : null;
  return fini(q.matiere === "maths" && p.age >= 7 && Math.random() < .5 && estimation(notion)) || fini(trier(notion, p)) || q;
}
function trier(notion, p){
  const n = p.age >= 8 ? 4 : 3, nf = p.age >= 8 && Math.random() < .5 ? 2 : 1; // d'abord toutes justes, puis les premières deviennent fausses
  let l = plusieurs(n, () => affirmation(notion), x => x.cle), phrases = false; if (l) l = l.map((x, i) => i < nf ? x : rendreJuste(x));
  if (!l && p.age >= 8 && /^(sciences|logique)$/.test(notion.matiere)) {      // trois phrases, une seule fausse
    const c = (Q.vfParNotion[notion.id] || []).filter(x => x.question.length <= 62 && !x.visuel && !x.propose), f = pick(c.filter(x => x.reponse === "faux"), 1), v = pick(c.filter(x => x.reponse === "vrai"), 2);
    if (f.length && v.length === 2) { l = [...f, ...v].map(x => ({t: x.question, v: x.reponse === "vrai", bon: x.explication})); phrases = true; }
  }
  if (!l) return null; const f = l.filter(x => !x.v), ecrit = x => x.image ? `${x.t} = ${x.image}` : x.t;
  return {exp: {type: "parade", phrases, ...(f[0].dire ? {langue: f[0].dire[1]} : {}), items: shuffle(l), texte: phrases ? "Une phrase est fausse. Renvoie-la !" : f.length > 1 ? "Deux attaques sont fausses. Renvoie-les !" : "Une attaque est fausse. Renvoie-la !"}, question: phrases ? "Quelle phrase est fausse ?" : "Laquelle est fausse ?", reponse: ecrit(f[0]), distracteurs: l.filter(x => x.v).map(ecrit),
    explication: phrases ? sansNon(f[0].bon) : f[0].image ? f.map(x => x.expl).join(" ") : `En vrai : ${f.map(x => x.bon).join(" et ")}.`, indice: phrases ? "Demande-toi pour chaque phrase : est-ce toujours vrai ?" : "Vérifie-les une par une."};
}
// « 48 + 31, à peu près ? » : arrondir d'abord
function estimation(notion){
  if (!/^(add_100|sous_100|mult_2chiffres)$/.test(notion.id)) return null;
  const x = plusieurs(1, () => { const q = questionPour(notion, "massive"), m = q && /^(\d+)\s*([+−×])\s*(\d+)\s*=\s*\?$/.exec(String(q.question).trim()), r = m && versNombre(q.reponse); if (!m || r < 20 || r > 300 || r % 10 === 0) return null; const [a, b] = [+m[1], +m[3]]; return m[2] === "×" || a > 10 && b > 10 ? {a, o: m[2], b, r} : null; }, z => z.r); if (!x) return null;
  const {a, o, b, r} = x[0], rond = n => n < 10 ? n : Math.round(n / 10) * 10, ar = o === "×" ? rond(a) * rond(b) : o === "+" ? rond(a) + rond(b) : rond(a) - rond(b), ecart = o === "×" ? Math.max(10, Math.ceil(Math.abs(ar - r) / 10) * 10) : 10, max = r <= 95 ? 100 : r <= 190 ? 200 : 300, pres = Math.round(r / 10) * 10, texte = `${a} ${o} ${b}, c'est à peu près combien ?`;
  return {exp: {type: "estimer", a, o, b, r, ecart, max, ar}, question: texte, reponse: String(pres), distracteurs: [pres + 40, pres >= 50 ? pres - 40 : pres + 70, pres + 100].map(String), explication: `${rond(a)} ${o} ${rond(b)} = ${ar}. Le résultat exact est ${r}.`, indice: `Arrondis d'abord : ${rond(a)} ${o} ${rond(b)}.`};
}

function gParade(J){
  const {items, phrases} = J.q.exp, nf = items.filter(x => !x.v).length, choisis = new Set(), g = el("div", "g-attaques" + (phrases ? " phrases" : "")); J.zone.append(g);
  const boutons = items.map((x, i) => { const b = el("button", "g-attaque"), t = el("b"); t.textContent = typo(x.t); b.append(t); if (x.image) { const im = el("span"); im.textContent = x.image; iconiser(im); b.append(im); if (x.dire) t.lang = x.dire[1]; } b.setAttribute("aria-pressed", "false");
    b.onclick = () => { J.touche(); if (choisis.has(i)) choisis.delete(i); else { if (choisis.size >= nf) { const v = [...choisis][0]; choisis.delete(v); } choisis.add(i); } ton([choisis.has(i) ? 494 : 294], .08); maj(); if (x.dire && (x.dire[1] === "lb" ? couvertLb(x.dire[0]) : aSaVoix(...x.dire))) dire(...x.dire); }; g.append(b); return b; });
  const maj = () => { boutons.forEach((b, i) => { b.classList.toggle("renvoi", choisis.has(i)); b.setAttribute("aria-pressed", String(choisis.has(i))); }); J.pret(choisis.size === nf); };
  J.lancer.replaceChildren(iconeDom("bouclier"), " Renvoyer !"); J.bas.append(J.lancer); maj(); const f = items.findIndex(x => !x.v);
  return {consigne: nf > 1 ? "Touche les deux qui sont fausses, puis renvoie-les !" : "Touche celle qui est fausse, puis renvoie-la !", valeur: () => [...choisis].map(i => items[i].t).join(" ; "), juste: () => [...choisis].every(i => !items[i].v), cible: () => boutons[[...choisis][0]] || g, boule: () => phrases ? "Faux !" : items[f].image ? `${items[f].t} ≠ ${items[f].image}` : items[f].t.replace("=", "≠"),
    essayer: (v, ok) => { if (ok) corriger(); }, bravo: () => items[f].image ? "" : J.q.explication, bonne: () => nf > 1 ? "Voilà les deux fausses." : "Voilà la fausse.",
    indice: () => { const x = items[[...choisis].find(i => items[i].v)]; return phrases ? `« ${x.t} » C'est vrai ! Cherche encore.` : x.image ? `« ${x.t} » va bien avec son image. Cherche encore !` : `${x.t}, c'est juste ! Vérifie les autres.`; }, montrer: () => { choisis.clear(); items.forEach((x, i) => { if (!x.v) choisis.add(i); }); maj(); corriger(); }};
  function corriger(){ if (!phrases) items.forEach((x, i) => { if (!x.v) { const s = el("small"); s.textContent = x.bon; iconiser(s); boutons[i].append(s); } }); }
}
function gEstimer(J){
  const {r, ecart, max} = J.q.exp, s = el("div", "g-estime"), X = n => 40 + n / max * 620, pas = max / 10; let g = "";
  for (let n = 0; n <= max; n += 10) { const grand = n % (max > 100 ? 50 : 10) === 0; g += `<path d="M${X(n)} ${grand ? 96 : 102}V${grand ? 124 : 118}" ${T_}/>${grand ? `<text x="${X(n)}" y="150" class="t">${n}</text>` : ""}`; }
  s.innerHTML = svgScene(700, 160, `<path d="M24 110H676" ${T_}/>${g}<g class="vrai" visibility="hidden"><path d="M${X(r)} 76V122" stroke="#EF4F3A" stroke-width="7" stroke-linecap="round"/><text x="${X(r)}" y="66" class="t">${r}</text></g><g class="ecu"><path d="M-26-46h52v24q0 26-26 38q-26-12-26-38z" fill="#8C6BE8" ${T_}/><text y="-18" class="t blanc"></text></g>`);
  const ecu = s.querySelector(".ecu"), vrai = s.querySelector(".vrai");
  const C = curseur(J, s, {min: 0, max, pas: 10, v: 0, nom: "Le bouclier sur la droite", moins: "−10", plus: "+10", lire: x => (x * 700 - 40) / 620 * max, maj: n => { ecu.setAttribute("transform", `translate(${X(n)} 84)`); ecu.querySelector("text").textContent = n; vrai.setAttribute("visibility", "hidden"); }});
  J.lancer.replaceChildren(iconeDom("bouclier"), " Parer !"); const voir = () => vrai.setAttribute("visibility", "visible"), bien = v => Math.abs(v - r) <= ecart;
  return {consigne: "Sans calculer tout juste : place le bouclier près du résultat !", valeur: () => C.v, juste: bien, essayer: (v, ok) => { if (ok) voir(); }, cible: () => ecu, boule: () => `≈ ${C.v}`, bonne: () => `C'est à peu près ${Math.round(r / 10) * 10}.`,
    indice: v => `C'est trop ${v > r ? "grand" : "petit"}. ${J.q.indice}`, bravo: () => `Exactement ${r} : bien estimé !`, montrer: () => { C.poser(Math.round(r / 10) * 10); voir(); }};
}
Object.assign(GESTES_PLUS, {parade: gParade, estimer: gEstimer});
