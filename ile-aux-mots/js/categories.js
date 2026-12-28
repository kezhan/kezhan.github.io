/* L'Île aux Mots : les îles rangées par ce qu'on y apprend de la langue, avec des onglets dans la langue apprise. The chosen tab is kept per child.
   L'Île aux Mots n'enseigne que des langues : tout jeu présent dans CAT_OF fait dire, écouter, lire ou écrire des mots. Les autres (calculs, logique, sciences, musique)
   ont déménagé vers le jeu du site dont c'est le sujet (AILLEURS) ; leurs étoiles et leurs niveaux restent dans la partie de l'enfant. */
const CATS = [
  {id:"all",     em:"", t:{en:"All", de:"Alle", lb:"All", zh:"全部"}},
  {id:"mots",    em:"", t:{en:"First words", de:"Erste Wörter", lb:"Éischt Wierder", zh:"学词语"}},
  {id:"ecoute",  em:"", t:{en:"Listen & play", de:"Hören & spielen", lb:"Lauschteren & spillen", zh:"听一听，玩一玩"}},
  {id:"lettres", em:"", t:{en:"Letters & spelling", de:"Buchstaben & Schreiben", lb:"Buschtawen & schreiwen", zh:"字母和拼写"}},
  {id:"phrases", em:"", t:{en:"Sentences", de:"Sätze", lb:"Sätz", zh:"学句子"}},
  {id:"temps",   em:"", t:{en:"Numbers & time", de:"Zahlen & Zeit", lb:"Zuelen & Zäit", zh:"数字和时间"}}
];
const CAT_OF = {
  imagier:"mots", memory:"mots", contraires:"mots", formes:"mots", emotions:"mots", metiers:"mots", pays:"mots", cris:"mots", habille:"mots", manque:"mots",
  ecoute:"ecoute", ballons:"ecoute", bingo:"ecoute", taupes:"ecoute", peche:"ecoute", monstre:"ecoute", labo:"ecoute", coloriage:"ecoute", simon:"ecoute", statues:"ecoute", labyrinthe:"ecoute",
  alphabet:"lettres", machine:"lettres", epelle:"lettres", pendu:"lettres",
  repete:"phrases", phrases:"phrases", vraifaux:"phrases", devinettes:"phrases", detective:"phrases", cachecache:"phrases",
  compte:"temps", heure:"temps", calendrier:"temps", loup:"temps"
};
const AILLEURS = {balance:"jeu-mesures", sudoku:"jeu-logique", suites:"jeu-logique", plusgrand:"jeu-calcul", marche:"jeu-monnaie", pirate:"jeu-robot", flotte:"jeu-matiere", espace:"jeu-planetes", oreille:"jeu-melodies", rythmes:"jeu-rythmes"};
addStyle(`
.cats{gap:8px; flex-wrap:wrap}
.cats .cat{font-family:var(--display); font-size:17px; font-weight:600; min-height:46px; padding:8px 18px; border-radius:999px; background:#fff; box-shadow:0 3px 0 rgba(20,48,74,.18); display:flex; align-items:center; gap:6px}
.cats .cat .ce{font-size:22px; line-height:1}
.cats .cat[aria-pressed="true"]{background:var(--sun); transform:translateY(-2px)}
.map .cat-titre{grid-column:1/-1; margin:6px 0 -4px; font-family:var(--display); font-size:24px; color:#fff; text-shadow:0 2px 4px rgba(20,48,74,.45); display:flex; align-items:center; gap:8px}
.map .cat-titre:first-child{margin-top:0}
.map .spot{animation-delay:calc(min(var(--i, 0), 12) * 45ms)} /* forty islands: the last ones must not wait two seconds */
`);
const catOf = a => CAT_OF[a.id] || "mots";
const catLabel = c => c.t[langOf()] || c.t.en;
function catChosen(){ const c = S.prof[S.kid].cat; return CATS.some(x => x.id === c) ? c : "all"; }
// tabs above the islands, then the islands of the chosen category (grouped under a title in "All")
function renderCategories(map, list, island){
  const bar = $("cats");
  if (bar) {
    bar.innerHTML = "";
    CATS.filter(c => c.id === "all" || list.some(a => catOf(a) === c.id)).forEach(c => {
      const b = el("button", "cat", `<span>${catLabel(c)}</span>`);
      b.setAttribute("aria-pressed", String(catChosen() === c.id)); b.dataset.cat = c.id;
      b.onclick = () => { S.prof[S.kid].cat = c.id; saveLocal(); sfx.tap(); renderHome(); sayT(catLabel(c)); };
      bar.append(b);
    });
  }
  const chosen = catChosen();
  CATS.filter(c => c.id !== "all" && (chosen === "all" || chosen === c.id)).forEach(c => {
    const here = list.filter(a => catOf(a) === c.id);
    if (!here.length) return;
    if (chosen === "all") map.append(el("h2", "cat-titre", `<span>${catLabel(c)}</span>`));
    here.forEach(a => map.appendChild(island(a)));
  });
  // les jeux déjà joués qui ont déménagé : l'enfant retrouve où
  const joues = chosen === "all" ? ACTS.filter(a => AILLEURS[a.id] && (S.prof[S.kid].scores || {})[a.id]) : [];
  if (joues.length) {
    map.append(el("h2", "cat-titre", "<span>Ces jeux ont déménagé</span>"));
    joues.forEach(a => { const l = el("a", "ailleurs", ""); l.href = "../" + AILLEURS[a.id] + "/"; l.textContent = actTitle(a); map.append(l); });
  }
}
