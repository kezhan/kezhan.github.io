/* Académia : le choix de l'attaque, au tour du compagnon (GDD §4). Jusqu'à 5 ans, un seul gros bouton avec le
   visage du compagnon, et l'étoile du combo qu'on touche quand elle brille ; la voix dit quoi toucher. À partir de
   6 ans, les trois attaques, lues à voix haute quand le panneau monte, le Sablier qui donne dix secondes de plus au
   combo minuté, et la fuite (touchée deux fois). Devant une Ombre brillante (`brillante`, à partir de 6 ans), les
   boutons disent que l'attaque rapide glisse sur elle et que la frappe massive la touche (js/combat.js).
   Rend {action: rapide | massive | combo | fuite, sablier}. */
function choisirAttaque(panneau, c, {boss = false, premier = false, brillante = false} = {}){
  return new Promise(fin => {
    const p = P(), A = attaquesDe(c), nom = nomCompagnon(c), pret = (c.charge || 0) >= COMBO_PLEIN;
    panneau.innerHTML = ""; panneau.classList.remove("cache"); panneau.classList.add("choix");
    let choisi = false, sablier = false;
    const t0 = Date.now();   // the second touch of a double touch on the text box before it chooses nothing
    const choisir = (action, parole) => {   // the voice reading the buttons stops at once
      if (choisi || (!TEST && Date.now() - t0 < 400)) return; choisi = true;
      sfx.tap(); if (typeof jouerSon === "function") jouerSon("bouton");
      if (parole) dire(parole); else taire();
      fin({action, sablier: action === "combo" && sablier});
    };
    // the combo's three charges, as little lights
    const pips = () => el("span", "pips", [0, 1, 2].map(i => `<i class="${i < (c.charge || 0) ? "plein" : ""}"></i>`).join(""));
    if (p.age <= 5) return petitPanneau();

    const g = el("div", "attaques");
    const bouton = (cls, ico, titre, aide, action) => {   // ico: its drawn icon (js/icones.js)
      const b = el("button", "attaque " + cls, `<span class="ico"></span><span><b></b><small></small></span>`);
      b.querySelector(".ico").append(iconeDom(ico));
      b.querySelector("b").textContent = affiche(titre); b.querySelector("small").textContent = affiche(aide);
      b.onclick = () => { if (!b.disabled) choisir(action, titre); };
      g.append(b); return b;
    };
    markOk(bouton("rapide", "eclair", A[0], brillante ? "Glisse sur l'Ombre brillante" : "Une question facile", "rapide"));
    bouton("massive", "choc", A[1], boss ? "Le défi du chef !" : brillante ? "Touche l'Ombre brillante !" : "Plus dur, plus d'XP !", "massive");
    const combo = bouton("combo" + (pret ? " prete" : ""), "etoile", A[2], pret ? "Prêt : trois bonnes réponses !" : "Trois bonnes réponses de suite", "combo");
    combo.querySelector("span:last-child").append(el("div", "jauge-combo", `<i style="width:${100 * (c.charge || 0) / COMBO_PLEIN}%"></i>`));
    combo.disabled = !pret;
    if (pret) scintiller(combo);
    panneau.append(g);
    const l = el("div", "jokers");
    if (pret && (p.jokers.sablier || 0) > 0) {   // the Hourglass: ten more seconds for each question of the timed combo
      const s = el("button", "joker sablier"); s.setAttribute("aria-pressed", "false");
      const ecrire = () => { ecrireIcones(s, affiche(`⏳ +10 s pour le combo · ${p.jokers.sablier}`)); };
      ecrire();
      s.onclick = () => {
        sfx.tap(); sablier = !sablier; s.setAttribute("aria-pressed", String(sablier));
        dire(sablier ? "Sablier : dix secondes de plus pour chaque question du combo ! Touche le combo." : "Pas de sablier.");
      };
      l.append(s);
    }
    const fuite = ecrireIcones(el("button", "joker"), "🏃 S'enfuir");
    fuite.onclick = () => {
      sfx.tap();
      if (fuite.dataset.sur) { choisir("fuite"); return; }
      fuite.dataset.sur = "1"; ecrireIcones(fuite, affiche("🏃 Partir ? Touche encore")); dire("Tu veux partir ? Touche encore.");
      setTimeout(() => { delete fuite.dataset.sur; ecrireIcones(fuite, "🏃 S'enfuir"); }, 3000);
    };
    l.append(fuite); panneau.append(l);
    // the voice reads the choices as the panel rises (all of it on the first turn, the names after), once the word just
    // found has been said again (js/question_vue.js, apresRedit), unless the child has already chosen
    const lire = premier ? (brillante ? `${A[0]} glisse sur elle. ${A[1]} la touche !` : `${A[0]} : une question facile. ${A[1]} : plus dur.`)
      + (pret ? ` Ou ${A[2]} : le combo est prêt !` : "")
      : `${A[0]}, ou ${A[1]} ?` + (pret ? ` Ou ${A[2]} !` : "");
    apresRedit(() => choisi ? null : dire(lire));

    // up to 5 years: the companion's face to touch, and the star of the combo once it shines
    function petitPanneau(){
      const g = el("div", "attaques unique");
      const b = markOk(el("button", "attaque unique"));
      b.setAttribute("aria-label", `${nom} attaque`);
      const nomB = el("b"); nomB.textContent = affiche(nom);
      b.append(spriteCompagnon(c, 96), nomB);
      b.onclick = () => choisir(boss ? "massive" : "rapide");
      const e = el("button", "attaque etoile" + (pret ? " prete" : ""));
      e.setAttribute("aria-label", A[2]);
      e.append(el("img", "", null), pips());
      e.querySelector("img").src = `${DOSSIER_HD}/effets/etoile.webp`; e.querySelector("img").alt = "";
      e.disabled = !pret;
      if (pret) scintiller(e);
      e.onclick = () => { if (pret) choisir("combo"); };
      g.append(b, e); panneau.append(g);
      const lire = pret ? `L'étoile brille ! Touche l'étoile : ${nom} va lancer ${A[2]} !`
        : premier ? `À toi, ${p.nom} ! Touche ${nom} pour attaquer !` : `Touche ${nom} !`;
      apresRedit(() => choisi ? null : dire(lire));
    }
  });
}
// three drawn twinkles around a ready combo button
function scintiller(b){
  ["etincelle", "etoile_p", "etincelle"].forEach((k, i) => {
    const im = el("img", "scintille s" + (i + 1)); im.alt = ""; im.src = pieceDom(k); b.append(im);
  });
}
