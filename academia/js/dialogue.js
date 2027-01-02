/* Académia : la boîte de dialogue des habitants et des maisons. Un portrait (un habitant, ou le dessin d'une créature :
   le chef des Ombres derrière sa porte), le texte qui s'écrit au rythme de la voix (un toucher l'affiche en entier),
   les lignes lues l'une après l'autre, des boutons de choix à la fin, lus eux aussi quand ils ont une phrase (dit).
   Un émoji de l'interface dans une ligne ou un bouton est montré par son icône dessinée (js/icones.js).
   Un petit haut-parleur, sur le portrait, redit la ligne sans passer à la suivante.
   Pendant qu'elle est ouverte, le village attend (js/jeu/monde.js, occupe) : un toucher sur le village passe à la ligne
   suivante, comme un toucher sur la boîte (avancerDialogue) ; sur la dernière ligne, il la ferme et compte comme un
   toucher du village (l'Ombre touchée lance la marche).
   dialogue(nom, portrait, lignes, choix, opts) ; un choix : {texte, dit, action, classe, aide}, ou contenu() à la place
   du texte (un bouton fait d'une image et d'une phrase : js/jeu/conversations.js) ; opts : quitter (un toucher sur
   le village ferme aussi une dernière ligne qui a des boutons, sans rien choisir), instantane (le texte d'un coup :
   une question aux parents), choixApresVoix (les boutons ne viennent qu'à la fin de la voix de la ligne, 4 s au
   plus : une question qu'il faut entendre avant d'y répondre), ligne(i, voix) (appelé à chaque ligne, voix : la
   promesse de la voix), fin() (appelé à la fermeture). */
const DLG = {fermable: false, fermer: null, suivante: null};
const dialogueOuvert = () => !$("dialogue").hidden;
const dialogueFermable = () => dialogueOuvert() && DLG.fermable;
// closes the open dialogue as if the child had walked away (no choice made); sansCalme: the touch that closed it
// goes on to the village
function fermerDialogue(sansCalme){ if (DLG.fermer) DLG.fermer(null, sansCalme); }
// a touch on the village while a line that is not the last is shown: the next line at once (never through choice
// buttons); false when there is nothing to move on
function avancerDialogue(){ return dialogueOuvert() && !!DLG.suivante && DLG.suivante(); }

// the face in the box: a villager's portrait, or a creature drawn from its sheet (a boss)
function portraitDialogue(cle){
  const box = $("dlgPortrait"); box.innerHTML = ""; box.hidden = !cle;
  if (!cle) return;
  if (typeAtlas(cle) === "humains") { const img = el("img"); img.alt = ""; box.append(img); imageReessayee(img, `${DOSSIER_HD}/portraits/${cle}.webp`); }
  else box.append(imageHD(cle, "face", 72));
}

// French punctuation keeps its word: no line starts with « : », « ! » or « ? » (a no-break space before them)
const insecables = t => String(t).replace(/ ([:;!?»])/g, "\u00a0$1").replace(/« /g, "«\u00a0");

// the little speaker on the portrait: a child who cannot read hears the line again, as often as wanted
function boutonRedire(redire){
  const x = el("button", "dlg-redire"); x.type = "button"; x.setAttribute("aria-label", "Réécouter"); x.append(iconeDom("haut_parleur"));
  x.onclick = e => { e.stopPropagation(); redire(); };
  return x;
}

function dialogue(nom, portrait, lignes, choix, opts = {}){
  if (DLG.fermer) DLG.fermer(null, true);   // a dialogue opened over another one takes its place
  const d = $("dialogue"), t = $("dlgTexte"), b = $("dlgChoix");
  d.hidden = false; ecrireIcones($("dlgNom"), nom);
  portraitDialogue(portrait);
  // the text is written letter by letter in place (the rest is there, invisible: the box keeps its size); a drawn icon
  // counts as one letter (its picture is made once, then moves from the rest to the written part)
  const ecrit = el("span"), reste = el("span", "dlg-reste");
  t.replaceChildren(ecrit, reste);
  let i = 0, minuteur = null, vite = 0;   // vite: lines touched before they were all written (the game journal)
  const t0 = Date.now();
  const lettresParSeconde = P() && P().age <= 5 ? 12 : 14;
  const fusionner = a => a.reduce((f, x) => { if (typeof x === "string" && typeof f[f.length - 1] === "string") f[f.length - 1] += x; else f.push(x); return f; }, []);
  const ecrire = texte => {
    clearInterval(minuteur); minuteur = null;
    if (window.Langues && Langues.active) texte = Langues.t(texte);      // dans une autre langue : traduit entier, avant d'être écrit lettre par lettre
    const l = [];
    morceauxIcones(texte).forEach(m => { if (typeof m === "string") l.push(...m); else l.push(iconeDom(m.icone)); });
    let n = calme() || opts.instantane ? l.length : 0;
    const maj = () => { ecrit.replaceChildren(...fusionner(l.slice(0, n))); reste.replaceChildren(...fusionner(l.slice(n))); };
    maj();
    if (n < l.length) minuteur = setInterval(() => { n++; maj(); if (n >= l.length) { clearInterval(minuteur); minuteur = null; } }, 1000 / lettresParSeconde);
  };
  const entier = () => { if (!minuteur) return false; clearInterval(minuteur); minuteur = null; ecrit.append(...reste.childNodes); return true; };
  const fermer = (apres, sansCalme) => {
    clearInterval(minuteur); d.hidden = true; d.onclick = null; DLG.fermer = null; DLG.suivante = null; DLG.fermable = false; taire();
    if (typeof noterJournal === "function") noterJournal("dialogue", {nom: sansEmoji(String(nom)).trim(), n: lignes.length, vu: Math.min(i + 1, lignes.length), vite, ms: Date.now() - t0});
    if (!sansCalme) window.__calme = performance.now() + 250;
    if (opts.fin) opts.fin();
    if (apres) apres();
  };
  DLG.fermer = fermer;
  const afficher = () => {
    const derniere = i === lignes.length - 1, avecChoix = derniere && choix && choix.length;
    ecrire(insecables(lignes[i])); b.innerHTML = "";
    const dits = avecChoix ? choix.map(c => c.dit).filter(Boolean) : [];
    // a villager's « foreign words » in their own recorded voice, the rest in French (js/jeu/langues_habitants.js)
    const texte = [lignes[i], ...dits].join(" ");
    const lire = () => opts.langue && typeof direMixte === "function" ? direMixte(texte, {langue: opts.langue}) : dire(texte);
    const voix = lire(), ancien = d.querySelector(".dlg-redire");
    if (ancien) ancien.remove();
    d.append(boutonRedire(lire));
    if (opts.ligne) opts.ligne(i, voix);
    DLG.fermable = derniere && (!avecChoix || !!opts.quitter);
    b.style.visibility = "";
    if (avecChoix) {
      choix.forEach((c, k) => {
        const x = el("button", "moyen" + (k ? " gris" : "") + (c.classe ? " " + c.classe : ""));
        if (c.contenu) x.append(c.contenu()); else ecrireIcones(x, c.texte);
        if (c.aide) x.setAttribute("aria-label", c.aide);
        if (!k) markOk(x);
        x.onclick = e => { e.stopPropagation(); if (b.style.visibility) return; sfx.tap(); if (typeof jouerSon === "function") jouerSon("bouton"); fermer(c.action); };
        b.append(x);
      });
      if (opts.choixApresVoix) {   // the buttons come once the question has been heard (4 s at most)
        b.style.visibility = "hidden";
        const moi = DLG.fermer;
        Promise.race([Promise.resolve(voix), wait(4000)]).then(() => { if (DLG.fermer === moi) b.style.visibility = ""; });
      }
    } else {
      const x = markOk(el("button", "rond suite" + (derniere ? " fin" : "")));
      x.setAttribute("aria-label", derniere ? "Fermer" : "Suite"); x.append(iconeDom(derniere ? "coche" : "lecture"));
      b.append(x);
    }
  };
  // a touch on the box: the whole line first, then the next line (never through its choice buttons)
  const suivante = () => {
    if (choix && choix.length && i === lignes.length - 1) return false;
    clearInterval(minuteur); minuteur = null;
    sfx.tap(); i++; if (i < lignes.length) afficher(); else fermer();
    return true;
  };
  d.onclick = () => { if (entier()) vite++; else suivante(); };
  DLG.suivante = () => i < lignes.length - 1 && suivante();   // the last line: the village closes it itself (fermable)
  afficher();
}
