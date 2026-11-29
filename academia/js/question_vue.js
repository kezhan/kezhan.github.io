/* Académia : pose une question dans le panneau et attend la réponse de l'enfant.
   1. En haut, collés au haut du panneau même quand il défile : le titre de l'attaque, les jokers, le gros bouton
      haut-parleur et l'énoncé (icônes dessinées : js/icones.js). Une question de langue dit d'abord le mot
      étranger, deux fois, lentement ; ses réponses s'ouvrent quand il a été dit (2,5 s au plus). Jusqu'à 5 ans, le
      haut-parleur lit aussi les réponses ; une question à l'oreille les lit toujours, chacune dans sa langue.
   2. Les réponses sont dessinées par js/question_dessin.js : une image remplit son bouton, un nombre de 1 à 10 a ses
      points de dé, des groupes en faces de dé.
   3. Jokers : Potion de clarté (elle clignote à la question qui suit une erreur) et Indice du sage (grisé quand la
      question n'a pas d'indice écrit) ; leur nombre baisse dès qu'on s'en sert.
   4. Une erreur montre la bonne réponse et l'explication, lue à voix haute (les mots étrangers avec leur voix), à côté
      des réponses sur un écran large ; une bonne réponse dit le nom écrit sous l'image (« Hiver ! »), et à une
      question de langue le mot étranger trouvé, par sa voix enregistrée, puis son sens pour la petite (« pig… le
      cochon ! ») : outils/voix/decoupage.py le refait (mot_reussi). La question qui suit attend qu'ils aient été
      dits (6 s au plus) avant d'être lue.
   5. Le minuteur du combo s'arrête quand la page est cachée et repart au retour, la question relue. */
let erreurAvant = false;   // the potion blinks at the question that follows a mistake

// the foreign word of a language question, said first: q.mot (a word only heard), or the « … » of the sentence
function motEtranger(q){
  const lang = q.langue || "fr";
  if (q.mot) return {mot: q.mot, lang, avant: q.question, dans: false, apres: ""};
  const m = lang !== "fr" && /^(.*?)«\s*(.+?)\s*»(.*)$/.exec(q.question);
  return m ? {mot: m[2], lang, avant: m[1].trim(), dans: true, apres: m[3].replace(/^[\s?!.]*$/, "").trim()} : null;
}
// the foreign word found, heard again at the right answer: the answer itself when it is foreign (a question to the
// ear), else the word the question said; with its meaning in French when the question gives one (the picture's
// caption, or the start of its explanation: « « pig », c'est le cochon », « « Danke », ça veut dire « merci » : on
// le dit… », up to its colon or its full stop). null without a word, or without its recording
function motReussi(q, mot){
  let w = "", lang = "fr";
  if (q.oreille && q.oreille !== "fr" && !estVraiFaux(q)) { w = sansEmoji(q.reponse); lang = q.oreille; }
  else if (mot) { w = mot.mot; lang = mot.lang; }
  if (!w || lang === "fr" || !(lang === "lb" ? couvertLb(w) : aSaVoix(w, lang))) return null;
  return {mot: w, lang, sens: sensReussi(q, w)};
}
function sensReussi(q, w){
  const leg = q.legendes && q.legendes[q.reponse];
  if (leg) return leg;
  const m = /^«\s*(.+?)\s*»\s*,\s*(?:c'est|ce sont|ça veut dire)\s+([^:.]+)/.exec(sansEmoji(q.explication || ""));
  if (!m || m[1].toLowerCase() !== w.toLowerCase()) return null;
  const s = m[2].trim().replace(/^«\s*(.+?)\s*»$/, "$1");
  return !s || /[«»]/.test(s) ? null : s;
}
// the word found being said again (and its meaning): what the fight or the garden says next waits for it to end, in
// turn, instead of cutting it (the Ombre's « Danke! », then the badge's or the card's first words; 6 s at most each);
// nothing waits for the voice, only the voice waits. Each voice joins the line even when nothing is said before it, so
// that the next one waits for it too (the Ombre's « Danke! » said at once, then the card's words after it)
let fileRedit = null;
function apresRedit(f){
  const avant = fileRedit ? Promise.race([fileRedit, wait(6000)]) : Promise.resolve();
  const suite = avant.then(() => f()), fin = suite.then(() => {}, () => {});
  fileRedit = fin; fin.then(() => { if (fileRedit === fin) fileRedit = null; });
  return suite;
}
function redire(etapes){
  const v = suiteDeVoix(etapes), fin = v.then(() => {}, () => {});
  fileRedit = fin; fin.then(() => { if (fileRedit === fin) fileRedit = null; });
  return v;
}
// the line of voices said to its end, 6 s at most, or as soon as nothing is said any more (js/mots_du_jeu.js,
// voixEnCours: a voice cut by a touch need not tell its own end)
function apresFile(){
  if (!fileRedit) return Promise.resolve();
  let v = null;
  const calme = new Promise(ok => { v = setInterval(() => { if (!fileRedit || !(typeof voixEnCours === "function" && voixEnCours())) ok(); }, 100); });
  return Promise.race([fileRedit, wait(6000), calme]).then(() => clearInterval(v));
}
// the question's own foreign word not heard in time (js/voix.js, NON_ENTENDU): its reading goes on all the same, the
// little one hears the rest of her question
const malgreSilence = p => Promise.resolve(p).then(v => typeof NON_ENTENDU !== "undefined" && v === NON_ENTENDU ? undefined : v);
// voices one after the other; stops as soon as something else is said (an answer, « J'ai compris », the speaker again).
// A step that is itself a chain (direMot: the word, then its meaning; direMixte) tells by its result whether it was cut:
// its own voices are not something else
async function suiteDeVoix(etapes){
  for (const e of etapes) {
    const r = e(), g = typeof generation !== "undefined" ? generation : 0;
    const v = await r;
    if (typeof NON_ENTENDU !== "undefined" && v === NON_ENTENDU) return true;   // a recording not heard in time (js/voix.js): what follows it is not said
    if (v === false) return false;
    if (v !== true && typeof generation !== "undefined" && generation !== g) return false;
  }
  return true;
}
// a French text whose « foreign words » are said with their own voice (der Bär, Moien…); in Luxembourgish, whatever
// the recordings say entirely (« Maach d'Dier zou, dajee »), never the French voice
function direMixte(texte, q){
  texte = String(texte).replace(/(\d)[  ](?=\d{3}(?!\d))/g, "$1");   // 4 782 is said « quatre-mille… », not « 4, 782 »
  const lang = q.oreille || q.langue || "fr", mots = Q.mots[lang] || new Set(), parts = [];
  if (lang === "fr") return dire(texte);
  const etranger = w => mots.has(w.toLowerCase()) || (lang === "lb" ? couvertLb(w) : aSaVoix(w, lang));   // recorded: js/voix.js
  const re = /«\s*(.+?)\s*»/g; let m, i = 0;
  while ((m = re.exec(texte))) if (etranger(m[1])) { parts.push([texte.slice(i, m.index), "fr"], [m[1], lang]); i = re.lastIndex; }
  parts.push([texte.slice(i), "fr"]);
  return suiteDeVoix(parts.filter(([t]) => /[\p{L}\p{N}]/u.test(t)).map(([t, l]) => () => dire(t, l)));
}
const son = nom => { if (typeof jouerSon === "function") jouerSon(nom); };
// French typography on screen: no line break before « ? » or « ! », nor inside « … »
const typo = t => String(t || "").replace(/ ([?!;])/g, " $1").replace(/ :/g, " :").replace(/« /g, "« ").replace(/ »/g, " »");

function poserQuestion(panneau, q, {titre = "", limite = 0, jokers = true} = {}){
  if (estForme(q)) return poserForme(panneau, q, {titre});   // to order, to link, to sort: no buttons, no timer (js/question_formes.js)
  return new Promise(fin => {
    const vf = estVraiFaux(q), lang = q.langue || "fr", t0 = Date.now(), p = P(), petit = !!p && p.age <= 5;
    const mot = motEtranger(q), langueReponses = q.oreille || "fr";
    window.__q = q; window.__qn = (window.__qn || 0) + 1;   // the question on screen and its number, read by the recette
    let fini = false, ouvert = !mot, chrono = null;
    panneau.innerHTML = ""; panneau.classList.remove("cache"); panneau.scrollTop = 0;
    const boite = el("div", "question" + (vf ? " vraifaux" : ""));
    const haut = el("div", "q-haut"), tete = el("div", "q-tete"), titreP = el("p", "titre-bouclier"), outils = el("div", "outils");
    ecrireIcones(titreP, titre); tete.append(titreP, outils);   // the attack's title, its emoji drawn
    const ligne = el("div", "q-enonce"), ecoute = el("button", "ecouter"), enonce = el("p", "enonce");
    ecoute.append(iconeDom("haut_parleur"));
    ecoute.setAttribute("aria-label", "Écouter"); ecoute.title = "Écouter";
    if (/[\d?]\/\d/.test(q.question) && typeof ecrireTexteQ === "function") ecrireTexteQ(enonce, typo(q.question));   // 3/4 as at school
    else enonce.textContent = typo(q.question);
    if (enonce.textContent.length <= 16) enonce.classList.add("courte");   // « 7 − 1 = ? », a word: big in a fight (style_combat.css)
    ligne.append(ecoute, enonce); haut.append(tete, ligne); boite.append(haut);
    let anim = null, reste = limite, depart = 0, cachee = false;
    const lancer = () => { depart = Date.now(); chrono = setTimeout(() => repondre(null), TEST ? 600000 : reste); if (anim) anim.play(); };
    if (limite) {
      const m = el("div", "minuteur", "<i></i>"); haut.append(m);
      if (!TEST) anim = m.firstChild.animate([{transform: "scaleX(1)"}, {transform: "scaleX(0)"}], {duration: limite, fill: "forwards"});
      if (anim) anim.pause();   // the time starts with the reading of the question (lire)
    }
    // the picture and the answers: one above the other, side by side on a wide and low screen
    const milieu = el("div", "q-milieu"), vis = dessinVisuel(q); if (vis) milieu.append(vis);
    const corps = el("div", "q-corps"), grille = el("div", "reponses");
    const boutons = boutonsDe(q), enGroupes = !vf && boutons.some(estGroupe);
    grille.classList.add("n" + boutons.length);
    boutons.forEach(v => {
      const b = el("button", "reponse");
      b.dataset.v = v;
      if (vf) b.append(iconeDom(v === "vrai" ? "vrai" : "faux"), v === "vrai" ? "Vrai" : "Faux");
      else { const c = contenuReponse(v, q, enGroupes); b.append(c.contenu); b.classList.add(c.genre); }
      if (v === q.reponse) markOk(b);
      b.onclick = () => { if (ouvert && Date.now() - t0 >= 700) repondre(b); };
      grille.append(b);
    });
    corps.append(grille); milieu.append(corps); boite.append(milieu);
    // a language question: the answers wait for the foreign word (they look the same, they just do not answer yet)
    const ouvrir = () => { if (ouvert || fini) return; ouvert = true; grille.classList.remove("attend"); [...grille.children].forEach(x => { x.disabled = false; }); };
    if (!ouvert) { grille.classList.add("attend"); [...grille.children].forEach(x => { x.disabled = true; }); }

    if (jokers && !vf && boutons.length >= 3 && p) {
      const joker = (ico, nom, n) => { const b = el("button", "outil", "<b></b>"); b.prepend(iconeDom(ico)); b.title = nom; b.setAttribute("aria-label", nom); b.lastChild.textContent = n; return b; };
      const potion = joker("potion", "Potion de clarté", p.jokers.potion);
      potion.disabled = !p.jokers.potion;
      if (erreurAvant && p.jokers.potion) potion.classList.add("clignote");   // after a mistake: help is here
      potion.onclick = () => {   // removes two wrong answers (GDD §4)
        p.jokers.potion--; sauver(); potion.lastChild.textContent = p.jokers.potion; potion.disabled = true; potion.classList.remove("clignote");
        son("bouton"); sfx.juste(); dire("Potion de clarté !");
        [...grille.children].filter(b => b.dataset.v !== q.reponse).slice(0, 2).forEach(b => b.classList.add("retiree"));
      };
      const indice = joker("chouette", "Indice du sage", p.jokers.indice);
      indice.disabled = !p.jokers.indice || !q.indice;   // no written hint: the owl rests (it never gives the answer away)
      indice.onclick = () => {
        p.jokers.indice--; sauver(); indice.lastChild.textContent = p.jokers.indice; indice.disabled = true; son("bouton");
        const t = el("div", "explication indice"); t.append(iconeDom("chouette"), " " + typo(q.indice)); boite.insertBefore(t, milieu);
        direMixte(q.indice, q);
      };
      outils.append(potion, indice);
    }
    panneau.append(boite);
    if (typeof ajusterFiguresQ === "function") ajusterFiguresQ(panneau);   // a drawing shrinks to fit (js/question_figures.js)
    grille.scrollIntoView({block: "nearest"});   // a low screen: the answers stay in sight, the top stays stuck

    // what the voice says: the foreign word first, twice and slowly; then the sentence; the answers when asked
    const texteDit = v => (q.legendes && q.legendes[v]) || sansEmoji(v);
    let lecture = 0;
    async function ecouter(lireLesReponses){
      const moi = ++lecture;
      ecoute.classList.add("parle");
      const etapes = [];
      if (mot) {
        etapes.push(() => malgreSilence(dire(`${mot.mot}, ${mot.mot} !`, mot.lang, {lent: true})), () => ouvrir());   // a comma: the Luxembourgish recordings play word by word
        if (mot.avant) etapes.push(() => dire(mot.avant, "fr"));
        if (mot.dans) etapes.push(() => malgreSilence(dire(mot.mot, mot.lang, {lent: true})));
        if (mot.apres) etapes.push(() => dire(mot.apres, "fr"));
      } else etapes.push(() => dire(q.dire || q.question, lang));
      if (q.propose != null) etapes.push(() => dire("C'est ça ?", "fr"));
      if (lireLesReponses && !vf) [...grille.children].forEach(b => {
        const t = texteDit(b.dataset.v);
        if (t && !b.classList.contains("retiree")) etapes.push(async () => { b.classList.add("lue"); const r = dire(t + " ?", langueReponses); await r; b.classList.remove("lue"); });
      });
      await suiteDeVoix(etapes);
      if (moi !== lecture) return;   // 🔊 touched again: the new reading keeps the waves
      [...grille.children].forEach(b => b.classList.remove("lue"));
      ecoute.classList.remove("parle");
    }
    let reecoute = 0;   // the voice asked again (the game journal, js/journal.js)
    ecoute.onclick = () => { reecoute++; son("bouton"); sfx.tap(); ecouter(!!q.oreille || petit); };
    // the word found at the question before (the combo's questions in a row), and what waits for it, said to their
    // end first (apresFile): then the reading, the combo's time, and the answers' 2.5 s at most until they open
    const lire = () => {
      if (limite && !fini && !depart && !cachee) lancer();
      if (!ouvert) setTimeout(ouvrir, TEST ? 0 : 2500);
      if (!fini && !lecture) ecouter(!!q.oreille);
    };
    if (fileRedit) apresFile().then(lire); else lire();

    // the page hidden (another app on the tablet): the combo timer waits; back on the page, the question is said again
    function vu(){
      if (fini || !boite.isConnected) return document.removeEventListener("visibilitychange", vu);
      if (document.hidden && !cachee) {
        cachee = true;
        if (limite && depart) { clearTimeout(chrono); reste -= Date.now() - depart; if (anim) anim.pause(); }
      } else if (!document.hidden && cachee) { cachee = false; if (limite) lancer(); ecouter(!!q.oreille); }
    }
    document.addEventListener("visibilitychange", vu);

    function repondre(b){
      if (fini) return; fini = true; clearTimeout(chrono); document.removeEventListener("visibilitychange", vu);
      const juste = !!b && b.dataset.v === q.reponse, ms = Date.now() - t0;
      if (typeof noterJournal === "function") noterJournal("question", {id: q.id || null, n: q.notion || null, m: q.matiere || null, niv: q.niveau || null,
        j: juste, r: b ? String(b.dataset.v).slice(0, 40) : null, ms, ec: reecoute});
      grille.classList.remove("attend");
      [...grille.children].forEach(x => { x.disabled = true; x.classList.remove("lue"); if (x.dataset.v === q.reponse) x.classList.add("juste"); });
      ecoute.classList.remove("parle");
      erreurAvant = !juste;
      const leg = q.legendes && q.legendes[q.reponse];
      if (juste) {
        sfx.juste();
        const [x, y] = centre(b);   // drawn sparkles burst from the right answer (js/effets_dom.js)
        jaillir(x, y, {pieces: ["etincelle", "etoile_p", "etincelle_p"], n: 10, angle: [0, 360], gravite: 240, vitesse: [130, 260], taille: [14, 26], duree: [600, 900]});
        // a language question: the foreign word again, at the very moment it is found (its meaning after it for the
        // little one; the big one sees it); the voice goes on over the attack, nothing waits for it (the fight's next
        // words wait for it: apresRedit)
        const redit = motReussi(q, mot);
        if (redit) redire([() => dire(redit.mot, redit.lang), ...(petit && redit.sens ? [() => dire(redit.sens + " !")] : [])]);
        else if (leg) dire(leg + " !"); else taire();
        return setTimeout(() => fin({juste, ms}), TEST ? 0 : 650);
      }
      sfx.faux(); if (b) b.classList.add("faux");
      // the companion explains (GDD §8.1), next to the answers on a wide screen; the child taps on to continue
      boite.classList.add("corrige");
      const t = el("div", "explication");
      const rep = leg || q.reponse, point = /[.?!…]$/.test(rep) ? "" : ".";   // « What's your name? » keeps its own mark
      const dessinee = !vf && !!(q.dessin && q.dessin.boutons);   // the answers are drawings (pizzas): the green one says it
      const bonne = vf ? (q.reponse === "vrai" ? "C'est vrai !" : "C'est faux !") : dessinee ? "La bonne réponse est en vert." : `La bonne réponse est ${rep}${point}`;
      const l1 = el("b"); l1.textContent = typo((b ? "" : "Trop tard ! ") + bonne); t.append(l1);
      if (!b) l1.prepend(iconeDom("sablier"), " ");   // the time ran out: the hourglass
      if (q.explication) { const l2 = el("p"); l2.textContent = typo(q.explication); t.append(l2); }
      const suite = markOk(el("button", "moyen vert", "J'ai compris")); suite.append(iconeDom("pouce"));
      suite.onclick = () => { son("bouton"); sfx.tap(); taire(); fin({juste: false, ms}); };
      const correction = el("div", "q-correction"); correction.append(t, suite); corps.append(correction);
      if (typeof ajusterFiguresQ === "function") ajusterFiguresQ(panneau);
      suite.scrollIntoView({block: "nearest"});
      // said aloud, a foreign answer stands between « » so that it gets its own voice (its recordings in Luxembourgish)
      const bonneDite = vf || leg || (q.oreille || lang) === "fr" ? bonne : `La bonne réponse est « ${rep} »${point}`;
      const dite = !dessinee && (vf || leg || sansEmoji(q.reponse)) ? bonneDite : "Regarde la bonne réponse, en vert.";
      direMixte((b ? "" : "Trop tard ! ") + dite + (q.explication ? " " + q.explication : ""), q);
    }
  });
}
