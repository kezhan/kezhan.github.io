/* Académia : la voix lit les questions et les explications (la petite ne lit pas encore).
   1. Le français : la voix du navigateur, ou celle de la tablette dans l'application Android.
   2. L'anglais et l'allemand : des enregistrements Azure faits à l'avance (outils/voix/, assets/audio/en et de), un
      par morceau de passage (une phrase, ou une partie entre virgules : « dog, dog ! » joue deux fois « dog »),
      trouvés par donnees/voix_etrangeres.json. Un morceau sans enregistrement, ou dont l'enregistrement ne joue pas
      même redemandé, reste écrit et n'est jamais dit par une autre voix (noté dans window.__voixManquante) ; ce qui le
      suit dans sa suite de voix (son sens) n'est pas dit non plus. La recette relève dans window.__sansEnregistrement
      un passage anglais ou allemand qui n'a pas ses enregistrements. Seul le français va à la voix du navigateur.
   3. Le luxembourgeois n'est JAMAIS dit par le navigateur (sa voix serait
   mauvaise) : chaque phrase enregistrée d'un seul tenant (exemple du dictionnaire), sinon chaque mot, est jouée
   depuis son enregistrement de lod.lu, copié dans le jeu (assets/audio/lb, donnees/lexique_lb.json, données CC0)
   pour marcher sans réseau. Un passage sans enregistrement se tait (le contrôle des questions l'interdit, la recette
   le relève dans window.__lbMuet) ; un enregistrement qui ne joue pas est redemandé une fois. Quand la tablette passe
   à une autre application, la voix et les sons s'arrêtent.
   4. Un enregistrement fait taire la phrase française restée en cours, comme une phrase française fait taire un
      enregistrement (une suite de voix attend la fin de chacune, rien d'elle n'est coupé). Un enregistrement qui tarde
      à partir (la tablette charge les dessins d'un écran) est attendu 12 s ; pas parti à temps, il est arrêté pour de
      bon, jamais remplacé par la voix du navigateur, et ce qui le suit dans sa suite de voix (son sens) n'est pas dit.
      Jamais deux enregistrements l'un sur l'autre : chacun attend la fin du précédent. */
const LOCALES = {fr: "fr-FR", en: "en-GB", de: "de-DE", lb: "lb-LU", zh: "zh-CN"};
let voixListe = [];
function chargerVoix(){ try { voixListe = speechSynthesis.getVoices() || []; } catch (e) { voixListe = []; } }
if ("speechSynthesis" in window) { chargerVoix(); speechSynthesis.onvoiceschanged = chargerVoix; }
function voixPour(lang){
  if (!voixListe.length) chargerVoix();
  const voulu = LOCALES[lang].toLowerCase(), base = voulu.slice(0, 2);
  const norm = v => v.lang.toLowerCase().replace("_", "-");
  const belle = v => /natural|online|google|enhanced|premium|neural/i.test(v.name);
  const exactes = voixListe.filter(v => norm(v) === voulu), proches = voixListe.filter(v => norm(v).startsWith(base));
  const l = exactes.length ? exactes : proches;
  return l.find(belle) || l[0] || null;
}
// emojis are shown, never read aloud ("🍎🍎" would be read as "pomme rouge pomme rouge")
const sansEmoji = t => String(t || "").replace(/[\p{Extended_Pictographic}\u{FE0F}\u{200D}]/gu, "").replace(/\s+/g, " ").replace(/ ([.,])/g, "$1").trim();
let voixCoupee = false, generation = 0, audioLb = null;   // audioLb: the recording playing (any language, js/sons.js)
const ENREGISTREES = ["en", "de"];
// the music listens (js/sons.js): it steps back while the voice speaks
const signalerVoix = parle => document.dispatchEvent(new CustomEvent("voix", {detail: parle ? "debut" : "fin"}));
// options.lent: a slow French voice (a foreign word keeps the pace of its recording)
function dire(texte, lang = "fr", options){
  const t = sansEmoji(texte), moi = ++generation, lent = !!(options && options.lent);
  if (TEST) {   // nothing is heard in the checks; a passage without its recordings is noted
    window.__dit = t; (window.__dits = window.__dits || []).push({lang, texte: t});
    if (ENREGISTREES.includes(lang)) chargerVoixEtrangeres().then(() => { if (!aSaVoix(t, lang)) (window.__sansEnregistrement = window.__sansEnregistrement || []).push({lang, texte: t}); });
    if (lang === "lb") chargerLexiqueLb().then(lex => { if (!enregistrementsLb(motsLb(t), lex)) (window.__lbMuet = window.__lbMuet || []).push(t); });
    return Promise.resolve();
  }
  if (audioLb) { audioLb.pause(); audioLb = null; }
  if (!t || voixCoupee) return Promise.resolve();
  if (lang === "lb" || ENREGISTREES.includes(lang)) couperPhrase();
  signalerVoix(true);
  const fini = () => { if (moi === generation) signalerVoix(false); };
  // French by the browser's (or the tablet's) voice, and nothing else: English and German by their recordings,
  // Luxembourgish by lod.lu's, any other language not said
  const p = lang === "lb" ? direLb(t, moi) : ENREGISTREES.includes(lang) ? direEtranger(t, lang, moi)
    : lang === "fr" ? parler(t, lang, lent) : (manque(lang, t), Promise.resolve(null));
  // a foreign text not heard (no recording, one that does not play, or not in time): NON_ENTENDU, so that a chain of
  // voices ends there (suiteDeVoix, js/question_vue.js), its meaning never said without the word, and what waits for
  // the chain goes on
  return p.then(v => { fini(); if (v === null) return NON_ENTENDU; }, fini);
}
const NON_ENTENDU = Symbol("non entendu");
// a foreign text that stays written only: noted for the recettes (tests/recette_apprendre.py)
function manque(lang, texte){
  (window.__voixManquante = window.__voixManquante || []).push({lang, texte});
  console.warn("pas d'enregistrement", lang, ":", texte);
}
// a recording silences the French sentence still being said, as a French sentence stops a recording (parler): what
// is left of an earlier one (« Atchoum ! » still going when « Bless you! » starts); a chain waits for each voice to
// end before the next one, so nothing of its own is cut
function couperPhrase(){
  try {
    if (window.AcademiaAndroid) { if (Object.keys(attenteAndroid).length) AcademiaAndroid.taire(); return; }
    if ("speechSynthesis" in window && (speechSynthesis.speaking || speechSynthesis.pending)) speechSynthesis.cancel();
  } catch (e) {}
}
// in the Android app (android/), the web view has no speech synthesis: the tablet's own voice speaks, and tells when
// it has finished (window.__voixAndroid); never for Luxembourgish (the app refuses it too)
const attenteAndroid = {};
let numeroAndroid = 0;
window.__voixAndroid = id => { const f = attenteAndroid[id]; delete attenteAndroid[id]; if (f) f(); };
function parlerAndroid(t, lang, lent){
  return new Promise(fin => {
    const id = "v" + (++numeroAndroid), p = P();
    attenteAndroid[id] = fin;
    setTimeout(() => window.__voixAndroid(id), 3000 + t.length * 110);   // never waits forever
    try { AcademiaAndroid.parler(id, t, LOCALES[lang] || "fr-FR", lent ? .7 : p && p.age <= 5 ? .85 : .95); } catch (e) { window.__voixAndroid(id); }
  });
}
function parler(t, lang, lent = false){
  if (window.AcademiaAndroid && lang !== "lb") return parlerAndroid(t, lang, lent);
  const moi = generation;   // another voice within the 60 ms before speak: this sentence is not said at all
  return new Promise(fin => {
    if (!("speechSynthesis" in window)) return fin();
    try {
      speechSynthesis.cancel();
      const u = new SpeechSynthesisUtterance(t), v = voixPour(lang);
      u.lang = v ? v.lang : (LOCALES[lang] || "fr-FR"); if (v) u.voice = v;
      const p = P(); u.rate = lent ? .7 : p && p.age <= 5 ? .82 : .92;   // a little slower for the little ones, slow for a foreign word
      let fait = false; const ok = () => { if (!fait) { fait = true; fin(); } };
      u.onend = ok; u.onerror = ok; setTimeout(ok, 2500 + t.length * 90);
      setTimeout(() => { if (moi !== generation) return ok(); try { speechSynthesis.resume(); speechSynthesis.speak(u); } catch (e) { ok(); } }, 60);
    } catch (e) { fin(); }
  });
}

// English and German: the recordings of the pieces, one after the other (the same cut as outils/voix/decoupage.py)
let indexVoix = null, promesseIndex = null;
function chargerVoixEtrangeres(){
  if (indexVoix) return Promise.resolve(indexVoix);
  return promesseIndex = promesseIndex || (async () => {   // a network hiccup: asked again (nothing kept on failure)
    for (let essai = 0; !indexVoix && essai < 3; essai++) {
      try { const r = await fetch("donnees/voix_etrangeres.json"); if (r.ok) indexVoix = await r.json(); } catch (e) {}
      if (!indexVoix) await new Promise(ok => setTimeout(ok, 400 * (essai + 1)));
    }
    promesseIndex = null;
    return indexVoix || {};
  })();
}
chargerVoixEtrangeres();
const morceauxEtrangers = t => t.split(/[,;:.!?…]+/).map(s => s.trim()).filter(s => /[\p{L}\p{N}]/u.test(s));
const cleVoix = t => t.toLowerCase().replace(/[’`]/g, "'").replace(/[^\p{L}\p{N}' -]/gu, " ").replace(/\s+/g, " ").trim();
const fichierVoix = (m, lang) => { const f = indexVoix && indexVoix[lang] && indexVoix[lang][cleVoix(m)]; return f ? `assets/audio/${lang}/${f}` : null; };
// a text whose every piece has its recording (a quote of a French text can then be said with its own voice)
const aSaVoix = (t, lang) => { const m = morceauxEtrangers(sansEmoji(t)); return ENREGISTREES.includes(lang) && m.length > 0 && m.every(x => fichierVoix(x, lang)); };
// a recording that has not started is waited for 12 s (the tablet may be loading a screen's drawings ahead of it)
const DEPART_ENREGISTREMENT = 12000;
// true when ended (or stopped by taire or another voice), false when it could not play, null when it did not start
// in time: it is then stopped for good, so that it never starts over the next voice
function jouerEnregistrement(u){
  return new Promise(fin => {
    if (audioLb) audioLb.pause();   // never two recordings at once
    const a = audioLb = new Audio(u);
    let fait = false, parti = false, minuteur = null;
    const fini = v => { if (!fait) { fait = true; clearTimeout(minuteur); fin(v); } };
    const arreter = v => {
      if (fait) return;
      fini(v); a.onpause = null;
      try { a.pause(); a.removeAttribute("src"); a.load(); } catch (e) {}
      if (audioLb === a) audioLb = null;
    };
    a.onplaying = () => {   // started: its own length, and 1.5 s more
      if (fait || parti) return;
      parti = true; clearTimeout(minuteur);
      const d = isFinite(a.duration) && a.duration > 0 ? a.duration * 1000 : 8000;
      minuteur = setTimeout(() => arreter(true), Math.max(0, d - a.currentTime * 1000) + 1500);
    };
    a.onended = () => fini(true); a.onpause = () => fini(true); a.onerror = () => fini(false);
    minuteur = setTimeout(() => { if (!parti) arreter(null); }, DEPART_ENREGISTREMENT);
    a.play().catch(() => fini(false));
  });
}
// null when a piece is not heard: no recording, or it does not play even asked again (noted: manque), or not in time;
// then nothing more of this text is said, and never by another voice
async function direEtranger(t, lang, moi){
  await chargerVoixEtrangeres();
  for (const m of morceauxEtrangers(t)) {
    if (moi !== generation) return;
    const f = fichierVoix(m, lang);
    let r = f ? await jouerEnregistrement(f) : false;
    if (f && r === false && moi === generation) r = await jouerEnregistrement(f + "?essai=1");
    if (moi !== generation) return;
    if (r === true) continue;
    if (r === false) manque(lang, m);
    return null;
  }
}

// Luxembourgish: the recordings of the words, one after the other ("d'Kaz": the article, then the word)
let lexiqueLb = null;
async function chargerLexiqueLb(){
  for (let essai = 0; !lexiqueLb && essai < 3; essai++) {   // a network hiccup: asked again (nothing kept on failure)
    try { const r = await fetch("donnees/lexique_lb.json"); if (r.ok) lexiqueLb = (await r.json()).mots || {}; } catch (e) {}
    if (!lexiqueLb) await new Promise(ok => setTimeout(ok, 400 * (essai + 1)));
  }
  return lexiqueLb || {};
}
function motsLb(t){
  const mots = [];
  t.replace(/[?!.,;:«»]/g, " ").split(/\s+/).filter(Boolean).forEach(m => {
    m = m.toLowerCase().replace("’", "'");
    if (m.startsWith("d'") && m.length > 2) { mots.push("d'"); m = m.slice(2); }
    mots.push(m);
  });
  return mots;
}
// a text that the recordings say entirely (the lexicon already loaded: chargerLexiqueLb at the start of the game)
const couvertLb = t => !!lexiqueLb && !!enregistrementsLb(motsLb(sansEmoji(t)), lexiqueLb);
// the recordings that say a text: the longest sentence recorded whole first (« ech hunn dech gär », an example of
// lod.lu), else word by word; null when a word has none
function enregistrementsLb(mots, lex){
  const urls = [];
  for (let i = 0; i < mots.length;) {
    let n = Math.min(mots.length - i, 8);
    while (n > 1 && !(lex[mots.slice(i, i + n).join(" ")] || {}).audio) n--;
    const e = lex[mots.slice(i, i + n).join(" ")];
    if (!e || !e.audio) return null;
    urls.push(e.audio); i += n;
  }
  return urls;
}
// null when a word has no recording, or a recording does not play even asked twice (noted), or did not start in
// time: then nothing more is said, its meaning neither. Each word waits for the end of the one before
async function direLb(t, moi){
  const lex = await chargerLexiqueLb(), urls = enregistrementsLb(motsLb(t), lex);
  if (!urls || !urls.length) { (window.__lbMuet = window.__lbMuet || []).push(t); console.warn("luxembourgeois sans enregistrement :", t); return null; }
  for (const u of urls) {
    if (moi !== generation) return true;
    let r = await jouerEnregistrement(u);
    if (r === false && moi === generation) r = await jouerEnregistrement(u + "?essai=1");
    if (r === null) return null;
    if (r === false && moi === generation) { manque("lb", t); return null; }
  }
  return true;
}
function taire(){
  generation++;
  if (audioLb) { audioLb.pause(); audioLb = null; }
  try { speechSynthesis.cancel(); } catch (e) {}
  try { if (window.AcademiaAndroid) AcademiaAndroid.taire(); } catch (e) {}
  signalerVoix(false);
}
// another app in front: the voice stops and the little sounds sleep (ton() wakes them up at the next sound)
document.addEventListener("visibilitychange", () => {
  if (!document.hidden) return;
  taire();
  try { if (audioCtx && audioCtx.state === "running") audioCtx.suspend(); } catch (e) {}
});
