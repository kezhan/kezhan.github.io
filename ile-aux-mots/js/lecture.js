/* L'Île aux Mots : tout ce qui est écrit se dit. Un enfant qui ne lit pas encore joue seul.
   - une seule voix à la fois : une phrase attend la fin de la précédente ; seul un toucher de l'enfant la coupe ;
   - le lecteur dit à la suite les consignes et les réponses écrites que le jeu n'a pas dites, en les montrant ;
   - 🔊 en haut de chaque écran redit tout ; 🔔 coupe le son (voix, bruits, musique) sur cet appareil ;
   - la voix s'arrête quand la page est cachée ou quittée.
   Au niveau 4, le grand (celui qui sait lire) lit lui-même : le lecteur ne dit que la consigne, et 🔊 lui lit le reste s'il le demande.
   Le luxembourgeois n'a pas de voix : seuls ses mots enregistrés s'entendent (langues.js). */
const MUET_CLE = "iam-muet";
let muet = false; try { muet = localStorage.getItem(MUET_CLE) === "1"; } catch(e) {}
let toucher = 0, ligne = null, suite = Promise.resolve(), coupure = 0, derniere = "", attente = [], enCours = 0, silence = 0, dites = [];
const maintenant = () => performance.now();
addEventListener("pointerdown", () => { toucher = maintenant(); lecteur++; }, true);
addEventListener("keydown", () => { toucher = maintenant(); }, true);

/* ---------- one line at a time ---------- */
const dire = say; // the voice itself (noyau.js)
const visible = () => document.hidden ? new Promise(r => document.addEventListener("visibilitychange", function v(){ if (!document.hidden) { document.removeEventListener("visibilitychange", v); r(); } })) : Promise.resolve();
// the lines still waiting are dropped: their say() ends, as a cancelled line does
function vider(){ coupure++; attente.splice(0).forEach(f => f()); suite = Promise.resolve(); ligne = null; }
function taire(){
  vider(); lecteur++;
  try { speechSynthesis.cancel(); } catch(e) {}   // stops the recordings too (voix_lecture.js)
  if (lbPlayer) { lbPlayer.pause(); lbPlayer = null; }
}
say = function(text, lang, rate, pitch){
  if (voixSkip) return dire(text, lang, rate, pitch); // a recording that could not be played: same line, browser voice
  derniere = text; dites.push(plat(text)); if (dites.length > 14) dites.shift();
  if (TEST) return dire(text, lang, rate, pitch);
  return new Promise(res => {
    if (!ligne || ligne.debut < toucher) vider(); // nothing is playing, or the child has tapped since: speak now
    const mienne = {debut: maintenant()}, tour = coupure; let faite = false;
    const fin = () => { if (faite) return; faite = true; enCours--; silence = maintenant(); attente = attente.filter(f => f !== fin); if (ligne === mienne) ligne = null; res(); };
    enCours++; attente.push(fin); ligne = mienne;
    suite = suite.then(visible).then(() => {
      if (tour !== coupure || faite) return fin();
      mienne.debut = maintenant(); attente = attente.filter(f => f !== fin);
      const parle = muet ? new Promise(r => setTimeout(r, Math.min(2200, 350 + String(text).length * 30))) : dire(text, lang, rate, pitch);
      return parle.then(fin, fin);
    });
  });
};
const parleEncore = () => enCours > 0 || ("speechSynthesis" in window && speechSynthesis.speaking);
document.addEventListener("visibilitychange", () => { if (document.hidden) taire(); });
addEventListener("pagehide", taire);

/* ---------- the sound switch: every sound of every game goes through one gain ---------- */
const sorties = [];
try {
  const d = Object.getOwnPropertyDescriptor(BaseAudioContext.prototype, "destination"), par = new WeakMap();
  Object.defineProperty(AudioContext.prototype, "destination", {configurable: true, get(){
    let g = par.get(this);
    if (!g) { g = this.createGain(); g.gain.value = muet ? 0 : 1; g.connect(d.get.call(this)); par.set(this, g); sorties.push(g); }
    return g;
  }});
} catch(e) {}
function couperSon(v){
  muet = v; try { localStorage.setItem(MUET_CLE, v ? "1" : "0"); } catch(e) {}
  sorties.forEach(g => { g.gain.value = v ? 0 : 1; });
  if (v) taire();
  renderSon();
}

/* ---------- what is written on the screen ---------- */
const plat = t => String(t).toLowerCase().replace(/[^\p{L}\p{N}]/gu, "");
const lisible = t => String(t).replace(/\d\ufe0f?\u20e3/g, " ").replace(/[\p{Extended_Pictographic}\p{RI}\u200d\ufe0f\u20e3]/gu, " ")
  .replace(/(\d+)\s*\/\s*(\d+)/g, (m, a, b) => ({en:`${a} of ${b}`, de:`${a} von ${b}`, lb:`${a} vun ${b}`, zh:`${b}之${a}`})[langOf()])
  .replace(/(^|\s)(\d)(?=\p{Lu})/gu, "$1$2. ").replace(/[“”„]/g, "").replace(/\s+/g, " ").trim();
// not for the child, or already said by the game with its own voice, or a noise drawn in a bubble
const TAIT = ".speak,.chip,.card,.iconbtn,.stars,.dots,.score,.badge,.dt-s.out,.dt-say,.lab-alive,.ep-say,.mo-pop,.mo-burp,.tp-bub,.pc-say,.hb-pop,.cris-bub,[data-tait],svg,style";
const ADULTE = /^(Grown-up|Eltern|Elteren|家长)/;
function blocs(){
  const ecran = $(SCREENS.find(s => !$(s).hidden)), l = [], vus = new Set();
  if (!ecran || ecran.id === "parent") return l;
  ecran.querySelectorAll("*").forEach(n => {
    if (![...n.childNodes].some(x => x.nodeType === 3 && x.data.trim()) && !n.dataset.dit) return;
    const b = n.closest("[data-dit],button") || n.closest(".dt-n,small,p,h2,h3,div");
    if (!b || vus.has(b) || b === ecran || b.closest(TAIT) || !b.getClientRects().length) return;
    vus.add(b);
    const r = b.getBoundingClientRect(), bouton = !!b.closest("button,a");
    if (ecran.id === "home" && (r.bottom < 0 || r.top > innerHeight)) return;
    let t = b.dataset.dit;
    if (!t) {
      const c = b.cloneNode(true); c.querySelectorAll((bouton ? "" : "small,button,.dt-n,") + ".fr,.badge,.score,svg,style").forEach(x => x.remove());
      c.querySelectorAll("*").forEach(x => x.after(" ")); t = c.textContent;
    }
    t = lisible(t);
    if (/\p{Script=Han}/u.test(t)) { if (/(^|[^\p{Ll}])[a-z]{1,2}([^\p{Ll}]|$)/u.test(t)) return; t = t.replace(/\p{Ll}+/gu, "").replace(/\s+/g, " ").trim(); } // the sound b is said by the game; pinyin is not read
    if (!/\p{L}{2}|\p{Script=Han}/u.test(t) || /_/.test(t) || ADULTE.test(t)) return;
    // the words of the exercise itself (in bold, or on their own) are what the big one reads at level 4
    const aLire = bouton || !!b.querySelector(":scope > b, :scope > span") || !b.closest(".prompt,small,.ph-q,.hd,.bg-say,.dv-ask");
    l.push({b, t, bouton, aLire});
  });
  return l;
}

// a message for the child (new sticker, level, "play with a grown-up") is said too, after the line in progress
const ecrire = toast;
toast = function(msg){ ecrire(msg); const t = lisible(msg); if ($("parent").hidden && !dites.join("|").includes(plat(t))) say(t, langOf()); };

/* ---------- the reader ---------- */
let lecteur = 0, lit = false, stable = 0, avant = "", lus = new Set(), dernierGroupe = "", boutonsLus = new WeakMap(), aide = false;
function ecranNeuf(){ lus = new Set(); dernierGroupe = ""; boutonsLus = new WeakMap(); aide = false; dites = []; avant = ""; stable = maintenant(); }
async function lire(liste){
  const tour = ++lecteur; lit = true;
  for (const x of liste) {
    while (parleEncore() && tour === lecteur) await new Promise(r => setTimeout(r, 80));
    if (tour !== lecteur) break;
    if (!x.b) { await say(x.t, langOf()); continue; }
    if (!x.b.isConnected || !x.b.getClientRects().length) continue;
    x.b.classList.add("lu-voix"); await say(x.t, langOf()); x.b.classList.remove("lu-voix");
  }
  if (tour === lecteur) lit = false;
}
const litSeul = () => !$("game").hidden && G && G.kid === "p7" && G.lvl === 4;
setInterval(() => {
  if (muet || document.hidden || !$("home").hidden || !$("parent").hidden) return;
  if (parleEncore()) { stable = Math.max(stable, maintenant()); return; }
  const l = blocs(), cle = l.map(x => x.t).join("|");
  if (cle !== avant) { avant = cle; stable = maintenant(); return; }
  if (maintenant() - Math.max(stable, silence) < 380 || (lit && lecteur === tourLu)) return;
  const dit = dites.join("|"), seul = litSeul(), aDire = [];
  l.filter(x => !x.bouton).forEach(x => {
    const p = plat(x.t); if (lus.has(p) || dit.includes(p)) return;
    lus.add(p); if (seul && x.aLire) { if (!aide) { aide = true; aDire.push({t: tx("readAlone")}); } return; }
    aDire.push(x);
  });
  // the written answers: once per question, not again when the same buttons come back
  const bs = l.filter(x => x.bouton), groupe = bs.map(x => plat(x.t)).sort().join("|");
  if (!seul && groupe !== dernierGroupe) bs.forEach(x => { if (boutonsLus.get(x.b) !== x.t && !(x.b.matches(".dt-s") && document.querySelectorAll(".dt-s").length > 6) && !(plat(x.t).length > 12 && dit.includes(plat(x.t)))) aDire.push(x); boutonsLus.set(x.b, x.t); });
  dernierGroupe = groupe;
  if (aDire.length) { lire(aDire); tourLu = lecteur; }
}, 140);
let tourLu = -1;

// 🔊: the game says its line again (its own button knows it), then the rest of what is written
async function redire(){
  if (muet) couperSon(false);
  taire(); const tour = lecteur;
  if (!$("game").hidden && G) {
    G.replays++;
    const b = [...$("gameBody").querySelectorAll(".speak")].find(x => x.getClientRects().length && !x.disabled);
    if (b) { dites = []; b.click(); await new Promise(r => setTimeout(r, 60)); while (parleEncore() && tour === lecteur) await new Promise(r => setTimeout(r, 80)); }
    else { if (litSeul()) G.hints++; dites = []; }
    if (tour !== lecteur) return;
  } else dites = [];
  const dit = dites.join("|"), l = blocs().filter(x => x.bouton || !dit.includes(plat(x.t)));
  l.forEach(x => x.bouton ? boutonsLus.set(x.b, x.t) : lus.add(plat(x.t)));
  if (!l.length && !dit && derniere) return say(derniere, langOf());
  lire(l); tourLu = lecteur;
}

/* ---------- the two buttons, at the top of every screen ---------- */
addStyle(`.sons{display:flex; gap:6px}
  .sons button{width:52px; height:44px; padding:0; font-size:24px; line-height:1; border-radius:12px; background:#fff; position:relative}
  .sons #redireBtn{background:var(--sun)}
  .sons #sonBtn[aria-pressed="true"]{background:#FFD6CF}
  .lu-voix{outline:4px solid var(--sun); outline-offset:3px; border-radius:12px}
  @media (max-width:520px){ body:has(#home[hidden]):has(#parent[hidden]) .lock{display:none} }`); // pendant un jeu, sur un téléphone, la place va au jeu
function renderSon(){
  const r = $("redireBtn"), s = $("sonBtn"); if (!r || !s) return;
  r.setAttribute("aria-label", tx("listenAgain")); r.title = tx("listenAgain"); r.onclick = redire;
  s.textContent = muet ? "🔕" : "🔔"; s.setAttribute("aria-pressed", String(muet));
  s.setAttribute("aria-label", tx(muet ? "soundOn" : "soundOff")); s.title = tx(muet ? "soundOn" : "soundOff");
  s.onclick = () => { couperSon(!muet); if (!muet) sfx.tap(); };
}
