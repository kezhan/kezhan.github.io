// Le volcan et le cœur de la Terre — le jeu : l'accueil, la liste des missions, et chaque mission pas à pas.
// Le monde en 3D est dans monde.js, les textes et les missions dans donnees.js.
import { M, calme } from './monde.js';
import { ETAPES, MISSIONS, NOMS } from './donnees.js';
import { M9, ETAPES9 } from './donnees9.js';

const $ = id => document.getElementById(id);
const Q = new URLSearchParams(location.search);
const pause = ms => new Promise(r => setTimeout(r, ms));
const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };
const etat = { age: null, i: -1, pas: 0, course: 0, ecran: 'charge' };
const svg = (id, cls = '') => `<svg viewBox="0 0 48 48" class="${cls}" aria-hidden="true"><use href="#i-${id}"/></svg>`;

// ------------------------------------------------------------------ sons et voix
const Son = {
  ctx: null, actif: true, fond: null,
  pret() {
    if (!this.ctx) { try { this.ctx = new (window.AudioContext || window.webkitAudioContext)(); } catch (e) { return null; } }
    if (this.ctx.state === 'suspended' && !document.hidden) this.ctx.resume();
    return this.ctx;
  },
  note(f, d = .2, type = 'sine', vol = .16, quand = 0, f2 = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const t = c.currentTime + quand, o = c.createOscillator(), g = c.createGain();
    o.type = type; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + .012); g.gain.exponentialRampToValueAtTime(.0008, t + d);
    o.connect(g).connect(c.destination); o.start(t); o.stop(t + d + .03);
  },
  tampon(d) {
    const c = this.ctx, n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0);
    for (let i = 0; i < n; i++) x[i] = Math.random() * 2 - 1;
    return b;
  },
  bruit(d = .12, freq = 2400, vol = .1, type = 'bandpass', f2 = 0) {
    if (!this.actif) return;
    const c = this.pret(); if (!c) return;
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime;
    s.buffer = this.tampon(d); fl.type = type; fl.frequency.setValueAtTime(freq, t); fl.Q.value = .7;
    if (f2) fl.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(vol, t); g.gain.exponentialRampToValueAtTime(.0008, t + d);
    s.connect(fl).connect(g).connect(c.destination); s.start();
  },
  // le grondement du volcan : un bruit grave qui tourne en boucle
  gronde(force) {
    const c = this.actif ? this.pret() : this.ctx; if (!c) return;
    if (!this.fond) {
      const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain();
      s.buffer = this.tampon(2); s.loop = true; fl.type = 'lowpass'; fl.frequency.value = 130; g.gain.value = 0;
      s.connect(fl).connect(g).connect(c.destination); s.start(); this.fond = g;
    }
    this.fond.gain.setTargetAtTime(this.actif ? force : 0, c.currentTime, .4);
  },
  clic() { this.note(520, .08, 'triangle', .12, 0, 760); },
  oups() { this.note(330, .2, 'sine', .11, 0, 250); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  bravo() { [523, 659, 784, 1047, 1319].forEach((f, i) => this.note(f, .34, 'triangle', .14, i * .11)); },
  bulle(k = 0) { this.note(180 + 260 * k, .16, 'sine', .16, 0, 320 + 420 * k); },
  boum() { this.bruit(1.6, 900, .5, 'lowpass', 60); this.note(70, 1.1, 'sine', .4, 0, 32); },
  pschitt() { this.bruit(1.5, 5200, .12, 'highpass', 2600); },
  plouf() { this.bruit(.35, 900, .22, 'lowpass', 220); this.note(300, .25, 'sine', .12, .03, 110); },
  coupe() { this.bruit(.9, 3200, .1, 'bandpass', 900); },
  saut() { this.note(380, .28, 'triangle', .13, 0, 900); },
  crac() { this.bruit(.5, 500, .5, 'lowpass', 70); this.note(55, .9, 'sawtooth', .22, 0, 30); },
  tend(k) { this.note(90 + 80 * k, .07, 'square', .04); }
};
let dernierDit = '';
function dire(t) {
  if (!Son.actif || !('speechSynthesis' in window)) return;
  try {
    speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(t.replace(/[«»()]/g, ''));
    u.lang = 'fr-FR'; u.rate = .95;
    const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang));
    if (v) u.voice = v;
    speechSynthesis.speak(u);
  } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };

// ------------------------------------------------------------------ progression
const CLE = 'jeu-3d-volcan';
// La sauvegarde peut être absente, interdite ou abîmée : on ne garde que ce qui ressemble à { "4": [0, 1], "7": [0] }.
function sauve() {
  let s = null;
  try { s = JSON.parse(localStorage.getItem(CLE) || '{}'); } catch (e) {}
  return s && typeof s === 'object' && !Array.isArray(s) ? s : {};
}
function faites(age) { const f = sauve()[age], n = (MISSIONS[age] || []).length; return Array.isArray(f) ? [...new Set(f.filter(i => Number.isInteger(i) && i >= 0 && i < n))] : []; }
// L'adresse retient l'âge et la mission : si la page se recharge (tablette qui manque de mémoire), on reprend au même endroit.
function retiens(age, m) {
  try {
    const u = new URL(location.href);
    if (age) u.searchParams.set('age', age); else u.searchParams.delete('age');
    if (m) u.searchParams.set('m', m); else u.searchParams.delete('m');
    history.replaceState(null, '', u);
  } catch (e) {}
}
function note(age, i) { try { const s = sauve(), f = faites(age); if (!f.includes(i)) f.push(i); s[age] = f; localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} }

// ------------------------------------------------------------------ la série de l'enfant : deux portes, trois séries
// La seconde porte ouvre la série difficile quand le niveau du joueur (../joueurs/joueurs.js) le permet, ou que la série 7 est finie.
MISSIONS[9] = M9; ETAPES[9] = ETAPES9;
const JR = window.Joueurs, SERIES = [4, 7, 9];
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || faites(7).length >= MISSIONS[7].length || (cran() >= 8.2 && faites(9).length)) ? 9 : p;
const serie = a => { etat.age = a; document.body.setAttribute('data-age', a); document.body.dataset.serie = a; };
let faute = false;            // un seul avis par pas : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return;
  if (etat.i < 0 || faites(etat.age).includes(etat.i)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
}

// ------------------------------------------------------------------ écrans
function montre(nom) {
  etat.ecran = nom; document.body.setAttribute('data-ecran', nom);
  for (const s of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(s).hidden = s !== nom;
  $('versPlan').hidden = !(nom === 'jeu' || nom === 'fin'); $('num').hidden = nom !== 'jeu'; $('redire').hidden = nom !== 'jeu' && !(etat.age === 4 && (nom === 'plan' || nom === 'fin'));
  mesure();
}
// La place que prend l'interface en haut et en bas : la caméra cadre la scène dans ce qui reste libre.
function mesure() {
  const H = innerHeight, bas = e => e.getBoundingClientRect().bottom, vu = e => !e.hidden && e.getBoundingClientRect().height > 0;
  let h = 0, b = 0;
  if (etat.ecran === 'jeu') {
    h = Math.max(bas($('haut')), bas($('consigne')), vu($('aide')) ? bas($('aide')) : 0);
    const hauts = [...$('bas').children].filter(vu).map(e => e.getBoundingClientRect().top); if (hauts.length) b = H - Math.min(...hauts);
    // en paysage sur un téléphone, la consigne se glisse entre les boutons du haut
    const g = $('num').hidden ? $('versPlan') : $('num'), d = $('redire').hidden ? $('son') : $('redire');
    const cote = Math.max(g.getBoundingClientRect().right, innerWidth - d.getBoundingClientRect().left) + 8;
    $('jeu').style.setProperty('--cote', cote + 'px');
  } else if (etat.ecran === 'accueil') {
    h = bas(document.querySelector('#accueil h1')); b = H - document.querySelector('#accueil .histoire').getBoundingClientRect().top;
  }
  if (h + b > H * .72) { const k = H * .72 / (h + b); h *= k; b *= k; }
  M.marges(h, b);
}
addEventListener('resize', () => requestAnimationFrame(mesure));
if (window.ResizeObserver) { const ro = new ResizeObserver(mesure); for (const n of ['consigne', 'aide', 'bas', 'outils', 'choix']) ro.observe($(n)); }
let fondus = 0;                                              // plusieurs fondus peuvent se chevaucher (boutons touchés très vite)
async function fondu(f) {
  const v = $('voile'); fondus++; v.classList.add('vu'); await pause(calme ? 60 : 320);
  try { await f(); } finally { await pause(60); if (--fondus <= 0) { fondus = 0; v.classList.remove('vu'); } }
}
function nettoie() {
  M.surTouche = null; M.voulu = null; M.surSecousse = null; M.auto(0); repere(null); Son.gronde(0);
  $('aide').hidden = true; $('outils').hidden = true; $('outils').innerHTML = ''; $('choix').hidden = true; $('choix').innerHTML = '';
  $('suite').hidden = true; $('points').hidden = true; $('consigne').classList.remove('oui'); $('texte').textContent = '';
}
function repere(nom) {
  M.E.repere = nom; if (!nom) { $('repere').hidden = true; return; }
  // ce qu'on montre est au bord de l'écran ou derrière le volcan ? l'île tourne pour l'amener devant
  const v = M.E.vue === 'ile' && !M.E.coupe && M.ancre(nom); if (!v || Math.hypot(v.x, v.z) < 2) return;
  const p = M.ecran(v), bord = Math.min(70, innerWidth * .16);
  if (!p.devant || p.x < bord || p.x > innerWidth - bord) M.camVers(null, 1.2, { az: Math.atan2(v.x, v.z) + .5 });       // un peu de côté : rien ne passe sous le bas de l'écran
}
M.apresImage = () => {
  const nom = M.E.repere; if (!nom) return;
  const v = M.ancre(nom), r = $('repere'); if (!v) { r.hidden = true; return; }
  const p = M.ecran(v); r.hidden = !p.devant; r.style.transform = `translate(${p.x.toFixed(1)}px, ${p.y.toFixed(1)}px)`;
};
const typo = t => etat.age === 9 ? t.replace(/ ([?!:;»×÷=])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d)/g, '$1\u202f').replace(/(\d) (?=[a-z°])/g, '$1\u00a0') : t;      // rien ne se coupe avant un « ! » ni dans un nombre
function ecris(t, oui = false) {
  t = typo(t);
  $('texte').textContent = t; $('consigne').classList.toggle('oui', oui); dernierDit = t;
  if (etat.age === 4) dire(t);
}
function aide(t, erreur = true) {            // erreur : une vraie mauvaise réponse, dont le niveau tient compte
  if (erreur) avis(false);
  t = typo(t);
  const a = $('aide'); a.hidden = true; void a.offsetWidth; a.textContent = t; a.hidden = false; Son.oups(); dernierDit = t; mesure();
  if (etat.age === 4) dire(t);
}
const sansAide = () => { $('aide').hidden = true; mesure(); };
function points(n, total) { const p = $('points'); p.hidden = false; p.innerHTML = Array.from({ length: total }, (_, i) => `<i class="${i < n ? 'fait' : ''}"></i>`).join(''); }
// Attend « Continuer ». À 4 ans, on continue aussi tout seul après le temps d'écouter la phrase.
function suite(auto = 0) {
  const b = $('suite'); b.hidden = false;
  return new Promise(ok => {
    let fini = false; const fin = () => { if (fini) return; fini = true; b.hidden = true; b.onclick = null; ok(); };
    b.onclick = () => { Son.clic(); fin(); };
    if (auto) setTimeout(fin, auto);
  });
}
async function bravo(t) {
  M.surTouche = null; sansAide(); Son.oui();
  if (t) ecris(t, true);
  await suite(etat.age === 4 ? 1700 + 68 * (t || '').length : 0);
  repere(null);
}
function outil(texte, ico, cls = '') {
  const b = document.createElement('button'); b.type = 'button'; b.className = 'outil ' + cls;
  b.innerHTML = (ico ? svg(ico) : '') + `<span>${texte}</span>`;
  $('outils').append(b); $('outils').hidden = false; return b;
}
function sansOutils() { $('outils').innerHTML = ''; $('outils').hidden = true; }

// ------------------------------------------------------------------ les pas d'une mission
const PAS = {
  async dis(p) {
    if (p.montre) repere(p.montre);
    ecris(p.txt);
    await suite(etat.age === 4 ? 2200 + 70 * p.txt.length : 0);
    repere(null);
  },

  async touche(p, stop) {
    ecris(p.txt); M.voulu = p.bon; let fautes = 0, dernier = Date.now();
    const rappel = setInterval(() => { if (stop()) return clearInterval(rappel); if (etat.age === 4 && Date.now() - dernier > 11000) { repere(p.bon[0]); } }, 1000);
    await new Promise(ok => {
      M.surTouche = noms => {
        if (!noms.length) return;
        dernier = Date.now();
        if (noms.some(n => p.bon.includes(n))) { M.surTouche = null; ok(); return; }
        fautes++;
        const cle = noms.find(n => p.aides && p.aides[n]);
        aide(cle ? p.aides[cle] : p.aide);
        if (fautes >= (etat.age === 4 ? 1 : 2)) repere(p.bon[0]);     // après l'explication, on montre où c'est
      };
    });
    clearInterval(rappel); M.voulu = null;
    if (stop()) return;
    await bravo(p.oui);
  },

  async choix(p, stop) {
    ecris(p.txt); if (p.montre) repere(p.montre);
    const zone = $('choix'); zone.innerHTML = ''; zone.hidden = false;
    zone.className = (p.gros ? 'gros-choix' : '') + (p.options.length === 2 ? ' deux' : '');
    const bonne = await new Promise(ok => {
      for (const o of (p.fixe ? p.options : melange(p.options))) {
        const b = document.createElement('button'); b.type = 'button'; b.className = 'rep';
        b.innerHTML = (o.ico ? svg(o.ico) : '') + `<span>${typo(o.l)}</span>`;
        b.onclick = () => {
          if (o.ok) { b.classList.add('bon'); zone.querySelectorAll('button').forEach(x => { x.disabled = true; }); ok(o); }
          else { b.classList.add('essaye'); b.disabled = true; aide(o.aide); }
        };
        zone.append(b);
      }
    });
    if (stop()) return;
    await bravo(bonne.oui);
    zone.hidden = true; zone.innerHTML = '';
  },

  async ordre(p, stop) {
    let n = 0; const total = p.suite.length;
    const dit = () => ecris(p.txt + (n ? ' ' + p.suite.slice(0, n).map((x, i) => (i + 1) + '. ' + NOMS[x].toLowerCase()).join(', ') + '…' : ''));
    dit(); points(0, total); M.voulu = [p.suite[0]];          // le doigt est large : la couche attendue se laisse toucher à quelques pixels près
    await new Promise(ok => {
      M.surTouche = noms => {
        if (!noms.length) return;
        if (noms.includes(p.suite[n])) { n++; M.voulu = [p.suite[n]]; Son.clic(); sansAide(); points(n, total); if (n >= total) { M.surTouche = null; M.voulu = null; ok(); } else dit(); }
        else if (!p.suite.slice(0, n).some(x => noms.includes(x))) aide(p.aide + ' Tu cherches maintenant la couche n° ' + (n + 1) + '.');
      };
    });
    if (stop()) return;
    $('points').hidden = true;
    await bravo(p.oui);
  },

  action(p, stop) { return ACTIONS[p.a](p, stop); },

  // ---- la série difficile : régler, enchaîner les causes, mesurer un temps
  async regle(p, stop) {
    ecris(p.txt); if (p.montre) repere(p.montre); etat.bon = p.bon;
    const vit = v => { if (p.effet === 'profondeur') M.niveau(1 - .94 * v / 2000); };
    $('outils').innerHTML = `<div class="curseur"><label for="reglage">${p.nom}</label><output for="reglage"></output><button type="button" class="cran" id="moins" aria-label="Un peu moins">−</button><input type="range" id="reglage" min="${p.min}" max="${p.max}" step="${p.pas}" value="${p.val}"><button type="button" class="cran" id="plus" aria-label="Un peu plus">+</button></div><button type="button" class="gros" id="valide">${p.bouton}</button>`;
    $('outils').hidden = false;
    const r = $('reglage'), maj = () => { $('outils').querySelector('output').textContent = r.value.replace('.', ',') + p.unite.replace(' ', '\u00a0'); vit(+r.value); };
    r.oninput = () => { sansAide(); maj(); }; maj();
    for (const [id, s] of [['moins', -1], ['plus', 1]]) $(id).onclick = () => { Son.clic(); r.value = +r.value + s * p.pas; r.oninput(); };
    await new Promise(ok => { $('valide').onclick = () => { const v = +r.value, d = p.juge(v); if (!d) ok(); else aide((d < 0 ? p.moins : p.plus)(v)); }; });
    if (stop()) return;
    sansOutils(); await bravo(p.oui);
  },

  async cartes(p, stop) {
    ecris(p.txt); const n = p.cartes.length, zone = $('choix'); let k = 0; points(0, n);
    zone.innerHTML = ''; zone.className = 'chaine'; zone.hidden = false;
    let rang = p.cartes.map((x, i) => i); do rang = melange(rang); while (rang.every((r, i) => r === i));
    await new Promise(ok => {
      for (const i of rang) {
        const x = p.cartes[i], b = document.createElement('button'); b.type = 'button'; b.className = 'rep'; b.dataset.rang = i; b.innerHTML = `<i></i><span>${typo(x.l)}</span>`;
        b.onclick = () => {
          if (i < k || k >= n) return;
          if (i !== k) { b.classList.remove('faux'); void b.offsetWidth; b.classList.add('faux'); aide(p.cartes[k].aide); return; }
          k++; Son.clic(); sansAide(); b.classList.remove('faux'); b.classList.add('bon'); b.firstChild.textContent = k; points(k, n);
          if (x.scene) { M.regle(x.scene); if (x.scene.eruption) Son.boum(); }
          if (x.secousse) { M.secousse(x.secousse); Son.crac(); }
          repere(x.montre || null);
          if (k === n) ok();
        };
        zone.append(b);
      }
    });
    await pause(1100); if (stop()) return;
    $('points').hidden = true;
    await bravo(p.oui);
    zone.hidden = true; zone.innerHTML = '';
  },

  async chrono(p, stop) {
    ecris(p.txt); const duree = p.durees[Math.floor(Math.random() * p.durees.length)]; etat.bon = [duree];
    const lave = k => { M.flux(0, 'chaud'); M.O.coulees[0].material.uniforms.niveau.value = k; M.E.sale = 3; };
    for (;;) {
      sansOutils(); if (p.genre === 'lave') M.flux(0, null);
      const d = outil('Départ', 'suite'); await new Promise(ok => { d.onclick = ok; });
      sansOutils(); sansAide();
      const h = document.createElement('b'); h.className = 'chrono'; $('outils').append(h);
      const b = outil(p.bouton, null, 'stop'); let bruit = false; etat.temps = 0;
      if (p.genre === 'son') M.eruption('explosive');
      if (p.genre === 'onde') { M.secousse(.25); Son.gronde(.12); }
      if (p.genre === 'lave') { M.eruption('effusive'); Son.gronde(.4); }
      const t0 = performance.now(), t = await new Promise(ok => {
        const i = setInterval(() => {
          if (stop()) return clearInterval(i);
          const s = (performance.now() - t0) / 1000; h.textContent = String(Math.floor(s * 10) / 10).replace('.', ',') + p.unite; etat.temps = s;
          if (p.genre === 'lave') lave(Math.min(1, s / duree));
          if (s >= duree && !bruit) {                  // l'événement attendu : on l'entend, et on le voit aussi (son coupé)
            bruit = true; h.classList.add('la');
            if (p.genre === 'lave') { Son.pschitt(); M.grandir(0, 1); } else if (p.genre === 'son') { Son.boum(); M.secousse(.9); } else { Son.crac(); M.secousse(1.6); }
          }
          if (s > duree + 6) { clearInterval(i); ok(s); }
        }, 50);
        // le temps se lit quand le doigt se pose, mais on attend qu'il se lève : sinon le même toucher relancerait « Départ »
        let pose = 0; b.onpointerdown = () => { pose = pose || performance.now(); };
        b.onclick = () => { clearInterval(i); ok(((pose || performance.now()) - t0) / 1000); };
      });
      if (stop()) return;
      Son.gronde(0); if (p.genre !== 'onde') M.eruption('repos');
      if (t > duree - .3 && t < duree + 1.5) break;
      if (p.genre === 'lave') M.regle({ deltas: 0 });
      aide(t < duree ? p.moins : p.plus);
    }
    sansOutils(); Son.oui(); avis(true); faute = false;
    await PAS.choix(p.question(duree), stop);
  }
};

// l'éruption complète : le magma arrive en haut, la lave jaillit ; puis l'île se referme et on voit la lave couler dehors
async function jaillit(stop) {
  M.niveau(1); M.eruption('effusive'); Son.boum(); Son.gronde(.5);
  await pause(2200); if (stop()) return;
  M.camVers('ile', 1.6); await M.coupe(false); if (stop()) return;
  M.couler(0, 4); M.couler(1, 4.5);
}
// un bouton sur lequel on garde le doigt : rend une promesse tenue quand la jauge est pleine
function maintien(b, chaque) {
  const j = document.createElement('i'); j.className = 'plein-jauge'; b.append(j);
  let tenu = false, k = 0;
  const lache = () => { tenu = false; b.classList.remove('tenu'); };
  b.addEventListener('pointerdown', e => { tenu = true; b.classList.add('tenu'); try { b.setPointerCapture(e.pointerId); } catch (x) {} });
  b.addEventListener('pointerup', lache); b.addEventListener('pointercancel', lache);
  let clavier = 0;                                             // au clavier : chaque appui pousse un peu, et rien ne redescend entre deux appuis
  b.addEventListener('click', e => { if (e.detail === 0) { k = Math.min(1, k + .2); clavier = Date.now(); } });
  b.addEventListener('contextmenu', e => e.preventDefault());
  return new Promise(ok => {
    const h = setInterval(() => {
      if (!b.isConnected) return clearInterval(h);
      k = Math.max(0, Math.min(1, k + (tenu ? .016 : Date.now() - clavier < 2500 ? 0 : -.005)));
      j.style.width = (k * 100) + '%'; chaque(k, tenu);
      if (k >= 1) { clearInterval(h); ok(); }
    }, 40);
  });
}

const ACTIONS = {
  async tourner(p, stop) {
    ecris(p.txt); M.tour = 0;
    $('outils').innerHTML = svg('main', 'geste'); $('outils').hidden = false;
    while (M.tour < 1.2) { await pause(120); if (stop()) return; }
    sansOutils();
    await bravo(p.oui);
  },

  async couper(p, stop) {
    ecris(p.txt);
    const b = outil('Couper', 'coupe', 'geant');
    await new Promise(ok => { b.onclick = ok; });
    if (stop()) return;
    sansOutils(); Son.coupe();
    M.camVers('coupe', 1.3); await M.coupe(true);
    if (stop()) return;
    await bravo(p.oui);
  },

  async pomper(p, stop) {
    ecris(p.txt); let k = M.E.niveau;
    const b = outil('Pousser', 'monte', 'geant');
    await new Promise(ok => {
      b.onclick = () => {
        const a = k; k = Math.min(1, k + .135); Son.bulle(k);
        M.bouge(.3, x => M.niveau(a + (k - a) * x));
        if (k >= 1) { b.onclick = null; ok(); }
      };
    });
    if (stop()) return;
    sansOutils(); await pause(350); ecris(p.oui, true); await jaillit(stop);
    if (stop()) return;
    await bravo();
  },

  async pression(p, stop) {
    ecris(p.txt); let tic = 0;
    const b = outil('Faire monter la pression', 'monte');
    await maintien(b, (k, tenu) => { M.niveau(.06 + .94 * k); if (tenu && ++tic % 5 === 0) Son.bulle(k); });
    if (stop()) return;
    sansOutils(); ecris(p.oui, true); await jaillit(stop);
    if (stop()) return;
    await bravo();
  },

  async deuxLaves(p, stop) {
    ecris(p.txt);
    const vus = {}, bs = { fluide: outil('Lave fluide', 'chaud'), pateuse: outil('Lave pâteuse', 'fumee') };
    let fini = null; const pret = new Promise(ok => { fini = ok; });
    for (const [nom, b] of Object.entries(bs)) {
      b.onclick = async () => {
        Object.values(bs).forEach(x => { x.disabled = true; });
        ecris(p[nom]); Son.boum(); Son.gronde(.5);
        for (let k = 0; k < 4; k++) M.flux(k, null);
        if (nom === 'fluide') { M.eruption('effusive'); M.couler(0, 4); M.couler(1, 4.5); } else M.eruption('explosive');
        await pause(5200);
        if (stop()) return;
        M.eruption('repos'); Son.gronde(0); vus[nom] = 1; b.classList.add('vu');
        Object.values(bs).forEach(x => { x.disabled = false; });
        if (vus.fluide && vus.pateuse) fini();
      };
    }
    await pret;
    if (stop()) return;
    await suite();
    sansOutils();
  },

  async animaux(p, stop) {
    ecris(p.txt); points(0, 5); M.eruption('gronde'); Son.gronde(.25);
    const noms = Object.keys(M.O.animaux); M.voulu = noms; let dernier = Date.now(), n = 0;
    const rappel = setInterval(() => {
      if (stop()) return clearInterval(rappel);
      if (Date.now() - dernier < 10000) return;
      dernier = Date.now();
      const reste = noms.find(x => !M.E.sauves.includes(x)); if (!reste) return;
      const pos = M.ancre(reste); M.camVers(null, 1.5, { az: Math.atan2(pos.x, pos.z) + .2 }); repere(reste);
    }, 1000);
    await new Promise(ok => {
      M.surTouche = async noms2 => {
        const a = noms2.find(x => noms.includes(x) && !M.E.sauves.includes(x));
        if (!a) {
          if (noms2.includes('bateau')) aide('C’est le bateau : les animaux y seront à l’abri. Cherche les animaux sur l’île !');
          else if (noms2.some(x => noms.includes(x))) aide(NOMS[noms2.find(x => noms.includes(x))] + ' est déjà à l’abri sur le bateau. Cherche les autres animaux !');
          else if (noms2.length) aide(p.aide || 'Ici, il n’y a pas d’animal. Cherche bien : ils sautillent sur l’île, près des arbres et sur la plage.');
          return;
        }
        dernier = Date.now(); repere(null); sansAide(); Son.saut(); n++; points(n, 5);
        ecris(NOMS[a] + ' est à l’abri !');
        await M.sauve(a); Son.plouf();
        if (M.E.sauves.length >= 5 && n >= 5) { n = 99; ok(); }
      };
    });
    clearInterval(rappel); M.voulu = null;
    if (stop()) return;
    M.camVers('ile', 1.5); await pause(900);
    if (stop()) return;
    M.eruption('effusive'); Son.boum(); Son.gronde(.5); M.couler(2, 4); M.couler(3, 4);
    $('points').hidden = true;
    await bravo(p.oui);
  },

  async grandir(p, stop) {
    ecris(p.txt); points(0, 3); let n = 0, occupe = false;
    M.voulu = ['cratere'];
    await new Promise(ok => {
      M.surTouche = async noms => {
        if (occupe || !noms.length) return;
        if (!noms.some(x => ['volcan', 'cratere', 'lave', 'cone'].includes(x))) { aide('Touche le volcan : la grande montagne, au milieu de l’île.', false); return; }
        occupe = true; sansAide(); const k = n;
        M.camVers(null, 1.4, { az: M.faceA(k) + (k === 2 ? -.5 : 0), el: .44, l: 18, h: 10.6, c: [0, 1.1, 0] });
        M.eruption('effusive'); Son.boum(); Son.gronde(.45);
        await M.couler(k, 3.4); if (stop()) return;
        Son.pschitt();
        await M.grandir(k, 1.25); if (stop()) return;
        M.eruption('repos'); Son.gronde(0); M.refroidir(k);
        n++; points(n, 3);
        if (n >= 3) { M.surTouche = null; ok(); } else { ecris(p.apres[n - 1]); occupe = false; }
      };
    });
    M.voulu = null;
    if (stop()) return;
    M.camVers('ile', 2, { el: .55 }); $('points').hidden = true;
    await bravo(p.oui);
  },

  async flotter(p, stop) {
    ecris(p.txt); points(0, 3); let n = 0;
    const dit = { basalte: 'Le basalte coule : c’est une roche lourde.', obsidienne: 'L’obsidienne coule, elle aussi.', ponce: 'La pierre ponce flotte !' };
    await new Promise(ok => {
      M.surTouche = async noms => {
        const r = noms.find(x => dit[x]); if (!r || M.E.plonges[r]) return;
        Son.saut(); const p2 = M.plonge(r); await pause(1050); Son.plouf(); await p2;
        if (stop()) return;
        n++; points(n, 3); ecris(dit[r]);
        if (n >= 3) { M.surTouche = null; await pause(etat.age === 4 ? 2400 : 1400); ok(); }
      };
    });
    if (stop()) return;
    $('points').hidden = true;
    await bravo(p.oui);
  },

  async ouvrirTerre(p, stop) {
    ecris(p.txt);
    await new Promise(ok => { M.surTouche = noms => { if (noms.length) { M.surTouche = null; ok(); } }; });
    if (stop()) return;
    Son.coupe(); await M.ouvert(true, true);
    if (stop()) return;
    await bravo(p.oui);
  },

  async plaques(p, stop) {
    ecris(p.txt);
    const vus = {}; let fini = null; const pret = new Promise(ok => { fini = ok; });
    M.surSecousse = () => Son.crac();
    for (const [nom, texte] of [['ecart', 'Elles s’écartent'], ['rapproche', 'Elles se rapprochent'], ['coulisse', 'Elles coulissent']]) {
      const b = outil(texte, null);
      b.onclick = () => { Son.clic(); M.plaques(nom); ecris(p[nom]); vus[nom] = 1; b.classList.add('vu'); if (Object.keys(vus).length === 3) fini(); };
    }
    await pret;
    if (stop()) return;
    await suite();
    sansOutils(); M.surSecousse = null;
  },

  async seisme(p, stop) {
    ecris(p.txt); M.plaques('tension'); let tic = 0;
    const b = outil('Tendre les roches', 'onde');
    await maintien(b, (k, tenu) => { M.tension(k); if (tenu && ++tic % 4 === 0) Son.tend(k); });
    if (stop()) return;
    sansOutils(); Son.crac(); await M.lache();
    if (stop()) return;
    await bravo(p.oui);
  }
};

// ------------------------------------------------------------------ dérouler une mission
async function lance(i) {
  const age = etat.age, mission = MISSIONS[age][i], course = ++etat.course, stop = () => course !== etat.course;
  etat.i = i; etat.pas = 0; tais(); retiens(age, i + 1);
  await fondu(async () => {
    if (stop()) return;                                     // carte touchée plusieurs fois : seul le dernier appui compte
    montre('jeu'); nettoie();
    $('num').innerHTML = `<span><span class="mot">Mission </span>${i + 1}</span>` + mission.pas.map(() => '<i></i>').join('');
    await M.regle(mission.pas[0].scene || {});
  });
  for (let n = 0; n < mission.pas.length; n++) {
    if (stop()) return;
    const p = mission.pas[n]; etat.pas = n;
    $('num').querySelectorAll('i').forEach((x, j) => x.classList.toggle('fait', j < n));
    if (n > 0 && p.scene) { if (p.scene.vue) await fondu(() => M.regle(p.scene)); else await M.regle(p.scene); }
    if (stop()) return;
    faute = false;
    await PAS[p.t](p, stop);
    if (!stop() && p.t !== 'dis' && p.t !== 'action') avis(true);
  }
  if (stop()) return;
  finMission(i);
}

function finMission(i) {
  const age = etat.age, deja = faites(age).includes(i);
  note(age, i); retiens(age, 0);
  const f = faites(age), k = Math.floor(i / 3), etapeFinie = [0, 1, 2].every(j => f.includes(k * 3 + j)), tout = f.length >= MISSIONS[age].length;
  let adresse = '';
  if (etapeFinie && !deja) { try { if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'volcan-' + age + '-etape-' + (k + 1)) || ''; } catch (e) {} }
  const prochaine = MISSIONS[age].findIndex((m, j) => !f.includes(j));
  nettoie(); tais(); montre('fin'); Son.bravo();
  $('finSur').textContent = etapeFinie && !deja ? 'Étape terminée : ' + ETAPES[age][k].nom : 'Mission ' + (i + 1) + ' réussie';
  $('finTitre').textContent = tout && !deja ? 'Tu as tout réussi !' : 'Bravo !';
  const texte = (tout && !deja ? 'Du cratère jusqu’au centre de la Terre, tu sais tout du volcan.' : MISSIONS[age][i].titre + ' : c’est fait.') + (adresse ? ' Tu gagnes un paquet de cartes !' : '');
  $('finTxt').textContent = texte;
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').hidden = prochaine < 0; $('finSuite').innerHTML = svg('suite') + '<span>Mission suivante</span>';
  $('finSuite').onclick = () => { Son.clic(); lance(prochaine); };
  if (age === 4) dire(dernierDit = 'Bravo ! ' + (tout && !deja ? 'Tu as tout réussi ! ' : '') + (adresse ? 'Tu gagnes un paquet de cartes ! ' : '') + (prochaine >= 0 ? 'Touche le gros bouton pour continuer.' : ''));
}

function plan() {
  etat.course++; nettoie(); tais(); retiens(etat.age, 0);
  const age = etat.age, f = faites(age), tout = Q.has('tout');
  const suivante = MISSIONS[age].findIndex((m, j) => !f.includes(j));
  $('etapes').innerHTML = ETAPES[age].map((e, k) => {
    const cartes = [0, 1, 2].map(j => {
      const i = k * 3 + j, m = MISSIONS[age][i], fait = f.includes(i), ouvert = tout || fait || i === 0 || f.includes(i - 1);
      return `<button type="button" class="carte${i === suivante ? ' suivante' : ''}" data-i="${i}" ${ouvert ? '' : 'disabled'} aria-label="Mission ${i + 1} : ${m.titre}${fait ? ' (réussie)' : ouvert ? '' : ' (fermée)'}">` +
        `<span class="n">${i + 1}</span>${svg(m.ico)}<b>${m.titre}</b>${fait ? svg('ok', 'etat') : ouvert ? '' : svg('cadenas', 'etat')}</button>`;
    }).join('');
    return `<div class="etape"><h3>${k + 1}. ${e.nom}</h3><div class="cartes">${cartes}</div></div>`;
  }).join('');
  montre('plan');
  document.querySelector('.plusFacile').hidden = age === 4; document.querySelector('.plusDifficile').hidden = age === 9;
  M.regle({ vue: 'ile', coupe: false, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false }); M.auto(.1);
  if (age === 4) dire(dernierDit = suivante >= 0 ? 'Touche la mission entourée pour commencer !' : 'Choisis une mission !');
}

function accueil() {
  etat.course++; nettoie(); tais(); retiens(0, 0); montre('accueil');
  document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) === 9 ? 'Je mesure, je cherche les causes' : 'Je lis et je deviens volcanologue';
  M.regle({ vue: 'ile', coupe: false, niveau: 1, eruption: 'effusive', coulees: 2, deltas: 0, animaux: false }); M.auto(.12);
}

// ------------------------------------------------------------------ départ
function rate(e) {
  console.error(e);
  $('chargeTxt').textContent = 'Oh ! L’île n’a pas pu se charger. Vérifie la connexion, puis touche le bouton.';
  document.querySelector('.jauge').hidden = true; $('recharger').hidden = false; $('recharger').onclick = () => location.reload();
}
/** Ouvre un écran qui a besoin de tous les décors : s'il en manque encore, la jauge revient le temps qu'ils arrivent. */
async function ouvre(f) {
  if (!M.complet) { montre('charge'); try { await M.reste; } catch (e) { return; } }
  f();
}
async function depart() {
  if (!window.VOLCAN_GL) return;
  try {
    await M.prepare(k => { $('jauge').style.width = Math.round(k * 100) + '%'; });
  } catch (e) { rate(e); return; }
  M.reste.catch(e => { montre('charge'); rate(e); });
  document.querySelectorAll('.age').forEach(b => { b.onclick = () => { serie(serieDe(+b.dataset.age)); Son.clic(); ouvre(plan); }; });
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelector(s).onclick = () => { Son.clic(); serie(SERIES[Math.max(0, Math.min(2, SERIES.indexOf(etat.age) + n))]); plan(); };
  $('etapes').addEventListener('click', e => { const c = e.target.closest('.carte'); if (c && !c.disabled) { Son.clic(); lance(+c.dataset.i); } });
  $('changerAge').onclick = () => { Son.clic(); accueil(); };
  $('versPlan').onclick = () => { Son.clic(); fondu(() => plan()); };
  $('finPlan').onclick = () => { Son.clic(); fondu(() => plan()); };
  $('redire').onclick = () => { if (dernierDit) dire(dernierDit); };
  $('son').onclick = () => {
    Son.actif = !Son.actif; $('son').setAttribute('aria-pressed', String(Son.actif)); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
    if (!Son.actif) { tais(); Son.gronde(0); } else Son.clic();
  };
  // la carte graphique reprise par le système : on prévient, puis on reprend quand elle revient
  M.surPerte = perdu => { $('perdu').hidden = !perdu; if (perdu) { tais(); Son.gronde(0); } };
  $('perduBouton').onclick = () => location.reload();
  document.addEventListener('visibilitychange', () => {
    M.marche(!document.hidden);
    if (document.hidden) { tais(); if (Son.ctx) Son.ctx.suspend(); } else if (Son.ctx) Son.ctx.resume();
  });
  const age = +Q.get('age');
  if (SERIES.includes(age)) {
    serie(age);
    const m = +Q.get('m'); ouvre(() => { if (m >= 1 && m <= MISSIONS[age].length) lance(m - 1); else plan(); });
  } else accueil();
  window.__jeu = { etat, M, Son, MISSIONS, ou: (nom, pas) => M.cherche(nom, pas) };
}
depart();
