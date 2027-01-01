// Les secrets de la pyramide — le moteur : les écrans, les sons et la voix, les doigts, la progression, et les outils
// dont se servent les missions (missions.js). Le monde en 3D est dans monde.js, les décors des missions dans scenes.js.
import { THREE, V3, M, calme, borne, vue, creeRendu, construis, construisSuite, regleQualite, taille, image, va, regarde, tourne, zoome, ecran, ombreVers, rayon, surPlan } from './monde.js';
import { bougeEclats, chauffe, eclats, vignette } from './scenes.js';
import { repos, apresAppui } from './chargeur.js';
import { svgSigne } from './signes.js';
import { MISSIONS, SERIES, marche0 } from './marches.js';

window.__parti = true;
const $ = id => document.getElementById(id), Q = new URLSearchParams(location.search);
export const dodo = ms => new Promise(r => setTimeout(r, ms));
export const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };
const etat = { age: null, i: -1, ecran: 'charge', course: null, attend: null, images: 0 };

// ------------------------------------------------------------------ les sons et la voix
export const Son = {
  ctx: null, actif: true,
  pret() {
    if (!this.ctx) { try { this.ctx = new (window.AudioContext || window.webkitAudioContext)(); } catch (e) { return null; } }
    if (this.ctx.state === 'suspended' && !document.hidden) this.ctx.resume().catch(() => {}); return this.ctx;
  },
  note(f, d = .2, type = 'sine', vol = .16, quand = 0, f2 = 0) {
    if (!this.actif) return; const c = this.pret(); if (!c) return; const t = c.currentTime + quand, o = c.createOscillator(), g = c.createGain();
    o.type = type; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + .012); g.gain.exponentialRampToValueAtTime(.0008, t + d); o.connect(g).connect(c.destination); o.start(t); o.stop(t + d + .03);
  },
  bruit(d = .12, freq = 2400, vol = .1, type = 'bandpass', f2 = 0) {
    if (!this.actif) return; const c = this.pret(); if (!c) return; const n = Math.floor(c.sampleRate * d), b = c.createBuffer(1, n, c.sampleRate), x = b.getChannelData(0); for (let i = 0; i < n; i++) x[i] = Math.random() * 2 - 1;
    const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime; s.buffer = b; fl.type = type; fl.frequency.setValueAtTime(freq, t); fl.Q.value = .7; if (f2) fl.frequency.exponentialRampToValueAtTime(f2, t + d);
    g.gain.setValueAtTime(vol, t); g.gain.exponentialRampToValueAtTime(.0008, t + d); s.connect(fl).connect(g).connect(c.destination); s.start();
  },
  clic() { this.note(520, .08, 'triangle', .12, 0, 760); }, oups() { this.note(330, .2, 'sine', .11, 0, 250); },
  oui() { [523, 659, 784].forEach((f, i) => this.note(f, .22, 'triangle', .13, i * .09)); },
  // une petite gamme jouée comme sur une harpe
  bravo() { [392, 466, 523, 587, 784, 932].forEach((f, i) => this.note(f, .6, 'triangle', .12, i * .12)); },
  pose() { this.bruit(.12, 700, .3, 'lowpass', 160); this.note(150, .12, 'sine', .2, 0, 80); }, sable() { this.bruit(.13, 3000, .07, 'bandpass', 1500); }, eau() { this.bruit(.35, 900, .2, 'lowpass', 220); this.note(300, .25, 'sine', .1, .03, 110); },
  glisse() { this.bruit(.8, 500, .22, 'lowpass', 180); }, pas() { this.note(190, .05, 'triangle', .07, 0, 140); }
};
let dernierDit = '';
function dire(t) {
  if (!Son.actif || !('speechSynthesis' in window)) return;
  try { speechSynthesis.cancel(); const net = t.replace(/[«»()]/g, ''), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, net) : net); u.lang = 'fr-FR'; u.rate = .95; const v = speechSynthesis.getVoices().find(v => /^fr/i.test(v.lang)); if (v) u.voice = v; speechSynthesis.speak(u); } catch (e) {}
}
const tais = () => { try { speechSynthesis.cancel(); } catch (e) {} };
const typo = t => t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2');

// ------------------------------------------------------------------ la progression
const CLE = 'jeu-3d-egypte';
function lis() { let s = null; try { s = JSON.parse(localStorage.getItem(CLE) || '{}'); } catch (e) {} return s && typeof s === 'object' && !Array.isArray(s) ? s : {}; }
const memoire = new Set();                                   // si rien ne peut être gardé, la partie en cours se souvient quand même
// Une marche montre des missions de plusieurs listes : chacune se note sous sa clé d'origine, [liste, rang] (marches.js).
const reussi = ([k, n]) => { const l = lis()[k]; return memoire.has(k + '-' + n) || Array.isArray(l) && l.includes(n); };
const faites = age => MISSIONS[age].map((m, i) => reussi(m.cle) ? i : -1).filter(i => i >= 0);
function note(age, i) { const [k, n] = MISSIONS[age][i].cle; memoire.add(k + '-' + n); try { const s = lis(), l = Array.isArray(s[k]) ? s[k].filter(x => Number.isInteger(x) && x >= 0 && x < 20) : []; s[k] = [...new Set([...l, n])].sort((a, b) => a - b); localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} }
// Deux portes, six marches : le niveau (joueurs.js) choisit seulement où l'on commence ; tout reste ouvert.
const JR = window.Joueurs, finie = a => faites(a).length >= MISSIONS[a].length, DITE = 7;      // jusqu'à la marche 7, tout ce qui s'écrit se dit
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => marche0(p, cran(), finie);
const serie = a => { etat.age = a; document.body.dataset.age = document.body.dataset.serie = a; };
let faute = false;                                           // un seul avis par question : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return; if (etat.i < 0 || faites(etat.age).includes(etat.i)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
}
// L'adresse retient l'âge et la mission : si la page se recharge, on reprend au même endroit.
function retiens(age, m) { try { const u = new URL(location.href); age ? u.searchParams.set('age', age) : u.searchParams.delete('age'); m ? u.searchParams.set('m', m) : u.searchParams.delete('m'); history.replaceState(null, '', u); } catch (e) {} }

// ------------------------------------------------------------------ les écrans
const ECRANS = ['charge', 'sansgl', 'accueil', 'plan', 'jeu', 'fin'];
function montre(nom) {
  etat.ecran = nom; document.body.setAttribute('data-ecran', nom); for (const s of ECRANS) $(s).hidden = s !== nom;
  $('versPlan').hidden = !(nom === 'jeu' || nom === 'fin'); $('num').hidden = nom !== 'jeu' || etat.age === 4; $('redire').hidden = nom !== 'jeu' && !(etat.age <= DITE && (nom === 'plan' || nom === 'fin')); mesure(); marche();
}
// La place que prend l'interface : la caméra cadre la scène dans ce qui reste libre.
export function mesure() {
  const W = innerWidth, H = innerHeight, bas = e => e.getBoundingClientRect().bottom, vu = e => !e.hidden && e.getBoundingClientRect().height > 0; let h = 0, b = 0, d = 0; const k = etat.course;
  if (etat.ecran === 'jeu') {
    const g = $('num').hidden ? $('versPlan') : $('num'); $('jeu').style.setProperty('--cote', Math.max(g.getBoundingClientRect().right, W - $('redire').getBoundingClientRect().left) + 8 + 'px');
    h = Math.max(bas($('haut')), $('texte').textContent ? bas($('consigne')) : 0); if (k) { if (k.haut) h = Math.min(H * .4, Math.max(h, k.haut)); k.haut = h; } if (vu($('aide'))) h = Math.max(h, bas($('aide'))); const l = [...$('bas').children].filter(vu).map(e => e.getBoundingClientRect());
    if (l.length) { if ((H <= 520 || W > H * 1.25) && document.body.classList.contains('cotes')) d = W - Math.min(...l.map(r => r.left)); else b = H - Math.min(...l.map(r => r.top)); }
    // les points et « Continuer » vont et viennent : la scène garde leur place pour ne pas bouger sans cesse
    if (k && !d) { if ($('choix').hidden && $('outils').hidden) k.bas = Math.max(b, k.bas || 0); b = Math.max(b, k.bas || 0); }
  } else if (etat.ecran === 'accueil') { h = bas(document.querySelector('.titre')) * .8; b = H - document.querySelector('.pied').getBoundingClientRect().top; }
  if (h + b > H * .7) { const k = H * .7 / (h + b); h *= k; b *= k; } if (d > W * .45) d = W * .45; vue.marge = { h, b, g: 0, d };
}
addEventListener('resize', () => { if (M.rendu) { taille(); requestAnimationFrame(() => { mesure(); if (etat.course && etat.course.surTaille) etat.course.surTaille(); }); } });
if (window.ResizeObserver) { const ro = new ResizeObserver(() => mesure()); for (const n of ['consigne', 'aide', 'bas', 'outils', 'choix']) ro.observe($(n)); }
let fondus = 0;
async function fondu(f) { const v = $('voile'); fondus++; v.classList.add('vu'); await dodo(calme ? 40 : 300); try { await f(); } finally { await dodo(60); if (--fondus <= 0) { fondus = 0; v.classList.remove('vu'); } } }

// ------------------------------------------------------------------ montrer un endroit, trouver ce que touche le doigt
let repere = null;                                          // un point, ou une fonction qui rend un point
function pointe(p) { repere = p || null; if (!p) $('repere').hidden = true; }
const dans = (o, n = 48) => {                               // quelques points de la surface d'un objet, en coordonnées du monde
  if (Array.isArray(o)) return o; const l = []; o.updateWorldMatrix(true, true);
  o.traverse(m => { if (!m.isMesh || !m.visible || m.userData.pasCible) return; const g = m.geometry; if (!g.userData.pts) { const p = g.attributes.position, k = Math.max(1, Math.floor(p.count / n)), q = []; for (let i = 0; i < p.count; i += k) q.push(new V3().fromBufferAttribute(p, i)); g.computeBoundingBox(); const b = g.boundingBox; for (const e of ['x', 'y', 'z']) { let a = 0, z = 0; for (let i = 0; i < p.count; i++) { const v = p['get' + e.toUpperCase()](i); if (v < p['get' + e.toUpperCase()](a)) a = i; if (v > p['get' + e.toUpperCase()](z)) z = i; } q.push(new V3().fromBufferAttribute(p, a), new V3().fromBufferAttribute(p, z)); } g.userData.pts = q; } for (const v of g.userData.pts) l.push(v.clone().applyMatrix4(m.matrixWorld)); });
  return l;
};
function enveloppe(o) {                                     // le contour de l'objet à l'écran, son centre et sa distance
  const l = []; let d = 0; for (const p of dans(typeof o === 'function' ? o() : o)) { const e = ecran(p); if (e.devant) { l.push(e); d += p.distanceTo(M.cam.position); } } if (l.length < 2) return null; d /= l.length;
  l.sort((a, b) => a.x - b.x || a.y - b.y); const t = (a, b, c) => (b.x - a.x) * (c.y - a.y) - (b.y - a.y) * (c.x - a.x), mi = q => { const h = []; for (const p of q) { while (h.length > 1 && t(h[h.length - 2], h[h.length - 1], p) <= 0) h.pop(); h.push(p); } h.pop(); return h; };
  const h = [...mi(l), ...mi(l.slice().reverse())], xs = l.map(p => p.x), ys = l.map(p => p.y), x0 = Math.min(...xs), x1 = Math.max(...xs), y0 = Math.min(...ys), y1 = Math.max(...ys);
  let sx = 0, sy = 0; for (const p of h) { sx += p.x; sy += p.y; } return { h, d, x: sx / h.length, y: sy / h.length, l: x1 - x0, t: y1 - y0, x0, x1, y0, y1 };
}
function ecart(e, x, y) {                                    // 0 dedans, sinon la distance au contour
  const h = e.h, n = h.length; let de = n > 2, m = 1e9; for (let i = 0; i < n; i++) { const a = h[i], b = h[(i + 1) % n], ux = b.x - a.x, uy = b.y - a.y, k = borne(((x - a.x) * ux + (y - a.y) * uy) / (ux * ux + uy * uy || 1), 0, 1); m = Math.min(m, Math.hypot(x - a.x - k * ux, y - a.y - k * uy)); if (ux * (y - a.y) - uy * (x - a.x) < 0) de = false; } return de ? 0 : m;
}
function vise(cibles, x, y) {
  let r = null, s = 1e9; for (const n in cibles) { const e = enveloppe(cibles[n]); if (!e) continue; const d = ecart(e, x, y), marge = Math.max(0, (52 - Math.min(e.l, e.t)) / 2); if (d > Math.max(24, marge)) continue; const v = d <= marge ? e.d : 1e4 + d; if (v < s) { s = v; r = n; } } return r;
}

// ------------------------------------------------------------------ les doigts
const doigts = new Map(); let geste = null, dernierTap = 0;
function ecouteDoigts(c) {
  const fin = (e, annule) => {
    const p = doigts.get(e.pointerId); if (!p) return; doigts.delete(e.pointerId); const k = etat.course;
    if (geste && geste.id === e.pointerId && geste.trace) { geste.trace.fin && geste.trace.fin(e.clientX, e.clientY); geste = null; return; }
    if (!annule && !p.bouge && !p.pince && performance.now() - dernierTap > 200 && k && k.surTape) { dernierTap = performance.now(); k.surTape(e.clientX, e.clientY); }
    if (geste && geste.id === e.pointerId) geste = null;
  };
  c.addEventListener('pointerdown', e => {
    if (e.button > 0) return; Son.pret(); try { c.setPointerCapture(e.pointerId); } catch (x) {} const p = { x: e.clientX, y: e.clientY, x0: e.clientX, y0: e.clientY, bouge: false, pince: false }; doigts.set(e.pointerId, p); const k = etat.course;
    if (k && k.surTrace) { if (!geste) { geste = { id: e.pointerId, trace: k.surTrace }; k.surTrace.debut && k.surTrace.debut(e.clientX, e.clientY); } else p.pince = true; return; }
    if (doigts.size === 2) for (const q of doigts.values()) q.pince = true;
  });
  c.addEventListener('pointermove', e => {
    const p = doigts.get(e.pointerId); if (!p) return; const dx = e.clientX - p.x, dy = e.clientY - p.y;
    if (geste && geste.trace) { if (geste.id === e.pointerId) { p.x = e.clientX; p.y = e.clientY; geste.trace.bouge && geste.trace.bouge(e.clientX, e.clientY); } return; }
    if (doigts.size === 2) { const [a, b] = [...doigts.values()], d0 = Math.hypot(a.x - b.x, a.y - b.y); p.x = e.clientX; p.y = e.clientY; const d1 = Math.hypot(a.x - b.x, a.y - b.y); if (d0 > 10 && d1 > 10) zoome(d0 / d1); return; }
    if (!p.bouge && Math.hypot(e.clientX - p.x0, e.clientY - p.y0) < 18) return; p.bouge = true; p.x = e.clientX; p.y = e.clientY; if (vue.vol || etat.ecran !== 'jeu') return; tourne(dx * 3.2 / Math.max(500, innerWidth), dy * 2 / Math.max(500, innerHeight));
  });
  c.addEventListener('pointerup', e => fin(e, false)); c.addEventListener('pointercancel', e => fin(e, true)); c.addEventListener('contextmenu', e => e.preventDefault());
  c.addEventListener('wheel', e => { e.preventDefault(); if (etat.ecran === 'jeu') zoome(Math.exp(e.deltaY * .001)); }, { passive: false });
}

// ------------------------------------------------------------------ une mission en cours : tout ce qu'elle lance s'arrête quand on la quitte
const ARRET = Symbol('arret');
class Course {
  constructor(age) { this.age = age; this.vivante = true; this.nettoyages = []; this.anims = []; this.surImage = null; this.surTape = null; this.surTrace = null; this.surTaille = null; this.pret = new Promise(ok => { this.surPret = ok; }); }
  arrete() { if (!this.vivante) return; this.vivante = false; this.surPret(); for (const f of this.nettoyages.reverse()) { try { f(); } catch (e) { console.error(e); } } this.nettoyages = []; }
  fin(f) { this.nettoyages.push(f); return f; }
  async att(p) { const r = await p; if (!this.vivante) throw ARRET; return r; }
  pause(ms) { return this.att(dodo(calme ? Math.min(ms, 500) : ms)); }
  // fait varier k de 0 à 1 pendant d secondes
  anime(d, f) { if (calme) d = Math.min(d, .01); return this.att(new Promise(ok => this.anims.push({ t: 0, d, f, ok }))); }
  bouge(dt) { for (const a of this.anims.slice()) { a.t += dt; const k = Math.min(1, a.t / a.d); a.f(k); if (k >= 1) { this.anims.splice(this.anims.indexOf(a), 1); a.ok(); } } if (this.surImage) this.surImage(dt); }

  // --- la caméra : v = { l: lieu, c, az, el, r, ombre, d: les réglages en écran debout }
  async vue(v, duree = 1.5) {
    this.haut = this.bas = 0; const cadre = () => { mesure(); const m = vue.marge, w = { ...v, ...(innerHeight > innerWidth ? v.d : innerHeight <= 520 ? v.b : null) }; if (typeof w.r === 'function') w.r = w.r((innerWidth - m.g - m.d) / (innerHeight - m.h - m.b)); return w; }, w = cadre(), change = M.lieu !== v.l;
    const f = () => { if (!this.vivante) return; va(v.l); this.ombre(v); regarde(w, change ? 0 : duree); };
    this.surTaille = () => { this.haut = this.bas = 0; regarde(cadre(), 0); }; if (change && this.entre) { await this.att(fondu(f)); } else { f(); if (vue.vol) await this.att(new Promise(ok => { const a = vue.vol, g = a.fin; a.fin = () => { g(); ok(); }; })); } this.entre = true; this.surPret();
  }
  ombre(v) { if (v.ombre) ombreVers([v.c[0], 0, v.c[2]], v.ombre); else if (v.l === 'dehors') ombreVers([-12, 0, 20], 78); }

  // --- dire, montrer, aider
  ecris(t, oui = false) { $('texte').textContent = typo(t); $('consigne').classList.toggle('oui', oui); dernierDit = t; mesure(); if (this.age <= DITE) dire(t); }
  aide(t, simple) { const a = $('aide'); if (!simple) avis(false); a.hidden = true; void a.offsetWidth; a.textContent = typo(t); a.hidden = false; Son.oups(); dernierDit = t; mesure(); if (this.age <= DITE) dire(t); }
  sansAide() { $('aide').hidden = true; mesure(); }
  pointe(p) { pointe(p && (p instanceof V3 || typeof p === 'function' ? p : (() => { const l = dans(p), b = new THREE.Box3().setFromPoints(l); return b.getCenter(new V3()); }))); }
  points(n, total) { const p = $('points'); p.hidden = !total; if (total) p.innerHTML = Array.from({ length: total }, (_, i) => `<i class="${i < n ? 'fait' : ''}"></i>`).join(''); mesure(); }
  eclats(p, t = 1) { eclats(p instanceof V3 ? p : new THREE.Box3().setFromPoints(dans(p)).getCenter(new V3()), t); }
  // attend « Continuer » ; à 4 ans, on continue aussi tout seul après le temps d'écouter
  suite(t = '') {
    const b = $('suite'), ne = performance.now(); b.hidden = false; mesure(); etat.attend = { suite: true };
    return this.att(new Promise(ok => {
      let fini = false; const f = () => { if (fini) return; fini = true; b.hidden = true; b.onclick = null; clearTimeout(h); etat.attend = null; mesure(); ok(); };
      b.onclick = () => { if (performance.now() - ne < 350) return; Son.clic(); f(); }; const h = this.age === 4 ? setTimeout(function attends() { if (document.hidden) setTimeout(attends, 1500); else f(); }, 2200 + 75 * t.length) : 0; this.fin(() => { clearTimeout(h); fini = true; });
    }));
  }
  async dis(t, montre) { this.ecris(t); if (montre) this.pointe(montre); await this.suite(t); this.pointe(null); }
  async bravo(t) { avis(true); faute = false; this.surTape = null; this.sansAide(); this.pointe(null); Son.oui(); if (t) { this.ecris(t, true); await this.suite(t); } else await this.pause(700); }
  // après un moment sans réponse, on montre où regarder (à 4 ans)
  rappel(p, ms = 11000) { if (this.age !== 4) return () => {}; let t = Date.now(); const h = setInterval(() => { if (!this.vivante) return clearInterval(h); if (!document.hidden && Date.now() - t > ms) this.pointe(p()); }, 900); const f = () => clearInterval(h); f.touche = () => { t = Date.now(); }; this.fin(f); return f; }

  // --- toucher la bonne chose dans la scène. parmi : { nom: objet ou points } ; bon : un nom ou une liste
  async touche(o) {
    const bons = [].concat(o.bon); if (o.txt) this.ecris(o.txt); let fautes = 0; const r = this.rappel(() => o.parmi[bons[0]]); etat.attend = { bon: bons, parmi: o.parmi };
    const n = await this.att(new Promise(ok => { this.surTape = (x, y) => {
      if (vue.vol) return; r.touche && r.touche(); const c = vise(o.parmi, x, y); if (!c) { Son.pas(); return; }
      if (bons.includes(c)) { this.surTape = null; ok(c); return; }
      fautes++; this.aide((o.aides && o.aides[c]) || o.aide); if (o.surFaute) o.surFaute(c); if (fautes >= (this.age === 4 ? 1 : 2)) this.pointe(o.parmi[bons[0]]);
    }; })); r(); etat.attend = null; this.sansAide(); this.pointe(null);
    if (o.oui !== null) { this.eclats(o.parmi[n], o.eclat || 1); await this.bravo(o.oui); } else Son.oui(); return n;
  }
  // --- choisir une réponse. options : [{ l: texte, s: signe(s), im: modèle, ok, aide }]
  async choix(o) {
    this.ecris(o.txt); if (o.montre) this.pointe(o.montre); const z = $('choix'); z.innerHTML = ''; z.hidden = false; z.className = (o.images ? 'images' : '') + (o.options.length === 2 || o.options.length === 4 ? ' deux' : ''); etat.attend = { choix: true }; let rep = () => {};
    if (this.age === 4) rep = this.rappel(() => { const b = [...z.children].find(x => x.dataset.ok); if (b) b.classList.add('montre'); return null; });
    const b = await this.att(new Promise(ok => { for (const p of (o.fixe ? o.options : melange(o.options))) {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'rep'; b.innerHTML = (p.s ? `<span class="signes">${[].concat(p.s).map(s => svgSigne(s)).join('')}</span>` : '') + (p.im ? `<img alt="" src="${vignette(p.im)}">` : ''); if (p.l) { const s = document.createElement('span'); s.textContent = typo(p.l); b.append(s); } if (p.nom) b.setAttribute('aria-label', p.nom); if (p.ok) b.dataset.ok = '1';
      b.onclick = () => { if (p.ok) { b.classList.add('bon'); z.querySelectorAll('button').forEach(x => { x.disabled = true; }); ok(p); } else { b.classList.add('essaye'); b.disabled = true; this.aide(p.aide); } }; z.append(b);
    } mesure(); })); rep(); etat.attend = null; this.pointe(null); if (o.fait) await this.att(o.fait()); await this.bravo(b.oui || o.oui); z.hidden = true; z.innerHTML = ''; mesure();
  }
  // --- demander un avis : aucune réponse n'est fausse, rien n'est noté. Rend l'option choisie ; `oui` lui répond
  async libre(o) {
    this.ecris(o.txt); const z = $('choix'); z.innerHTML = ''; z.hidden = false; z.className = ''; etat.attend = { libre: true };
    const p = await this.att(new Promise(ok => { for (const p of o.options) { const b = document.createElement('button'); b.type = 'button'; b.className = 'rep'; b.dataset.libre = '1'; b.textContent = typo(p.l); b.onclick = () => { b.classList.add('bon'); z.querySelectorAll('button').forEach(x => { x.disabled = true; }); ok(p); }; z.append(b); } mesure(); }));
    etat.attend = null; Son.clic(); this.ecris(p.oui); await this.suite(p.oui); z.hidden = true; z.innerHTML = ''; mesure(); return p;
  }
  // --- remettre des étapes dans l'ordre : suite = [{ l, s, im }], aide(attendu, touché)
  async ordre(o) {
    this.ecris(o.txt); const z = $('choix'); z.innerHTML = ''; z.hidden = false; z.className = o.images ? 'images' : o.suite.length === 4 ? 'deux' : ''; let n = 0; this.points(0, o.suite.length); etat.attend = { ordre: 0 };
    await this.att(new Promise(ok => { for (const i of melange(o.suite.map((_, i) => i))) { const p = o.suite[i], b = document.createElement('button'); b.type = 'button'; b.className = 'rep'; b.dataset.rang = i; b.innerHTML = [].concat(p.s || []).map(s => svgSigne(s)).join('') + (p.im ? `<img alt="" src="${vignette(p.im)}">` : ''); const s = document.createElement('span'); s.textContent = typo(p.l); b.append(s);
      b.onclick = () => { if (i !== n) { this.aide(o.aide(n, i)); return; } n++; etat.attend = { ordre: n }; b.classList.add('bon'); b.disabled = true; s.textContent = n + '. ' + typo(p.l); this.sansAide(); this.points(n, o.suite.length); Son.clic(); if (o.fait) o.fait(i); if (n === o.suite.length) ok(); }; z.append(b); } mesure(); }));
    etat.attend = null; await this.bravo(o.oui); z.hidden = true; z.innerHTML = ''; this.points(0, 0);
  }
  // --- la série difficile : régler une mesure, puis la vérifier. o : { txt, nom, min, max, pas, val, bon, dit(v), bouge(v), moins(v), plus(v), oui }
  async regle(o) {
    this.ecris(o.txt); const z = this.zone(); z.innerHTML = '<div class="reglage mesure"><b></b><output></output><button type="button" class="cran" data-cran="-1" aria-label="Un peu moins">−</button><input type="range"><button type="button" class="cran" data-cran="1" aria-label="Un peu plus">+</button></div>';
    const r = z.querySelector('input'), s = z.querySelector('output'), v = this.outil('Vérifier', 'or'); z.querySelector('b').textContent = typo(o.nom); r.setAttribute('aria-label', o.nom); Object.assign(r, { min: o.min, max: o.max, step: o.pas }); r.value = o.val;
    const maj = () => { s.textContent = typo(o.dit(+r.value)); r.setAttribute('aria-valuetext', s.textContent); o.bouge(+r.value); }; r.oninput = () => { this.sansAide(); maj(); }; z.querySelectorAll('.cran').forEach(b => { b.onclick = () => { r.value = +r.value + o.pas * b.dataset.cran; Son.clic(); r.oninput(); }; }); maj(); mesure(); etat.attend = { regle: o.bon };
    await this.att(new Promise(ok => { v.onclick = () => { const n = +r.value; if (n === o.bon) ok(); else this.aide((n < o.bon ? o.moins : o.plus)(n)); }; })); etat.attend = null; this.sansOutils(); await this.bravo(o.oui);
  }
  // --- cocher des lignes dont la somme fait `but`. o : { txt, l, but, dit(n), bouge(prises), aide(somme, prises), oui }
  async lignes(o) {
    this.ecris(o.txt); const pris = new Set(), liste = () => o.l.filter(n => pris.has(n));
    for (const n of o.l) { const b = this.outil(o.dit(n), 'coche'); b.dataset.ligne = n; b.setAttribute('aria-pressed', 'false'); b.onclick = () => { pris.has(n) ? pris.delete(n) : pris.add(n); b.setAttribute('aria-pressed', String(pris.has(n))); Son.clic(); this.sansAide(); o.bouge(liste()); }; }
    const v = this.outil('Vérifier', 'or'); etat.attend = { lignes: o.l.filter(n => o.but & n) };
    await this.att(new Promise(ok => { v.onclick = () => { const s = liste().reduce((a, n) => a + n, 0); if (s === o.but) ok(); else this.aide(o.aide(s, liste()), !s); }; })); etat.attend = null; this.sansOutils(); await this.bravo(o.oui);
  }
  // --- des boutons d'action, sous la scène
  outil(texte, cls = '', signe) { const b = document.createElement('button'); b.type = 'button'; b.className = 'outil ' + cls; b.innerHTML = signe ? svgSigne(signe) : ''; if (texte) { const s = document.createElement('span'); s.textContent = typo(texte); b.append(s); } this.zone().append(b); mesure(); return b; }
  zone() { $('outils').hidden = false; return $('outils'); }
  sansOutils() { $('outils').innerHTML = ''; $('outils').hidden = true; mesure(); }
  cotes(on) { document.body.classList.toggle('cotes', on); mesure(); }
  image(nom) { return vignette(nom); }
}
function quitte() {
  if (etat.course) etat.course.arrete(); etat.course = null; etat.attend = null; pointe(null); geste = null; tais(); M.pilote = false; document.body.classList.remove('cotes'); document.activeElement && document.activeElement.blur && document.activeElement.blur();
  for (const n of ['aide', 'outils', 'choix', 'suite', 'points']) $(n).hidden = true; for (const n of ['outils', 'choix']) $(n).innerHTML = ''; $('suite').onclick = null; $('consigne').classList.remove('oui'); $('texte').textContent = '';
}

// ------------------------------------------------------------------ l'accueil, la liste, la mission, la fin
const ACCUEIL = { l: 'dehors', c: [-20, 6, 4], az: 1.0, el: .17, r: 48, d: { c: [-26, 6, -8], r: 40, az: .95 } };
function accueil() { quitte(); document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) >= 9 ? 'Je calcule, je mesure, je raisonne' : 'Je lis, je cherche, je comprends'; retiens(null); va('dehors'); const debout = innerHeight > innerWidth; montre('accueil'); ombreVers([-12, 0, 20], 78); regarde(debout ? { ...ACCUEIL, ...ACCUEIL.d } : ACCUEIL, 0); }
// les images du plan : celles qui ne sont pas encore prêtes arrivent une à une, juste après les cartes
const vues = new Set();
async function completeVignettes() {
  for (const im of document.querySelectorAll('#cartes img:not([src])')) { await dodo(0); if (!im.isConnected) return; vues.add(im.dataset.im); im.src = vignette(im.dataset.im); }
}
function plan() {
  quitte(); const age = etat.age; retiens(age); const f = faites(age), l = MISSIONS[age], prochaine = l.findIndex((_, i) => !f.includes(i));
  $('cartes').innerHTML = l.map((m, i) => `<button type="button" class="carte${i === prochaine ? ' suivante' : ''}" data-i="${i}"><span class="im">${m.im ? `<img alt="" data-im="${m.im}"${vues.has(m.im) ? ` src="${vignette(m.im)}"` : ''}>` : svgSigne(m.s, m.co || '#8a4a1c', '#f7d28e')}</span><b>${typo(m.titre)}</b><span class="n">${i + 1}</span>${f.includes(i) ? '<svg class="ok" viewBox="0 0 48 48" role="img" aria-label="réussie"><circle cx="24" cy="24" r="21" fill="#3f9a62" stroke="#fff" stroke-width="3"/><path d="M13 25l8 8 15-17" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/></svg>' : ''}</button>`).join('');
  document.querySelector('.plusFacile').hidden = age === 4; document.querySelector('.plusDifficile').hidden = age === 11; montre('plan'); $('plan').scrollTop = 0; completeVignettes(); 
  $('marches').innerHTML = SERIES.map((a, k) => `<button type="button" class="marche${finie(a) ? ' fait' : ''}" data-marche="${a}"${a === age ? ' aria-current="step"' : ''} aria-label="${k ? 'Étape ' + k : 'Première marche'}${finie(a) ? ', réussie' : ''}">${k || '★'}</button>`).join('');
  if (age <= DITE) dire(dernierDit = prochaine < 0 ? 'Tout est réussi ! Choisis une mission pour rejouer.' : 'Touche la mission entourée d’or !');
}
async function lance(i) {
  quitte(); const age = etat.age, m = MISSIONS[age][i], c = etat.course = new Course(age); etat.i = i; faute = false; retiens(age, i + 1);
  $('num').innerHTML = `<span class="mot">Mission\u00a0</span>${i + 1}`; montre('jeu');
  try { const j = m.joue(c); j.catch(() => {}); fondu(() => Promise.race([c.pret, j.catch(() => {})])); await j; if (!c.vivante) return; c.arrete(); reussie(i); }
  catch (e) { if (e === ARRET) return; console.error(e); c.arrete(); plan(); }
}
function reussie(i) {
  const age = etat.age, m = MISSIONS[age][i], deja = faites(age).includes(i); quitte(); retiens(age); note(age, i); let adresse = '';
  if (!deja) { try { if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'egypte-' + m.cle[0] + '-mission-' + (m.cle[1] + 1)) || ''; } catch (e) {} }
  const n = MISSIONS[age].length, f = faites(age), tout = f.length === n; let s = -1; for (let k = 1; k < n; k++) { const j = (i + k) % n; if (!f.includes(j)) { s = j; break; } }
  $('finSur').hidden = age === 4; $('finSur').textContent = `Mission ${i + 1} réussie`; $('finTitre').textContent = typo(tout ? 'Bravo, toutes les missions sont réussies !' : m.bravo || 'Bravo !'); $('finTxt').textContent = typo(m.retenir);
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').textContent = s >= 0 ? 'Mission suivante' : 'Recommencer'; $('finSuite').onclick = () => { Son.clic(); lance(s >= 0 ? s : i); }; montre('fin'); Son.bravo(); dernierDit = m.retenir; if (age <= DITE) dire((tout ? 'Bravo, toutes les missions sont réussies ! ' : 'Bravo ! ') + m.retenir + (s >= 0 ? ' Touche le gros bouton pour continuer.' : ''));
}

// ------------------------------------------------------------------ la boucle des images, et la qualité qui baisse si l'appareil peine
let boucle = 0, avant = 0; const durees = [];
function marche() { const veut = !document.hidden && $('perdu').hidden && ['accueil', 'jeu', 'fin'].includes(etat.ecran); if (veut && !boucle) { avant = 0; durees.length = 0; boucle = requestAnimationFrame(tic); } else if (!veut && boucle) { cancelAnimationFrame(boucle); boucle = 0; } }
function tic(t) {
  boucle = requestAnimationFrame(tic); const ms = avant ? t - avant : 16; avant = t; const dt = Math.min(.12, ms / 1000);
  // derrière l'écran de fin, une image de temps en temps suffit
  if (etat.ecran === 'fin' && etat.images % 4 && !M.ombreSale) { etat.images++; return; }
  if (etat.course) etat.course.bouge(dt); bougeEclats(dt); image(dt); etat.images++;
  const r = $('repere'); if (repere) { const p = typeof repere === 'function' ? repere() : repere, e = p && ecran(p); r.hidden = !e || !e.devant; if (e) r.style.transform = `translate(${borne(e.x, 30, innerWidth - 30).toFixed(1)}px, ${borne(e.y, 30, innerHeight - 30).toFixed(1)}px)`; }
  if (ms < 1000 && etat.ecran !== 'fin') durees.push(ms); if (durees.length >= 45) { const m = durees.slice().sort((a, b) => a - b)[22]; durees.length = 0; if (m > 36 && M.qualite < 3 && !Q.has('q')) regleQualite(M.qualite + 1); }
}

// ------------------------------------------------------------------ le départ
let suite = null;
const jauge = k => { $('jauge').style.width = Math.round(k * 100) + '%'; };
function rate(e, encore) {                                 // un fichier n'est pas arrivé, même en insistant : un message et un bouton
  console.error(e); $('chargeTxt').textContent = 'Oh ! Le voyage n’a pas pu commencer. Vérifie la connexion, puis touche le bouton.';
  document.querySelector('.jauge').hidden = true; $('recharger').hidden = false; $('recharger').onclick = encore;
}
function chargeSuite() {
  jauge(0); suite = construisSuite(jauge);
  // les vignettes du plan se dessinent d'avance, une à la fois, tant que l'accueil est là ; le plan fait lui-même celles qui lui manquent
  const accueilVu = () => etat.ecran === 'accueil' && !document.hidden;
  suite.then(async () => {
    for (const m of SERIES.flatMap(a => MISSIONS[a])) {
      if (!m.im || vues.has(m.im)) continue;
      await repos(); if (!accueilVu()) return; await chauffe(m.im); await repos(); if (!accueilVu()) return;
      vues.add(m.im); vignette(m.im);
    }
  }).catch(() => {});
}
/** Ouvre un écran qui a besoin de tous les lieux : s'il en manque encore, la jauge revient le temps qu'ils arrivent. */
async function ouvre(f) {
  if (!M.complet) {
    montre('charge'); try { await suite; } catch (e) { rate(e, () => { $('chargeTxt').textContent = 'Le soleil se lève sur le Nil…'; document.querySelector('.jauge').hidden = false; $('recharger').hidden = true; chargeSuite(); ouvre(f); }); return; }
  }
  f();
}
async function depart() {
  const sans = () => { montre('sansgl'); $('son').hidden = true; };
  if (Q.has('sansgl')) return sans(); try { creeRendu($('toile')); } catch (e) { return sans(); }
  const police = document.fonts && document.fonts.load ? Promise.race([document.fonts.load('800 40px "Baloo 2"').catch(() => {}), dodo(2500)]) : null;
  try { await construis(jauge); await police; regleQualite(Q.has('q') ? +Q.get('q') : (navigator.hardwareConcurrency || 4) <= 2 || (navigator.deviceMemory || 4) <= 2 ? 1 : 0); }
  catch (e) { rate(e, () => location.reload()); return; }
  chargeSuite();
  const toile = $('toile'); ecouteDoigts(toile);
  document.querySelectorAll('.age').forEach(b => { b.onclick = () => { serie(serieDe(+b.dataset.age)); Son.clic(); apresAppui(b, () => ouvre(plan), Son.actif); }; });
  for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelector(s).onclick = () => { serie(SERIES[borne(SERIES.indexOf(etat.age) + n, 0, SERIES.length - 1)]); Son.clic(); plan(); };
  $('marches').addEventListener('click', e => { const b = e.target.closest('.marche'); if (b) { serie(+b.dataset.marche); Son.clic(); plan(); } });
  $('cartes').addEventListener('click', e => { const c = e.target.closest('.carte'); if (c) { Son.clic(); lance(+c.dataset.i); } });
  $('changerAge').onclick = () => { Son.clic(); accueil(); }; $('versPlan').onclick = $('finPlan').onclick = () => { Son.clic(); plan(); }; $('redire').onclick = () => { if (dernierDit) { Son.pret(); dire(dernierDit); } };
  const bouton = () => { $('son').setAttribute('aria-pressed', String(Son.actif)); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son'); }; Son.actif = lis().muet !== true; bouton();
  $('son').onclick = () => { Son.actif = !Son.actif; bouton(); try { const s = lis(); s.muet = !Son.actif; localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} if (!Son.actif) tais(); else Son.clic(); };
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); $('perdu').hidden = false; tais(); marche(); }); toile.addEventListener('webglcontextrestored', () => { $('perdu').hidden = true; M.ombreSale = 3; marche(); }); $('perduBouton').onclick = () => location.reload();
  document.addEventListener('visibilitychange', () => { marche(); if (document.hidden) { tais(); if (Son.ctx) Son.ctx.suspend().catch(() => {}); } else if (Son.ctx) Son.ctx.resume().catch(() => {}); });
  window.__jeu = { etat, M, Son, MISSIONS, vue, enveloppe, vise, ecran, rayon, surPlan, V3, regleQualite };
  const age = +Q.get('age'); if (SERIES.includes(age)) { serie(age); const m = +Q.get('m'); ouvre(() => { if (m >= 1 && m <= MISSIONS[age].length) lance(m - 1); else plan(); }); } else accueil();
}
depart();
