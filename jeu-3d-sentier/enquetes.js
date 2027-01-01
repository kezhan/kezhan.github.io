// Le sentier — « Les enquêtes de la forêt » à l'écran : la carte des dix enquêtes, le panneau des questions et les façons de répondre.
// Les questions viennent de grands.js, la scène de foret.js. Deux réussites du premier coup de suite : un cran de plus ; deux questions de suite avec une erreur : un cran de moins. L'enfant peut toujours choisir lui-même.
import { ENQUETES, FAMILLES, LETTRES, CARTE, REPERES, VENTS, cap, courbe, nb } from './grands.js';
import { creeForet } from './foret.js';

const $ = id => document.getElementById(id), calme = matchMedia('(prefers-reduced-motion: reduce)').matches, CLE = 'sentier-calculs-foret', MUET = 'sentier-calculs-muet';
const J = f => { try { return window.Joueurs && f(window.Joueurs); } catch (e) { return null; } };
const el = (t, c, h) => { const x = document.createElement(t); if (c) x.className = c; if (h !== undefined) x.textContent = h; return x; }, bouton = (c, t, f) => { const b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; };
/** Un « ! » ou un « : » ne se retrouve jamais seul au début d'une ligne. */
const typo = t => t.replace(/ ([!?:;»%×÷=])/g, '\u00a0$1').replace(/« /g, '«\u00a0');

// ---------------------------------------------------------------- la mémoire, le son, la voix
const lis = () => { try { return JSON.parse(localStorage.getItem(CLE)) || {}; } catch (e) { return {}; } }, ecris = f => { const s = lis(); f(s); try { localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) { /* sans mémoire, on joue quand même */ } };
const faites = () => lis().faites || [];
function niveau(n) {                                       // gardé comme un mot : joueurs.js compte les nombres qui montent comme des réussites
  if (n) { ecris(s => { s.niveau = String(n); }); return n; } const g = +lis().niveau; if (g >= 1 && g <= 4) return g; const d = J(x => x.difficulte()); return !d || d < 8.5 ? 1 : d < 9.5 ? 2 : d < 10.5 ? 3 : 4;
}
let muet = false, audio = null, dernier = ''; try { muet = localStorage.getItem(MUET) === '1'; } catch (e) { /* sans mémoire */ }
function note(f, q, d, type = 'triangle', v = .12) { if (muet) return; try { audio = audio || new (window.AudioContext || window.webkitAudioContext)(); if (audio.state === 'suspended') audio.resume(); const o = audio.createOscillator(), g = audio.createGain(), t = audio.currentTime + q; o.type = type; o.frequency.value = f; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + .015); g.gain.exponentialRampToValueAtTime(.001, t + d); o.connect(g).connect(audio.destination); o.start(t); o.stop(t + d + .05); } catch (e) { /* pas de son */ } }
const Son = { toc: () => note(500, 0, .07, 'triangle', .07), oui: () => [523, 659, 784].forEach((f, i) => note(f, i * .08, .3)), oups: () => { note(294, 0, .22, 'sine'); note(247, .16, .34, 'sine'); }, bravo: () => [523, 659, 784, 1047, 1319].forEach((f, i) => note(f, i * .11, .4)) };
const parole = () => { try { return window.speechSynthesis; } catch (e) { return null; } }, tais = () => { const s = parole(); if (s) s.cancel(); };
const aVoix = t => t.replace(/(\d)\u00a0(?=\d{3})/g, '$1').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/ − /g, ' moins ').replace(/ \+ /g, ' plus ').replace(/ = /g, ' égale ').replace(/ %/g, ' pour cent').replace(/(\d) cm\b/g, '$1 centimètres').replace(/(\d) km\b/g, '$1 kilomètres').replace(/(\d) min\b/g, '$1 minutes').replace(/(\d) h\b/g, '$1 heures').replace(/(\d) m\b/g, '$1 mètres').replace(/…/g, ',');
function dire(t, force) { dernier = t; const s = parole(); if (!s || muet || !force || !window.SpeechSynthesisUtterance) return; const lu = aVoix(t); if (window.Langues) window.Langues.dit(t, lu); try { s.cancel(); const u = new SpeechSynthesisUtterance(lu), v = s.getVoices().filter(x => /^fr/i.test(x.lang)); u.lang = 'fr-FR'; u.rate = .95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ } }

const F = creeForet({ toile: $('toile'), etiquettes: $('etiquettes'), papier: $('papier'), joueur: J(x => x.possible && x.actif()) || { perso: 'renard', couleur: '#e2543b', tenue: {} }, calme });
const E = { i: 0, n: 0, tours: [], q: null, attend: null, saisie: '', erreurs: 0, jeton: 0, bon: 0, faux: 0, trouves: [] };
const ecran = x => { document.body.dataset.ecran = x; $('carte').hidden = x !== 'carte'; $('enquete').hidden = $('versCarte').hidden = x !== 'enquete'; $('retour').hidden = x !== 'carte'; $('redire').hidden = x === 'carte'; cadre(); };

// ---------------------------------------------------------------- la carte : l'ensemble d'abord
function carte() {
  tais(); E.jeton++; E.attend = null; F.vide(); const f = faites(), z = $('eqFamilles'); z.textContent = '';
  FAMILLES.forEach((q, k) => { const d = el('div', 'eqFamille'); d.style.setProperty('--c', q.c); d.append(el('h2', '', q.mot));
    ENQUETES.forEach((e, i) => { if (e.famille !== k) return; const b = bouton('enquete' + (f.includes(i) ? ' faite' : ''), '', () => { Son.toc(); commence(i); }); b.dataset.i = i; b.append(el('b', '', String(i + 1)), el('span', '', e.titre), el('i', '', f.includes(i) ? '★' : '')); d.append(b); }); z.append(d); });
  ecran('carte');
}

// ---------------------------------------------------------------- le panneau
function cadre() { if ($('enquete').hidden) { F.cadre(0, 60, innerWidth, innerHeight - 60); return; } const p = $('eqPanneau').getBoundingClientRect(), h = $('haut').getBoundingClientRect().bottom + 4; if (p.left > innerWidth * .3) F.cadre(6, h, p.left - 12, innerHeight - h - 8); else F.cadre(4, h, innerWidth - 8, p.top - h - 4); }
function pose(t, sorte) { for (const c of ['eqLignes', 'eqOutils', 'eqZone', 'eqAide', 'eqRep', 'eqSuite']) $(c).hidden = true; $('eqZone').textContent = ''; $('eqDit').textContent = typo(t); $('enquete').dataset.sorte = sorte; $('eqCorps').scrollTop = 0; dire(t); }
function suite(t, f) { const b = $('eqSuite'); b.textContent = t; b.hidden = false; b.onclick = () => { if (b.hidden) return; Son.toc(); b.hidden = true; f(); }; cadre(); requestAnimationFrame(() => b.scrollIntoView({ block: 'nearest' })); }
function dit(t, sorte) { const a = $('eqAide'); a.textContent = typo(t); a.className = sorte; a.hidden = false; a.style.animation = 'none'; void a.offsetWidth; a.style.animation = ''; dernier = t; cadre(); requestAnimationFrame(() => a.scrollIntoView({ block: 'nearest' })); }
function cran() { const n = niveau(); [...$('eqCrans').children].forEach((x, i) => x.classList.toggle('mis', i < n)); $('eqCrans').setAttribute('aria-label', 'Difficulté : ' + n + ' sur 4'); $('eqMoins').disabled = n === 1; $('eqPlus').disabled = n === 4; }
function points() { const z = $('eqPas'); z.textContent = ''; E.tours.forEach((_, i) => z.append(el('i', i < E.n ? 'fait' : i === E.n ? 'ici' : ''))); }

function commence(i, direct) {
  const e = ENQUETES[i]; Object.assign(E, { i, n: -1, attend: null, bon: 0, faux: 0, trouves: [], q: null, tours: e.tours(niveau(), Math.random) }); E.jeton++; ecran('enquete'); $('eqTitre').textContent = e.titre; $('enquete').style.setProperty('--c', FAMILLES[e.famille].c); cran(); points();
  if (direct) return tour(0); F.vide(); pose(e.question, 'question'); E.attend = 'question'; suite('Je commence', () => tour(0));
}
/** Deux questions de suite sur la même scène : elle reste comme l'enfant l'a laissée. */
const cle = s => JSON.stringify(s);
function tour(n) {
  const q = E.tours[n], avant = E.q; Object.assign(E, { n, q, erreurs: 0, saisie: '', dits: new Set(), attend: null }); E.jeton++; points(); pose(q.dit, q.t); cadre(); if (q.t === 'tous') q.scene = { ...q.scene, touche: true }; if (!avant || cle(avant.scene) !== cle(q.scene)) F.montre(q.scene, !!avant);
  if (q.lignes && q.lignes.length) { const z = $('eqLignes'); z.textContent = ''; for (const [a, b] of q.lignes) { const l = el('p'); l.append(el('span', '', typo(a)), el('b', '', b)); z.append(l); } z.hidden = false; }
  outils(q); const r = $('eqRep'); r.textContent = ''; r.className = q.t; r.hidden = false; POSE[q.t](q, r); E.attend = q.t; cadre();
}
/** Les boutons qui agissent sur la scène : tout ce qu'un doigt peut glisser se fait aussi avec un bouton. */
function outils(q) {
  const s = q.scene, z = $('eqOutils'), L = []; z.textContent = ''; const o = (t, f) => { const b = bouton('', t, () => { Son.toc(); f(b); }); L.push(b); return b; };
  if (s.traces && F.defile()) { o('← Le début', () => F.suis(-4)); o('La suite →', () => F.suis(4)); }
  if (s.lieu === 'clairiere') { o('↶ À gauche', () => F.T.tourne(-15)); o('À droite ↷', () => F.T.tourne(15)); }
  if (s.lieu === 'colline') { const a = [['Du ciel', 'ciel'], ['De côté', 'cote']].map(([t, v]) => o(t, () => { F.T.vue(v); mis(); })), mis = () => { a[0].classList.toggle('mis', F.T.ciel); a[1].classList.toggle('mis', !F.T.ciel); }; mis(); }
  if (s.vue === 'deroule') o('Poser une baguette', b => { F.T.poser(); b.disabled = F.T.baguettes > 3; });
  if (s.vue === 'oeil') { o('Avancer d’un pas', () => F.T.va(-1)); o('Reculer d’un pas', () => F.T.va(1)); }
  if (q.t === 'glisse') { o('← Un anneau', () => F.T.pose(F.T.o + 1)); o('Un anneau →', () => F.T.pose(F.T.o - 1)); }
  z.append(...L); z.hidden = !L.length;
}

// ---------------------------------------------------------------- juste ou pas
function juste(t) {
  const q = E.q, premier = !E.erreurs, j = ++E.jeton; E.attend = null; for (const x of ['eqRep', 'eqLignes', 'eqOutils']) $(x).hidden = true; Son.oui(); F.geste('danse'); dit(t || q.fait, 'bravo'); const ms = F.bravo();
  J(x => x.resultat(premier)); if (premier) { E.faux = 0; if (++E.bon >= 2 && niveau() < 4) { E.bon = 0; niveau(niveau() + 1); } } else { E.bon = 0; if (++E.faux >= 2 && niveau() > 1) { E.faux = 0; niveau(niveau() - 1); } } cran();
  const fini_ = E.n === E.tours.length - 1; setTimeout(() => { if (j === E.jeton) suite(fini_ ? 'Ce que je retiens' : 'Continuer', () => fini_ ? fini() : tour(E.n + 1)); }, ms || 0);
}
function faux(t) { E.erreurs++; Son.oups(); F.geste('pense'); dit(t, 'aide'); }
/** Trois erreurs : on donne la réponse et son explication, sans rien perdre. */
const donne = t => { E.erreurs++; Son.oups(); juste(t); };
function fini() {
  const e = ENQUETES[E.i], i = E.i; E.n = E.tours.length; E.attend = 'fini'; points(); ecris(s => { s.faites = s.faites || []; if (!s.faites.includes(i)) s.faites.push(i); }); let adresse = ''; try { if (window.Paquet) adresse = window.Paquet.donner('7', 'sentier-foret-' + (i + 1)) || ''; } catch (x) { /* pas de paquet */ }
  pose(e.retenir, 'fin'); Son.bravo(); const z = $('eqZone'), v = el('div', 'vrai'); v.append(el('h3', '', 'Essaie en vrai'), el('p', '', typo(e.vrai))); z.append(v); z.hidden = false; if (adresse) { const a = el('a', 'gros cadeau', 'Ouvrir mon paquet de cartes'); a.href = adresse; z.append(a); }
  const f = faites(), k = ENQUETES.findIndex((_, k) => !f.includes(k)); suite(k < 0 ? 'Toutes les enquêtes' : 'Enquête suivante', () => k < 0 ? carte() : commence(k)); $('eqCorps').scrollTop = 0;
}

// ---------------------------------------------------------------- les façons de répondre
const dessin = B => { let t = ''; for (let z = 1; z < 12; z++) { const s = courbe(B, z); if (!s.length) break; t += `<path${z === 1 ? ' class="epais"' : ''} d="${s.map(p => `M${p[0].toFixed(2)} ${p[1].toFixed(2)}L${p[2].toFixed(2)} ${p[3].toFixed(2)}`).join('')}"/>`; } return `<svg viewBox="${-CARTE.U} ${-CARTE.V} ${CARTE.U * 2} ${CARTE.V * 2}" aria-hidden="true">${t}</svg>`; };
const verifie = (t, f) => { const b = bouton('verifie', t, () => { if (E.attend === E.q.t) f(); }); return b; };
const POSE = {
  calcul(q, r) {
    const v = el('output'), h = el('div', 'nombre'), k = el('div', 'pave' + (q.virgule ? ' virgule' : '')); h.append(v); if (q.unite) h.append(el('span', '', q.unite)); r.append(h);
    const ecrit = E.ecrit = () => { v.textContent = E.saisie || '?'; v.classList.toggle('vide', !E.saisie); ok.disabled = !E.saisie; };
    for (const c of ['1', '2', '3', '4', '5', ...(q.virgule ? [','] : []), 'efface', '6', '7', '8', '9', '0', 'ok']) { const b = bouton(c === 'ok' || c === 'efface' ? c : '', c === 'ok' ? 'OK' : c === 'efface' ? '' : c, () => tape(c)); b.dataset.c = c; if (c === ',') b.setAttribute('aria-label', 'Virgule'); if (c === 'efface') { b.setAttribute('aria-label', 'Effacer'); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6h11v12H9l-6-6zM12 9.500l5 5M17 9.500l-5 5" fill="none"/></svg>'; } k.append(b); }
    const ok = k.lastChild; r.append(k); ecrit();
  },
  choix(q, r) { if (q.rep.some(x => x[2])) r.classList.add('cartes'); q.rep.forEach(([t, non, c], i) => { const b = bouton('', typo(t), () => { if (E.attend !== 'choix') return; if (!non) { b.classList.add('juste'); return juste(); } b.disabled = true; b.classList.add('faux'); faux(non); }); if (c) { b.innerHTML = dessin(c); b.setAttribute('aria-label', 'Carte ' + (i + 1)); } if (!non) b.dataset.bon = 1; r.append(b); }); },
  tous(q, r) {
    const [a, b] = q.scene.brins, c = [null, null], l = el('div', 'trouves'), p = el('p', 'rangs'); E.trouves = []; r.append(p, l);
    const maj = () => { p.textContent = c[0] === null ? 'Touche un premier sentier.' : 'Touche la suite, vers la cabane.'; F.T.montre(c); }; F.T.surBrin = (e, k) => { if (E.attend !== 'tous') return; Son.toc(); c[e] = k; maj(); if (c[0] === null || c[1] === null) return; const m = LETTRES[c[0]] + (c[1] + 1), j = E.jeton; if (E.trouves.includes(m)) dit('Cette promenade-là, tu l’as déjà : ' + m + '.', 'aide'); else { E.trouves.push(m); l.append(el('span', '', m)); $('eqAide').hidden = true; cadre(); } const d = c.slice(); setTimeout(() => { if (j !== E.jeton || c[0] !== d[0] || c[1] !== d[1]) return; c[1] = null; maj(); }, 900); };
    r.append(verifie('Je les ai toutes', () => { if (E.trouves.length === a * b) { tableau(a, b); return juste(); } if (E.erreurs >= 2) { tableau(a, b); return donne(q.fait); } faux(q.aide); })); maj();
  },
  place(q, r) {
    r.append(el('p', 'rangs', 'Touche un croisement de la carte.')); F.T.feuille.onclick = ev => { if (E.attend !== 'place') return; const p = F.T.croisement(ev); Son.toc(); const non = q.scene.reperes.find(x => cap(p, x.p) !== x.cap || p[0] === x.p[0] && p[1] === x.p[1]); if (!non) { F.T.toi(p, 1); return juste(); }
      F.T.toi(p); if (E.erreurs >= 2) { F.T.toi(q.bon, 1); return donne('Regarde, tu étais ici. ' + q.aide); } faux(E.erreurs ? q.aide : 'D’ici, ' + REPERES[non.id] + ' ne serait pas ' + (q.scene.deg ? 'à ' + non.cap + ' degrés' : VENTS[non.cap / 45]) + '. ' + q.aide); };
  },
  recule(q, r) { r.append(verifie('C’est ici', () => { const d = F.T.d; if (d === q.bon) return juste(); if (E.erreurs >= 4) { F.T.va(q.bon - d); return donne('Regarde, c’était ici. ' + q.fait); } faux(d < q.bon ? q.aide.pres : q.aide.loin); })); },
  glisse(q, r) { r.append(verifie('Ça colle', () => { if (F.T.o === q.bon) return juste(); if (E.erreurs >= 3) { F.T.pose(q.bon); return donne('Regarde, c’était ici. ' + q.fait); } faux(q.aide); })); }
};
function tableau(a, b) { const t = el('table'), h = el('tr'); h.append(el('th')); for (let k = 1; k <= b; k++) h.append(el('th', '', String(k))); t.append(h); for (let i = 0; i < a; i++) { const l = el('tr'); l.append(el('th', '', LETTRES[i])); for (let k = 1; k <= b; k++) l.append(el('td', '', LETTRES[i] + k)); t.append(l); } $('eqZone').textContent = ''; $('eqZone').append(t); $('eqZone').hidden = false; }
function tape(c) {
  if (E.attend !== 'calcul') return; if (c === 'ok') return valide(E.q); Son.toc();
  if (c === 'efface') E.saisie = E.saisie.slice(0, -1); else if (c === ',') { if (E.saisie && !E.saisie.includes(',')) E.saisie += c; } else if (E.saisie.length < 6) E.saisie = (E.saisie === '0' ? '' : E.saisie) + c; E.ecrit();
}
function valide(q) {
  const x = parseFloat(E.saisie.replace(',', '.')); if (isNaN(x)) return; if (Math.abs(x - q.bon) < 1e-6) return juste(); if (E.erreurs >= 2) return donne('La réponse est ' + (q.unite ? nb(q.bon) : q.bon) + '. ' + q.fait);
  const p = q.pieges[x]; faux(p && !E.dits.has(x) ? p : q.aide); E.dits.add(x); E.saisie = ''; E.ecrit();
}
addEventListener('keydown', e => { if (E.attend !== 'calcul' || e.ctrlKey || e.metaKey || e.altKey) return; const c = /^\d$/.test(e.key) ? e.key : { Backspace: 'efface', Enter: 'ok', ',': ',', '.': ',' }[e.key]; if (!c || c === ',' && !E.q.virgule || c === 'ok' && document.activeElement && document.activeElement.closest('#eqNiveau, #haut')) return; e.preventDefault(); tape(c); });

// ---------------------------------------------------------------- le doigt sur la scène
{ let d = null; const t = $('toile'); t.onpointerdown = e => { d = { x: e.clientX, y: e.clientY, x0: e.clientX, y0: e.clientY, loin: 0 }; try { t.setPointerCapture(e.pointerId); } catch (x) { /* ancien navigateur */ } };
  t.onpointermove = e => { if (!d || !E.q) return; if (!d.loin && Math.hypot(e.clientX - d.x0, e.clientY - d.y0) > 9) d.loin = 1; if (d.loin) { F.tire(e.clientX - d.x); d.x = e.clientX; } }; t.onpointerup = e => { if (d && !d.loin && E.attend && F.touche(e.clientX, e.clientY)) Son.toc(); d = null; }; t.onpointercancel = () => { d = null; };
  const p = $('papier'); let g = null; p.onpointerdown = e => { if (E.attend !== 'glisse') return; g = { x: e.clientX, o: F.T.pos(), loin: 0 }; p.setPointerCapture(e.pointerId); }; p.onpointermove = e => { if (!g) return; const k = (e.clientX - g.x) / F.T.ratio(); if (Math.abs(e.clientX - g.x) > 6) g.loin = 1; if (g.loin) F.T.libre(g.o + k); }; p.onpointerup = e => { if (!g) return; if (g.loin) { F.T.pose(F.T.pres(g.o + (e.clientX - g.x) / F.T.ratio())); Son.toc(); } g = null; };
  p.onclick = e => { if (E.attend === 'calcul' && F.T.marque && F.T.marque(e)) Son.toc(); }; }
for (const [id, d] of [['eqMoins', -1], ['eqPlus', 1]]) $(id).onclick = () => { Son.toc(); niveau(Math.max(1, Math.min(4, niveau() + d))); commence(E.i, E.n >= 0 && E.attend !== 'fini'); };
$('versCarte').onclick = () => { Son.toc(); carte(); }; $('redire').onclick = () => { const a = $('eqAide'); dire(a.hidden ? $('eqDit').textContent : a.textContent, true); };
const montreSon = () => { $('son').setAttribute('aria-pressed', String(!muet)); $('son').setAttribute('aria-label', muet ? 'Mettre le son' : 'Couper le son'); }; $('son').onclick = () => { muet = !muet; try { localStorage.setItem(MUET, muet ? '1' : '0'); } catch (e) { /* sans mémoire */ } if (muet) tais(); montreSon(); }; montreSon();
addEventListener('resize', cadre); if (window.ResizeObserver) new ResizeObserver(cadre).observe($('eqPanneau')); document.addEventListener('visibilitychange', () => { if (document.hidden) tais(); });
window.Foret = { E, F, carte, commence, tour, niveau, ENQUETES }; carte();
