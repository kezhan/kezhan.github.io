/* Les cubes de l'architecte : le déroulement du jeu (écrans, défis, panneau, sons, sauvegarde).
 * La 3D est dans monde.js, les défis et leur vérification dans defis.js.
 * Rien n'est envoyé nulle part : l'avancée, la ville et le chantier libre restent dans le navigateur (localStorage). */
import { DEFIS, SOLIDES, OBJETS, lire, plateau, reponse, verifier, batiment, vues, plier, ombre, total, fait, extremes, facesPeintes, SIGNES } from './defis.js';
import { creerMonde, webglPossible, PALETTE } from './monde.js';
import { apresAppui } from './chargeur.js';

const $ = s => document.querySelector(s), $$ = s => Array.from(document.querySelectorAll(s));
const calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
const params = new URLSearchParams(location.search);

/* ───────── ce qu'on garde ───────── */
const CLE = 'cubes-architecte-v1';
const SERIES = [4, 7, 9], parcelle = (a, i) => SERIES.indexOf(a) * 10 + i, SUR_PLATEAU = ['copie', 'vues', 'miroir', 'code', 'compte', 'caches', 'ombre', 'boite', 'manque', 'peint'];
let garde = { son: true, faits: { 4: [], 7: [], 9: [] }, series: { 4: 0, 7: 0, 9: 0 }, libre: null };
try {                                       // on ne reprend que ce qui a la bonne forme : une sauvegarde abîmée ne doit pas casser le jeu
  const g = JSON.parse(localStorage.getItem(CLE) || 'null');
  if (g && typeof g === 'object') {
    if (typeof g.son === 'boolean') garde.son = g.son;
    SERIES.forEach(a => {
      const f = g.faits && g.faits[a], n = g.series && Math.floor(+g.series[a]);
      if (Array.isArray(f)) garde.faits[a] = DEFIS[a].map(d => d.id).filter(id => f.includes(id));
      if (n > 0) garde.series[a] = n;
    });
    if (Array.isArray(g.libre)) garde.libre = g.libre;
  }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
const sauver = () => { try { localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } };

/* ───────── la série de l'enfant ─────────
 * Les deux portes ouvrent les séries 4 et 7 ; la seconde ouvre la série difficile quand le niveau de l'enfant (joueurs.js) le permet, ou quand il a fini la série 7. */
const JR = window.Joueurs;
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const finie = a => garde.series[a] > 0 || garde.faits[a].length >= DEFIS[a].length;
const serieDe = p => (p === 7 && (cran() >= 8.8 || finie(7) || (cran() >= 8.2 && garde.faits[9].length)) ? 9 : p);
/* l'avis donné au niveau : une seule fois par défi, et avant de sauver (la sauvegarde ferait compter la réussite deux fois) */
let juge = false;
function avis(juste) { if (juge || garde.faits[age].includes(defi.id)) return; juge = true; try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) { /* sans joueur */ } }

/* ───────── les sons (Web Audio) et la voix ───────── */
let ctx = null;
function audio() { if (!ctx) { const A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } } if (ctx && ctx.state === 'suspended') ctx.resume(); return ctx; }
function note(f, debut, duree, type = 'sine', vol = 0.18, f2) {
  const c = audio(); if (!c || !garde.son) return; const t = c.currentTime + debut, o = c.createOscillator(), g = c.createGain();
  o.type = type; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  o.connect(g).connect(c.destination); o.start(t); o.stop(t + duree + 0.05);
}
function souffle(debut, duree, f, vol = 0.12) {
  const c = audio(); if (!c || !garde.son) return; const n = Math.floor(c.sampleRate * duree), b = c.createBuffer(1, n, c.sampleRate), d = b.getChannelData(0);
  for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * Math.pow(1 - i / n, 1.5);
  const s = c.createBufferSource(), fl = c.createBiquadFilter(), g = c.createGain(); s.buffer = b; fl.type = 'bandpass'; fl.frequency.value = f; g.gain.value = vol;
  s.connect(fl).connect(g).connect(c.destination); s.start(c.currentTime + debut);
}
const SONS = {
  pose: y => { note(190 + (y || 0) * 45, 0, 0.13, 'triangle', 0.25, 110 + (y || 0) * 30); souffle(0, 0.06, 1800, 0.1); },
  retire: () => note(300, 0, 0.12, 'sine', 0.16, 620),
  tourne: () => souffle(0, 0.09, 900, 0.05),
  clic: () => note(660, 0, 0.06, 'sine', 0.1),
  bravo: () => [523, 659, 784, 1047].forEach((f, i) => note(f, i * 0.1, 0.32, 'triangle', 0.2)),
  oups: () => { note(392, 0, 0.18, 'sine', 0.14); note(330, 0.16, 0.26, 'sine', 0.14); },
  plie: () => { souffle(0, 0.5, 2600, 0.08); souffle(0.45, 0.5, 2200, 0.08); },
  batiment: () => { [392, 494, 587].forEach(f => note(f, 0, 0.5, 'triangle', 0.13)); souffle(0, 0.2, 400, 0.15); },
  fanfare: () => [523, 523, 659, 784, 659, 784, 1047].forEach((f, i) => note(f, i * 0.14, 0.3, 'triangle', 0.2)),
  compte: n => note(392 * Math.pow(1.122, n), 0, 0.16, 'triangle', 0.2)
};
const son = (nom, a) => { if (SONS[nom]) SONS[nom](a); };
let derniereConsigne = '';
function dire(texte, suite) {              // suite : la phrase attend la fin de la précédente au lieu de la couper
  if (!garde.son || !window.speechSynthesis) return;
  try {
    if (!suite) speechSynthesis.cancel(); const u = new SpeechSynthesisUtterance(texte.replace(/ × /g, ' fois ').replace(/ − /g, ' moins ').replace(/ = /g, ' égale ')); u.lang = 'fr-FR'; u.rate = 0.95;
    const v = speechSynthesis.getVoices().find(x => /^fr/i.test(x.lang)); if (v) u.voice = v; speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images et le texte suffisent */ }
}

/* ───────── sans WebGL : un mot gentil et le retour ───────── */
let monde = null;
function sansWebgl() { document.body.dataset.ecran = 'sanswebgl'; $('#accueil').hidden = true; $('#sanswebgl').hidden = false; $('#monde').hidden = true; }
if (!webglPossible()) sansWebgl();
else { try { monde = creerMonde($('#monde'), { calme, qualite: params.get('qualite'), lisse: params.get('lisse') !== '0', objets: OBJETS }); } catch (e) { monde = null; sansWebgl(); } }

/* ───────── petits dessins du panneau ───────── */
const NOMS_NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze', 'treize', 'quatorze', 'quinze', 'seize', 'dix-sept', 'dix-huit', 'dix-neuf', 'vingt'];
function dessinVue(sorte, voulu, fait, hmax) {
  // voulu / fait : hauteurs par colonne (face, côté) ou grille de 0 et 1 (dessus)
  let w, hh, c = '';
  const cellule = (x, y, a, b) => {
    const cl = a && b ? 'plein' : a && !b && fait ? 'manque' : !a && b ? 'trop' : 'case';
    c += `<rect class="${cl === 'plein' ? 'plein juste' : cl}" x="${x + 0.04}" y="${y + 0.04}" width=".92" height=".92" rx=".12"/>`;
    if (cl === 'trop') c += `<path class="croix" d="M${x + 0.25} ${y + 0.25}l.5 .5m0-.5l-.5 .5"/>`;
  };
  if (sorte === 'dessus') { hh = voulu.length; w = voulu[0].length; voulu.forEach((r, z) => r.forEach((v, x) => cellule(x, z, !!v, fait ? !!fait[z][x] : !!v))); }
  else { w = voulu.length; hh = hmax; voulu.forEach((v, x) => { for (let y = 0; y < hmax; y++) cellule(x, hmax - 1 - y, y < v, fait ? y < fait[x] : y < v); }); c += `<rect x="-.1" y="${hh}" width="${w + 0.2}" height=".14" fill="#8a5a34"/>`; }
  return `<svg viewBox="-.15 -.05 ${w + 0.3} ${hh + 0.25}" style="aspect-ratio:${w + 0.3}/${hh + 0.25}" role="img">${c}</svg>`;
}
function dessinOmbre(profil, hmax) {
  let c = ''; profil.forEach((v, x) => { if (v) c += `<rect x="${x}" y="${hmax - v}" width="1.02" height="${v}" fill="#27304f"/>`; });
  return `<svg viewBox="-.3 -.2 ${profil.length + 0.6} ${hmax + 0.5}" role="img"><rect x="-.3" y="-.2" width="${profil.length + 0.6}" height="${hmax + 0.5}" rx=".3" fill="#fff7e0"/>${c}<rect x="-.3" y="${hmax}" width="${profil.length + 0.6}" height=".3" fill="#d9c9a0"/></svg>`;
}
const PICTOS = {
  cube: '<path d="M14 26l26-10 26 10v30L40 68 14 56z" fill="#f6c85f"/><path d="M14 26l26 11 26-11M40 37v31" fill="none" stroke="#b98a1e" stroke-width="2.5"/>',
  boule: '<circle cx="40" cy="42" r="27" fill="#f6c85f"/><path d="M24 30a22 22 0 0 1 18-9" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>',
  cylindre: '<path d="M18 24v36c0 5 10 9 22 9s22-4 22-9V24z" fill="#f6c85f"/><ellipse cx="40" cy="24" rx="22" ry="9" fill="#ffe29a" stroke="#b98a1e" stroke-width="2.5"/>',
  cone: '<path d="M40 10L16 60c0 5 11 9 24 9s24-4 24-9z" fill="#f6c85f"/><path d="M16 60c0 5 11 9 24 9s24-4 24-9" fill="none" stroke="#b98a1e" stroke-width="2.5"/>',
  pyramide: '<path d="M40 10L10 56l24 13 36-15z" fill="#f6c85f"/><path d="M40 10l-6 59" fill="none" stroke="#b98a1e" stroke-width="2.5"/>',
  doigt: '<path d="M30 70V34a6 6 0 0 1 12 0v18l14 3c5 1 8 5 7 10l-2 13H38z" fill="#fff" stroke="#1d2340" stroke-width="3" stroke-linejoin="round"/><path d="M22 22a14 14 0 0 1 28 0" fill="none" stroke="#f08a24" stroke-width="4" stroke-linecap="round"/>',
  copie: '<path d="M4 40h20m-7-7l7 7-7 7" fill="none" stroke="#1d2340" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/><path d="M55 24l23 12-23 12-23-12z" fill="#f6e3c0"/><path d="M32 36l23 12v7L32 43zM78 36L55 48v7l23-12z" fill="#d9984f"/><path d="M39.700 32l23 12M47.300 28l23 12M62.700 28l-23 12M70.300 32l-23 12" fill="none" stroke="#d9b98a" stroke-width="1.5"/>',
  miroir: '<path d="M8 50l11-5 11 5v13l-11 5-11-5z" fill="#3a86e8"/><path d="M40 12v62" stroke="#8a5a34" stroke-width="4" stroke-linecap="round"/><path d="M50 50l11-5 11 5v13l-11 5-11-5z" fill="none" stroke="#1d2340" stroke-width="2.5" stroke-dasharray="4 3"/>',
  patron: '<g fill="#3cb06e" stroke="#fff" stroke-width="2"><rect x="31" y="8" width="18" height="18"/><rect x="13" y="26" width="18" height="18"/><rect x="31" y="26" width="18" height="18"/><rect x="49" y="26" width="18" height="18"/><rect x="31" y="44" width="18" height="18"/><rect x="31" y="62" width="18" height="14"/></g>'
};
const SIGNE = {
  etoile: 'M50 10L61 38 91 40 68 59 76 88 50 72 24 88 32 59 9 40 39 38Z', coeur: 'M50 88C-8 48 16 14 38 18Q47 20 50 32Q53 20 62 18C84 14 108 48 50 88Z', rond: 'M50 16A34 34 0 1 0 50.1 16Z',
  carre: 'M20 20H80V80H20Z', triangle: 'M50 14L90 84H10Z', croix: 'M38 14H62V38H86V62H62V86H38V62H14V38H38Z'
};
const dessinSigne = n => `<svg viewBox="0 0 100 100" aria-hidden="true"><path d="${SIGNE[n]}" fill="#1d2340"/></svg>`;
function dessinPlan(h) {                    // le plan vu de dessus : le devant est en bas, chaque nombre est la hauteur de la tour
  const D = h.length, W = h[0].length; let c = '';
  h.forEach((r, z) => r.forEach((v, x) => { c += `<rect class="case${v ? ' tour' : ''}" x="${x + 0.04}" y="${z + 0.04}" width=".92" height=".92" rx=".12"/><text x="${x + 0.5}" y="${z + 0.74}" text-anchor="middle">${v}</text>`; }));
  return `<div class="vue plan"><svg viewBox="-.1 -.1 ${W + 0.2} ${D + 0.2}" role="img" aria-label="${typo('Le plan : ' + h.map(r => r.join(' ')).join(', '))}">${c}</svg><b>▲ côté FACE</b></div>`;
}
// le modèle à recopier, dessiné comme il est posé sur sa table : les mêmes cubes, la même couleur
const TEINTES = [['#f2685d', '#e2483c', '#b8352b'], ['#ffd766', '#f7be28', '#cf9812'], ['#6ea7f2', '#3a86e8', '#2766b8'], ['#66cd90', '#3cb06e', '#2a8451'], ['#fab6cc', '#f48cb0', '#cc6388'], ['#ad8bea', '#8c64dc', '#6843b0']];
const modele = (h, c) => {
  const [haut, gauche, droite] = TEINTES[c], q = []; let x0 = 99, x1 = -99, y0 = 99, y1 = -99;
  h.forEach((r, z) => r.forEach((n, x) => { for (let y = 0; y < n; y++) { const X = (x - z) * 14, Y = (x + z) * 7 - y * 16; x0 = Math.min(x0, X - 14); x1 = Math.max(x1, X + 14); y0 = Math.min(y0, Y - 7); y1 = Math.max(y1, Y + 23); q.push(`<path d="M${X} ${Y - 7}l14 7-14 7-14-7z" fill="${haut}" stroke="#fff6e4" stroke-width="1.2" stroke-linejoin="round"/><path d="M${X - 14} ${Y}l14 7v16l-14-7z" fill="${gauche}" stroke="#fff6e4" stroke-width="1.2" stroke-linejoin="round"/><path d="M${X + 14} ${Y}l-14 7v16l14-7z" fill="${droite}" stroke="#fff6e4" stroke-width="1.2" stroke-linejoin="round"/>`); } }));
  const t = Math.max(x1 - x0, y1 - y0, 60) + 6; return `<svg viewBox="${(x0 + x1 - t) / 2} ${(y0 + y1 - t) / 2} ${t} ${t}" aria-hidden="true">${q.join('')}</svg>`;
};
const picto = (...noms) => `<div class="picto">${noms.map(n => `<svg viewBox="0 0 80 80" aria-hidden="true">${PICTOS[n]}</svg>`).join('')}</div>`;

/* ───────── l'état du jeu ───────── */
let tour = 0;   // change à chaque nouveau défi : une minuterie d'un défi quitté ne touche plus à rien
let age = 4, rang = 0, defi = null, essais = 0, gagne = false, libre = false, voulu = null, compte = 0, occupe = false, aideVues = false, minuterie = 0;
const el = { panneau: $('#panneau'), consigne: $('#consigne'), contenu: $('#contenu'), aide: $('#aide'), verifier: $('#verifier'), suivant: $('#suivant'), num: $('#num'), progres: $('#progres'), outils: $('#outils') };
const crans = () => { $$('.plusFacile').forEach(b => { b.hidden = age === 4; }); $$('.plusDifficile').forEach(b => { b.hidden = age === 9; }); };
const debout = () => window.matchMedia('(max-aspect-ratio: 1/1)').matches;
function cadre() {
  if (!monde) return; const W = innerWidth, H = innerHeight;
  if (document.body.dataset.ecran !== 'jeu') {           // la carte d'accueil est à gauche (en bas si l'écran est debout) : l'île se montre à côté
    const c = (document.body.dataset.ecran === 'fin' ? $('#final') : $('#accueil')).getBoundingClientRect();
    monde.cadre(debout() ? { x: 0, y: 0, w: W, h: Math.max(140, c.top) } : { x: c.right, y: 0, w: Math.max(200, W - c.right), h: H }); return;
  }
  const p = el.panneau.getBoundingClientRect(), o = el.outils.getBoundingClientRect(), b = $('#barre').getBoundingClientRect();
  if (debout()) { const haut = Math.max(b.bottom, o.bottom) + 6; monde.cadre({ x: 0, y: haut, w: W, h: Math.max(120, p.top - 8 - haut) }); }
  else monde.cadre({ x: 0, y: b.bottom + 2, w: Math.max(120, p.left), h: Math.max(120, (o.height ? o.top : H) - b.bottom - 8) });
}
window.addEventListener('resize', cadre);
const typo = t => String(t || '').replace(/ ([!?:;])/g, '\u00a0$1').replace(/ × /g, '\u00a0×\u00a0');     // l'espace insécable du français : jamais de « ! » seul en début de ligne
const aide = (t, bravo) => { el.aide.textContent = typo(t); el.aide.classList.toggle('bravo', !!bravo); };
function consigne(t, voix) { el.consigne.textContent = typo(t); derniereConsigne = voix || t; dire(derniereConsigne); }

function avancees() {
  $('.age[data-age="7"] .quoi').textContent = serieDe(7) === 9 ? 'Plans, volumes, dés, cube peint' : 'Vues, ombres, patrons, miroir';
  [4, 7].forEach(p => { const a = serieDe(p); $(`[data-avance="${p}"]`).innerHTML = DEFIS[a].map(d => `<i class="${garde.faits[a].includes(d.id) ? 'fait' : ''}"></i>`).join(''); });
}
function peindreProgres() {
  el.progres.innerHTML = DEFIS[age].map((d, i) => `<li class="${garde.faits[age].includes(d.id) ? 'fait' : ''} ${i === rang ? 'ici' : ''}"><button type="button" data-rang="${i}" aria-label="Défi ${i + 1}${garde.faits[age].includes(d.id) ? ', réussi' : ''}"><i></i></button></li>`).join('');
}
function ville() {
  monde.viderVille();
  SERIES.forEach(a => DEFIS[a].forEach((d, i) => { if (garde.faits[a].includes(d.id)) monde.batiment(parcelle(a, i), batiment(d)); }));
}

function ecran(nom) {
  document.body.dataset.ecran = nom; const jeu = nom === 'jeu';
  $('#accueil').hidden = nom !== 'titre'; $('#final').hidden = nom !== 'fin'; el.panneau.hidden = !jeu; el.outils.hidden = !jeu; el.progres.hidden = !jeu || libre; $('#maison').hidden = nom === 'titre';
  if (jeu) document.body.dataset.age = age; else delete document.body.dataset.age;
  if (jeu || nom === 'fin') document.body.dataset.serie = age; else delete document.body.dataset.serie;
  crans(); if (libre) $$('#panneau .palier').forEach(b => { b.hidden = true; });
  if (libre && jeu) document.body.dataset.libre = '1'; else delete document.body.dataset.libre;
  monde.titre(!jeu); cadre();
}
const ACCUEIL = 'Bienvenue sur le chantier ! Pour commencer doucement, touche l’image avec deux cubes. Pour des défis plus grands, touche l’image avec quatre cubes. Pour construire ce que tu veux, touche le bouton bleu.';
function accueil() {
  tour++; libre = false; taire(); avancees(); ville();
  monde.preparer({ W: 3, D: 3, mode: 'regarder' }); [[0, 1, 0], [1, 1, 1], [1, 2, 2], [2, 1, 3], [1, 0, 4], [1, 1, 5], [1, 1, 0]].forEach(c => monde.poser(c[0], c[1], { coul: c[2], sansAnim: true, sansHistoire: true }));
  ecran('titre'); derniereConsigne = ACCUEIL;
}

/* ───────── lancer un défi ───────── */
function commencer(a) { age = a; libre = false; const i = DEFIS[a].findIndex(d => !garde.faits[a].includes(d.id)); if (i < 0) { fin(false); return; } ecran('jeu'); lancer(i); }
function chantier(on) { document.body.dataset.outils = on ? 'chantier' : ''; if (!on) { $('#gomme').setAttribute('aria-pressed', 'false'); monde.gomme(false); } }
function lancer(i) {
  tour++; rang = i; defi = DEFIS[age][i]; essais = 0; juge = false; gagne = false; voulu = null; compte = 0; occupe = false; aideVues = false; monde.gele = false;
  el.num.textContent = `Défi ${i + 1} / ${DEFIS[age].length}`; el.verifier.hidden = true; el.suivant.hidden = true; aide(''); peindreProgres(); chantier(false);
  const d = defi, p = plateau(d), h = d.plan ? lire(d.plan) : null, pose = (o = {}) => h.forEach((r, z) => r.forEach((n, x) => { for (let y = 0; y < n; y++) monde.poser(x, z, Object.assign({ coul: (x + z * 2 + y) % 6, sansAnim: true, sansHistoire: true }, o)); }));
  if (d.type === 'copie') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'construire' }); monde.montrerModele(h, i % 6); chantier(true); el.verifier.hidden = false;
    const debut = !garde.faits[age].length;
    el.contenu.innerHTML = picto('copie').replace('<svg', modele(h, i % 6) + '<svg'); consigne('Construis la même chose que le modèle.', 'Regarde bien le modèle, et construis la même chose sur ton plateau !' + (debut ? ' Appuie sur une case pour y poser un cube.' : ''));
    if (debut) aide('Appuie sur une case : le cube tombe où tu vois le cube clair.');
  } else if (d.type === 'compte' || d.type === 'caches') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'toucher' }); pose({ touchable: d.type === 'compte' }); monde.mode('toucher');
    el.contenu.innerHTML = boutons(d.choix);
    if (d.type === 'compte') consigne('Combien y a-t-il de cubes ?', 'Combien y a-t-il de cubes ? Touche les cubes pour les compter, puis choisis le bon nombre.');
    else consigne('Combien de cubes en tout ? Attention : certains sont cachés ! Fais tourner le plateau.', 'Combien de cubes y a-t-il en tout ? Attention, certains sont cachés ! Fais tourner le plateau.');
  } else if (d.type === 'solide' || d.type === 'objet') {
    monde.preparer({ W: 4, D: 4, grille: false, mode: 'toucher' }); monde.montrerSolide(d.cible); monde.placerChoix(d.choix);
    el.contenu.innerHTML = picto(d.cible, 'doigt');
    if (d.type === 'solide') consigne(`Trouve ${SOLIDES[d.cible].nom}.`, `Trouve ${SOLIDES[d.cible].nom} ! C’est la même forme que le modèle en or.`);
    else consigne(`Quel objet a la forme ${SOLIDES[d.cible].de} ?`, `Regarde ${SOLIDES[d.cible].nom} en or. Quel objet a la même forme ? Touche-le.`);
  } else if (d.type === 'vues') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'construire', temoins: true }); chantier(true); el.verifier.hidden = false; voulu = vues(h); peindreVues();
    if (d.nombre === 'min') consigne('Construis cette maison avec le moins de cubes possible.', 'Construis une maison qui donne ces trois vues, avec le moins de cubes possible !');
    else if (d.nombre === 'max') consigne('Construis cette maison avec le plus de cubes possible.', 'Construis une maison qui donne ces trois vues, avec le plus de cubes possible !');
    else consigne('Construis la maison qui donne ces trois vues.', 'Construis la maison qui donne ces trois vues : de face, de côté, et de dessus. L’architecte la regarde de face, son aide la regarde de côté.');
  } else if (d.type === 'ombre') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'toucher' }); pose(); monde.montrerMur(d.lampe); monde.mode('toucher');
    el.contenu.innerHTML = `<div class="grille trois">${d.choix.map((c, k) => `<button type="button" class="rep" data-k="${k}" aria-label="Ombre ${k + 1}">${dessinOmbre(c, p.hmax)}</button>`).join('')}</div>`;
    consigne('La lampe éclaire la construction. Quelle ombre voit-on sur le mur ?');
  } else if (d.type === 'patron') {
    monde.preparer({ W: d.patrons.length === 2 ? 7 : 9, D: 5, grille: false, mode: 'toucher' }); monde.montrerPatrons(d.patrons.map((q, k) => ({ pli: plier(q), coul: [2, 3, 5][k] })));
    el.contenu.innerHTML = picto('patron', 'doigt'); consigne('Quel patron se plie en cube ? Touche un patron pour le plier.');
  } else if (d.type === 'code') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'construire', temoins: true }); chantier(true); el.verifier.hidden = false; el.contenu.innerHTML = dessinPlan(h);
    consigne('Construis ce plan : chaque nombre dit la hauteur de la tour.', 'Voici le plan, vu de dessus. Chaque nombre dit combien de cubes il y a dans la tour. L’architecte se tient du côté face : c’est le bas du plan.');
  } else if (d.type === 'boite' || d.type === 'manque') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'toucher' }); pose(d.type === 'boite' ? { coul: 1 } : {}); monde.montrerBoite(); monde.mode('toucher'); el.contenu.innerHTML = boutons(d.choix);
    if (d.type === 'boite') consigne('Combien de cubes faut-il en tout pour remplir la boîte ?', 'Combien de cubes faut-il en tout pour remplir la boîte bleue ? Les cubes déjà posés comptent aussi.');
    else consigne(`Combien de cubes manque-t-il pour finir le grand cube de ${d.cote} × ${d.cote} × ${d.cote} ?`, `Combien de cubes manque-t-il pour finir le grand cube ? Il a ${d.cote} cubes de long, ${d.cote} de large et ${d.cote} de haut.`);
  } else if (d.type === 'peint') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, mode: 'toucher' }); for (let z = 0; z < d.cote; z++) for (let x = 0; x < d.cote; x++) for (let y = 0; y < d.cote; y++) monde.poser(x, z, { coul: 0, sansAnim: true, sansHistoire: true }); monde.mode('toucher'); el.contenu.innerHTML = boutons(d.choix);
    const q = d.faces ? `ont exactement ${d.faces} face${d.faces > 1 ? 's' : ''} rouge${d.faces > 1 ? 's' : ''}` : 'n’ont aucune face rouge';
    consigne(`On peint ce cube en rouge, dessous aussi, puis on le démonte. Combien de petits cubes ${q} ?`);
  } else if (d.type === 'de') {
    const q = plier(d.patron), l = Math.max(...q.carres.map(c => c[0])) + 1; monde.preparer({ W: l, D: 4, hmax: 2, grille: false, mode: 'regarder' }); monde.montrerPatrons([{ pli: q, coul: 2, signes: d.signes.map(s => SIGNE[s]) }]);
    el.contenu.innerHTML = `<div class="grille">${d.choix.map((s, k) => `<button type="button" class="rep" data-k="${k}" aria-label="${SIGNES[s].nom}">${dessinSigne(s)}</button>`).join('')}</div>`;
    consigne(`On plie ce patron pour faire un dé. Quel signe sera sur la face opposée à celle ${SIGNES[d.cible].face} ?`);
  } else if (d.type === 'miroir') {
    monde.preparer({ W: p.W, D: p.D, hmax: p.hmax, libreDepuis: p.libreDepuis, mode: 'construire' });
    h.forEach((r, z) => r.forEach((n, x) => { for (let y = 0; y < n; y++) monde.poser(x, z, { fixe: true, sansAnim: true }); }));
    monde.montrerMiroir(); chantier(true); el.verifier.hidden = false; el.contenu.innerHTML = picto('miroir');
    consigne('Construis le reflet des cubes blancs, de l’autre côté du miroir.');
  }
  requestAnimationFrame(cadre);
}
function boutons(choix) { return `<div class="grille">${choix.map((n, k) => `<button type="button" class="rep" data-k="${k}" aria-label="${n}">${n}${n <= 6 && age < 9 ? `<span class="points">${'<i></i>'.repeat(n)}</span>` : ''}</button>`).join('')}</div>`; }
function peindreVues(fait) {
  const p = plateau(defi) || {}, hm = libre ? 6 : p.hmax, v = voulu;
  const carte = (s, nom) => `<div class="vue ${s}"><b>${nom}</b>${dessinVue(s, v[s], fait ? fait[s] : null, hm)}</div>`;
  el.contenu.innerHTML = `<div class="vues">${carte('face', 'de face')}${carte('cote', 'de côté')}${carte('dessus', 'de dessus')}</div>` + (defi.nombre ? `<p class="compteur">Tes cubes : <b>${total(monde.hauteurs())}</b></p>` : '') +
    (fait && JSON.stringify(fait) !== JSON.stringify(v) ? '<p class="legende"><i style="background:#fff;outline:2px dashed #2f9e6e"></i>il manque un cube &nbsp; <i style="background:#ffd2cd;outline:2px solid #e2483c"></i>cube en trop</p>' : '');
}

/* ───────── le chantier libre ───────── */
function ouvrirLibre() {
  tour++; libre = true; defi = { type: 'libre' }; gagne = false; ecran('jeu'); el.num.textContent = 'Chantier libre'; el.verifier.hidden = true; el.suivant.hidden = true; aide('');
  monde.preparer({ W: 6, D: 6, hmax: 6, mode: 'construire', temoins: true }); chantier(true);
  try { if (garde.libre) garde.libre.slice(0, 6).forEach((r, z) => r.slice(0, 6).forEach((pile, x) => pile.slice(0, 6).forEach(c => monde.poser(x, z, { coul: (c | 0) % 6, sansAnim: true, sansHistoire: true })))); } catch (e) { garde.libre = null; }
  consigne('Construis ce que tu veux ! Tes trois vues se dessinent ici.', 'Chantier libre : construis ce que tu veux !'); vuesLibres(); requestAnimationFrame(cadre);
}
function vuesLibres() { voulu = vues(monde.hauteurs()); peindreVues(); }

/* ───────── réussir, se tromper ───────── */
function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* une voix en panne ne doit rien casser */ }
}
const BRAVOS = ['Bravo !', 'Super !', 'Magnifique !', 'Formidable !', 'Parfait !'];

const APPUIE = () => (garde.faits[age].length >= DEFIS[age].length ? 'Touche la flèche pour voir ta ville !' : 'Touche la flèche pour continuer.');   // à 4 ans on ne lit pas « Suivant »
function reussi(mot, x, delai) {
  if (gagne) return; gagne = true; monde.gele = true; const d = defi, premiere = !garde.faits[age].includes(d.id);
  avis(!essais); son('bravo'); monde.fete(x || 0); monde.effacerDifference(); chantier(false); monde.mode('regarder'); el.verifier.hidden = true;
  const b = (mot || BRAVOS[(rang + age) % BRAVOS.length]) + ' ' + fait(d); aide(b, true);
  if (premiere) { garde.faits[age].push(d.id); sauver(); }
  dire(b + (age === 4 ? ' ' + APPUIE() : ''));
  peindreProgres();
  const construit = ['copie', 'vues', 'miroir', 'code'].includes(d.type) ? monde.hauteurs() : batiment(d), jeton = tour, place = parcelle(age, rang);
  setTimeout(() => {
    if (jeton !== tour) { if (document.body.dataset.ecran === 'jeu') monde.batiment(place, construit); return; }   // l'enfant est déjà ailleurs : le bâtiment se pose sans bruit
    monde.batiment(parcelle(age, rang), construit, SUR_PLATEAU.includes(d.type) ? { x: 0 } : null);
    if (!SUR_PLATEAU.includes(d.type)) son('batiment');
    el.suivant.hidden = false; el.suivant.querySelector('span').textContent = garde.faits[age].length >= DEFIS[age].length ? 'Voir ma ville' : 'Suivant'; requestAnimationFrame(cadre);
  }, calme ? 300 : (delai || (d.type === 'ombre' || d.type === 'caches' ? 2600 : 1300)));
}
function rate(mot, vide) { if (!vide) avis(false); essais++; son('oups'); aide(mot); dire(mot); }

function controler() {
  if (gagne || libre || !defi) return; const d = defi, h = monde.hauteurs(), r = verifier(d, h);
  if (r.ok) { if (d.type === 'vues' && aideVues) peindreVues(vues(h)); reussi(); return; }   // plus de croix ni de pointillés sur une maison juste
  if (d.type === 'vues' && r.memes) {       // les vues sont bonnes, pas le nombre de cubes
    peindreVues(r.fait); rate(d.nombre === 'min' ? `Les trois vues sont bonnes ! Mais on peut le faire avec ${r.reste > 1 ? r.reste + ' cubes de moins' : 'un cube de moins'}.` + (essais ? ' Cherche une tour haute qui sert de face et de côté à la fois.' : '')
      : `Les trois vues sont bonnes ! Mais on peut encore ajouter ${r.reste > 1 ? r.reste + ' cubes' : 'un cube'} sans rien changer aux vues.`); requestAnimationFrame(cadre); return;
  }
  if (d.type === 'vues') { aideVues = true; peindreVues(r.fait); rate(total(h) ? 'Presque ! Pointillés verts : il manque un cube. Croix rouge : un cube en trop.' : 'Pose des cubes sur le plateau, puis vérifie.', !total(h)); requestAnimationFrame(cadre); return; }
  if (!essais) {                             // première erreur : dire où chercher ; ensuite seulement, montrer la différence
    const n = total(r.cible), m = total(h), nb = k => (NOMS_NOMBRES[k] || k) + (k > 1 ? ' cubes' : ' cube');
    rate(!m ? 'Pose d’abord des cubes : touche une case du plateau.' : d.type === 'code' ? (m !== n ? `Pas encore. Additionne les nombres du plan : ${nb(n)}. Toi, tu en as ${m}.` : 'Le nombre de cubes est bon, mais pas leur place. Le bas du plan est du côté FACE.') : d.type === 'miroir' ? 'Pas encore. Un cube collé au miroir a son reflet collé au miroir.'
      : m !== n ? `Pas encore. Le modèle a ${nb(n)}, et toi ${nb(m)}. ${m < n ? 'Ajoutes-en' : 'Enlèves-en avec la gomme'} !` : 'Le nombre de cubes est bon, mais pas leur place. Compare avec le modèle !', !m);
    return;
  }
  monde.difference(r.cible);
  rate('Presque ! Les cubes verts manquent. Ceux qui ont une croix sont en trop.');
}
function apresGeste() {                     // après chaque cube posé ou retiré
  if (libre) { garde.libre = monde.couleurs(); sauver(); vuesLibres(); return; }
  if (!defi || gagne) return;
  if (el.aide.textContent && !el.aide.classList.contains('bravo')) aide('');
  const h = monde.hauteurs();
  if (defi.type === 'vues' && (aideVues || defi.nombre)) peindreVues(aideVues ? vues(h) : null);
  if (age === 4 && defi.type === 'copie' && verifier(defi, h).ok) setTimeout(() => { if (!gagne && verifier(defi, monde.hauteurs()).ok) reussi(); }, 450);
}
function repondre(k, bouton) {
  if (gagne || occupe) return; const d = defi, bon = reponse(d);
  if (k === bon) {
    bouton.classList.add('oui');
    if (d.type === 'ombre') { monde.revelerOmbre(); monde.regarder(d.lampe === 'cote' ? Math.PI / 2 - 0.35 : 0.35, 0.5); reussi('Oui ! Voilà l’ombre sur le mur.'); }
    else if (d.type === 'caches') { clearTimeout(minuterie); monde.eclater(1); reussi(`Oui, ${d.choix[k]} cubes ! Regarde, je les écarte.`); }
    else if (d.type === 'boite' || d.type === 'manque') { monde.effacerDifference(); reussi(`Oui, ${d.choix[k]} cubes !`, 0, calme ? 600 : monde.remplir(d.type === 'boite' ? 1 : 2) * 1000 + 900); if (calme) monde.remplir(2); }
    else if (d.type === 'peint') { clearTimeout(minuterie); monde.eclater(1); monde.trier((x, y, z) => facesPeintes(d.cote, x, y, z) === d.faces); reussi(`Oui, ${d.choix[k]} cubes !`, 0, 3600); }
    else if (d.type === 'de') { occupe = true; const jeton = tour, S1 = SIGNES[d.choix[k]].nom; monde.plier(0, 1).then(() => { if (jeton !== tour) return; occupe = false; monde.dorer(0, [d.cible, d.choix[k]].map(s => d.signes.indexOf(s))); monde.tournerPatron(0); reussi(`Oui, ${S1} !`, 0, 2200); }); }
    else reussi(`Oui, ${NOMS_NOMBRES[d.choix[k]] || d.choix[k]} cubes !`);
    return;
  }
  bouton.classList.add('non'); bouton.disabled = true;
  if (d.type === 'boite') { const [L, l, H] = d.boite; rate(essais ? `Une couche a ${L} × ${l} = ${L * l} cubes. Et il y a ${H} couches !` : `Pas tout à fait. La boîte a ${L} cubes de long, ${l} de large et ${H} de haut. Combien de cubes dans une seule couche ?`); return; }
  if (d.type === 'manque') { rate(essais ? `Le grand cube a ${d.cote ** 3} petits cubes. Combien sont déjà là ?` : 'Pas tout à fait. Regarde en vert les places vides, et fais tourner le plateau.'); monde.difference(lire(d.plan).map(r => r.map(() => d.cote))); return; }
  if (d.type === 'peint') {
    const jeton = tour; monde.eclater(1); if (essais) monde.trier((x, y, z) => facesPeintes(d.cote, x, y, z) === d.faces);
    rate(essais ? 'Je garde en jaune ceux qu’il faut compter. Fais tourner le plateau !' : ['Pas tout à fait. Les cubes sans peinture ne touchent aucun bord : ils sont tout au milieu.', 'Pas tout à fait. Cherche au milieu de chaque face.', 'Pas tout à fait. Un coin a 3 faces peintes. Cherche plutôt le long des arêtes, entre les coins.', 'Pas tout à fait. Cherche les coins.'][d.faces]);
    clearTimeout(minuterie); if (essais < 2) minuterie = setTimeout(() => { if (jeton === tour && !gagne) monde.eclater(0); }, 6000); return;
  }
  if (d.type === 'de') {                    // le patron se plie sous ses yeux, se tourne, puis se rouvre
    const jeton = tour; occupe = true; rate('Pas tout à fait. Regarde bien le patron se plier !');
    monde.plier(0, 1).then(() => { if (jeton !== tour) return; monde.tournerPatron(0); setTimeout(() => { if (jeton === tour) monde.plier(0, 0).then(() => { if (jeton !== tour) return; occupe = false; if (!gagne) { const m = 'Dans une ligne de carrés, deux faces opposées sont séparées par un seul carré.'; aide(m); dire(m); } }); }, calme ? 1200 : 2400); }); return;
  }
  if (d.type === 'compte') { monde.cubes().forEach(c => monde.marquer(c, 0)); compte = 0; rate('Pas tout à fait. Touche chaque cube, un par un, pour les compter.'); }
  else if (d.type === 'caches') {            // les cubes restent écartés un moment ; l'enfant peut répondre tout de suite s'il a compté
    const jeton = tour; monde.eclater(1); rate('Pas tout à fait. Regarde : j’écarte les cubes pour montrer ceux qui étaient cachés. Compte encore !');
    clearTimeout(minuterie); minuterie = setTimeout(() => { if (jeton === tour && !gagne) monde.eclater(0); }, 6000);
  } else if (d.type === 'ombre') { monde.regarder(d.lampe === 'cote' ? Math.PI / 2 : 0, 0.43); rate('Pas tout à fait. Regarde la construction depuis la lampe : l’ombre a la même forme.'); }
}
function toucher(u, objet) {
  if (gagne || occupe || !defi) return; const d = defi;
  if (d.type === 'compte' && u.touchable) {
    if (objet.userData.marque) { monde.marquer(objet, objet.userData.numero); return; }
    compte++; objet.userData.numero = compte; monde.marquer(objet, compte); son('compte', compte); dire(NOMS_NOMBRES[compte] || String(compte)); return;
  }
  if (u.choix === undefined) return;
  if (d.type === 'solide' || d.type === 'objet') {
    const forme = d.type === 'solide' ? u.nom : OBJETS[u.nom].solide;
    const Nom = d.type === 'objet' ? OBJETS[u.nom].nom[0].toUpperCase() + OBJETS[u.nom].nom.slice(1) : '';
    if (u.choix === reponse(d)) { monde.sauter(objet); reussi(d.type === 'solide' ? `Oui, c’est ${SOLIDES[forme].nom} !` : `Oui ! ${Nom} a la forme d’${SOLIDES[forme].un}.`, objet.position.x); }
    else { monde.secouer(objet); monde.revelerForme(objet, forme); rate(d.type === 'solide' ? `Ça, c’est ${SOLIDES[forme].un}. Cherche ${SOLIDES[d.cible].nom} !` : `${Nom} ressemble à ${SOLIDES[forme].un}. Cherche l’objet qui a la forme ${SOLIDES[d.cible].de} !`); }
  } else if (d.type === 'patron') {
    const jeton = tour; occupe = true; const pli = plier(d.patrons[u.choix]); son('clic');
    monde.plier(u.choix, 1).then(() => {
      if (jeton !== tour) return;
      if (pli.valide) { occupe = false; monde.tournerPatron(u.choix); reussi('Oui ! Ce patron se referme en cube.', objet.position.x); return; }
      monde.montrerDoublons(u.choix); rate('Ce patron ne ferme pas le cube : des carrés se recouvrent, et il reste un trou. Essaie un autre patron !');
      setTimeout(() => { if (jeton === tour) monde.plier(u.choix, 0).then(() => { if (jeton === tour) occupe = false; }); }, calme ? 1500 : 2200);
    });
  }
}

/* ───────── la fin d'une série ───────── */
function fin(nouvelle) {
  tour++; libre = false; ecran('fin'); ville(); monde.preparer({ W: 3, D: 3, mode: 'regarder' });
  $('#motFinal').textContent = 'Dix bâtiments de plus sur ton île. Bravo, l’architecte\u00a0!';
  const lien = $('#paquet'); lien.hidden = true; derniereConsigne = 'Ta ville est construite ! Pour rejouer, touche le premier bouton.'; if (!nouvelle) dire(derniereConsigne);
  if (nouvelle) {
    son('fanfare'); monde.fete(0); 
    // un paquet de Cartes des sciences par série terminée ; la raison est unique : revoir cet écran n'en redonne pas
    let adresse = ''; try { adresse = window.Paquet ? window.Paquet.donner(age === 4 ? '4' : '7', `cubes-architecte-${age}-serie-${garde.series[age] || 0}`) : ''; } catch (e) { adresse = ''; }
    if (adresse) { lien.href = adresse; lien.hidden = false; }
    derniereConsigne = 'Bravo ! Ta ville est construite ! ' + (adresse ? 'Touche le gros bouton pour ouvrir ton paquet de cartes.' : 'Pour rejouer, touche le premier bouton.'); dire(derniereConsigne);
  }
}

/* ───────── les boutons ───────── */
if (monde) {
  monde.sur.son = son;
  const changer = pas => { son('clic'); taire(); commencer(SERIES[Math.max(0, Math.min(2, SERIES.indexOf(age) + pas))]); };
  $$('.plusFacile').forEach(b => b.addEventListener('click', () => changer(-1))); $$('.plusDifficile').forEach(b => b.addEventListener('click', () => changer(1)));
  monde.sur.change = apresGeste;
  monde.sur.touche = toucher;
  monde.sur.plein = () => { const m = 'Cette tour est assez haute !'; if (!gagne && el.aide.textContent !== typo(m)) { aide(m); dire(m); } };   // dit une seule fois, pas à chaque appui
  monde.sur.geste = audio;
  // la carte graphique a repris sa mémoire : si elle ne la rend pas vite, on propose de réveiller le jeu (rien n'est perdu, tout est gardé)
  let sommeil = 0;
  monde.sur.perdu = () => { clearTimeout(sommeil); sommeil = setTimeout(() => { $('#endormi').hidden = false; dire('Le chantier s’est endormi. Touche le gros bouton pour le réveiller !'); }, 2500); };
  monde.sur.retrouve = () => { clearTimeout(sommeil); $('#endormi').hidden = true; };
  $('#reveiller').addEventListener('click', () => location.reload());
  $$('.age').forEach(b => b.addEventListener('click', () => { audio(); son('clic'); apresAppui(b, () => commencer(serieDe(+b.dataset.age)), garde.son); }));
  $('#libre').addEventListener('click', () => { audio(); son('clic'); ouvrirLibre(); });
  $('#maison').addEventListener('click', () => { son('clic'); accueil(); dire(ACCUEIL); });
  $('#changer').addEventListener('click', () => { son('clic'); accueil(); dire(ACCUEIL); });
  $('#rejouer').addEventListener('click', () => { son('clic'); garde.faits[age] = []; garde.series[age] = (garde.series[age] || 0) + 1; sauver(); ville(); commencer(age); });
  $('#son').addEventListener('click', e => {
    garde.son = !garde.son; sauver(); e.currentTarget.setAttribute('aria-pressed', String(!garde.son)); e.currentTarget.setAttribute('aria-label', garde.son ? 'Couper le son' : 'Remettre le son');
    if (!garde.son) taire(); else { audio(); son('clic'); }
  });
  $('#son').setAttribute('aria-pressed', String(!garde.son));
  $('#redire').addEventListener('click', () => { audio(); dire(gagne ? el.aide.textContent + (age === 4 ? ' ' + APPUIE() : '') : derniereConsigne + (el.aide.textContent ? ' ' + el.aide.textContent : '')); });   // après une erreur : la consigne, puis l'aide
  $('#reecouter').addEventListener('click', () => { audio(); dire(derniereConsigne); });
  el.verifier.addEventListener('click', () => { audio(); controler(); });
  el.suivant.addEventListener('click', () => {
    if (!gagne || el.suivant.hidden) return;      // un double appui ne saute pas un défi
    son('clic'); const reste = DEFIS[age].findIndex((d, i) => i > rang && !garde.faits[age].includes(d.id)), autre = DEFIS[age].findIndex(d => !garde.faits[age].includes(d.id));
    if (autre < 0) fin(true); else lancer(reste >= 0 ? reste : autre);
  });
  el.progres.addEventListener('click', e => { const b = e.target.closest('button'); if (b) { son('clic'); lancer(+b.dataset.rang); } });
  el.contenu.addEventListener('click', e => { const b = e.target.closest('.rep'); if (b && !b.disabled) { audio(); repondre(+b.dataset.k, b); } });
  $('#gauche').addEventListener('click', () => monde.tourner(-1));
  $('#droite').addEventListener('click', () => monde.tourner(1));
  $('#annuler').addEventListener('click', () => { if (monde.annuler()) apresGeste(); });
  $('#gomme').addEventListener('click', e => { const v = e.currentTarget.getAttribute('aria-pressed') !== 'true'; e.currentTarget.setAttribute('aria-pressed', String(v)); monde.gomme(v); son('clic'); });
  $('#effacer').addEventListener('click', () => { monde.toutEffacer(); son('retire'); apresGeste(); });
  $('#palette').innerHTML = PALETTE.map((c, i) => `<button type="button" style="--c:${c}" data-c="${i}" aria-label="${['Rouge', 'Jaune', 'Bleu', 'Vert', 'Rose', 'Violet'][i]}" aria-pressed="${i === 0}"></button>`).join('');
  $('#palette').addEventListener('click', e => {
    const b = e.target.closest('button'); if (!b) return; $$('#palette button').forEach(x => x.setAttribute('aria-pressed', String(x === b)));
    monde.couleur(+b.dataset.c); $('#gomme').setAttribute('aria-pressed', 'false'); monde.gomme(false); son('clic');
  });
  window.addEventListener('keydown', e => {
    if (document.body.dataset.ecran !== 'jeu') return;
    if (e.key === 'ArrowLeft') monde.tourner(-1); else if (e.key === 'ArrowRight') monde.tourner(1);
    else if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === 'z') { if (monde.annuler()) apresGeste(); }
  });
  window.addEventListener('pagehide', () => { taire(); });
  document.addEventListener('visibilitychange', () => { if (document.hidden) { taire(); if (ctx && ctx.state === 'running') ctx.suspend(); } });
  window.__cubes = { monde, etat: () => ({ age, rang, defi, gagne, libre, essais, occupe, garde }), aller: (a, i) => { age = a; libre = false; ecran('jeu'); lancer(i); } };   // pour les essais automatiques
  monde.charger().then(() => { if (document.body.dataset.ecran === 'titre') accueil(); else ville(); });
  accueil();
}
