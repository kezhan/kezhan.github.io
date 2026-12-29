/* La grande plongée : les règles du jeu, l'interface, la voix et les sons.
 *
 * Trois séries : huit missions pour les deux premières (donnees.js), dix pour la difficile (donnees9.js), qui s'ouvre selon le niveau. On pilote en touchant l'eau ; on photographie un
 * animal en le touchant : le sous-marin s'approche, clic, la photo va dans le carnet de bord.
 * Une erreur ne coûte rien : elle fait venir une aide (un conseil dit à voix haute, puis la flèche).
 * Rien n'est envoyé nulle part : le carnet et le réglage du son restent dans ce navigateur.
 */
import { creerMonde, webglPossible } from './monde.js';
import { M9 } from './donnees9.js';
import { apresAppui } from './chargeur.js';
import { ANIMAUX, MISSIONS, ZONES, animal, profondeur, temperature, zoneDe } from './donnees.js';

const $ = id => document.getElementById(id);
const calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
const CLE = 'jeu-3d-ocean';

/* ---- la typographie française : pas de « ! » tout seul en début de ligne, « 1 000 » et non « 1000 » ---- */
const FINE = '\u202f', INSEC = '\u00a0';
function fr(t) {
  return String(t)
    .replace(/(\d)(?=(\d{3})+(?!\d))/g, '$1' + FINE)                                  // 4000 -> 4 000
    .replace(/ ([!?;])/g, FINE + '$1').replace(/ :/g, INSEC + ':')                     // espaces insécables avant ! ? ; :
    .replace(/(\d) (m|mètres?|centimètres|degrés|°C|ans|photos?)(?![a-zà-ÿ])/g, '$1' + INSEC + '$2')   // un nombre ne quitte pas son unité
    .replace(/« /g, '«' + INSEC).replace(/ »/g, INSEC + '»').replace(/ ([·/]) /g, INSEC + '$1 ');
}
MISSIONS[9] = M9;
(function typographier(o) {   // tous les textes de donnees.js, une fois pour toutes
  for (const k in o) { if (typeof o[k] === 'string') { if (!/^(id|type|zone|nage|os|couleur)$/.test(k)) o[k] = fr(o[k]); } else if (o[k] && typeof o[k] === 'object') typographier(o[k]); }
})([ANIMAUX, MISSIONS, ZONES]);

/* ---- ce qui est gardé dans le navigateur ---- */
/* {photos: {tortue: {img, prof}, …}, muet, partie: {4: n, 7: n}} — partie : le numéro de la mission où l'on s'est arrêté
 * (ajouté après coup : une sauvegarde sans « partie » est lue telle quelle, et l'on commence à la mission 1). */
let garde = {photos: {}, muet: false, partie: {}};
try { garde = Object.assign(garde, JSON.parse(localStorage.getItem(CLE) || '{}')); } catch (e) { /* navigation privée : on joue sans mémoire */ }
if (!garde.photos || typeof garde.photos !== 'object') garde.photos = {};
if (!garde.partie || typeof garde.partie !== 'object') garde.partie = {};
if (!garde.finies || typeof garde.finies !== 'object') garde.finies = {};      // par série, le plus grand nombre de missions réussies ; « Rejouer » ne l'efface pas
function sauver() { try { localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } }

/* ---- l'état ---- */
let monde = null, portraits = {};
let age = null, iMission = 0, mission = null, etape = '', ecran = 'charge';
let bloque = false;            // une fenêtre est ouverte : le sous-marin attend
let aideActive = false, erreurs = 0, tMission = 0, tStable = 0, tTrop = 0, tNoir = 0;
let libre = false;             // exploration sans mission, après la fin
const zonesVues = {};
let zoneActuelle = 'lumiere';

/* la série de l'enfant : deux portes, trois séries ; la seconde ouvre la difficile quand le niveau (joueurs.js) le permet ou que la série 7 est finie */
const JR = window.Joueurs, SERIES = [4, 7, 9];
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || garde.finies[7] >= MISSIONS[7].length || (cran() >= 8.2 && (garde.finies[9] || garde.partie[9]))) ? 9 : p;
let faute = false;            // un seul avis par mission : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
function avis(juste) {
  if (juste ? faute : faute || !(faute = true)) return;
  if (!mission || libre || iMission < (garde.finies[age] | 0)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) { /* le jeu continue sans niveau */ }
}
function reussie() { garde.finies[age] = Math.max(garde.finies[age] | 0, iMission + 1); }

const minuteries = [];
const plusTard = (f, ms) => { const id = setTimeout(f, ms); minuteries.push(id); return id; };

/* ---- les sons (Web Audio, fabriqués ici : aucun fichier) ---- */
let ctx = null, sortie = null, moteur = null, fond = null;
function audio() {
  if (garde.muet) return null;
  if (!ctx) {
    const A = window.AudioContext || window.webkitAudioContext;
    if (!A) return null;
    try { ctx = new A(); } catch (e) { return null; }
    sortie = ctx.createGain(); sortie.gain.value = 0.9; sortie.connect(ctx.destination);
    // le grondement doux de la mer : du bruit filtré
    const n = ctx.sampleRate * 2, tampon = ctx.createBuffer(1, n, ctx.sampleRate), d = tampon.getChannelData(0);
    let b = 0;
    for (let i = 0; i < n; i++) { b = (b + 0.02 * (Math.random() * 2 - 1)) / 1.02; d[i] = b * 3.5; }
    const src = ctx.createBufferSource(); src.buffer = tampon; src.loop = true;
    const f = ctx.createBiquadFilter(); f.type = 'lowpass'; f.frequency.value = 420;
    fond = ctx.createGain(); fond.gain.value = 0.0;
    src.connect(f); f.connect(fond); fond.connect(sortie); src.start();
    // le ronron du moteur
    const o = ctx.createOscillator(); o.type = 'sawtooth'; o.frequency.value = 58;
    const fm = ctx.createBiquadFilter(); fm.type = 'lowpass'; fm.frequency.value = 180;
    moteur = ctx.createGain(); moteur.gain.value = 0;
    o.connect(fm); fm.connect(moteur); moteur.connect(sortie); o.start();
    moteur.osc = o;
  }
  if (ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function note(freq, debut, duree, vol = 0.12, type = 'sine', glisse = 0) {
  const c = audio(); if (!c) return;
  const t = c.currentTime + debut, o = c.createOscillator(), g = c.createGain();
  o.type = type; o.frequency.setValueAtTime(freq, t);
  if (glisse) o.frequency.exponentialRampToValueAtTime(freq * glisse, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
}
function souffle(debut, duree, vol, freq) {
  const c = audio(); if (!c) return;
  const n = Math.floor(c.sampleRate * duree), tampon = c.createBuffer(1, n, c.sampleRate), d = tampon.getChannelData(0);
  for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
  const s = c.createBufferSource(); s.buffer = tampon;
  const f = c.createBiquadFilter(); f.type = 'bandpass'; f.frequency.value = freq;
  const g = c.createGain(); g.gain.value = vol;
  s.connect(f); f.connect(g); g.connect(sortie); s.start(c.currentTime + debut);
}
const sons = {
  sonar() { note(880, 0, 0.9, 0.09, 'sine', 0.985); note(880, 0.32, 0.7, 0.03, 'sine', 0.985); },
  clic() { souffle(0, 0.06, 0.5, 3200); souffle(0.09, 0.09, 0.4, 1800); },
  bravo() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * 0.11, 0.42, 0.11, 'triangle')); },
  fete() { [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.13, 0.5, 0.11, 'triangle')); },
  oups() { note(392, 0, 0.22, 0.08, 'sine'); note(330, 0.16, 0.3, 0.08, 'sine'); },
  bulle() { note(300 + Math.random() * 200, 0, 0.14, 0.05, 'sine', 2.4); },
  touche() { note(660, 0, 0.08, 0.04, 'sine', 1.3); },
  phare() { note(220, 0, 0.12, 0.06, 'square', 2); }
};

/* ---- la voix ---- */
let voix = null, derniereParole = '';
function choisirVoix() {
  if (!window.speechSynthesis) return;
  const l = window.Langues && Langues.active ? Langues.langue : 'fr', v = speechSynthesis.getVoices().filter(x => x.lang.slice(0, 2).toLowerCase() === l);
  voix = v.find(x => /fr[-_]FR/i.test(x.lang) && x.localService) || v.find(x => /fr[-_]FR/i.test(x.lang)) || v[0] || null;
}
const puisContinue = () => age === 4 ? ' Touche le bouton pour continuer.' : '';   // le bouton « Continuer » ne se lit pas à 4 ans
function dire(texte, coupe = true) {
  derniereParole = texte;
  if (garde.muet || !window.speechSynthesis || !texte) return;
  try {
    if (coupe) speechSynthesis.cancel();
    // pour la voix : « 4 000 » redevient « 4000 », les espaces insécables de simples espaces, « m » se dit « mètres »
    const u = new SpeechSynthesisUtterance(texte.replace(/(\d)\u202f(?=\d)/g, '$1').replace(/[\u202f\u00a0]/g, ' ').replace(/ m(?![\wÀ-ÿ’])/g, ' mètres'));
    u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; u.pitch = 1.05;
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : le texte reste écrit */ }
}
function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
/* iPhone et iPad ne laissent parler la page que si la première phrase part d'un geste : on en dit une vide dans le clic */
let voixAmorcee = false;
function amorcerVoix() {
  if (voixAmorcee || garde.muet || !window.speechSynthesis) return;
  voixAmorcee = true;
  try { const u = new SpeechSynthesisUtterance(' '); u.volume = 0; u.lang = 'fr-FR'; speechSynthesis.speak(u); } catch (e) { /* tant pis */ }
}

/* ---- écrans ---- */
function montrer(nom) {
  ecran = nom;
  document.body.setAttribute('data-ecran', nom); if (nom === 'accueil') portes(); $('ici').hidden = $('suivante').hidden = true;
  ['charge', 'sansgl', 'accueil', 'final'].forEach(n => { $(n).hidden = n !== nom; });
  $('hud').hidden = nom !== 'jeu';
  $('maison').hidden = !(nom === 'jeu' || nom === 'final');
  if (nom !== 'jeu') { $('photo').hidden = true; $('quiz').hidden = true; $('carnet').hidden = true; bloque = false; cacherAide(); $('zone').classList.remove('montre', 'fixe'); }
}
function toutArreter() { minuteries.forEach(clearTimeout); minuteries.length = 0; taire(); bloque = false; if (monde) monde.arreter(); }

function metres(m) { return m < 1000 ? Math.round(m) : Math.round(m / 10) * 10; }
function ecrireMetres(m) { return fr(metres(m) + ' m'); }

/* ---- les missions ---- */
function lancerMission() {
  mission = MISSIONS[age][iMission];
  etape = mission.sous ? 'descendre' : 'chercher';
  aideActive = false; erreurs = 0; faute = false; mesure = null;
  $('ici').hidden = mission.type !== 'calcul'; tMission = 0; tStable = 0; tTrop = 0;
  $('mNum').textContent = fr('Mission ' + (iMission + 1) + ' / ' + MISSIONS[age].length + (mission.zone ? ' · ' + ZONES.find(z => z.id === mission.zone).nom : ''));
  $('mTexte').textContent = mission.texte;
  const im = $('mPhoto'), pic = $('mPicto');
  if (mission.type === 'photo' && (age === 4 || age === 7 && iMission === 7)) { im.src = portraits[mission.cible[0]]; im.hidden = false; pic.hidden = true; }
  else { im.hidden = true; pic.hidden = false; pic.textContent = mission.picto ? fr(mission.picto) : mission.type === 'profondeur' ? fr('100 m') : mission.sous ? ecrireMetres(mission.sous) : '?'; pic.classList.toggle('long', pic.textContent.length > 6); }
  const carte = $('mission'); carte.classList.remove('neuve'); void carte.offsetWidth; carte.classList.add('neuve');
  cacherAide();
  $('jauge').classList.toggle('regarde', mission.type === 'profondeur' || mission.type === 'calcul');
  $('thermo').classList.remove('regarde');
  sons.sonar();
  dire(mission.dit);
}
function missionSuivante() {
  avis(true); reussie();                    // le niveau d'abord, la sauvegarde ensuite
  iMission++;
  if (iMission >= MISSIONS[age].length) { finir(); return; }
  garde.partie[age] = iMission; sauver();   // si on recharge ou si on repasse par l'accueil, on reprendra ici
  lancerMission();
}
function montrerAide(texte, parle = true) {
  const a = $('aide'); a.textContent = fr(texte); a.hidden = false;
  if (parle) dire(texte);
  clearTimeout(montrerAide.id); montrerAide.id = plusTard(() => { a.hidden = true; }, 9000);
}
function cacherAide() { $('aide').hidden = true; clearTimeout(montrerAide.id); }
function demanderAide() {
  if (!mission || libre) { montrerAide('Touche l’eau pour avancer. Touche un animal pour le photographier.'); return; }
  if (mission.type !== 'calcul' || $('aide').textContent === fr(mission.aide)) aideActive = true;      // un calcul : d'abord la méthode, la flèche si l'on redemande
  $('bAide').classList.remove('appelle');
  montrerAide(mission.aide);
}

/* cible la plus proche parmi les animaux qui conviennent */
function cibleProche() {
  if (!mission || mission.type !== 'photo') return null;
  let mieux = null, d = Infinity;
  for (const a of monde.animaux) {
    if (!mission.cible.includes(a.id)) continue;
    const e = Math.hypot(a.pos.x - monde.sub.x, a.pos.y - monde.sub.y);
    if (e < d) { d = e; mieux = a; }
  }
  return mieux;
}

/* ---- la photo ---- */
function prendrePhoto(a) {
  bloque = true; monde.arreter();
  const url = monde.photo(a);
  sons.clic();
  const ec = $('eclair'); ec.classList.remove('clic'); void ec.offsetWidth; if (!calme) ec.classList.add('clic');
  const prof = profondeur(a.pos.y), nouveau = !garde.photos[a.id];
  garde.photos[a.id] = {img: url, prof: Math.round(prof)};
  sauver(); majCompte(nouveau);
  const d = a.def, fait = age === 4 ? d.fait4 : d.fait7;
  let sur = fr('Clic ! Dans le carnet !'), conseil = '', bon = false, doux = false;
  if (mission && !libre && mission.type === 'photo') {
    if (mission.cible.includes(a.id)) { bon = true; sur = fr('Bravo ! Dans le carnet !'); }
    else {
      doux = true; erreurs++; aideActive = true; if (erreurs > 1 || age === 9) avis(false);      // une première photo d'un autre animal n'est qu'une rencontre
      sur = fr('Belle photo ! Mais ce n’est pas encore ça…');
      conseil = (mission.autre && mission.autre[a.id]) || fr(age === 4
        ? 'Ça, c’est ' + d.le + ' ! Nous, on cherche ' + animal(mission.cible[0]).le + '. Suis la flèche !'
        : 'Ça, c’est ' + d.le + '. ' + mission.aide);
    }
  }
  $('pImage').src = url; $('pImage').alt = fr('Ta photo : ' + d.nom);
  $('pSur').textContent = sur; $('pSur').classList.toggle('doux', doux);
  $('pNom').textContent = d.nom;
  $('pFait').textContent = doux ? '' : (bon && mission.bravo ? mission.bravo + ' ' : '') + fait;
  $('pFait').hidden = doux;
  $('pInfos').textContent = age !== 4 ? fr('Photographié à ' + ecrireMetres(prof) + ' · Vraie taille : ' + d.taille.charAt(0).toLowerCase() + d.taille.slice(1)) : '';
  $('pInfos').hidden = age === 4 || doux;
  $('pAide').textContent = conseil; $('pAide').hidden = !conseil;
  plusTard(() => {
    $('photo').hidden = false; $('pSuite').focus({preventScroll: true});
    if (bon) { sons.bravo(); dire((mission.bravo ? mission.bravo + ' ' : 'Bravo ! ') + fait + puisContinue()); }
    else if (doux) { sons.oups(); dire(conseil + puisContinue()); }
    else dire(d.nom + '. ' + fait + puisContinue());
  }, calme ? 50 : 320);
  $('pSuite').onclick = () => {
    $('photo').hidden = true; bloque = false; taire();
    if (bon) missionSuivante();
    else if (doux && mission) montrerAide(age === 4 ? 'Suis la flèche !' : mission.aide, false);
  };
}
function majCompte(saute) {
  const n = Object.keys(garde.photos).filter(id => animal(id)).length, c = $('compte');
  c.textContent = n;
  if (saute) { c.classList.remove('plus'); void c.offsetWidth; c.classList.add('plus'); }
}

/* ---- les questions ---- */
function ouvrirQuiz() {
  bloque = true; monde.arreter(); etape = 'question';
  const ouvert = performance.now();      // le doigt touchait l'eau pour descendre : ce toucher-là ne doit pas choisir une réponse
  $('qSur').textContent = 'Tu es à ' + ecrireMetres(Math.max(mission.sous, profondeur(monde.sub.y)));
  $('qSuite').onclick = () => { $('quiz').hidden = true; bloque = false; taire(); $('thermo').classList.remove('regarde'); missionSuivante(); };
  $('quiz').hidden = false;
  if (mission.type === 'chaine') { poserChaine(ouvert); return; }
  if (mission.type === 'sonar') { poserSonar(ouvert); return; }
  poserQuestion(mission, ouvert);
}
let question = null;           // la question affichée : celle de la mission, ou celle que le sonar vient de donner
const melange = l => { const r = l.map(x => [Math.random(), x]).sort((a, b) => a[0] - b[0]).map(x => x[1]); return r.length > 2 && r.every((x, i) => x === l[i]) ? melange(l) : r; };
function preparer(q) { question = q; $('qQuestion').textContent = q.question; $('qQuestion').classList.toggle('longue', q.question.length > 70); $('qChoix').textContent = ''; $('qChoix').className = ''; $('qSonar').setAttribute('hidden', ''); $('quiz').classList.remove('resolu'); $('qAide').hidden = true; $('qSuite').hidden = true; }
function conseil(t) { const a = $('qAide'); a.textContent = t; a.hidden = false; dire(t); }
function trouve(t) { $('quiz').classList.add('resolu'); sons.bravo(); conseil(t + puisContinue()); $('qAide').textContent = t; $('qSuite').hidden = false; $('qSuite').focus({preventScroll: true}); $('qSuite').scrollIntoView({block: 'nearest'}); }
function poserQuestion(mission, ouvert) {
  preparer(mission);
  const boite = $('qChoix');
  if (mission.question.indexOf('température') >= 0) $('thermo').classList.add('regarde');
  (age === 9 ? melange(mission.choix) : mission.choix).forEach(ch => {
    const b = document.createElement('button'); b.type = 'button'; b.textContent = ch.t;
    b.onclick = () => {
      if ($('qSuite').hidden === false || performance.now() - ouvert < 450) return;
      if (ch.ok) {
        b.classList.add('oui');
        [...boite.children].forEach(x => { if (x !== b) x.disabled = true; });
        trouve(mission.bravo);
      } else {
        b.classList.add('non'); b.disabled = true; erreurs++; avis(false); sons.oups(); conseil(ch.aide);
      }
    };
    boite.appendChild(b);
  });
  dire(mission.question + ' ' + mission.choix.map(c => c.t).join(' ? ') + ' ?');   // pour qui ne lit pas encore vite
}

/* ---- la série difficile : des événements à remettre dans l'ordre ---- */
function poserChaine(ouvert) {
  preparer(mission);
  const boite = $('qChoix'), l = mission.cartes; let n = 0; boite.className = 'chaine';
  melange(l).forEach(c => {
    const b = document.createElement('button'), i = document.createElement('i'), s = document.createElement('span'); b.type = 'button'; b.dataset.rang = l.indexOf(c); s.textContent = c.t; b.append(i, s);
    b.onclick = () => {
      if (b.classList.contains('oui') || performance.now() - ouvert < 450) return;
      if (l[n] !== c) { erreurs++; avis(false); sons.oups(); b.classList.remove('faux'); void b.offsetWidth; b.classList.add('faux'); conseil(l[n].aide); return; }
      n++; b.classList.add('oui'); i.textContent = n; $('qAide').hidden = true;
      if (n === l.length) trouve(mission.bravo); else { sons.touche(); dire(c.t); }
    };
    boite.appendChild(b);
  });
  dire(mission.question);
}

/* ---- le sonar : le son descend, rebondit, remonte ; l'enfant le chronomètre pour de vrai, puis calcule ---- */
let mesure = null;             // {duree, temps} : pour les robots d'essai
function poserSonar(ouvert) {
  preparer(mission);
  const la = mission, boite = $('qChoix'), vue = $('qSonar'), onde = $('sOnde'), encore = () => mission === la && !$('quiz').hidden;
  vue.removeAttribute('hidden'); boite.className = 'sonde';
  const duree = la.durees[Math.floor(Math.random() * la.durees.length)]; mesure = {duree, temps: 0};
  const bouton = (t, cl) => { const b = document.createElement('button'); b.type = 'button'; b.className = cl; b.textContent = t; boite.appendChild(b); return b; };
  const placer = t => { const k = t / duree, h = k < 0 || k > 1 ? -1 : k < .5 ? k * 2 : 2 - k * 2; onde.style.opacity = h < 0 ? 0 : 1; onde.setAttribute('transform', 'translate(0 ' + (26 + 92 * Math.max(0, h)).toFixed(1) + ') scale(1 ' + (k > .5 ? -1 : 1) + ')'); };
  const attendre = () => {
    boite.textContent = ''; placer(-1); mesure.temps = 0;
    bouton('Départ', 'depart').onclick = () => {
      if (performance.now() - ouvert < 600) return;      // le doigt pilotait encore le sous-marin
      boite.textContent = ''; $('qAide').hidden = true; taire(); sons.sonar();
      const horloge = document.createElement('output'), b = bouton('L’écho est là !', 'stop'); horloge.textContent = fr('0,0 s'); boite.prepend(horloge);
      const t0 = performance.now(); let pose = 0, echo = false;
      const tic = setInterval(() => {
        if (!encore()) { clearInterval(tic); return; }
        const t = (performance.now() - t0) / 1000; mesure.temps = t; horloge.textContent = fr(t.toFixed(1).replace('.', ',') + ' s'); placer(t);
        if (!echo && t >= duree) { echo = true; vue.classList.add('retour'); sons.sonar(); }
      }, 40);
      // le temps se lit quand le doigt se pose ; on attend qu'il se lève, sinon le même toucher relancerait « Départ »
      b.onpointerdown = () => { pose = pose || performance.now(); };
      b.onclick = () => {
        clearInterval(tic); vue.classList.remove('retour'); const t = ((pose || performance.now()) - t0) / 1000;
        if (t > duree - .3 && t < duree + 1.5) { const q = la.suite(duree); q.question = fr(q.question); q.bravo = fr(q.bravo); q.choix.forEach(c => { c.t = fr(c.t); if (c.aide) c.aide = fr(c.aide); }); sons.touche(); poserQuestion(q, performance.now()); return; }
        erreurs++; avis(false); sons.oups(); attendre(); conseil(t < duree ? la.moins : la.plus);
      };
    };
  };
  attendre(); dire(la.question);
}

/* ---- la série difficile : « C'est ici ! », la profondeur trouvée par le calcul ---- */
function mesurerIci() {
  if (bloque || !mission || libre || mission.type !== 'calcul') return;
  const m = metres(profondeur(monde.sub.y));
  if (m < mission.de || m > mission.a) { erreurs++; avis(false); if (erreurs > 1) aideActive = true; sons.oups(); montrerAide(mission.ici(m)); return; }
  bloque = true; monde.arreter(); sons.bravo(); $('jauge').classList.remove('regarde'); $('ici').hidden = true;
  const panne = mission.panne; mission = Object.assign({}, mission, {panne: false}); if (panne) $('thermo').classList.add('regarde');
  montrerAide(mission.bravo); clearTimeout(montrerAide.id);
  const s = $('suivante'); s.hidden = false; s.onclick = () => { s.hidden = true; bloque = false; cacherAide(); taire(); missionSuivante(); };
}

/* ---- le carnet ---- */
function ouvrirCarnet() {
  bloque = true; monde.arreter();
  const ul = $('cPages'); ul.textContent = '';
  let n = 0;
  ANIMAUX.forEach(a => {
    const p = garde.photos[a.id], li = document.createElement('li'), b = document.createElement('button'), im = document.createElement('img');
    b.type = 'button'; im.alt = '';
    if (p) { im.src = p.img; b.appendChild(im); }
    else { const m = document.createElement('i'); m.textContent = '?'; b.appendChild(m); }
    const nom = document.createElement('span'); nom.textContent = p ? a.nom : 'À découvrir'; b.appendChild(nom);
    if (p) { n++; const s = document.createElement('small'); s.textContent = 'vu à ' + ecrireMetres(+p.prof || 0); b.appendChild(s); }
    else { li.className = 'pasvu'; b.setAttribute('aria-label', 'Animal pas encore photographié'); }
    b.onclick = () => {
      const t = fr(p ? a.nom + '. ' + (age === 4 ? a.fait4 : a.fait7 + ' Vraie taille : ' + a.taille.charAt(0).toLowerCase() + a.taille.slice(1) + '.')
                     : 'Cet animal se cache encore. Continue ta plongée pour le photographier !');
      $('cLecture').textContent = t; dire(t);
    };
    li.appendChild(b); ul.appendChild(li);
  });
  $('cCompte').textContent = n + ' / ' + ANIMAUX.length;
  $('cLecture').textContent = fr(n ? 'Touche une photo pour écouter son histoire.' : 'Ton carnet est vide : touche un animal pour le photographier.');
  paliers(); $('carnet').hidden = false; $('cFermer').focus({preventScroll: true}); if (age === 4) dire($('cLecture').textContent);
}
function fermerCarnet() { $('carnet').hidden = true; bloque = false; taire(); }

/* ---- « Plus facile », « Plus difficile » : dans le carnet et à la fin ---- */
function paliers() {
  document.querySelectorAll('.plusFacile').forEach(b => { b.hidden = age === 4; b.onclick = () => demarrer(SERIES[SERIES.indexOf(age) - 1]); });
  document.querySelectorAll('.plusDifficile').forEach(b => { b.hidden = age === 9; b.onclick = () => demarrer(SERIES[SERIES.indexOf(age) + 1]); });
}
function portes() { document.querySelector('.age[data-age="7"] .quoi').textContent = serieDe(7) === 9 ? 'Je mesure, je calcule, je pilote' : 'Je plonge jusqu’aux abysses'; }

/* ---- début et fin ---- */
function demarrer(a, duDebut) {
  toutArreter(); amorcerVoix();
  age = a; libre = false; mission = null;
  // on reprend là où l'on s'était arrêté (retour à l'accueil, page rechargée) ; « Rejouer » repart de la mission 1
  if (duDebut) { delete garde.partie[age]; sauver(); }
  iMission = Math.min(MISSIONS[age].length - 1, Math.max(0, garde.partie[age] | 0));
  document.body.setAttribute('data-age', String(age)); document.body.dataset.serie = age;
  for (const k in zonesVues) delete zonesVues[k];
  zonesVues.lumiere = true; zoneActuelle = 'lumiere';
  monde.placer(-36, -4); monde.phare(false); majPhare();
  $('photo').hidden = $('quiz').hidden = $('carnet').hidden = true;
  montrer('jeu'); majCompte(false);
  audio();
  plusTard(lancerMission, 500);
}
function finir() {
  toutArreter(); mission = null;
  delete garde.partie[age]; sauver();
  const n = Object.keys(garde.photos).filter(id => animal(id)).length;
  $('fTexte').textContent = fr(age === 4
    ? 'Tu as réussi toutes les missions ! Ton carnet de bord a ' + n + '\u00a0photo' + (n > 1 ? 's' : '') + '.'
    : age === 9 ? 'Tu as trouvé ta route par le calcul, de la lumière jusqu’aux abysses. Pression, lumière, température, sonar : tu mesures l’océan comme un scientifique !'
    : 'Tu as traversé les quatre zones de l’océan, de la lumière jusqu’aux abysses, à près de 5000 mètres. Ton carnet de bord a ' + n + '\u00a0photo' + (n > 1 ? 's' : '') + '.');
  let adresse = '';
  try {
    const j = new Date(), jour = j.getFullYear() + '-' + (j.getMonth() + 1) + '-' + j.getDate();
    // une raison par âge et par jour : rejouer tout de suite ne redonne pas de paquet
    if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'ocean-3d-' + age + '-' + jour) || '';
  } catch (e) { adresse = ''; }
  $('fPaquet').hidden = !adresse;
  if (adresse) $('fLien').href = adresse;
  paliers(); montrer('final');
  sons.fete();
  dire($('fTexte').textContent + (adresse ? ' Tu gagnes un paquet de cartes des sciences !' : ''));
}

/* ---- le phare ---- */
function majPhare() {
  const b = $('bPhare'), on = monde.sub.phare;
  b.setAttribute('aria-pressed', on ? 'true' : 'false');
  b.setAttribute('aria-label', on ? 'Éteindre le phare' : 'Allumer le phare');
  if (on) b.classList.remove('appelle');
}

/* ---- à chaque image ---- */
let dernier = 0, enMarche = false, glisse = false, doigt = null, perdu = false;
function image(maintenant) {
  if (!enMarche) return;
  requestAnimationFrame(image);
  // quand la mer n'est qu'un décor, on la redessine moins souvent : dix fois par seconde derrière une fenêtre (photo,
  // question, carnet), trente derrière l'accueil et l'écran de fin. La tablette chauffe moins, la batterie dure plus.
  const decor = bloque || ecran !== 'jeu';
  if (decor && maintenant - dernier < (bloque ? 95 : 30)) return;
  const dt = Math.min(0.05, Math.max(0.001, (maintenant - dernier) / 1000)); dernier = maintenant;
  if (bloque) monde.arreter();
  monde.maj(dt);
  monde.rendre();
  if (!decor) monde.mesure();
  const sub = monde.sub, prof = profondeur(sub.y);
  // le voile de lumière suit la profondeur
  document.documentElement.style.setProperty('--jour', (0.2 * monde.amb.soleil).toFixed(3));
  document.documentElement.style.setProperty('--ombre', (0.55 * (1 - monde.amb.ciel)).toFixed(3));
  if (moteur && ctx) { moteur.gain.value = garde.muet ? 0 : Math.min(0.035, sub.vitesse * 0.004); moteur.osc.frequency.value = 52 + sub.vitesse * 3; fond.gain.value = garde.muet || ecran !== 'jeu' ? 0 : 0.5; }
  if (ecran !== 'jeu') return;

  // les instruments
  $('prof').textContent = ecrireMetres(prof);
  $('temp').textContent = mission && mission.panne ? '? °C' : Math.round(temperature(prof)) + ' °C';
  $('curseur').style.top = (Math.min(1, -sub.y / 170) * 100).toFixed(1) + '%';
  if (etape === 'question' && mission && !$('quiz').hidden) $('qSur').textContent = 'Tu es à ' + ecrireMetres(prof);   // le sous-marin finit de ralentir

  // on change de zone : on le dit une fois
  const z = zoneDe(prof);
  if (z.id !== zoneActuelle) {
    zoneActuelle = z.id;
    const bandeau = $('zone'); bandeau.textContent = z.nom;
    bandeau.classList.remove('montre'); void bandeau.offsetWidth; bandeau.classList.add('montre');
    if (calme) { bandeau.classList.add('fixe'); clearTimeout(bandeau.id_); bandeau.id_ = setTimeout(() => bandeau.classList.remove('fixe'), 3000); }
    if (!zonesVues[z.id] && !bloque) { zonesVues[z.id] = true; dire(age === 4 ? z.dit4 : z.dit, false); }
  }

  // dans le noir : le phare s'allume tout seul pour les petits, on le propose aux grands
  if (monde.amb.ciel < 0.3 && !sub.phare) {
    tNoir += dt;
    if (age === 4 && tNoir > 0.5) { monde.phare(true); majPhare(); sons.phare(); }
    else if (age !== 4 && tNoir > 4) {
      if (!$('bPhare').classList.contains('appelle')) { $('bPhare').classList.add('appelle'); montrerAide('Il fait noir : allume ton phare !', false); dire('Il fait noir : allume ton phare !', false); }
      if (tNoir > 14) { monde.phare(true); majPhare(); sons.phare(); }   // on ne laisse personne dans le noir
    }
  } else tNoir = 0;

  if (bloque) { $('fleche').hidden = true; $('anneau').hidden = true; return; }

  // on arrive près de l'animal visé : clic !
  const but = monde.but;
  if (but.animal) {
    const a = but.animal;
    if (Math.hypot(a.pos.x - sub.x, a.pos.y - sub.y) < a.rayon + 4.6) { prendrePhoto(a); return; }
  }
  if (!mission || libre) { $('fleche').hidden = true; $('anneau').hidden = true; return; }

  tMission += dt;
  let cible = null, versBas = 0;
  if (mission.type === 'photo') cible = cibleProche();
  else if (mission.type === 'profondeur') {
    if (prof >= mission.de && prof <= mission.a) {
      tTrop = 0;
      if (sub.vitesse < 1.3) tStable += dt; else tStable = 0;
      if (tStable > 1.0) {
        bloque = true; monde.arreter(); sons.bravo();
        $('jauge').classList.remove('regarde');
        montrerAide(mission.bravo); clearTimeout(montrerAide.id);
        plusTard(() => { bloque = false; cacherAide(); missionSuivante(); }, 6500);
        return;
      }
    } else {
      tStable = 0; versBas = prof < mission.de ? -1 : 1;
      if (prof > mission.a + 25) { tTrop += dt; if (tTrop > 2.5) { tTrop = -8; erreurs++; avis(false); aideActive = true; sons.oups(); montrerAide('Trop bas ! Remonte doucement : le profondimètre doit afficher 100 mètres.'); } }
    }
  } else if (mission.type === 'calcul') { versBas = prof < mission.de ? -1 : prof > mission.a ? 1 : 0; }
  else if (mission.sous && etape === 'descendre') {
    if (prof >= mission.sous) { ouvrirQuiz(); return; }
    versBas = -1;
  }
  // l'aide vient toute seule si on cherche longtemps
  if (!aideActive && tMission > (age === 4 ? 6 : 40)) { if (age !== 9) aideActive = true; if (age !== 4 && !(age === 9 && tMission > 41)) $('bAide').classList.add('appelle'); }

  const fl = $('fleche'), an = $('anneau');
  if (aideActive && cible) {
    const p = monde.ecran(cible.pos);
    if (p.dedans) {
      fl.hidden = true; an.hidden = false;
      const r = Math.max(70, cible.rayon * 42);
      an.style.width = an.style.height = r * 2 + 'px'; an.style.margin = (-r) + 'px 0 0 ' + (-r) + 'px';
      an.style.left = p.x.toFixed(0) + 'px'; an.style.top = p.y.toFixed(0) + 'px';
    } else { an.hidden = true; placerFleche(fl, cible.pos.x - sub.x, cible.pos.y - sub.y); }
  } else if (aideActive && versBas) { an.hidden = true; placerFleche(fl, 0, versBas < 0 ? -1 : 1); }
  else { fl.hidden = true; an.hidden = true; }
}
function placerFleche(fl, dx, dy) {
  // la flèche se pose au bord de l'écran, du côté où il faut aller (dy : vers le haut du monde)
  const w = innerWidth, h = innerHeight, ang = Math.atan2(-dy, dx);
  const haut = $('mission').getBoundingClientRect().bottom + Math.min(h * 0.08, 50);   // sous la carte de mission
  const rx = w / 2 - Math.min(w * 0.2, 150), ry = Math.sin(ang) < 0 ? h / 2 - haut : h / 2 - Math.min(h * 0.26, 140);
  const k = 1 / Math.max(Math.abs(Math.cos(ang)) / rx, Math.abs(Math.sin(ang)) / ry);
  fl.hidden = false;
  fl.style.transform = 'translate(' + (w / 2 + Math.cos(ang) * k).toFixed(0) + 'px,' + (h / 2 + Math.sin(ang) * k).toFixed(0) + 'px) rotate(' + ang.toFixed(3) + 'rad)';
}

function marche(oui) {
  if (oui && !enMarche && monde && !perdu) { enMarche = true; dernier = performance.now(); requestAnimationFrame(image); if (ctx && !garde.muet) ctx.resume(); }
  else if (!oui && enMarche) { enMarche = false; taire(); if (ctx) ctx.suspend(); }
}

/* ---- le doigt, la souris, le clavier ---- */
function brancher() {
  const toile = $('toile');
  const onde = (x, y) => { const t = $('touche'); t.style.transform = 'translate(' + x + 'px,' + y + 'px)'; t.classList.remove('onde'); void t.offsetWidth; t.classList.add('onde'); };
  toile.addEventListener('pointerdown', e => {
    if (ecran !== 'jeu' || bloque) return;
    audio();
    const v = monde.viser(e.clientX, e.clientY);
    onde(e.clientX, e.clientY);
    doigt = e.pointerId;   // deux doigts : le dernier posé guide, les mouvements de l'autre sont ignorés
    if (v.animal && (mission || libre)) { monde.suivre(v.animal); sons.touche(); glisse = false; }
    else { monde.allerVers(v.x, v.y); glisse = true; try { toile.setPointerCapture(e.pointerId); } catch (err) { /* vieux navigateur */ } if (Math.random() < 0.4) sons.bulle(); }
    e.preventDefault();
  });
  toile.addEventListener('pointermove', e => {
    if (!glisse || e.pointerId !== doigt || ecran !== 'jeu' || bloque) return;
    const v = monde.viser(e.clientX, e.clientY); monde.allerVers(v.x, v.y);
  });
  const fin = e => { if (e.pointerId === doigt) { glisse = false; doigt = null; } };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('contextmenu', e => e.preventDefault());

  const dir = {ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1]};
  const tenues = {};
  const majTouches = () => { let x = 0, y = 0; for (const k in tenues) { x += dir[k][0]; y += dir[k][1]; } monde.touches.x = x; monde.touches.y = y; };
  addEventListener('keydown', e => {
    if (ecran !== 'jeu') return;
    if (e.key === 'Escape') { if (!$('carnet').hidden) fermerCarnet(); return; }
    if (e.repeat && dir[e.key]) { e.preventDefault(); return; }
    if (bloque) return;
    if (dir[e.key]) { tenues[e.key] = 1; majTouches(); audio(); e.preventDefault(); }
    else if ((e.key === ' ' || e.key === 'Enter') && e.target === document.body) {   // photographier l'animal le plus proche
      let mieux = null, d = 16;
      for (const a of monde.animaux) { const q = Math.hypot(a.pos.x - monde.sub.x, a.pos.y - monde.sub.y) - a.rayon; if (a.vu && q < d) { d = q; mieux = a; } }
      if (mieux && (mission || libre)) monde.suivre(mieux); else if (!mieux) montrerAide('Approche-toi d’un animal pour le photographier.');
      e.preventDefault();
    }
  });
  addEventListener('keyup', e => { if (dir[e.key]) { delete tenues[e.key]; majTouches(); } });
  addEventListener('blur', () => { for (const k in tenues) delete tenues[k]; majTouches(); });

  document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { amorcerVoix(); apresAppui(b, () => demarrer(serieDe(+b.dataset.age))); }));
  $('redire').onclick = () => { audio(); dire(mission && !libre ? mission.dit : derniereParole); if (mission && mission.rappel && !bloque) montrerAide(mission.rappel, false); };
  $('pRedire').onclick = () => { audio(); dire(derniereParole); };
  $('qRedire').onclick = () => { audio(); dire($('qSuite').hidden ? question.question + (question.choix ? ' ' + question.choix.map(c => c.t).join(' ? ') + ' ?' : '') : question.bravo + puisContinue()); };
  $('cRedire').onclick = () => { audio(); dire($('cLecture').textContent); };
  $('bCarnet').onclick = () => { if (!bloque) ouvrirCarnet(); };
  $('cFermer').onclick = fermerCarnet;
  $('carnet').addEventListener('click', e => { if (e.target === $('carnet')) fermerCarnet(); });
  $('bPhare').onclick = () => { monde.phare(!monde.sub.phare); majPhare(); sons.phare(); };
  $('bAide').onclick = demanderAide; $('ici').onclick = mesurerIci;
  $('maison').onclick = () => { toutArreter(); mission = null; libre = false; montrer('accueil'); };
  $('rejouer').onclick = () => demarrer(age, true);
  $('changer').onclick = () => { toutArreter(); mission = null; libre = false; montrer('accueil'); };
  $('explorer').onclick = () => {
    toutArreter(); libre = true; mission = null; montrer('jeu'); cacherAide(); $('ici').hidden = true;
    $('mNum').textContent = 'Exploration libre'; $('mTexte').textContent = fr('Promène-toi et complète ton carnet !');
    $('mPhoto').hidden = true; $('mPicto').hidden = false; $('mPicto').textContent = '★';
    $('jauge').classList.remove('regarde'); $('thermo').classList.remove('regarde'); $('bAide').classList.remove('appelle');
    dire('Promène-toi où tu veux, et complète ton carnet !');
  };
  const son = $('son');
  const majSon = () => { son.setAttribute('aria-pressed', garde.muet ? 'true' : 'false'); son.setAttribute('aria-label', garde.muet ? 'Remettre le son' : 'Couper le son'); };
  son.onclick = () => { garde.muet = !garde.muet; sauver(); majSon(); if (garde.muet) { taire(); if (ctx) ctx.suspend(); } else audio(); };
  majSon();

  addEventListener('resize', () => monde.taille());
  addEventListener('orientationchange', () => setTimeout(() => monde.taille(), 200));
  document.addEventListener('visibilitychange', () => marche(!document.hidden));   // onglet caché : tout s'arrête
  addEventListener('pagehide', taire);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
}

/* ---- départ ---- */
function sansGL() { montrer('sansgl'); }
(function depart() {
  const forceSans = /[?&]sansgl\b/.test(location.search);
  if (forceSans || !webglPossible()) { sansGL(); return; }
  try { monde = creerMonde($('toile'), {calme}); }
  catch (e) { sansGL(); return; }
  // La carte graphique peut reprendre son contexte (tablette qui manque de mémoire, onglet resté longtemps derrière).
  // On met la partie en pause ; s'il revient, three.js recharge tout et l'on continue ; sinon on propose de relancer.
  let attente = 0;
  $('toile').addEventListener('webglcontextlost', e => {
    e.preventDefault(); perdu = true; marche(false); $('pause').hidden = false;
    clearTimeout(attente); attente = setTimeout(() => { if (perdu) { $('pause').hidden = true; $('sansglTexte').hidden = true; $('perduTexte').hidden = false; $('relancer').hidden = false; sansGL(); } }, 6000);
  });
  $('toile').addEventListener('webglcontextrestored', () => {
    if (ecran === 'sansgl') return;
    perdu = false; clearTimeout(attente); $('pause').hidden = true; monde.taille(); marche(!document.hidden);
  });
  $('relancer').onclick = () => location.reload();
  monde.charger(p => { $('avance').style.width = Math.round(p * 100) + '%'; }).then(() => {
    monde.placer(-36, -4);
    for (let i = 0; i < 20; i++) monde.maj(0.05);
    portraits = monde.portraits();
    $('imgAge4').src = portraits.tortue; $('imgAge7').src = portraits.baudroie;
    brancher();
    const Q = new URLSearchParams(location.search), a = +Q.get('age');      // ?age=9&m=3 : une série, une mission
    if (SERIES.includes(a)) { demarrer(a); if (Q.has('m')) iMission = Math.max(0, Math.min(MISSIONS[a].length, +Q.get('m')) - 1); } else montrer('accueil');
    marche(!document.hidden);
    // pour outils/jouer.mjs : lire l'état, et sauter à une mission sans rejouer les précédentes
    window.__plongee = {monde, MISSIONS, mesure: () => mesure, etat: () => ({age, iMission, etape, ecran, bloque, erreurs, aideActive, libre, ips: monde.ips, ratio: monde.ratio, niveau: monde.niveau}),
                        aller(i) { if (!age || ecran !== 'jeu') return; toutArreter(); libre = false; $('photo').hidden = $('quiz').hidden = $('carnet').hidden = true; iMission = i; lancerMission(); }};
  }).catch(err => {      // un modèle n'est pas arrivé, même en insistant : un message, et un bouton pour réessayer
    console.error(err); montrer('charge');
    $('chargeSur').hidden = document.querySelector('.barreCharge').hidden = true; $('chargeTxt').hidden = $('chargeEncore').hidden = false;
    $('bEncore').onclick = () => location.reload();
  });
})();
