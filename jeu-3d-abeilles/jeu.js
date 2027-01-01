/* La ruche en 3D : les règles du jeu, l'interface, la voix et les sons.
 *
 * Deux âges, neuf missions chacun (donnees.js). Dans le pré on touche une fleur, la ruche ou une bête :
 * l'abeille y vole. Dans la ruche on touche les alvéoles et les abeilles du rayon.
 * Une erreur ne coûte rien : elle fait venir une explication, puis des ronds de lumière qui montrent où aller.
 * Chaque mission réussie laisse un fait à retenir, et un paquet de cartes (une seule fois par mission).
 * Rien n'est envoyé nulle part : la progression et le réglage du son restent dans ce navigateur.
 */
import { creerMonde, webglPossible } from './monde.js';
import { FLEURS, BETES, MISSIONS } from './donnees.js';
import { ENQUETES } from './grands.js';
import { creeEnquetes } from './enquetes.js';

const $ = id => document.getElementById(id);
const calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
const CLE = 'jeu-3d-abeilles';
const params = new URLSearchParams(location.search);
const TOUT = params.has('tout');
const NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six'];
const DEPART = {'4:voler': [3, 6], '4:butiner': [-7, 8.5], '4:ruche': [5, 8], '4:pollen': [-10.5, 12.5], '4:insectes': [0.5, 10.5], '4:proteger': [0, 17],
  '7:nectar': [0, 5.5], '7:pollinisation': [0, 8], '7:insectes': [0, 9.5], '7:proteger': [0, 17]};

/* ---- ce qui est gardé dans le navigateur ---- */
let garde = {fait: {4: {}, 7: {}}, muet: false, grandes: {faites: [], niveau: ''}};      // grandes : les grandes enquêtes réussies, et la difficulté choisie
try {      // on ne reprend que ce qu'on reconnaît : une sauvegarde abîmée ne casse rien
  const g = JSON.parse(localStorage.getItem(CLE) || '{}');
  if (g && typeof g === 'object') {
    garde.muet = g.muet === true;
    for (const a of [4, 7]) { const f = g.fait && g.fait[a]; if (f && typeof f === 'object') for (const m of MISSIONS[a]) if (f[m.id]) garde.fait[a][m.id] = 1; }
    const q = g.grandes; if (q && typeof q === 'object') { if (Array.isArray(q.faites)) garde.grandes.faites = ENQUETES.map(x => x.id).filter(id => q.faites.includes(id)); if (/^[1-4]$/.test(q.niveau)) garde.grandes.niveau = String(q.niveau); }
  }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function sauver() { try { localStorage.setItem(CLE, JSON.stringify(garde)); } catch (e) { /* tant pis */ } }

/* ---- l'état ---- */
const opt = {calme, large: false, adapte: !params.has('beau')};   // ?beau : garder toute la qualité, même si c'est lent (pour les captures)
let monde = null, portraits = {}, grandes = null;
let age = null, iMission = 0, mission = null, e = {}, ecran = 'charge';
let bloque = false;            // une fenêtre est ouverte ou une animation se joue : on attend
let aideActive = false, erreurs = 0, tCalme = 0, vite = 1;
let tour = 0, nFondu = 0;      // tour : change dès qu'on quitte ou relance une mission, pour annuler ce qui était en route
/* à l'écran, la ponctuation double ne passe jamais seule à la ligne (espace insécable) ; la voix, elle, lit le texte tel quel */
const typo = t => String(t == null ? '' : t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
const ecrire = (el, t) => { el.textContent = typo(t); };
const minuteries = [];
const plusTard = (f, ms) => { const id = setTimeout(f, calme ? Math.min(ms, 900) : ms); minuteries.push(id); return id; };

/* ---- les sons (Web Audio, fabriqués ici : aucun fichier) ---- */
let ctx = null, sortie = null, bzz = null, fond = null, fondFiltre = null;
function audio() {
  if (garde.muet) return null;
  if (!ctx) {
    const A = window.AudioContext || window.webkitAudioContext;
    if (!A) return null;
    try { ctx = new A(); } catch (err) { return null; }
    sortie = ctx.createGain(); sortie.gain.value = 0.9; sortie.connect(ctx.destination);
    // le souffle du vent dans le pré (ou le ronron de la ruche) : du bruit filtré
    const n = ctx.sampleRate * 2, tampon = ctx.createBuffer(1, n, ctx.sampleRate), d = tampon.getChannelData(0);
    let b = 0;
    for (let i = 0; i < n; i++) { b = (b + 0.02 * (Math.random() * 2 - 1)) / 1.02; d[i] = b * 3.5; }
    const src = ctx.createBufferSource(); src.buffer = tampon; src.loop = true;
    fondFiltre = ctx.createBiquadFilter(); fondFiltre.type = 'lowpass'; fondFiltre.frequency.value = 700;
    fond = ctx.createGain(); fond.gain.value = 0;
    src.connect(fondFiltre); fondFiltre.connect(fond); fond.connect(sortie); src.start();
    // le bourdonnement de l'abeille : deux ondes proches qui battent ensemble
    const g = ctx.createGain(); g.gain.value = 0;
    const f = ctx.createBiquadFilter(); f.type = 'lowpass'; f.frequency.value = 900;
    const o1 = ctx.createOscillator(), o2 = ctx.createOscillator(); o1.type = 'sawtooth'; o2.type = 'sawtooth'; o1.frequency.value = 196; o2.frequency.value = 203;
    o1.connect(f); o2.connect(f); f.connect(g); g.connect(sortie); o1.start(); o2.start();
    bzz = {g, o1, o2};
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
const GAMME = [523, 587, 659, 784, 880, 1047, 1175];
const sons = {
  mission() { note(659, 0, 0.18, 0.09, 'triangle'); note(880, 0.14, 0.3, 0.09, 'triangle'); },
  bravo() { [523, 659, 784, 1047].forEach((f, i) => note(f, i * 0.11, 0.42, 0.11, 'triangle')); },
  fete() { [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.13, 0.5, 0.11, 'triangle')); },
  oups() { note(392, 0, 0.22, 0.07, 'sine'); note(330, 0.16, 0.3, 0.07, 'sine'); },
  compte(n) { note(GAMME[(n - 1) % GAMME.length], 0, 0.35, 0.12, 'triangle'); note(GAMME[(n - 1) % GAMME.length] * 2, 0.05, 0.25, 0.04, 'sine'); },
  touche() { note(660, 0, 0.08, 0.04, 'sine', 1.3); },
  aspire() { note(300, 0, 0.5, 0.06, 'sine', 2.2); note(450, 0.25, 0.4, 0.04, 'sine', 1.8); },
  goutte() { note(900, 0, 0.16, 0.08, 'sine', 0.45); },
  pousse() { note(260, 0, 0.5, 0.07, 'triangle', 2.6); },
  oiseau() { const f = 2200 + Math.random() * 900; note(f, 0, 0.09, 0.025, 'sine', 1.25); note(f * 1.1, 0.12, 0.08, 0.025, 'sine', 0.85); note(f, 0.24, 0.12, 0.02, 'sine', 1.3); }
};

/* ---- la voix ---- */
let voix = null, derniereParole = '';
function choisirVoix() {
  if (!window.speechSynthesis) return;
  const v = speechSynthesis.getVoices().filter(x => /^fr/i.test(x.lang));
  voix = v.find(x => /fr[-_]FR/i.test(x.lang) && x.localService) || v.find(x => /fr[-_]FR/i.test(x.lang)) || v[0] || null;
}
function dire(texte, coupe = true) {
  if (!texte) return;
  derniereParole = texte;
  if (garde.muet || !window.speechSynthesis) return;
  try {
    if (coupe) speechSynthesis.cancel();
    const u = new SpeechSynthesisUtterance(texte);
    u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = age === 4 ? 0.9 : 0.97; u.pitch = 1.08;
    speechSynthesis.speak(u);
  } catch (err) { /* pas de voix : le texte reste écrit */ }
}
function taire() { if (window.speechSynthesis) speechSynthesis.cancel(); }

/* ---- écrans ---- */
function montrer(nom) {
  ecran = nom;
  document.body.setAttribute('data-ecran', nom);
  ['charge', 'sansgl', 'accueil', 'rayon', 'final', 'enquetes', 'enquete'].forEach(n => { $(n).hidden = n !== nom; });
  $('hud').hidden = nom !== 'jeu';
  $('maison').hidden = !(nom === 'jeu' || nom === 'final' || nom === 'enquetes' || nom === 'enquete');
  if (nom !== 'jeu') { $('bravo').hidden = true; $('quiz').hidden = true; bloque = false; }
}
function toutArreter() {
  tour++; minuteries.forEach(clearTimeout); minuteries.length = 0; taire(); bloque = false; mission = null;
  if (grandes) grandes.ferme();
  if (monde) { monde.arreter(); monde.signaler([]); }
  $('fleche').hidden = true; $('dChoix').hidden = true; $('etiquettes').textContent = ''; cacherAide(); document.body.classList.remove('aideEnBas');
}
/* le pré sert de décor aux panneaux : on y revient quand on quitte une mission */
function decor() { $('voile').classList.remove('ferme'); if (monde.lieu !== 'pre') monde.allerA('pre'); monde.rafraichirPre(); monde.placer(0.5, 4.5); }
/* la série difficile : sa carte s'ouvre par-dessus le pré ; une enquête prend tout l'écran */
function ouvrirEnquetes() { toutArreter(); decor(); grandes.carte(); }
function fondu(pendant) {
  if (calme) { pendant(); return; }
  const f = ++nFondu;
  $('voile').classList.add('ferme');
  // quoi qu'il arrive pendant le fondu (retour au rayon, écran tourné, deuxième toucher), le voile se rouvre
  setTimeout(() => { try { pendant(); } finally { setTimeout(() => { if (f === nFondu) $('voile').classList.remove('ferme'); }, 120); } }, 400);
}

/* ---- le rayon des missions ---- */
const faites = () => MISSIONS[age].filter(m => garde.fait[age][m.id]).length;
function suivante() { const k = MISSIONS[age].findIndex(m => !garde.fait[age][m.id]); return k < 0 ? MISSIONS[age].length : k; }
function ouvrirRayon(parle = true) {
  toutArreter(); decor(); montrer('rayon');
  const L = MISSIONS[age], prochaine = suivante(), boite = $('rAlveoles'); boite.textContent = '';
  const etroit = innerWidth < 700 && innerHeight > innerWidth, parRang = etroit ? [3, 3, 3] : [5, 4];
  let k = 0;
  parRang.forEach((nb, r) => {
    const rang = document.createElement('div'); rang.className = 'rang';
    if (etroit && r % 2) rang.style.marginLeft = 'calc(var(--l) * .525)'; else if (etroit) rang.style.marginRight = 'calc(var(--l) * .525)';
    for (let j = 0; j < nb && k < L.length; j++, k++) {
      const m = L[k], i = k, b = document.createElement('button'); b.type = 'button';
      const fait = !!garde.fait[age][m.id], ouverte = true;
      b.className = 'alv' + (fait ? ' faite' : i === prochaine ? ' suivante' : ouverte ? '' : ' fermee');
      const im = document.createElement('img'); im.alt = ''; im.src = portraits[m.image] || '';
      const n = document.createElement('b'); n.textContent = String(i + 1);
      const t = document.createElement('span'); ecrire(t, m.titre);
      b.append(im, n, t);
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + m.titre + (fait ? ' (réussie)' : ouverte ? '' : ' (pas encore ouverte)'));
      if (ouverte) b.onclick = () => { audio(); iMission = i; lancerMission(); };
      else { b.setAttribute('aria-disabled', 'true'); b.onclick = () => { const t2 = 'Réussis d’abord la mission ' + (prochaine + 1) + ' : c’est l’alvéole qui brille.'; ecrire($('rTexte'), t2); dire(t2); }; }
      rang.appendChild(b);
    }
    boite.appendChild(rang);
  });
  const n = faites();
  $('rSur').textContent = age === 4 ? 'Pour les jeunes abeilles' : 'Pour les abeilles savantes';
  const texte = n === 0 ? 'Touche l’alvéole qui brille pour commencer !' : n >= L.length ? 'Tout le rayon est plein de miel ! Touche une alvéole pour rejouer.' : 'Déjà ' + n + ' sur ' + L.length + ' ! Touche l’alvéole qui brille pour continuer.';
  ecrire($('rTexte'), texte);
  const ul = $('rFaits'); ul.textContent = '';
  L.forEach(m => { if (garde.fait[age][m.id]) { const li = document.createElement('li'); ecrire(li, m.fait); ul.appendChild(li); } });
  $('rSavoir').hidden = age === 4 || n === 0; $('rSavoir').open = false;
  if (parle) dire(texte);
}

/* ---- l'aide ---- */
function montrerAide(texte, parle = true, bien = false, duree = 9000) {
  const a = $('aide'); ecrire(a, texte); a.hidden = false; a.classList.toggle('bien', bien);
  if (parle) dire(texte);
  clearTimeout(montrerAide.id); montrerAide.id = setTimeout(() => { a.hidden = true; }, duree);
}
function cacherAide() { clearTimeout(montrerAide.id); $('aide').hidden = true; }
function erreur(texte) { erreurs++; aideActive = true; sons.oups(); montrerAide(texte); }
function demanderAide() {
  if (!mission || bloque) return;
  audio(); aideActive = true; $('bAide').classList.remove('appelle');
  if (mission.type === 'danse') monde.montrerFleche(true);
  montrerAide(e.aide || mission.aide);
}
function pips(n, total, titre) {
  const c = $('compteur'); c.textContent = '';
  if (!total) return;
  if (titre && age === 7) { const t = document.createElement('em'); t.textContent = titre; c.appendChild(t); }
  for (let i = 0; i < total; i++) { const p = document.createElement('i'); if (i < n) p.className = 'plein' + (i === n - 1 ? ' neuf' : ''); c.appendChild(p); }
}
function nombre(n) {
  sons.compte(n);
  const el = $('nombre'); el.textContent = String(n); el.classList.remove('montre', 'fixe'); void el.offsetWidth;
  if (calme) { el.classList.add('fixe'); clearTimeout(nombre.id); nombre.id = setTimeout(() => el.classList.remove('fixe'), 1100); } else el.classList.add('montre');
  if (age === 4) dire(NOMBRES[n] || String(n));
}
function consigne(texte, dit, image) {
  ecrire($('mTexte'), texte);
  if (image && portraits[image]) $('mPhoto').src = portraits[image];
  e.dit = dit || texte;
  const carte = $('mission'); carte.classList.remove('neuve'); void carte.offsetWidth; carte.classList.add('neuve');
  dire(e.dit);
}
function progres() { tCalme = 0; if (age === 4) aideActive = false; }

/* ---- les questions ---- */
function ouvrirQuiz(q, apres) {
  bloque = true; monde.arreter(); monde.signaler([]); $('fleche').hidden = true; cacherAide();
  ecrire($('qQuestion'), q.question);
  const boite = $('qChoix'); boite.textContent = '';
  const zone = $('qAide'); zone.hidden = true; zone.classList.remove('bien'); $('qSuite').hidden = true;
  let fini = false;
  // les réponses changent de place d'une fois sur l'autre
  const choix = q.choix.map((c, i) => ({c, k: (i * 7 + (erreurs + iMission) * 3) % q.choix.length + i / 10})).sort((a, b) => a.k - b.k).map(x => x.c);
  choix.forEach(ch => {
    const b = document.createElement('button'); b.type = 'button'; ecrire(b, ch.t); if (ch.ok) b.dataset.ok = '1';
    b.onclick = () => {
      if (fini) return;
      if (ch.ok) {
        fini = true; b.classList.add('oui'); sons.bravo();
        [...boite.children].forEach(x => { if (x !== b) x.disabled = true; });
        ecrire(zone, q.bravo); zone.classList.add('bien'); zone.hidden = false; dire(q.bravo + (age === 4 ? ' Touche le bouton pour continuer.' : ''));
        $('qSuite').hidden = false; $('qSuite').focus({preventScroll: true});
      } else {
        b.classList.add('non'); b.disabled = true; erreurs++; sons.oups();
        ecrire(zone, ch.aide); zone.classList.remove('bien'); zone.hidden = false; dire(ch.aide);
      }
    };
    boite.appendChild(b);
  });
  $('quiz').hidden = false;
  dire(q.question);
  $('qSuite').onclick = () => { $('quiz').hidden = true; bloque = false; taire(); apres(); };
}

/* ================================================================================================
 *  LES MISSIONS : une petite machine par type
 * ================================================================================================ */
const dansLeBloc = (cel, dc, dr) => Math.abs(cel.c - monde.C0) <= dc && Math.abs(cel.r - monde.R0) <= dr;
const posCel = cel => ({x: cel.x, y: cel.y, z: 0.3});
const posHab = h => ({x: h.x, y: h.y, z: 0.8});
const ruchePre = () => ({pos: {x: 0, y: 3.6, z: -6}, taille: 9});
function poseEtRepart(duree, apres, o) { monde.agir(duree, () => { apres && apres(); const a = monde.abeille; if (a.mode === 'pose') { monde.decoller(); monde.volerVers(a.pos.x + 0.2, a.pos.z + 1.2); } }, o); }
function semerIci(trou, total, apres) {
  if (trou.plante) { montrerAide(age === 4 ? 'Ici, ça pousse déjà ! Cherche un autre trou.' : 'Une fleur pousse déjà ici. Choisis un autre trou.'); return; }
  const especes = ['pissenlit', 'bleuet', 'lavande', 'marguerite', 'coquelicot', 'pissenlit'];
  monde.semer(trou, especes[trou.i]); sons.pousse(); e.n++; progres(); pips(e.n, total, 'Fleurs semées'); nombre(e.n);
  if (e.n >= total) { bloque = true; monde.signaler([]); plusTard(apres, 2600); }
}

const TYPES = {
  /* butiner n fleurs de certaines espèces, puis (parfois) rentrer à la ruche */
  butiner: {
    prepare() { e.etape = 'fleurs'; pips(0, mission.n > 1 ? mission.n : 0, mission.pollen ? 'Pollen' : 'Jabot'); },
    arrive(c) {
      if (c.type === 'ruche') {
        if (e.etape === 'retour') { bloque = true; sons.goutte(); monde.jetPre(c.atterrir.x, c.atterrir.y, c.atterrir.z, 0xffc21a, 14, {force: 1.5}); monde.agir(1.3, reussir); }
        else { montrerAide(age === 4 ? 'D’abord les fleurs ! Touche une fleur ' + FLEURS[mission.especes[0]].couleur + '.' : 'Ton jabot n’est pas encore plein : il te faut ' + mission.n + ' fleurs.'); poseEtRepart(0.5); }
        return;
      }
      if (c.type !== 'fleur') return;
      const f = c.ref, d = FLEURS[f.espece];
      if (e.etape === 'retour') { montrerAide('Ton jabot est plein ! Rentre à la ruche.'); poseEtRepart(0.5); return; }
      if (f.butinee > 0) { montrerAide(age === 4 ? 'Cette fleur est déjà vide. Choisis-en une autre !' : 'Tu viens de butiner cette fleur : elle n’a plus rien pour l’instant. Changes-en !'); poseEtRepart(0.5); return; }
      if (!mission.especes.includes(f.espece)) {
        const bon = FLEURS[mission.especes[0]];
        const texte = age === 4 ? 'Ça, c’est une fleur ' + d.couleur + '. Cherche une fleur ' + bon.couleur + ' !' : (mission.autre && mission.autre[f.espece]) || mission.aide;
        sons.aspire(); poseEtRepart(1.2, () => erreur(texte), {langue: true, pres: true});
        return;
      }
      sons.aspire();
      poseEtRepart(calme ? 0.9 : 1.9, () => {
        monde.fleurButinee(f, mission.pollen ? 0x4a4a55 : 0xffd21a); e.n++; progres(); sons.goutte();
        pips(e.n, mission.n > 1 ? mission.n : 0, mission.pollen ? 'Pollen' : 'Jabot');
        if (mission.pollen) monde.chargerPollen(e.n / mission.n);
        if (mission.compte || age === 7) nombre(e.n);
        if (e.n >= mission.n) {
          if (mission.retour) { e.etape = 'retour'; plusTard(() => consigne(mission.texteRetour, mission.texteRetour, 'ruche'), 1200); }
          else { bloque = true; plusTard(reussir, 1300); }
        }
      }, {langue: true, pres: true});
    },
    cibles() { return e.etape === 'retour' ? [ruchePre()] : monde.fleurs.filter(f => mission.especes.includes(f.espece) && f.butinee <= 0 && f.pousse >= 1).map(f => ({pos: f.coeur, taille: 3.2})); }
  },
  ruche: {
    prepare() { pips(0, 0); },
    arrive(c) {
      if (c.type === 'ruche') { bloque = true; sons.goutte(); monde.jetPre(c.atterrir.x, c.atterrir.y, c.atterrir.z, 0xffc21a, 14, {force: 1.5}); monde.agir(1.3, reussir); }
      else if (c.type === 'fleur') { sons.aspire(); poseEtRepart(1.2, () => montrerAide('Miam ! Maintenant, rentre à la ruche.'), {langue: true, pres: true}); }
    },
    cibles() { return [ruchePre()]; }
  },
  /* retrouver des petites bêtes : à 4 ans une par une, à 7 ans les trois insectes parmi cinq */
  betes: {
    prepare() { e.k = 0; e.vus = {}; pips(0, mission.demandes ? mission.demandes.length : mission.bons.length, 'Insectes'); },
    arrive(c) {
      if (c.type === 'fleur') { sons.aspire(); poseEtRepart(1.0, null, {langue: true}); return; }
      if (c.type !== 'bete') return;
      const b = c.ref, d = BETES[b.id];
      if (mission.demandes) {
        const dem = mission.demandes[e.k];
        if (b.id !== dem.id) { erreur('Ça, c’est ' + d.le + '. Cherche ' + BETES[dem.id].le + ' !'); return; }
        b.joie = 1.2; sons.bravo(); monde.jetPre(b.pos.x, b.pos.y + 0.6, b.pos.z, 0xffffff, 16, {force: 2}); e.k++; e.n++; progres(); pips(e.n, mission.demandes.length);
        if (e.k >= mission.demandes.length) { bloque = true; plusTard(reussir, 1500); }
        else { const s = mission.demandes[e.k]; plusTard(() => consigne(s.texte, s.dit, s.image), 1100); }
      } else {
        if (e.vus[b.id]) { montrerAide('Tu as déjà trouvé ' + d.le + '. Cherche une autre petite bête.'); return; }
        if (!d.insecte) { erreur(d.mot); return; }
        e.vus[b.id] = true; b.joie = 1.2; e.n++; progres(); sons.bravo(); nombre(e.n); pips(e.n, mission.bons.length, 'Insectes');
        monde.jetPre(b.pos.x, b.pos.y + 0.6, b.pos.z, 0xffffff, 16, {force: 2});
        montrerAide(d.mot, true, true);
        if (e.n >= mission.bons.length) { bloque = true; plusTard(reussir, 4200); }
      }
    },
    cibles() { if (mission.demandes && !mission.demandes[e.k]) return []; const ids = mission.demandes ? [mission.demandes[e.k].id] : mission.bons.filter(id => !e.vus[id]); return monde.betes.filter(b => ids.includes(b.id)).map(b => ({pos: b.pos, taille: 4})); }
  },
  /* la pollinisation : du pollen pris sur une fleur doit arriver sur une autre fleur de la même espèce */
  polliniser: {
    prepare() { e.porte = null; e.source = null; pips(0, mission.n, 'Fleurs pollinisées'); },
    arrive(c) {
      if (c.type === 'ruche') { montrerAide('Pas tout de suite ! Les fleurs attendent leur pollen.'); poseEtRepart(0.5); return; }
      if (c.type !== 'fleur') return;
      const f = c.ref, d = FLEURS[f.espece];
      if (!e.porte) {
        if (f.pollinisee) { montrerAide('Cette fleur a déjà reçu son pollen : elle prépare ses graines. Choisis-en une autre.'); poseEtRepart(0.5); return; }
        sons.aspire();
        poseEtRepart(1.6, () => { e.porte = f.espece; e.source = f; monde.fleurButinee(f); monde.chargerPollen(1); progres(); sons.goutte();
          e.aide = 'Tu portes du pollen ' + d.de + '. Pose-toi sur ' + d.autre + '.';
          montrerAide('Du pollen ' + d.de + ' s’est collé à tes poils. Porte-le sur ' + d.autre + ' !', true, true); }, {langue: true, pres: true});
        return;
      }
      const p = FLEURS[e.porte];
      if (f === e.source) { montrerAide('C’est la fleur d’où vient ton pollen. Il faut le porter sur ' + p.autre + '.'); poseEtRepart(0.5); return; }
      if (f.espece !== e.porte) { poseEtRepart(0.9, () => erreur('Ça, c’est ' + d.un + '. Le pollen ' + p.de + ' ne sert qu’à ' + p.autre + ' : même forme, même couleur.')); return; }
      if (f.pollinisee) { montrerAide('Cette fleur a déjà reçu son pollen. Cherche ' + p.autre + '.'); poseEtRepart(0.5); return; }
      poseEtRepart(1.6, () => {
        monde.fleurPollinisee(f); e.porte = null; e.source = null; e.aide = null; monde.chargerPollen(0); e.n++; progres(); sons.bravo(); nombre(e.n); pips(e.n, mission.n, 'Fleurs pollinisées');
        if (e.n >= mission.n) { bloque = true; plusTard(() => ouvrirQuiz(mission.quiz, () => { bloque = true; reussir(); }), 2200); }
        else montrerAide('Pollinisée ! La fleur va fabriquer des graines. Encore ' + (mission.n - e.n) + ' !', true, true);
      }, {pres: true});
    },
    cibles() { return monde.fleurs.filter(f => !f.pollinisee && f.pousse >= 1 && f !== e.source && (!e.porte || f.espece === e.porte)).map(f => ({pos: f.coeur, taille: 3.2})); }
  },
  planter: {
    prepare() { pips(0, mission.n); },
    arrive(c) { if (c.type === 'trou') semerIci(c.ref, mission.n, reussir); else if (c.type === 'fleur') { sons.aspire(); poseEtRepart(1.0, null, {langue: true}); } },
    cibles() { return monde.trous.filter(t => !t.plante).map(t => ({pos: {x: t.pos.x, y: t.pos.y + 0.3, z: t.pos.z}, taille: 2.6})); }
  },
  proteger: {
    prepare() { e.etape = 'questions'; bloque = true; pips(0, 0);
      const poser = i => { if (i < mission.questions.length) return ouvrirQuiz(mission.questions[i], () => poser(i + 1)); e.etape = 'semer'; pips(0, mission.n, 'Fleurs semées'); consigne(mission.texteSemer, mission.texteSemer, 'pousse'); };
      plusTard(() => poser(0), 4200); },
    arrive(c) { if (e.etape !== 'semer') return; if (c.type === 'trou') semerIci(c.ref, mission.n, reussir); else if (c.type === 'fleur') { sons.aspire(); poseEtRepart(1.0, null, {langue: true}); } },
    cibles() { return e.etape === 'semer' ? TYPES.planter.cibles() : []; }
  },

  /* ---- dans la ruche ---- */
  roles: {
    prepare() {
      monde.installer({abeilles: {ouvriere: age === 4 ? 5 : 8, male: age === 4 ? 2 : 4, reine: true}, cadre: {x: 0, y: 0, w: innerWidth < innerHeight ? 13 : 19, h: 11.5}, graine: 11 + iMission, reineEn: innerWidth < innerHeight ? [1.6, -2.4] : [3.4, -1.6]});
      e.k = 0; pips(0, mission.demandes.length > 1 ? mission.demandes.length : 0, 'Trouvées');
    },
    touche(v) {
      const h = v.habitant; if (!h) { montrerAide(age === 4 ? 'Touche une abeille !' : 'Touche une abeille du rayon.'); return; }
      const dem = mission.demandes[e.k]; if (!dem) return;
      if (h.role !== dem.role) { erreur(mission.autre[h.role]); return; }
      h.joie = 1.2; sons.bravo(); monde.jetRuche(h.x, h.y, 1.2, 0xffffff, 16, {force: 2.2, plat: true, poids: 0}); e.k++; e.n++; progres(); pips(e.n, mission.demandes.length > 1 ? mission.demandes.length : 0, 'Trouvées');
      const fin = e.k >= mission.demandes.length;
      if (dem.bravo) montrerAide(dem.bravo, true, true, 12000);
      bloque = true;
      plusTard(() => { if (fin) reussir(); else { bloque = false; const s = mission.demandes[e.k]; e.aide = null; consigne(s.texte, s.dit); } }, dem.bravo ? 6500 : 1400);
    },
    cibles() { const dem = mission.demandes[e.k]; if (!dem) return []; const r = dem.role; return monde.habitants.filter(h => h.role === r && h.mode !== 'cour').slice(0, 3).map(h => ({pos: posHab(h), taille: 4})); }
  },
  remplir: {
    prepare() {
      monde.installer({abeilles: {ouvriere: 5}, cadre: {x: 0, y: -0.4, w: 13.5, h: 8.4}, libre: {x: 0, y: 0, w: 13, h: 3}, graine: 3});
      for (const cel of monde.cellules) { if (dansLeBloc(cel, 3, 1)) monde.poser(cel, 'vide'); else if (dansLeBloc(cel, 5, 3)) monde.poser(cel, (cel.i * 7) % 5 < 2 ? 'miel' : 'ferme'); }
      pips(0, mission.n);
    },
    touche(v) {
      const cel = v.cellule; if (!cel) return;
      if (cel.etat === 'miel' || cel.etat === 'ferme') { montrerAide('Celle-ci est déjà pleine de miel. Touche une alvéole vide !'); return; }
      if (cel.etat !== 'vide') { montrerAide('Touche une alvéole vide !'); return; }
      monde.poser(cel, 'miel', {niveau: 0.02, vers: 0.85}); sons.goutte(); monde.jetRuche(cel.x, cel.y, 0.5, 0xffb21a, 12, {force: 1.6, plat: true, poids: 0});
      e.n++; progres(); pips(e.n, mission.n); nombre(e.n);
      if (e.n >= mission.n) { bloque = true; monde.signaler([]); plusTard(reussir, 2000); }
    },
    cibles() { return monde.cellules.filter(c => c.etat === 'vide' && dansLeBloc(c, 3, 1)).slice(0, 4).map(c => ({pos: posCel(c), taille: 2.3})); }
  },
  nourrir: {
    prepare() {
      monde.installer({abeilles: {ouvriere: 5}, cadre: {x: 0, y: -0.4, w: 13.5, h: 8.4}, libre: {x: 0, y: 0, w: 13, h: 3}, graine: 8});
      const larves = [[-3, 0], [-1, -1], [1, 1], [3, 0]];
      for (const cel of monde.cellules) {
        if (!dansLeBloc(cel, 5, 3)) continue;
        const l = larves.some(q => cel.c === monde.C0 + q[0] && cel.r === monde.R0 + q[1]);
        monde.poser(cel, l ? 'larve' : dansLeBloc(cel, 3, 1) ? ((cel.i * 5) % 7 < 2 ? 'vide' : 'couvain') : 'couvain');
      }
      pips(0, mission.n);
    },
    touche(v) {
      const cel = v.cellule; if (!cel) return;
      if (cel.etat !== 'larve') { montrerAide(cel.etat === 'couvain' ? 'Cette alvéole est fermée. Cherche une larve : elle ressemble à un petit ver blanc.' : 'Cherche une larve : elle ressemble à un petit ver blanc.'); return; }
      if (cel.nourrie) { montrerAide('Cette larve a déjà mangé. Il y en a d’autres !'); return; }
      cel.nourrie = true; cel.joie = 1.4; monde.appeler(cel, false); sons.goutte(); monde.jetRuche(cel.x, cel.y, 0.5, 0xffffff, 12, {force: 1.5, plat: true, poids: 0});
      e.n++; progres(); pips(e.n, mission.n); nombre(e.n);
      if (e.n >= mission.n) { bloque = true; monde.signaler([]); plusTard(reussir, 2200); }
    },
    cibles() { return monde.cellules.filter(c => c.etat === 'larve' && !c.nourrie && dansLeBloc(c, 3, 1)).map(c => ({pos: posCel(c), taille: 2.3})); }
  },
  cotes: {
    prepare() {
      const cel = monde.cellule(monde.C0, monde.R0); e.cel = cel;
      monde.installer({abeilles: {ouvriere: 0}, cadre: {x: cel.x, y: cel.y - 0.15, w: 4.4, h: 4.4}, libre: {x: 0, y: 0, w: 9, h: 8}, graine: 2});
      for (const c of monde.cellules) if (dansLeBloc(c, 3, 3)) monde.poser(c, c === cel ? 'vide' : ['miel', 'ferme', 'miel', 'pollen', 'ferme'][c.i % 5]);
      monde.allumerCotes(cel); pips(0, 6, 'Côtés');
    },
    touche(v) {
      const k = monde.coteTouche(e.cel, v.x, v.y);
      if (k < 0) { montrerAide('Touche un bord de l’alvéole du milieu.'); return; }
      if (!monde.allumerCote(k)) { montrerAide('Ce côté est déjà compté. Continue de faire le tour !'); return; }
      e.n++; progres(); pips(e.n, 6, 'Côtés'); nombre(e.n);
      if (e.n >= 6) { bloque = true; monde.signaler([]); plusTard(() => ouvrirQuiz(mission.quiz, () => { bloque = true; reussir(); }), 1900); }
    },
    cibles() { return []; }
  },
  cycle: {
    prepare() {
      const milieu = (monde.cellule(monde.C0 - 3, monde.R0).x + monde.cellule(monde.C0 + 3, monde.R0).x) / 2;      // les quatre alvéoles bien au centre
      monde.installer({abeilles: {ouvriere: 4}, cadre: {x: milieu, y: 0.3, w: 13.4, h: 7.2}, libre: {x: milieu, y: 0, w: 13, h: 2.2}, graine: 6});
      for (const c of monde.cellules) if (dansLeBloc(c, 5, 2)) monde.poser(c, 'couvain');
      const ordres = [['larve', 'naissance', 'oeuf', 'nymphe'], ['nymphe', 'oeuf', 'naissance', 'larve'], ['naissance', 'larve', 'nymphe', 'oeuf']], ordre = ordres[(erreurs + faites()) % 3];
      e.cels = [-3, -1, 1, 3].map((dc, k) => { const c = monde.cellule(monde.C0 + dc, monde.R0); monde.poser(c, ordre[k]); return c; });
      pips(0, 4, 'Dans l’ordre');
    },
    touche(v) {
      const cel = v.cellule; if (!cel || !e.cels.includes(cel)) { montrerAide('Touche une des quatre alvéoles ouvertes.'); return; }
      const et = mission.etapes[e.n], k = mission.etapes.findIndex(x => x.etat === cel.etat);
      if (k < e.n) { montrerAide('Celle-ci est déjà rangée. Et ensuite ?'); return; }
      if (k !== e.n) { erreur('Ça, c’est ' + mission.etapes[k].nom + '. On cherche ce qui vient ' + (e.n === 0 ? 'en tout premier : un minuscule grain blanc.' : 'juste après ' + mission.etapes[e.n - 1].nom + '.')); return; }
      const b = document.createElement('b'); b.textContent = String(e.n + 1); $('etiquettes').appendChild(b); e.etiq = (e.etiq || []).concat([{el: b, pos: {x: cel.x, y: cel.y + 1.15, z: 0.3}}]);
      monde.jetRuche(cel.x, cel.y, 0.6, 0xffffff, 14, {force: 1.8, plat: true, poids: 0});
      e.n++; progres(); sons.compte(e.n); pips(e.n, 4, 'Dans l’ordre'); montrerAide(et.bravo, true, true, 12000);
      if (e.n >= 4) { bloque = true; monde.signaler([]); plusTard(reussir, 5200); }
    },
    cibles() { const c = e.cels.find(x => x.etat === mission.etapes[e.n].etat); return c ? [{pos: posCel(c), taille: 2.5}] : []; }
  },
  miel: {
    prepare() {
      monde.installer({abeilles: {ouvriere: 6}, cadre: {x: 0, y: 0.35, w: 12.5, h: 8.6}, libre: {x: 0, y: 0, w: 12, h: 1.6}, graine: 9});
      for (const c of monde.cellules) if (dansLeBloc(c, 5, 3)) monde.poser(c, c.r < monde.R0 ? ((c.i * 3) % 4 ? 'ferme' : 'miel') : c.r > monde.R0 && (c.i * 5) % 7 === 0 ? 'pollen' : 'vide');
      e.cels = [-2, 0, 2].map(dc => { const c = monde.cellule(monde.C0 + dc, monde.R0); monde.poser(c, 'nectar', {niveau: 0.62}); c.murit = undefined; c.pret = false; c.lance = false; return c; });
      e.etape = 'ventiler'; e.ventileuses = []; pips(0, 3, 'Miel prêt');
    },
    touche(v) {
      const cel = v.cellule; if (!cel || !e.cels.includes(cel)) { montrerAide(e.etape === 'ventiler' ? mission.aide : 'Touche une alvéole de miel prêt, encore ouverte.'); return; }
      if (e.etape === 'ventiler') {
        if (cel.lance) { montrerAide(cel.pret ? 'Ce miel est prêt. Occupe-toi des autres alvéoles de nectar.' : 'Les ouvrières ventilent déjà celle-ci. Patience, l’eau s’en va !'); return; }
        cel.lance = true; cel.murit = 0; cel.muritEn = calme ? 1.2 : 3.4; cel.niveauVoulu = 0.34; sons.touche(); progres();
        const h = monde.appeler(cel, true); if (h) e.ventileuses.push(h);
      } else {
        if (cel.etat === 'ferme') { montrerAide('Celle-ci est déjà fermée.'); return; }
        monde.poser(cel, 'ferme', {anime: true}); sons.goutte(); monde.jetRuche(cel.x, cel.y, 0.5, 0xfbe6a2, 10, {force: 1.4, plat: true, poids: 0});
        e.n2++; progres(); pips(e.n2, 3, 'Fermées'); nombre(e.n2);
        if (e.n2 >= 3) { bloque = true; monde.signaler([]); plusTard(() => ouvrirQuiz(mission.quiz, () => { bloque = true; reussir(); }), 1900); }
      }
    },
    tic() {
      if (e.etape !== 'ventiler') return;
      for (const c of e.cels) {
        if (c.lance && !c.pret && Math.random() < 0.12) monde.jetRuche(c.x + (Math.random() - 0.5) * 0.8, c.y + 0.3, 0.4, 0xffffff, 1, {force: 0.4, plat: true, poids: 0, monte: 1.3, taille: 0.3, duree: 1.2});
        if (c.lance && !c.pret && c.murit >= 1) { c.pret = true; e.n++; sons.compte(e.n); pips(e.n, 3, 'Miel prêt'); progres(); }
      }
      if (e.n >= 3) {
        e.etape = 'fermer'; e.n2 = 0; e.ventileuses.forEach(h => { h.mode = 'marche'; h.pause = 0.2; });
        plusTard(() => { pips(0, 3, 'Fermées'); consigne(mission.texteFermer, mission.texteFermer); }, 900);
      }
    },
    cibles() { return e.cels.filter(c => e.etape === 'ventiler' ? !c.lance : c.etat !== 'ferme').map(c => ({pos: posCel(c), taille: 2.4})); }
  },
  danse: {
    prepare() {
      const portrait = innerWidth < innerHeight;
      monde.installer({abeilles: {ouvriere: 3}, cadre: {x: 0, y: portrait ? -3.5 : -2.6, w: portrait ? 11 : 15, h: portrait ? 15 : 13.4}, libre: {x: 0, y: 1, w: 12, h: 12}, graine: 4});
      for (const c of monde.cellules) if (Math.hypot(c.x, c.y - 0.5) < 6.6) monde.poser(c, (c.i * 3) % 11 === 0 ? 'miel' : 'vide');
      e.k = 0; pips(0, mission.manches.length, 'Danses comprises');
      document.body.classList.add('aideEnBas');
      this.manche();
    },
    manche() {
      const m = mission.manches[e.k]; monde.danser(m.angle, 0, 0.5); monde.montrerFleche(false); $('dChoix').hidden = true;
      plusTard(() => { if (mission && mission.type === 'danse') this.choix(); }, e.k === 0 ? 5200 : 3200);
    },
    choix() {
      const boite = $('dBoutons'); boite.textContent = '';
      const noms = {0: 'Vers le soleil', 90: 'À droite du soleil', 180: 'À l’opposé du soleil', 270: 'À gauche du soleil'}, sens = {0: 'vers le haut', 90: 'vers la droite', 180: 'vers le bas', 270: 'vers la gauche'};
      const bon = mission.manches[e.k].angle;
      [0, 90, 180, 270].forEach(a => {
        const b = document.createElement('button'); b.type = 'button'; b.dataset.angle = String(a);
        const fx = 50 + Math.sin(a * Math.PI / 180) * 31, fy = 56 - Math.cos(a * Math.PI / 180) * 31;
        b.innerHTML = '<svg viewBox="0 0 100 100" aria-hidden="true"><rect x="2" y="2" width="96" height="96" rx="14" fill="#8fd46a"/>' +
          '<g fill="#ffd21a" stroke="#f59a0c" stroke-width="2"><circle cx="50" cy="11" r="7"/></g>' +
          '<path d="M50 56L' + fx.toFixed(1) + ' ' + fy.toFixed(1) + '" stroke="#fff" stroke-width="3" stroke-dasharray="4 4" fill="none"/>' +
          '<path d="M50 46l8.5 5v10L50 66l-8.500-5V51z" fill="#f7cf5a" stroke="#8a5a14" stroke-width="2.500"/>' +
          [[-6, 3], [6, 3], [0, -5]].map(([dx, dy]) => '<circle cx="' + (fx + dx).toFixed(1) + '" cy="' + (fy + dy).toFixed(1) + '" r="5.500" fill="#ff5fa2" stroke="#fff" stroke-width="1.500"/><circle cx="' + (fx + dx).toFixed(1) + '" cy="' + (fy + dy).toFixed(1) + '" r="1.800" fill="#ffe14a"/>').join('') + '</svg>';
        const t = document.createElement('span'); ecrire(t, noms[a]); b.appendChild(t);
        b.onclick = () => {
          if (bloque) return;
          if (a === bon) {
            b.classList.add('oui'); sons.bravo(); e.k++; e.n++; progres(); pips(e.n, mission.manches.length, 'Danses comprises'); bloque = true;
            montrerAide(mission.manches[e.k - 1].bravo, true, true, 12000);
            plusTard(() => { if (e.k >= mission.manches.length) { $('dChoix').hidden = true; reussir(); } else { bloque = false; cacherAide(); this.manche(); } }, 5200);
          } else {
            b.classList.add('non'); b.disabled = true; monde.montrerFleche(true);
            erreur('Regarde encore : elle avance en frétillant ' + sens[bon] + '. Sur le rayon, le haut veut dire « vers le soleil ».');
          }
        };
        boite.appendChild(b);
      });
      $('dChoix').hidden = false;
      if (e.k === 0) dire('Où sont les fleurs ? Touche le bon plan : le soleil est en haut, la ruche au milieu.');
    },
    touche() { montrerAide('Regarde la danseuse, puis choisis un des plans en bas.'); },
    cibles() { return []; }
  }
};

function lancerMission() {
  toutArreter();
  mission = MISSIONS[age][iMission]; e = {n: 0, n2: 0}; aideActive = false; erreurs = 0; tCalme = 0; bloque = true;
  const monTour = tour;
  const pret = () => {
    if (monTour !== tour || !mission) return;      // on est reparti ailleurs pendant le fondu
    if (monde.lieu !== mission.lieu) monde.allerA(mission.lieu);
    if (mission.lieu === 'pre') { monde.rafraichirPre(); const d = DEPART[age + ':' + mission.id] || [0, 5]; monde.placer(d[0], d[1]); }
    montrer('jeu'); bloque = false;
    ecrire($('mNum'), 'Mission ' + (iMission + 1) + ' / ' + MISSIONS[age].length + (age === 7 ? ' · ' + mission.titre : ''));
    $('bAide').classList.remove('appelle'); $('compteur').textContent = '';
    TYPES[mission.type].prepare();
    const premier = mission.demandes ? mission.demandes[0] : mission;
    sons.mission(); consigne(premier.texte || mission.texte, premier.dit || mission.dit, mission.image);
  };
  if (ecran === 'jeu' && monde.lieu === mission.lieu) pret(); else fondu(pret);
}

function reussir() {
  bloque = true; monde.arreter(); monde.signaler([]); $('fleche').hidden = true; $('dChoix').hidden = true; cacherAide();
  const m = mission, nouvelle = !garde.fait[age][m.id];
  garde.fait[age][m.id] = 1; sauver();
  let adresse = '';
  // un paquet de cartes par mission réussie ; la raison est unique : rejouer la mission n'en redonne pas
  if (nouvelle) { try { if (window.Paquet) adresse = window.Paquet.donner(String(age), 'ruche-3d-' + age + '-' + m.id) || ''; } catch (err) { adresse = ''; } }
  $('bImage').src = portraits[m.image] || ''; ecrire($('bFait'), m.fait);
  ecrire($('bSur'), 'Mission ' + (iMission + 1) + ' réussie !');
  $('bPaquet').hidden = !adresse; if (adresse) $('bLien').href = adresse;
  plusTard(() => {
    $('bravo').hidden = false; $('bSuite').focus({preventScroll: true});
    sons.bravo();
    dire('Bravo ! ' + m.fait + (adresse ? ' Tu gagnes un paquet de cartes !' : '') + (age === 4 ? ' Touche le bouton pour continuer.' : ''));
  }, 500);
  $('bSuite').onclick = () => {
    $('bravo').hidden = true; taire();
    if (faites() >= MISSIONS[age].length && nouvelle) { finir(); return; }
    if (iMission + 1 < MISSIONS[age].length) { iMission++; lancerMission(); } else ouvrirRayon();
  };
}
function finir() {
  toutArreter(); decor(); montrer('final');
  const texte = age === 4
    ? 'Tu sais voler, butiner et t’occuper de la ruche comme une vraie abeille. Tout le rayon est plein de miel !'
    : 'Nectar, pollen, alvéoles, reine, miel, danse : tu connais maintenant les secrets de la ruche. Et tu sais comment protéger les abeilles !';
  ecrire($('fTexte'), texte); sons.fete(); dire(texte);
  for (let i = 0; i < 5; i++) plusTard(() => monde.jetPre(monde.abeille.pos.x + (Math.random() - 0.5) * 8, 4 + Math.random() * 3, monde.abeille.pos.z - 3, [0xffc21a, 0xff5fa2, 0xffffff, 0x7cc4ea][i % 4], 26, {force: 3.5, taille: 0.34, duree: 1.8}), i * 350);
}
function choisirAge(a) {
  age = a; opt.large = age === 4;
  document.body.setAttribute('data-age', String(age));
  monde.abeille.vitesseMax = age === 4 ? 9 : 10.5;
}

/* ---- à chaque image ---- */
let dernier = 0, enMarche = false, glisse = false, idDoigt = -1, tOiseau = 3, idImage = 0, nImage = 0;
function image(maintenant) {
  if (!enMarche) return;
  idImage = requestAnimationFrame(image);
  // derrière un panneau ou une fenêtre, le pré n'est qu'un décor : une image sur deux suffit, la tablette chauffe moins
  const decorSeul = ecran !== 'jeu' && ecran !== 'enquete' || !$('bravo').hidden || !$('quiz').hidden;
  monde.mesure(decorSeul);
  if (decorSeul && (++nImage & 1)) return;
  const dt = Math.min(0.05, Math.max(0.001, (maintenant - dernier) / 1000)); dernier = maintenant;
  for (let k = 0; k < vite; k++) { if (bloque && monde.lieu === 'pre' && monde.abeille.mode === 'vol' && monde.abeille.action <= 0) monde.arreter(); monde.maj(dt); if (mission && !bloque && TYPES[mission.type].tic) TYPES[mission.type].tic(dt); }
  if (grandes) grandes.tic();
  monde.rendre();
  // les sons de fond : le vent et les oiseaux dehors, le ronron de la ruche dedans
  if (ctx && bzz) {
    const dehors = monde.lieu === 'pre', a = monde.abeille, v = Math.hypot(a.vit.x, a.vit.z);
    const muet = garde.muet || ecran !== 'jeu';
    bzz.g.gain.value = muet ? 0 : dehors ? (a.mode === 'vol' ? 0.012 + Math.min(0.03, v * 0.004) : 0.004) : 0.02;
    bzz.o1.frequency.value = dehors ? 190 + v * 4 : 150; bzz.o2.frequency.value = dehors ? 197 + v * 4.2 : 153;
    fond.gain.value = muet ? 0 : dehors ? 0.22 : 0.5; fondFiltre.frequency.value = dehors ? 900 : 260;
    if (dehors && !muet) { tOiseau -= dt; if (tOiseau < 0) { tOiseau = 3 + Math.random() * 7; sons.oiseau(); } }
  }
  if (ecran !== 'jeu' || !mission) return;
  // les numéros posés sur les alvéoles (le cycle de vie)
  if (e.etiq) for (const q of e.etiq) { const p = monde.ecran(q.pos); q.el.style.transform = 'translate(' + p.x.toFixed(0) + 'px,' + p.y.toFixed(0) + 'px)'; }
  if (bloque) { $('fleche').hidden = true; monde.signaler([]); return; }
  // l'aide vient toute seule si on cherche longtemps : vite pour les petits, plus tard (et sur demande) pour les grands
  tCalme += dt;
  if (!aideActive && tCalme > (age === 4 ? 7 : 45)) { if (age === 4) aideActive = true; else $('bAide').classList.add('appelle'); }
  const fl = $('fleche');
  if (!aideActive) { fl.hidden = true; monde.signaler([]); return; }
  let liste = TYPES[mission.type].cibles();
  if (monde.lieu === 'pre') {
    const a = monde.abeille.pos;
    liste = liste.map(c => ({c, d: Math.hypot(c.pos.x - a.x, c.pos.z - a.z)})).sort((x, y) => x.d - y.d).map(x => x.c);
    const vues = liste.filter(c => monde.ecran(c.pos).dedans).slice(0, 3);
    monde.signaler(vues);
    if (!vues.length && liste.length) placerFleche(fl, liste[0].pos.x - a.x, -(liste[0].pos.z - a.z)); else fl.hidden = true;
  } else { fl.hidden = true; monde.signaler(liste.slice(0, 4)); }
}
function placerFleche(fl, dx, dy) {
  // la flèche se pose au bord de l'écran, du côté où il faut aller (dy : vers le fond du pré)
  const w = innerWidth, h = innerHeight, ang = Math.atan2(-dy, dx);
  const haut = $('mission').getBoundingClientRect().bottom + Math.min(h * 0.08, 50);
  const rx = w / 2 - Math.min(w * 0.2, 150), ry = Math.sin(ang) < 0 ? h / 2 - haut : h / 2 - Math.min(h * 0.26, 140);
  const k = 1 / Math.max(Math.abs(Math.cos(ang)) / rx, Math.abs(Math.sin(ang)) / Math.max(40, ry));
  fl.hidden = false;
  fl.style.transform = 'translate(' + (w / 2 + Math.cos(ang) * k).toFixed(0) + 'px,' + (h / 2 + Math.sin(ang) * k).toFixed(0) + 'px) rotate(' + ang.toFixed(3) + 'rad)';
}

function marche(oui) {
  if (oui && !enMarche && monde) { enMarche = true; dernier = performance.now(); cancelAnimationFrame(idImage); idImage = requestAnimationFrame(image); if (ctx && !garde.muet) ctx.resume(); }
  else if (!oui && enMarche) { enMarche = false; cancelAnimationFrame(idImage); taire(); if (ctx) ctx.suspend(); }
}

/* ---- le doigt, la souris, le clavier ---- */
function brancher() {
  const toile = $('toile');
  const onde = (x, y) => { const t = $('touche'); t.style.transform = 'translate(' + x + 'px,' + y + 'px)'; t.classList.remove('onde'); void t.offsetWidth; t.classList.add('onde'); };
  toile.addEventListener('pointerdown', ev => {
    if (ecran === 'enquete') { onde(ev.clientX, ev.clientY); if (grandes.touche(ev.clientX, ev.clientY)) { glisse = true; idDoigt = ev.pointerId; } ev.preventDefault(); return; }
    if (ecran !== 'jeu' || bloque || !mission) return;
    audio();
    const v = monde.viser(ev.clientX, ev.clientY);
    onde(ev.clientX, ev.clientY);
    if (monde.lieu === 'ruche') { sons.touche(); TYPES[mission.type].touche(v); }
    else if (v.type === 'sol') { monde.volerVers(v.pos.x, v.pos.z); glisse = true; idDoigt = ev.pointerId; try { toile.setPointerCapture(ev.pointerId); } catch (err) { /* vieux navigateur */ } }
    else { monde.allerSur(v); sons.touche(); glisse = false; }
    ev.preventDefault();
  });
  toile.addEventListener('pointermove', ev => {
    if (glisse && ev.pointerId === idDoigt && ecran === 'enquete') { grandes.touche(ev.clientX, ev.clientY, true); return; }
    if (!glisse || ev.pointerId !== idDoigt || ecran !== 'jeu' || bloque || monde.lieu !== 'pre') return;
    const v = monde.viser(ev.clientX, ev.clientY); if (v.type === 'sol') monde.volerVers(v.pos.x, v.pos.z);
  });
  const fin = ev => { if (ev.pointerId === idDoigt) glisse = false; };
  toile.addEventListener('pointerup', fin); toile.addEventListener('pointercancel', fin);
  toile.addEventListener('contextmenu', ev => ev.preventDefault());

  const dir = {ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1]};
  const tenues = {};
  const majTouches = () => { let x = 0, y = 0; for (const k in tenues) { x += dir[k][0]; y += dir[k][1]; } monde.abeille.touches.x = x; monde.abeille.touches.y = y; };
  addEventListener('keydown', ev => {
    if (ecran !== 'jeu' || bloque || !mission || monde.lieu !== 'pre') return;
    if (dir[ev.key]) { if (monde.abeille.mode === 'pose' && monde.abeille.action <= 0) monde.decoller(); tenues[ev.key] = 1; majTouches(); audio(); ev.preventDefault(); }
    else if ((ev.key === ' ' || ev.key === 'Enter') && ev.target === document.body) {   // se poser sur ce qu'il y a de plus près
      const a = monde.abeille.pos; let mieux = null, d = 9;
      for (const c of monde.cibles) { if (c.inactif) continue; const q = Math.hypot(c.pos.x - a.x, c.pos.z - a.z) - (c.type === 'ruche' ? 3 : 0); if (q < d) { d = q; mieux = c; } }
      if (mieux) monde.allerSur(mieux); else montrerAide('Approche-toi d’une fleur, puis appuie sur Espace pour t’y poser.');
      ev.preventDefault();
    }
  });
  addEventListener('keyup', ev => { if (dir[ev.key]) { delete tenues[ev.key]; majTouches(); } });
  addEventListener('blur', () => { for (const k in tenues) delete tenues[k]; majTouches(); });

  document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { audio(); choisirAge(+b.dataset.age); ouvrirRayon(); }));
  $('reecouter').onclick = $('bRedire').onclick = $('qRedire').onclick = () => { audio(); dire(derniereParole); };
  $('redire').onclick = () => { audio(); dire(mission ? e.dit : derniereParole); };
  $('bAide').onclick = demanderAide;
  document.querySelectorAll('.versEnquetes').forEach(b => { b.onclick = () => { audio(); sons.touche(); ouvrirEnquetes(); }; });
  $('eqMissions').onclick = () => { audio(); if (age) ouvrirRayon(); else { toutArreter(); montrer('accueil'); } };
  $('maison').onclick = () => { if (ecran === 'enquete') ouvrirEnquetes(); else if (age) ouvrirRayon(); else { toutArreter(); montrer('accueil'); } };
  $('rejouer').onclick = () => ouvrirRayon();
  $('changer').onclick = () => { toutArreter(); montrer('accueil'); };
  $('rAge').onclick = () => { toutArreter(); montrer('accueil'); };
  const son = $('son');
  const majSon = () => { son.setAttribute('aria-pressed', garde.muet ? 'true' : 'false'); son.setAttribute('aria-label', garde.muet ? 'Remettre le son' : 'Couper le son'); };
  son.onclick = () => { garde.muet = !garde.muet; sauver(); majSon(); if (garde.muet) { taire(); if (ctx) ctx.suspend(); } else audio(); };
  majSon();

  let tRedim = 0;
  const redim = () => { monde.taille(); grandes.cadre(); clearTimeout(tRedim); tRedim = setTimeout(() => { if (ecran === 'rayon') ouvrirRayon(false); }, 250); };
  addEventListener('resize', redim);
  addEventListener('orientationchange', () => setTimeout(redim, 200));
  document.addEventListener('visibilitychange', () => marche(!document.hidden));   // onglet caché : tout s'arrête
  addEventListener('pagehide', taire);
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
}

/* ---- départ ---- */
function sansGL() { montrer('sansgl'); }
/* le modèle n'est pas arrivé, même en insistant : un message, et un bouton pour réessayer */
function rate(err) {
  console.error(err); montrer('charge');
  $('chargeSur').hidden = document.querySelector('.barreCharge').hidden = true; $('chargeTxt').hidden = $('chargeEncore').hidden = false;
  $('bEncore').onclick = () => location.reload();
}
(function depart() {
  if (params.has('sansgl') || !webglPossible()) { sansGL(); return; }
  try { monde = creerMonde($('toile'), opt); }
  catch (err) { sansGL(); return; }
  $('toile').addEventListener('webglcontextlost', ev => { ev.preventDefault(); marche(false); toutArreter(); sansGL(); });
  $('toile').addEventListener('webglcontextrestored', () => location.reload());      // la carte graphique revient : on repart proprement (la progression est gardée)
  monde.sur.arrive = c => {
    if (!mission || ecran !== 'jeu' || bloque) return;
    const t = TYPES[mission.type], semis = mission.type === 'planter' || mission.type === 'proteger'; if (!t.arrive) return;
    // l'abeille est allée voir autre chose que ce que la mission demande : on le dit, et on rappelle quoi faire
    if (c.type === 'bete' && mission.type !== 'betes') { montrerAide('Coucou, ' + BETES[c.ref.id].le + ' ! ' + (e.aide || mission.aide)); return; }
    if (c.type === 'trou' && !semis) { montrerAide(e.aide || mission.aide); return; }
    if (c.type === 'ruche' && (semis || mission.type === 'betes')) { montrerAide(e.aide || mission.aide); poseEtRepart(0.5); return; }
    t.arrive(c);
  };
  monde.charger(p => { $('avance').style.width = Math.round(p * 100) + '%'; }).then(() => {
    portraits = monde.portraits(['abeille', 'reine', 'larve', 'miel', 'ruche', 'pousse', 'papillon', 'coccinelle', 'pissenlit', 'lavande', 'bleuet', 'coquelicot']);
    $('imgAge4').src = portraits.abeille; $('imgAge7').src = portraits.reine;
    monde.placer(0.5, 4.5);
    for (let i = 0; i < 10; i++) monde.maj(0.05);
    grandes = creeEnquetes({$, monde, sons, dire, taire, audio, montrer, garde, sauver, calme});
    brancher();
    window.__ruche = {monde, TYPES, grandes, etat: () => ({age, iMission, id: mission && mission.id, e, ecran, bloque, erreurs, aideActive, lieu: monde.lieu, ips: monde.ips, ratio: monde.ratio, niveau: monde.niveau}),
      cibles: () => mission ? TYPES[mission.type].cibles().map(c => Object.assign({}, monde.ecran(c.pos))) : [], vite: k => { vite = k; }};
    const a = +params.get('age'), q = +params.get('enquete');      // ?enquete=3&n=2 : droit à une enquête, pour la regarder
    if (a === 4 || a === 7) {
      choisirAge(a);
      const k = +params.get('m');
      if (k >= 1 && k <= MISSIONS[a].length) { iMission = k - 1; lancerMission(); } else ouvrirRayon(false);
    } else montrer('accueil');
    if (q >= 1 && q <= ENQUETES.length) { ouvrirEnquetes(); if (/^[1-4]$/.test(params.get('n'))) grandes.niveau(+params.get('n')); grandes.commence(q - 1); } else if (params.has('enquetes')) ouvrirEnquetes();
    marche(!document.hidden);
  }).catch(rate);
})();
