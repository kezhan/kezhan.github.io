/* Living in one's home: the words and the buttons around the room (chezmoi.js) and its furniture (rangement.js).
 * habiter(o) → { arranger() } ; o: { $, M, carte, bouton, fermer, garder, dire, Son, note, age(), salle(): the room one is in, heros(x, z, cap): puts the hero there, gagner(id) }.
 * Arranging: the room is seen from above, each square of the floor is 50 cm of the plan. One moves a piece with a finger (or the arrows), turns it with a button. A piece that does not fit goes back, and the game says why, with the lengths.
 * What the child looks for: the largest place to play, a rectangle of free squares that grows or shrinks at each move. The small count its squares, the others multiply, the big ones read it in square metres.
 * Kept in M.chez: { m: { id: [x, z, quarter turns] } }. */
import { MEUBLES, ORDRE, cote, dit, manque, jouer, mesures, bon, libre, ECH } from './rangement.js?v=1';
const LE = { fenetre: 'la fenêtre', plan: 'le plan de la chambre' }, { max, min, round } = Math;
export function habiter(o) {
  const { $, M } = o, T = (t, v = {}) => Object.keys(v).reduce((s, k) => s.replace('{' + k + '}', v[k]), t);      // written in French: joueurs/langues.js puts each sentence in the child's language, on the screen and in the voice
  // the place to play, said at the child's level
  function place(s) { const j = jouer(s.plan), a = o.age(); if (!j.n) return ''; if (a < 7) return T('Ta place pour jouer : {n} carreaux.', { n: j.n }); if (a < 10) return T('Ta place pour jouer : {n} carreaux sur {n1}, cela fait {n2} carreaux.', { n: j.a, n1: j.c, n2: j.n }); return T('Ta place pour jouer : {x} sur {x1}, cela fait {n} m².', { x: dit(j.a), x1: dit(j.c), n: String(j.n / ECH / ECH).replace('.', ',') }); }
  function pourquoi(s, e) {
    const r = e.souci, id = e.id, a = o.age(); if (r.r === 'porte') return 'Il faut pouvoir ouvrir la porte et entrer : ce passage reste libre.'; if (r.r === 'fenetre') return 'Il faut un chemin jusqu’à la fenêtre, pour l’ouvrir et arroser les plantes.'; if (r.r === 'lumiere') return 'Un meuble haut devant la fenêtre cacherait la lumière du jour.';
    if (r.r === 'passage') return T('Il n’y aurait plus de chemin pour atteindre {x}. Laisse un passage.', { x: LE[r.avec] || MEUBLES[r.avec].le }); if (r.r === 'mur') return 'La chambre n’est pas assez large ici.';
    const m = a >= 7 && manque(e.essai, id); if (m) return T('Ici, il y a {x} de place. Il en faut {x1} : il manque {x2}.', { x: dit(m.place), x1: dit(m.piece), x2: dit(m.manque) }); return T('Pas ici : {x} prend déjà cette place.', { x: MEUBLES[r.avec].le });
  }
  function taille(s, id) { const [w, d] = cote(s.plan, id), a = o.age(); if (a < 7) return MEUBLES[id].nom + '. ' + 'Pose ton doigt dessus et fais glisser.'; if (id === 'tapis') return T('Le tapis : un rond de {x} de large. On peut marcher dessus.', { x: dit(3) }); return T('{x} : {x1} de long, {x2} de large.', { x: MEUBLES[id].nom, x1: dit(max(w, d)), x2: dit(min(w, d)) }); }
  function arranger() {
    const s = o.salle(); if (!s || !s.ranger) return; const R = s.ranger, a = o.age(), depart = jouer(s.plan).n; let dernier = '';
    const mot = (t, parle) => { const p = [t, place(s)].filter(Boolean).join(' '); $('texte').textContent = p.replace(/ ([!?:;»])/g, '\u00a0$1'); if (parle && a < 9 && p !== dernier) o.Son.dire(p); dernier = p; };
    o.carte({ nom: 'Arranger ma chambre', texte: '', classe: 'ranger', suite: [['C’est rangé', () => o.fermer()]] }); document.body.dataset.garde = 1; o.heros(0, -1.2, 0);
    const boutons = {}; ORDRE.forEach(id => { boutons[id] = o.bouton($('choix'), MEUBLES[id].nom, () => R.choisir(id)); boutons[id].dataset.meuble = id; }); const outils = document.createElement('div'); outils.className = 'outils'; $('choix').appendChild(outils); o.bouton(outils, 'Tourner', () => R.tourner()).id = 'chezTourner'; o.bouton(outils, 'Comme au début', () => R.remettre()).id = 'chezDebut';
    if (a >= 7) o.note(a >= 10 ? T('Un carreau du sol : 50 cm. La chambre : {x} sur {x1}, cela fait {n} m². Les meubles en couvrent {n1} %.', { x: dit(2 * s.W), x1: dit(s.L), n: String(mesures(s.plan).piece).replace('.', ','), n1: mesures(s.plan).pour100 }) : 'Un carreau du sol mesure 50 cm.'); o.note('Cette chambre est imaginée, et dessinée deux fois plus grande que son plan, pour s’y promener. En vrai, on mesure avant de pousser un meuble : essaie avec un mètre, et un grand.');
    const marges = () => { const c = $('carte').getBoundingClientRect(), W = innerWidth, H = innerHeight, h = min(.2, 64 / H); if (c.width > W * .7) R.marges(min(.6, max(0, (H - c.top) / H)), 0, h); else R.marges(0, min(.6, max(0, (W - c.left) / W)), h); };
    const touche = e => { const k = { ArrowLeft: [-.5, 0], ArrowRight: [.5, 0], ArrowUp: [0, -.5], ArrowDown: [0, .5] }[e.key]; if (k) { e.preventDefault(); e.stopPropagation(); R.pousser(...k); } else if (e.key === 't' || e.key === 'T') R.tourner(); };
    const finir = () => { if (!R.actif) return; R.fin(); removeEventListener('keydown', touche, true); s.temps = null; s.change = null; M.chez = Object.assign({}, M.chez, { m: JSON.parse(JSON.stringify(s.plan.m)) }); o.garder(); o.heros(0, -2.2, Math.PI); const n = jouer(s.plan).n; if (n > depart) { o.gagner('chezmoi-place'); o.dire(T(a < 10 ? 'Ta place pour jouer a grandi : {n} carreaux de plus !' : 'Ta place pour jouer a grandi de {n} carreaux. Un carreau, c’est un quart de mètre carré.', { n: n - depart }), 6000); } };
    s.change = e => { ORDRE.forEach(id => boutons[id].setAttribute('aria-pressed', String(id === e.id))); $('chezTourner').disabled = !e.id || e.id === 'tapis'; if (!e.id) return; if (!e.ok) { mot(e.pose ? pourquoi(s, e) : e.souci.r === 'meuble' ? T('Pas ici : {x} prend déjà cette place.', { x: MEUBLES[e.souci.avec].le }) : pourquoi(s, e), e.pose); if (e.pose) o.Son.bruit('non'); } else { mot(taille(s, e.id), e.pose); if (e.pose) o.Son.bruit('pas'); } };
    s.temps = () => { if ($('carte').hidden || !$('choix').classList.contains('ranger')) finir(); else marges(); };
    addEventListener('keydown', touche, true); R.debut(); marges();
  }
  return { arranger, place: () => jouer(o.salle().plan), bon: () => bon(o.salle().plan), libre: (x, z) => libre(o.salle().plan, x, z, .3) };      // the last three: for the robot
}
