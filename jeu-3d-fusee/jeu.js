// Mission fusée — le jeu : l'accueil, le choix de l'âge, le plan des missions, la progression gardée, les récompenses.
// monde.js bâtit les lieux en 3D, missions.js raconte les seize premières missions, missions9.js la série difficile (gravité, orbites), interface.js tient les boutons et les jauges.
import { $, Q, E, Son, Stop, arrete, creeRendu, branchesDoigt, demarre, suspend, viser, vue, redire, tais, dire, amorceVoix, image, V3, ecran, centre, vise, borne, rendu, toile, calme } from './moteur.js';
import { charge, aller, remonte, montre, F, G, astres } from './monde.js';
import { apresAppui } from './chargeur.js';
import { MISSIONS, icone, nettoie } from './missions.js';
import { etat, range, voile, tenu, relache, typo } from './interface.js';

const CLE = 'mission-fusee';
// Une sauvegarde abîmée (autre chose qu'un objet, des listes qui n'en sont pas, des numéros impossibles) ne bloque rien.
const sauve = () => { try { const s = JSON.parse(localStorage.getItem(CLE) || '{}'); return s && typeof s === 'object' && !Array.isArray(s) ? s : {}; } catch (e) { return {}; } };
const faites = age => { const f = sauve()[age]; return Array.isArray(f) ? [...new Set(f.filter(i => Number.isInteger(i) && i >= 0 && i < MISSIONS[age].length))] : []; };
function note(age, i) { try { const s = sauve(), f = faites(age); if (!f.includes(i)) f.push(i); s[age] = f; localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} }

let courante = -1;
// ------------------------------------------------------------------ la série de l'enfant : deux portes, trois séries ; la seconde ouvre la difficile quand le niveau (joueurs.js) le permet ou que la série 7 est finie
const JR = window.Joueurs, SERIES = [4, 7, 9];
const cran = () => { try { return (JR && JR.actif() && JR.difficulte()) || 0; } catch (e) { return 0; } };
const serieDe = p => p === 7 && (cran() >= 8.8 || faites(7).length >= MISSIONS[7].length || (cran() >= 8.2 && faites(9).length)) ? 9 : p;
const serie = a => { E.age = a; document.body.dataset.age = document.body.dataset.serie = a; };
let faute = false;            // un seul avis par question : la première erreur, ou la réussite sans erreur ; jamais pour une mission déjà réussie
E.avis = juste => {
  if (juste && faute) { faute = false; return; }
  if (!juste && faute) return;
  faute = !juste;
  if (courante < 0 || faites(E.age).includes(courante)) return;
  try { if (JR && JR.actif()) JR.resultat(juste); } catch (e) {}
};
function paliers() { document.querySelectorAll('.plusFacile').forEach(b => { b.hidden = E.age === 4; }); document.querySelectorAll('.plusDifficile').forEach(b => { b.hidden = E.age === 9; }); }
function ecranDe(nom) {
  document.body.dataset.ecran = nom;
  for (const id of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(id).hidden = id !== nom && !(id === 'jeu' && nom === 'fin');
  $('versPlan').hidden = nom !== 'jeu' && nom !== 'fin';
  $('num').hidden = nom !== 'jeu';
  $('redire').hidden = nom !== 'jeu' && nom !== 'fin' && !(nom === 'plan' && E.age === 4);
  if (nom !== 'jeu' && nom !== 'fin') tais();
  E.eco = nom === 'plan' ? 2 : nom === 'fin' ? 3 : 1;
}
function decorAccueil() {
  aller('pas'); remonte(['etage1', 'etage2', 'vaisseau', 'coiffe']); montre(F.g); G.passerelle.rotation.y = 0;
  viser({ cible: new V3(0, 10.4, 0), dist: 54, az: .7, el: .07, champ: 40 }, true);      // la fusée sous le titre, pas derrière
  vue.tourne = .07; vue.libre = true; vue.elMin = .02; vue.elMax = .6;
}
function accueil() { arrete(); nettoie(); voile(false); decorAccueil(); document.querySelector('.age[data-age="7"] span').textContent = serieDe(7) === 9 ? 'Gravité, orbites, rendez-vous' : 'Je pilote et je comprends pourquoi'; ecranDe('accueil'); }
function plan() {
  arrete(); nettoie(); voile(false);
  if (courante >= 0 || document.body.dataset.ecran === 'charge') decorAccueil();
  courante = -1;
  const f = faites(E.age), suivante = MISSIONS[E.age].findIndex((m, i) => !f.includes(i)), liste = $('missions');
  liste.textContent = '';
  MISSIONS[E.age].forEach((m, i) => {
    const li = document.createElement('li'), b = document.createElement('button');
    b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === suivante ? ' suivante' : '');
    b.innerHTML = `<i>${i + 1}</i>${icone(m.ico)}<b></b>`; b.querySelector('b').textContent = typo(m.titre);
    b.setAttribute('aria-label', `Mission ${i + 1} : ${m.titre}` + (f.includes(i) ? ' (réussie)' : ''));
    b.onclick = () => lance(i);
    li.appendChild(b); liste.appendChild(li);
  });
  paliers(); ecranDe('plan');
  if (E.age === 4) dire(suivante >= 0 ? 'Touche la mission qui brille !' : 'Choisis une mission !');
}
async function lance(i) {
  arrete(); nettoie();
  courante = i; faute = false; etat.erreurs = 0; etat.etape = ''; etat.fini = false;
  const m = MISSIONS[E.age][i], jeton = E.jeton;
  await transition();
  if (jeton !== E.jeton) return;
  $('num').textContent = `Mission ${i + 1}`;
  $('texte').textContent = ''; $('consigne').hidden = true;
  ecranDe('jeu');
  voile(false);
  try {
    await m.jouer();
    reussie(i);
  } catch (e) { if (!(e instanceof Stop)) throw e; }
}
function transition() { $('voile').classList.remove('blanc'); $('voile').classList.add('vu'); return new Promise(r => setTimeout(r, calme ? 30 : 380)); }
function reussie(i) {
  const age = E.age, m = MISSIONS[age][i], dernier = i === MISSIONS[age].length - 1;
  E.avis(true); note(age, i); range(); etat.fini = true;
  // un paquet de cartes par mission réussie, une seule fois (le jeu marche aussi sans ../cartes/paquet.js)
  let adresse = '';
  try { if (window.Paquet) adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'mission-fusee-' + age + '-' + (i + 1)) || ''; } catch (e) {}
  $('finSur').innerHTML = '<span class="etoiles">★★★</span>';
  $('finTitre').textContent = typo(dernier ? 'Mission accomplie !' : 'Mission réussie !');
  $('finTxt').textContent = typo(m.bravo + (dernier && age === 9 ? ' La gravité et les orbites n’ont plus de secret pour toi.' : dernier ? ' Tu as fait tout le voyage, du pas de tir jusqu’à la Lune.' : ''));
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').textContent = dernier ? 'Revoir les missions' : 'Mission suivante';
  $('finSuite').onclick = () => dernier ? plan() : lance(i + 1);
  $('finCabine').hidden = !/lune|alunissage/i.test(m.titre);      // après un voyage vers la Lune : la vraie cabine
  $('voile').classList.remove('vu');
  ecranDe('fin');
  Son.bravo();
  // à 4 ans on ne lit pas encore : le bravo (et ce qu'il faut retenir) est dit à voix haute, et le bouton haut-parleur le redit
  dire($('finTitre').textContent + ' ' + $('finTxt').textContent + (adresse ? ' Tu as gagné un paquet de cartes !' : '') + (age === 4 ? ' Touche le gros bouton pour continuer.' : ''), true, age !== 4);
}

// ------------------------------------------------------------------ les boutons
for (const b of document.querySelectorAll('.age')) b.onclick = () => { Son.pret(); Son.toc(); if (Son.actif) amorceVoix(); serie(+b.dataset.age); apresAppui(b, () => ouvre(() => { serie(serieDe(E.age)); plan(); })); };
for (const [s, n] of [['.plusFacile', -1], ['.plusDifficile', 1]]) document.querySelectorAll(s).forEach(b => { b.onclick = () => { Son.toc(); serie(SERIES[borne(SERIES.indexOf(E.age) + n, 0, 2)]); plan(); }; });
$('changerAge').onclick = accueil;
$('versPlan').onclick = () => { Son.toc(); plan(); };
$('finPlan').onclick = plan;
$('redire').onclick = redire;
$('son').onclick = () => {
  Son.actif = !Son.actif;
  $('son').setAttribute('aria-pressed', String(Son.actif)); $('son').setAttribute('aria-label', Son.actif ? 'Couper le son' : 'Remettre le son');
  if (!Son.actif) { tais(); Son.moteur(0); if (Son.ctx) Son.ctx.suspend(); } else { Son.pret(); Son.toc(); }
  try { localStorage.setItem(CLE + '-son', Son.actif ? '1' : '0'); } catch (e) {}
};
try { if (localStorage.getItem(CLE + '-son') === '0') { Son.actif = false; $('son').setAttribute('aria-pressed', 'false'); $('son').setAttribute('aria-label', 'Remettre le son'); } } catch (e) {}
document.addEventListener('visibilitychange', () => { relache(); suspend(document.hidden); });
addEventListener('blur', relache);
// ni zoom de la page par pincement (Safari), ni menu sur un appui long
for (const e of ['gesturestart', 'gesturechange']) document.addEventListener(e, x => x.preventDefault());
document.addEventListener('contextmenu', e => { if (!e.target.closest || !e.target.closest('a')) e.preventDefault(); });
addEventListener('pagehide', () => { tais(); });
toile.addEventListener('webglcontextlost', e => { e.preventDefault(); suspend(true); });
toile.addEventListener('webglcontextrestored', () => location.reload());

// ------------------------------------------------------------------ c'est parti
creeRendu(); branchesDoigt();
let suite = null, toutPret = false;
/** Ouvre un écran qui a besoin de tous les lieux : s'il en manque encore, la jauge revient le temps qu'ils arrivent. */
async function ouvre(f) {
  if (!toutPret) { ecranDe('charge'); try { await suite; } catch (e) { return; } }
  f();
}
function rate(e) {
  console.error(e);
  $('chargeTxt').textContent = 'Oh ! Le chargement n’a pas marché. Vérifie la connexion, puis touche le bouton.';
  document.querySelector('#charge .jauge').hidden = true; $('recharger').hidden = false; $('recharger').onclick = () => location.reload();
}
charge(p => { $('jauge').style.width = Math.round(p * 100) + '%'; }).then(({ reste }) => {
  suite = reste.then(() => { toutPret = true; }); suite.catch(e => { ecranDe('charge'); rate(e); });
  demarre();
  const age = +Q.get('age'), m = +Q.get('m');
  if (SERIES.includes(age)) { serie(age); ouvre(() => { if (m >= 1 && m <= MISSIONS[age].length) { decorAccueil(); lance(m - 1); } else plan(); }); }
  else accueil();
  if (document.hidden) suspend(true);
}).catch(rate);

// Pour les essais (outils/essai.js) : l'état du jeu et où toucher à l'écran.
window.__jeu = {
  E, etat, vue, tenu, image, G, astres, Son, calme, get rendu() { return rendu; },
  get ecran() { return document.body.dataset.ecran; },
  get mission() { return courante; },
  /** Où un point de la scène tombe à l'écran. */
  projette(x, y, z) { return ecran(new V3(x, y, z)); },
  /** Les cibles de l'étape en cours, avec un point de l'écran où le doigt les atteint vraiment. */
  cibles() {
    return etat.cibles.map(c => {
      const p = ecran(c.point ? c.point() : centre(c.objet));
      let ou = p.devant && p.x > 10 && p.x < innerWidth - 10 && p.y > 10 && p.y < innerHeight - 10 && document.elementFromPoint(p.x, p.y) === toile && vise(etat.cibles, p.x, p.y, 1) === c ? { x: p.x, y: p.y } : null;
      for (let y = 70; !ou && y < innerHeight - 20; y += 22) for (let x = 20; !ou && x < innerWidth - 20; x += 22) if (document.elementFromPoint(x, y) === toile && vise(etat.cibles, x, y, 1) === c) ou = { x, y };
      return { nom: c.nom, bon: !!c.bon, ou };
    });
  }
};
