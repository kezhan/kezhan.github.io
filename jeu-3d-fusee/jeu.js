// Mission fusée — le jeu : l'accueil, le choix de l'âge, le plan des missions, la progression gardée, les récompenses.
// monde.js bâtit les lieux en 3D, missions.js raconte les seize missions, interface.js tient les boutons et les jauges.
import { $, Q, E, Son, Stop, arrete, creeRendu, branchesDoigt, demarre, suspend, viser, vue, redire, tais, image, V3, ecran, centre, vise, rendu, toile, calme } from './moteur.js';
import { charge, aller, remonte, montre, F, G, astres } from './monde.js';
import { MISSIONS, icone, nettoie } from './missions.js';
import { etat, range, voile, tenu } from './interface.js';

const CLE = 'mission-fusee';
const sauve = () => { try { return JSON.parse(localStorage.getItem(CLE) || '{}'); } catch (e) { return {}; } };
const faites = age => (sauve()[age] || []).filter(i => i >= 0 && i < 8);
function note(age, i) { try { const s = sauve(), f = faites(age); if (!f.includes(i)) f.push(i); s[age] = f; localStorage.setItem(CLE, JSON.stringify(s)); } catch (e) {} }

let courante = -1;
function ecranDe(nom) {
  document.body.dataset.ecran = nom;
  for (const id of ['charge', 'accueil', 'plan', 'jeu', 'fin']) $(id).hidden = id !== nom && !(id === 'jeu' && nom === 'fin');
  $('versPlan').hidden = nom !== 'jeu' && nom !== 'fin';
  $('num').hidden = nom !== 'jeu';
  $('redire').hidden = nom !== 'jeu';
  if (nom !== 'jeu' && nom !== 'fin') tais();
}
function decorAccueil() {
  aller('pas'); remonte(['etage1', 'etage2', 'vaisseau', 'coiffe']); montre(F.g); G.passerelle.rotation.y = 0;
  viser({ cible: new V3(0, 6.4, 0), dist: 50, az: .7, el: .07, champ: 40 }, true);
  vue.tourne = .07; vue.libre = true; vue.elMin = .02; vue.elMax = .6;
}
function accueil() { arrete(); nettoie(); voile(false); decorAccueil(); ecranDe('accueil'); }
function plan() {
  arrete(); nettoie(); voile(false);
  if (courante >= 0 || document.body.dataset.ecran === 'charge') decorAccueil();
  courante = -1;
  const f = faites(E.age), suivante = [0, 1, 2, 3, 4, 5, 6, 7].find(i => !f.includes(i)), liste = $('missions');
  liste.textContent = '';
  MISSIONS[E.age].forEach((m, i) => {
    const li = document.createElement('li'), b = document.createElement('button');
    b.type = 'button'; b.className = 'mission' + (f.includes(i) ? ' faite' : '') + (i === suivante ? ' suivante' : '');
    b.innerHTML = `<i>${i + 1}</i>${icone(m.ico)}<b></b>`; b.querySelector('b').textContent = m.titre;
    b.disabled = !(f.includes(i) || i === suivante || Q.has('tout'));
    b.setAttribute('aria-label', `Mission ${i + 1} : ${m.titre}` + (f.includes(i) ? ' (réussie)' : b.disabled ? ' (à débloquer)' : ''));
    b.onclick = () => lance(i);
    li.appendChild(b); liste.appendChild(li);
  });
  ecranDe('plan');
}
async function lance(i) {
  arrete(); nettoie();
  courante = i; etat.erreurs = 0; etat.etape = ''; etat.fini = false;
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
  const age = E.age, m = MISSIONS[age][i], dernier = i === 7;
  note(age, i); range(); etat.fini = true;
  // un paquet de cartes par mission réussie, une seule fois (le jeu marche aussi sans ../cartes/paquet.js)
  let adresse = '';
  try { if (window.Paquet) adresse = window.Paquet.donner(String(age), 'mission-fusee-' + age + '-' + (i + 1)) || ''; } catch (e) {}
  $('finSur').innerHTML = '<span class="etoiles">★★★</span>';
  $('finTitre').textContent = dernier ? 'Mission accomplie !' : 'Mission réussie !';
  $('finTxt').textContent = m.bravo + (dernier ? ' Tu as fait tout le voyage, du pas de tir jusqu’à la Lune.' : '');
  $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
  $('finSuite').textContent = dernier ? 'Revoir les missions' : 'Mission suivante';
  $('finSuite').onclick = () => dernier ? plan() : lance(i + 1);
  $('voile').classList.remove('vu');
  ecranDe('fin');
  Son.bravo();
}

// ------------------------------------------------------------------ les boutons
for (const b of document.querySelectorAll('.age')) b.onclick = () => { Son.pret(); Son.toc(); E.age = +b.dataset.age; document.body.dataset.age = E.age; plan(); };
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
document.addEventListener('visibilitychange', () => suspend(document.hidden));
addEventListener('pagehide', () => { tais(); });
toile.addEventListener('webglcontextlost', e => { e.preventDefault(); suspend(true); });
toile.addEventListener('webglcontextrestored', () => location.reload());

// ------------------------------------------------------------------ c'est parti
creeRendu(); branchesDoigt();
charge(p => { $('jauge').style.width = Math.round(p * 100) + '%'; }).then(() => {
  demarre();
  const age = +Q.get('age'), m = +Q.get('m');
  if (age === 4 || age === 7) { E.age = age; document.body.dataset.age = age; if (m >= 1 && m <= 8) { decorAccueil(); lance(m - 1); } else plan(); }
  else accueil();
  if (document.hidden) suspend(true);
}).catch(e => {
  console.error(e);
  $('chargeTxt').textContent = 'Oh ! Le chargement n’a pas marché. Vérifie la connexion, puis recharge la page.';
});

// Pour les essais (outils/essai.js) : l'état du jeu et où toucher à l'écran.
window.__jeu = {
  E, etat, vue, tenu, image, G, astres, Son, calme,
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
