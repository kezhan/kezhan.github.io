// La page des objets : une lignée, son objet en volume que l'on essaie, trois demandes et une question, puis il évolue.
// Tous les objets s'essaient tout de suite ; la carte de l'objet se gagne en s'en servant. Gardé dans l'album : objets = { <id>: combien de fois réussi }.
import { etabli } from './objets/scene.js?v=13';
import calculer from './objets/calculer.js?v=13';
import peser from './objets/peser.js?v=13';
import temps from './objets/temps.js?v=13';
import algebre from './objets/algebre.js?v=13';
import moteur from './objets/moteur.js?v=13';
import lumiere from './objets/lumiere.js?v=13';
import loin from './objets/loin.js?v=13';
import ecrire from './objets/ecrire.js?v=14';
import petit from './objets/petit.js?v=13';
import orienter from './objets/orienter.js?v=14';
import naviguer from './objets/naviguer.js?v=13';
import musique from './objets/musique.js?v=15';
import voler from './objets/voler.js?v=14';
import rouler from './objets/rouler.js?v=14';
const FAB = { ...calculer, ...peser, ...temps, ...algebre, ...moteur, ...lumiere, ...loin, ...petit, ...orienter, ...naviguer, ...musique, ...voler, ...rouler, ...ecrire }, A = window.Album, L = window.OBJETS, T = A.echappe, zone = A.un('.obj'), TOUS = L.flatMap(l => l.etapes.map((e, i) => ({ ...e, ligne: l, i })));
let S = null, pret = false, tour = 0;
const fois = id => { const o = A.lire().objets; return o && typeof o === 'object' && o[id] > 0 ? Math.floor(o[id]) : 0; };
const trouve = id => { const o = A.lire().trouves; return fois(id) > 0 || !!(o && typeof o === 'object' && o[id]); };      // sa carte est gagnée : essayé ici, ou touché dans Académia (academia/js/cartes_objets.js)
const niveau = id => (A.age() === '4' ? 0 : 1) + fois(id);
const image = id => 'images/objet-' + id + '.webp';

// la carte d'un objet, comme celles de l'album
const carte = (e, cachee) => '<article class="carte s-objet t2' + (e.ligne.nuit ? ' nuit' : '') + (cachee ? ' cachee' : '') + '"><div class="face"><header><b class="nom">' + T(e.nom) + '</b><small class="surnom">' + T(e.ligne.nom) + '</small></header><div class="image"><img src="' + image(e.id) + '" alt="" loading="lazy"></div>' +
  (cachee ? '<p class="mystere">À essayer</p>' : '<div class="texte"><p class="stat">' + T(e.quand) + '</p><p class="decrit">' + T(e.apporte) + '</p><p class="fait">' + T(e.fait) + '</p></div>') + '<footer><span>' + T(e.ligne.nom) + '</span><span class="etoiles">' + '◆'.repeat(e.i + 1) + '<i>' + '◆'.repeat(e.ligne.etapes.length - e.i - 1) + '</i></span></footer></div></article>';

// ceux qui y ont pensé, et le moment où c'est arrivé (liens.js)
const histoire = id => { const l = window.OBJETS_LIENS.de(id); return l.length ? '<div class="liens-obj"><h3>Dans la grande histoire</h3>' + l.map(x => { const g = x[1].startsWith('g:') && x[1].slice(2); return '<a href="../univers/temps.html#' + encodeURIComponent(x[1]) + '">' + (g ? '<img src="../univers/visages/' + g + '.webp" alt="" loading="lazy">' : '<svg viewBox="0 0 48 48" aria-hidden="true"><path d="M4 30c7-9 13-9 20 0s13 9 20 0M4 18c7-9 13-9 20 0s13 9 20 0"/></svg>') + '<span><b>' + T(window.OBJETS_LIENS.noms.V[x[1]]) + '</b><small>' + T(x[2]) + '</small></span></a>'; }).join('') + '</div>' : ''; };

const fermer = () => { tour++; if (S) { S.fermer(); S = null; } A.taire(); };
function accueil() {
  fermer(); zone.className = 'obj collection';
  zone.innerHTML = L.map(l => '<section><h2>' + T(l.nom) + '</h2>' + (l.note ? '<p class="note">' + T(l.note) + '</p>' : '') + '<div class="lignee">' + TOUS.filter(e => e.ligne === l).map(e => '<button type="button" data-id="' + e.id + '" aria-label="' + T(e.nom) + '">' + carte(e, !trouve(e.id)) + '</button>').join('') + '</div></section>').join('');
  if (Joueurs.boutonLangue) { const d = document.createElement('div'); d.className = 'langues'; d.append(Joueurs.boutonLangue()); const un = A.un('section', zone); un.classList.add('premiere'); un.append(d); }
  A.tous('.lignee button', zone).forEach(b => { b.onclick = () => aller(b.dataset.id); });
  A.ecran('Les objets. Touche une carte pour essayer l’objet.');
}
const aller = id => { if (location.hash.slice(1) === id) ouvrir(); else location.hash = id; };
function ouvrir() { if (!pret) return; const e = TOUS.find(x => x.id === location.hash.slice(1)); if (e) essayer(e); else accueil(); }

// ce qu'il fait au combat : un cran plus fort à chaque évolution (objets/pouvoirs.js)
const pouvoir = id => { const o = ObjetsPouvoirs.tresor(id); return o ? '<a class="au-combat" href="duel.html"><b>Au combat : ' + T(o.effet) + '</b><span>' + T(o.dit) + '</span></a>' : ''; };

function essayer(e, vient) {
  const moi = ++tour, f = FAB[e.id], suite = e.ligne.etapes, prochain = TOUS.find(x => x.ligne === e.ligne && x.i === e.i + 1), t = niveau(e.id), defis = f.defis(t).concat({ q: e.q, fin: 1 }), deja = fois(e.id) > 0, eue = trouve(e.id); let n = 0, o = null;
  A.taire(); if (!vient) fermer(), tour = moi;
  const garder = vient ? A.un('.scene3d', zone) : null; zone.className = 'obj atelier';
  zone.innerHTML = '<nav class="file-obj" aria-label="' + T(e.ligne.nom) + '"><button type="button" class="petit revenir" aria-label="Tous les objets">‹</button>' + suite.map((x, i) => (i ? x.branche ? '<b class="ou">ou</b>' : '<i aria-hidden="true">›</i>' : '') + '<button type="button" data-id="' + x.id + '" class="' + (trouve(x.id) ? '' : 'ombre') + (e.ligne.nuit ? ' nuit' : '') + '"' + (x.id === e.id ? ' aria-current="step"' : '') + ' aria-label="' + T(x.nom) + '"><img src="' + image(x.id) + '" alt=""></button>').join('') + '</nav>' +
    '<div class="scene3d"></div><div class="panneau"><h2>' + T(e.nom) + '</h2><p class="quand">' + T(e.quand) + '</p><div class="demande" aria-live="polite"></div><p class="mieux">' + T(e.apporte) + '</p>' + pouvoir(e.id) + histoire(e.id) + '<details><summary>Son histoire</summary><p>' + T(e.garde) + '</p><p>' + T(e.fait) + '</p>' + (e.loin ? '<p><b>Plus loin.</b> ' + T(e.loin) + '</p>' : '') + '<a href="' + T(e.source) + '" target="_blank" rel="noopener">Source</a>' + (e.plus ? '<a href="' + T(e.plus[1]) + '">' + T(e.plus[0]) + '</a>' : '') + '</details></div>';
  if (garder) A.un('.scene3d', zone).replaceWith(garder);
  A.un('.revenir', zone).onclick = () => aller(''); A.tous('.file-obj [data-id]', zone).forEach(b => { b.onclick = () => { if (b.dataset.id !== e.id) aller(b.dataset.id); }; });
  const cadre = A.un('.scene3d', zone), dem = A.un('.demande', zone);
  try { if (!S) S = etabli(cadre); o = f(S, t); } catch (x) { cadre.innerHTML = '<img src="' + image(e.id) + '" alt="">'; console.warn(x); n = 3; }
  const vivant = () => moi === tour;
  function montrer() {
    const d = defis[n]; if (o && d.debut) d.debut(o); const pas = '<span class="pas" aria-hidden="true">' + defis.map((x, i) => '<i' + (i < n ? ' class="ok"' : '') + '></i>').join('') + '</span>';
    if (d.q) {
      dem.innerHTML = pas + '<p class="dire">' + T(d.q[0]) + '</p><div class="choix">' + A.melange([1, 2, 3]).map(i => '<button type="button" data-ok="' + (i === 1 ? 1 : '') + '">' + T(d.q[i]) + '</button>').join('') + '</div><p class="conseil"></p>';
      A.tous('.choix button', dem).forEach(b => { b.onclick = () => { const juste = !!b.dataset.ok; A.son(juste); b.classList.add(juste ? 'juste' : 'faux'); if (juste) { A.tous('.choix button', dem).forEach(x => { x.disabled = true; }); n++; setTimeout(() => { if (vivant()) { if (n < defis.length) montrer(); else reussi(); } }, 800); } else { b.disabled = true; A.un('.conseil', dem).textContent = d.q[4]; A.ecran(d.q[4]); } }; });
      A.ecran(d.q[0] + ' ' + A.tous('.choix button', dem).map(b => b.textContent).join(', ou ') + ' ?'); return;
    }
    dem.innerHTML = pas + '<p class="dire">' + T(d.dire) + '</p><div class="gestes"></div><div class="actions"><button type="button" class="rond ecoute" aria-label="Écouter">🔊</button><button type="button" class="gros or voir">C’est fait</button><button type="button" class="rond zero" aria-label="Recommencer" title="Recommencer">↺</button></div><p class="conseil"></p>';
    A.un('.ecoute', dem).onclick = () => A.redire(d.dire + ' ' + f.aide(t)); A.un('.zero', dem).onclick = () => { if (d.garde) { n = 0; montrer(); } o.zero(); };
    A.un('.voir', dem).onclick = () => { const r = d.but(o); if (r === true) { A.son(true); n++; if (!defis[n].garde && !defis[n].fin) o.zero(); montrer(); } else { A.son(false); dit(r); A.ecran(r); } };
    dit(n ? '' : f.aide(t)); A.ecran(d.dire + (n ? '' : ' ' + f.aide(t))); gestes();
  }
  const dit = m => { const c = A.un('.conseil', dem); if (c) c.textContent = m; };
  function gestes() { const g = A.un('.gestes', dem); if (!g || !o) return; g.innerHTML = ''; (o.actions ? o.actions() : []).forEach(a => { const b = document.createElement('button'); b.type = 'button'; b.className = 'petit'; b.textContent = a[0]; b.onclick = a[1]; g.append(b); }); }
  if (o) o.change = (joue, mot) => { if (!vivant()) return; if (mot) { dit(mot); A.ecran(mot); } else if (n && joue) dit(''); gestes(); };
  function reussi() {
    const a = A.lire(); if (!a.objets || typeof a.objets !== 'object' || Array.isArray(a.objets)) a.objets = {}; a.objets[e.id] = fois(e.id) + 1; A.ecrire(a);
    Joueurs.points(deja ? 3 : 10); document.dispatchEvent(new Event('points'));
    const b = A.un('.file-obj [data-id="' + e.id + '"]', zone); b.classList.remove('ombre'); A.son(true);
    dem.innerHTML = '<div class="gain">' + (eue ? '' : carte(e)) + '<div><p class="dire">' + (eue ? 'Bravo ! La prochaine fois sera plus difficile.' : 'Tu gagnes la carte « ' + T(e.nom) + ' » !') + '</p><div class="actions">' + (prochain ? '<button type="button" class="gros or suivre">' + (prochain.branche ? 'L’autre branche' : 'Faire évoluer') + '</button>' : '<button type="button" class="gros or fin">Ma collection</button>') + '<button type="button" class="petit encore">Encore, plus dur</button></div></div></div>';
    if (prochain) A.un('.suivre', dem).onclick = async () => { const x = f2(prochain); if (!x) { aller(prochain.id); return; } dem.innerHTML = ''; await S.evoluer(x, FAB[prochain.id].vue); if (vivant()) { history.pushState(null, '', '#' + prochain.id); essayer(prochain, true); } };
    else A.un('.fin', dem).onclick = () => aller(''); A.un('.encore', dem).onclick = () => { fermer(); essayer(e); };
    A.ecran(prochain ? 'Bravo ! Touche le grand bouton jaune : ' + (prochain.branche ? 'voici une autre idée.' : 'il va évoluer.') : 'Bravo ! Tu as la carte.');
  }
  const f2 = x => { try { return S && FAB[x.id](S, niveau(x.id)); } catch (y) { return null; } };
  if (o) S.poser(o, f.vue); window.Etabli = { S, o, f, defis, get n() { return n; } }; montrer();
}
window.addEventListener('hashchange', ouvrir); window.addEventListener('popstate', () => { if (!location.hash) ouvrir(); });
document.addEventListener('joueur', () => { if (pret) A.demarrer(ouvrir); });
A.barre('index.html');
const police = document.fonts ? Promise.all([document.fonts.load('800 40px "Baloo 2"'), document.fonts.load('700 40px "Baloo 2"')]).catch(() => {}) : Promise.resolve();
// venu pour un objet précis (le ciel, Académia) : il s'ouvre tout de suite ; le paquet de départ attend dans l'album
const entrer = () => { pret = true; ouvrir(); };
police.then(() => { if (location.hash.length > 1 && Joueurs.courant()) { document.body.dataset.age = A.age(); entrer(); } else A.demarrer(entrer); });
