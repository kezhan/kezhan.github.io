// Mission fusée — l'interface d'une mission : la consigne, l'aide, les choix, les cibles à toucher, les jauges, les manettes.
import { $, E, Son, dire, promesse, chaque, doigt, vise, ecran, centre, attends, etincelles, V3 } from './moteur.js';

const texte = $('texte'), aideEl = $('aide');
/** La typographie française : pas de retour à la ligne avant « ! ? : ; », ni dans « 28 000 km/h », « 0,8 m/s », « 1 h 30 ». */
export const typo = t => String(t)
  .replace(/ ([!?;])/g, '\u202f$1').replace(/ :/g, '\u00a0:').replace(/« /g, '«\u00a0').replace(/ »/g, '\u00a0»')
  .replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u202f')
  .replace(/(\d) (?=(km\/h|km|m\/s|cm|kg|m|t|h|%|°|ans|fois|Terres|minutes|heures|jours|mois|tonnes)(?![a-zà-ÿ]))/g, '$1\u00a0')
  .replace(/(\d\u00a0[hm]) (?=\d)/g, '$1\u00a0').replace(/(×|÷|=) /g, '$1\u00a0').replace(/ (×|÷|=)/g, '\u00a0$1');
export const etat = { erreurs: 0, cibles: [], bonne: null, etape: '', attente: '' };

/** La consigne : écrite pour tous, lue à voix haute pour les 4 ans (les 7 ans peuvent la réécouter avec le bouton). */
export function consigne(t, voix) {
  texte.textContent = typo(t); $('consigne').hidden = false;
  cacheAide();
  dire(voix || t, true, E.age !== 4);
}
/** Une erreur n'est jamais punie : on explique, et la mission continue. */
let minuteur = 0;
export function aide(t, bien = false) {
  aideEl.textContent = typo(t); aideEl.hidden = false; aideEl.classList.toggle('bien', bien);
  aideEl.style.animation = 'none'; void aideEl.offsetWidth; aideEl.style.animation = '';
  if (!bien) { etat.erreurs++; if (E.avis) E.avis(false); Son.oups(); }
  if (E.age === 4) dire(t, false);
  clearTimeout(minuteur);
  minuteur = setTimeout(cacheAide, 4500 + t.length * 70);
}
export function cacheAide() { aideEl.hidden = true; clearTimeout(minuteur); }
/** Un mot d'explication après une bonne réponse (vert), qu'on laisse le temps de lire (à 4 ans, d'écouter : la consigne suivante couperait la voix). */
export async function explique(t, pause) {
  aide(t, true);
  await attends(pause !== undefined ? pause : E.age === 4 ? Math.max(2.4, .8 + t.length * .07) : 2.2 + t.length * .045);
}

/** Des boutons de réponse. options : [{ t, ok, aide }] ; rend la main quand la bonne est choisie. */
export function choisir(options, melange = true) {
  const boite = $('choix'); boite.textContent = ''; boite.hidden = false;
  const liste = melange ? options.slice().sort(() => Math.random() - .5) : options;
  etat.attente = 'choix';
  return promesse(ok => {
    for (const o of liste) {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'option'; b.textContent = typo(o.t); b.dataset.ok = o.ok ? '1' : '0';
      b.onclick = () => {
        if (b.classList.contains('non')) return;
        if (o.ok) { if (E.avis) E.avis(true); b.classList.add('oui'); Son.oui(); for (const x of boite.children) x.onclick = null; etat.attente = ''; setTimeout(() => { boite.hidden = true; }, 500); ok(o); }
        else { b.classList.add('non'); aide(o.aide || 'Pas tout à fait. Essaie encore !'); }
      };
      boite.appendChild(b);
    }
  });
}
export function bouton(t) {
  const b = $('suite'); b.textContent = typo(t); b.hidden = false; etat.attente = 'suite';
  return promesse(ok => { b.onclick = () => { b.hidden = true; etat.attente = ''; Son.toc(); ok(); }; });
}

/** Attend qu'on touche la bonne cible dans la scène. cibles : [{ nom, objet, bon, aide }]. Une autre cible : son aide. */
const fleche = $('fleche');
let pointee = null;
export function pointe(o) { pointee = o; if (!o) fleche.hidden = true; }
chaqueImage();
function chaqueImage() {
  const pas = () => {
    if (pointee && !$('jeu').hidden) {
      const p = ecran(centre(pointee).add(new V3(0, pointee.userData.haut || 0, 0)));
      fleche.hidden = !p.devant; fleche.style.transform = `translate(${p.x}px, ${p.y}px)`;
    }
    requestAnimationFrame(pas);
  };
  requestAnimationFrame(pas);
}
let indice = 0;
export function toucher(cibles, o = {}) {
  etat.cibles = cibles; etat.attente = 'cible';
  let fautes = 0;
  const montreBonne = () => { const b = cibles.find(c => c.bon); if (b && etat.cibles === cibles) pointe(b.fleche || b.objet); };
  clearTimeout(indice);
  if (E.age === 4) indice = setTimeout(montreBonne, 9000);
  return promesse(ok => {
    const fini = v => { clearTimeout(indice); doigt.touche = null; etat.cibles = []; etat.attente = ''; pointe(null); Son.prise(); ok(v); };
    doigt.touche = (x, y) => {
      const c = vise(cibles, x, y, E.age === 4 ? 70 : 44);
      if (!c) { if (o.vide) o.vide(x, y, fini); return; }
      if (c.bon) { if (E.avis && cibles.length > 1) E.avis(true); fini(c); }
      else { aide(c.aide || o.aide || 'Ce n’est pas ça. Regarde bien !'); if (++fautes >= (E.age === 4 ? 1 : 2)) montreBonne(); }
    };
  });
}

/** Le tableau de bord : des lignes { id, nom, zone: [a, b] } ; jauge(id, part de 0 à 1, texte, état). */
export function tableau(lignes) {
  const t = $('tableau'); t.textContent = ''; t.hidden = !lignes;
  for (const l of lignes || []) {
    const d = document.createElement('div'); d.className = 'ligne'; d.id = 'l-' + l.id;
    d.innerHTML = '<span></span><output></output>' + (l.sansBarre ? '' : '<i class="barre"><s></s><u></u></i>');
    d.firstChild.textContent = l.nom;
    if (l.zone) { const s = d.querySelector('s'); s.style.left = l.zone[0] * 100 + '%'; s.style.width = (l.zone[1] - l.zone[0]) * 100 + '%'; }
    t.appendChild(d);
  }
}
export function jauge(id, part, txt, et = '') {
  const d = $('l-' + id); if (!d) return;
  const u = d.querySelector('u'); if (u) u.style.width = Math.max(0, Math.min(1, part)) * 100 + '%';
  const o = d.querySelector('output'); txt = typo(txt); if (o.textContent !== txt) o.textContent = txt;
  if (d.dataset.etat !== et) d.dataset.etat = et;
}

/** Des touches qu'on tient appuyées. groupes : [{ croix: true, touches: [{ k, t, nom, rouge, geant }] }] ; tenu.k dit si elle est enfoncée. */
export const tenu = {};
const CLAVIER = { ArrowUp: 'haut', ArrowDown: 'bas', ArrowLeft: 'gauche', ArrowRight: 'droite', ' ': 'feu', a: 'avance', f: 'frein' };
addEventListener('keydown', e => { const k = CLAVIER[e.key]; if (k && !$('manette').hidden && document.querySelector(`#manette [data-k="${k}"]`)) { tenu[k] = true; e.preventDefault(); } });
addEventListener('keyup', e => { const k = CLAVIER[e.key]; if (k) tenu[k] = false; });
// Chaque bouton retient les doigts posés sur lui : il reste tenu tant qu'il en reste un, même si le doigt glisse
// hors du bouton (il est « capturé »), et se relâche si le système annule le toucher ou si l'onglet se cache.
const laches = [];
export function relache() { for (const f of laches) f(); for (const k in tenu) tenu[k] = false; }
export function manette(groupes) {
  const m = $('manette'); m.textContent = ''; m.hidden = !groupes;
  laches.length = 0;
  for (const k in tenu) tenu[k] = false;
  if (!groupes) return;
  m.classList.toggle('ecarte', groupes.length > 1);
  for (const g of groupes) {
    const d = document.createElement('div'); d.className = g.croix ? 'croix' : 'groupe';
    for (const t of g.touches) {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'touche' + (t.rouge ? ' rouge' : '') + (t.geant ? ' geant' : ''); b.dataset.k = t.k; b.textContent = t.t; b.setAttribute('aria-label', t.nom || t.t);
      const doigts = new Set();
      const maj = () => { const v = doigts.size > 0; tenu[t.k] = v; b.classList.toggle('tenue', v); };
      b.addEventListener('pointerdown', e => { Son.pret(); doigts.add(e.pointerId); try { b.setPointerCapture(e.pointerId); } catch (err) {} maj(); e.preventDefault(); });
      for (const n of ['pointerup', 'pointercancel', 'lostpointercapture']) b.addEventListener(n, e => { if (doigts.delete(e.pointerId)) maj(); });
      // au clavier (Entrée ou Espace sur le bouton qui a le focus) : tenu tant que la touche est enfoncée
      b.addEventListener('keydown', e => { if (e.key === 'Enter' || (e.key === ' ' && t.k !== 'feu')) { tenu[t.k] = true; b.classList.add('tenue'); e.preventDefault(); } });
      b.addEventListener('keyup', e => { if (e.key === 'Enter' || e.key === ' ') { tenu[t.k] = doigts.size > 0; b.classList.toggle('tenue', tenu[t.k]); } });
      b.addEventListener('blur', () => { if (!doigts.size) { tenu[t.k] = false; b.classList.remove('tenue'); } });
      b.addEventListener('contextmenu', e => e.preventDefault());
      laches.push(() => { doigts.clear(); b.classList.remove('tenue'); });
      d.appendChild(b);
    }
    m.appendChild(d);
  }
}
/** Des boutons d'action simples : [{ t, f, rouge, id }]. */
export function actions(liste) {
  const m = $('manette'); m.textContent = ''; m.hidden = !liste; m.classList.remove('ecarte');
  if (!liste) return;
  const d = document.createElement('div'); d.className = 'groupe';
  for (const a of liste) {
    const b = document.createElement('button'); b.type = 'button'; b.className = 'touche' + (a.rouge ? ' rouge' : ''); b.textContent = typo(a.t); if (a.id) b.id = a.id;
    b.onclick = () => { Son.toc(); a.f(b); };
    d.appendChild(b);
  }
  m.appendChild(d);
}
/** Un curseur à glisser : rend sa valeur à chaque mouvement. */
export function glissiere(nom, min, max, val, pas, affiche, change) {
  const g = $('glisse'), c = $('curseur');
  g.hidden = false; $('glisseNom').textContent = nom; c.min = min; c.max = max; c.step = pas; c.value = val; c.setAttribute('aria-label', nom);
  const maj = () => { $('glisseVal').textContent = typo(affiche(+c.value)); change(+c.value); };
  c.oninput = () => { cacheAide(); maj(); }; maj();
  // un cran à la fois : le doigt seul ne règle pas une valeur au dixième
  for (const [id, s] of [['moins', -1], ['plus', 1]]) { const b = $(id); b.hidden = E.age !== 9; b.onclick = () => { Son.toc(); c.value = +c.value + s * pas; c.oninput(); }; }
}
export function grand(t) { const g = $('grand'); g.hidden = t === null; if (t !== null) { g.textContent = t; g.style.animation = 'none'; void g.offsetWidth; g.style.animation = ''; } }
/** Range toute l'interface de mission (entre deux étapes ou à la fin). */
export function range() {
  for (const id of ['choix', 'pave', 'glisse', 'manette', 'tableau', 'viseur', 'suite', 'grand', 'aide']) $(id).hidden = true;
  $('tableau').textContent = ''; pointe(null); doigt.touche = null; doigt.glisse = null; etat.cibles = []; etat.attente = '';
  for (const k in tenu) tenu[k] = false;
  clearTimeout(minuteur); clearTimeout(indice);
}
export function voile(vu, blanc = false) { const v = $('voile'); v.classList.toggle('blanc', blanc); v.classList.toggle('vu', vu); return attends(vu ? .4 : .05); }
export async function fete(ou, n = 60) {
  Son.bravo();
  if (ou) { etincelles(n, ou, 3, .7); etincelles(n / 2, ou, 4, .5, [.5, .9, 1]); }
  await attends(1.1);
}
export { chaque };
