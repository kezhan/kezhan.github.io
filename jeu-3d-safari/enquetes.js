// Le grand safari — « Les grandes enquêtes » à l'écran : la carte des dix enquêtes, le panneau des questions, le clavier, les choix, les graphiques.
// Les questions viennent de grands.js, le terrain de releves.js. Une bonne réponse du premier coup deux fois de suite : un cran de plus ; deux erreurs de suite : un cran de moins. L'enfant peut toujours choisir lui-même.
import { ENQUETES, FAMILLES, PASSANTS, GLACE, glace, nb, parcours } from './grands.js';
import * as R from './releves.js';
import './equilibre.js';

const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };
/** Un « ! » ou un « : » ne se retrouve jamais seul au début d'une ligne. */
const typo = t => t.replace(/ ([!?:;»%×÷=])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
const J = f => { try { return window.Joueurs && f(window.Joueurs); } catch (e) { return null; } };

export function creeEnquetes({ $, M, Son, dire, tais, ecran, lis, ecris, etat, ouvre, photos }) {
  const E = { i: 0, tours: [], n: 0, attend: null, saisie: '', erreurs: 0, route: [], choisi: [], vus: {}, h: 0, an: 0, lu: null, jeton: 0 };
  const el = (t, c, h) => { const x = document.createElement(t); if (c) x.className = c; if (h !== undefined) x.textContent = h; return x; };
  const bouton = (c, t, f) => { const b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; };
  const faites = () => (lis()[9] || {}).faites || [];
  function niveau(n) {                                     // gardé comme un mot : joueurs.js compte les nombres qui montent comme des réussites
    if (n) { ecris(s => { const a = s[9] = s[9] || { faites: [] }; a.niveau = String(n); }); return n; }
    const g = +(lis()[9] || {}).niveau; if (g >= 1 && g <= 4) return g; const d = J(x => x.difficulte()); return !d || d < 8.5 ? 1 : d < 9.5 ? 2 : d < 10.5 ? 3 : 4;
  }

  // ---------------------------------------------------------------- la carte : l'ensemble d'abord
  function carte() {
    tais(); E.jeton++; E.attend = null; R.ferme(); const f = faites(), z = $('eqFamilles'); z.innerHTML = '';
    FAMILLES.forEach((q, k) => {
      const d = el('div', 'eqFamille'); d.style.setProperty('--c', q.c); d.append(el('h3', '', q.mot));
      ENQUETES.forEach((e, i) => { if (e.famille !== k) return; const b = bouton('enquete' + (f.includes(i) ? ' faite' : ''), '', () => { Son.pret(); Son.toc(); ouvre(() => commence(i)); }); b.dataset.i = i; b.append(el('b', '', String(i + 1)), el('span', '', e.titre), el('i', '', f.includes(i) ? '★' : '')); d.append(b); });
      z.append(d);
    });
    ecran('enquetes');
  }

  // ---------------------------------------------------------------- le panneau
  const cases = ['eqDit', 'eqLignes', 'eqZone', 'eqAide', 'eqRep', 'eqSuite'];
  function pose(t, sorte = '') { for (const c of cases) $(c).hidden = true; $('eqDit').textContent = typo(t); $('eqDit').hidden = false; $('enquete').dataset.sorte = sorte; $('eqCorps').scrollTop = 0; dire(t, 'note'); }
  function suite(t, f) { const b = $('eqSuite'); b.textContent = t; b.hidden = false; b.onclick = () => { if (b.hidden) return; Son.pret(); Son.toc(); b.hidden = true; f(); }; cadre(); }
  function dit(t, sorte) { const a = $('eqAide'); a.textContent = typo(t); a.className = sorte; a.hidden = false; a.style.animation = 'none'; void a.offsetWidth; a.style.animation = ''; cadre(); requestAnimationFrame(() => a.scrollIntoView({ block: 'nearest' })); }
  function cran() { const n = niveau(); [...$('eqCrans').children].forEach((x, i) => x.classList.toggle('mis', i < n)); $('eqCrans').setAttribute('aria-label', 'Difficulté : ' + n + ' sur 4'); $('eqMoins').disabled = n === 1; $('eqPlus').disabled = n === 4; }
  function points() { const z = $('eqPas'); z.innerHTML = ''; E.tours.forEach((_, i) => z.append(el('i', i < E.n ? 'fait' : i === E.n ? 'ici' : ''))); }
  function cadre() {                                       // le relevé se cadre dans ce que le panneau laisse libre
    if ($('enquete').hidden) return; const p = $('eqPanneau').getBoundingClientRect(), h = $('haut').getBoundingClientRect().bottom + 4; if (p.left > innerWidth * .3) R.libre(8, h, p.left - 8, innerHeight - 8); else R.libre(6, h, innerWidth - 6, p.top - 4);
  }

  function commence(i, direct) {
    const e = ENQUETES[i]; E.i = i; E.n = -1; E.jeton++; E.attend = null; E.bon = E.faux = 0; E.tours = e.tours(niveau(), Math.random, window.Equilibre); E.route = []; E.vus = {}; E.an = 0; etat.attend = null;
    ecran('enquete'); $('eqTitre').textContent = e.titre; $('enquete').style.setProperty('--c', FAMILLES[e.famille].c); cran(); points(); const s = E.tours[0].scene; R.montre({ ...s, clair: s.clair ? [] : undefined, cachee: !!s.savane });
    if (direct) { tour(0); return; }
    pose(e.question, 'question'); E.attend = 'question'; suite('Je commence', () => tour(0));
  }
  function tour(n) {
    const q = E.tours[n]; E.n = n; E.q = q; E.erreurs = 0; E.saisie = ''; E.choisi = []; E.dits = new Set(); E.lu = null; E.jeton++; points(); R.montre(q.scene); pose(q.dit, q.t); if (q.scene.trajet) R.chemin(E.route, true);
    if (q.lignes && q.lignes.length) { const z = $('eqLignes'); z.innerHTML = ''; for (const [a, b] of q.lignes) { const l = el('p'); l.append(el('span', '', a), el('b', '', b)); z.append(l); } z.hidden = false; }
    graphe(q); const r = $('eqRep'); r.innerHTML = ''; r.className = q.t; r.hidden = false; POSE[q.t](q, r); E.attend = q.t; cadre();
  }

  // ---------------------------------------------------------------- juste ou pas
  function juste(t) {
    const q = E.q, premier = !E.erreurs; E.attend = null; $('eqRep').hidden = true; $('eqLignes').hidden = true; Son.oui(); R.pres() && R.recule(); dit(t || q.fait, 'bravo'); dire(t || q.fait, 'note');
    if (!q.libre) { J(x => x.resultat(premier)); if (premier) { E.faux = 0; if (++E.bon >= 2 && niveau() < 4) { E.bon = 0; niveau(niveau() + 1); } } else { E.bon = 0; if (++E.faux >= 2 && niveau() > 1) { E.faux = 0; niveau(niveau() - 1); } } cran(); }
    const j = E.jeton, apres = () => { if (j === E.jeton) suite(E.n < E.tours.length - 1 ? 'Continuer' : 'Ce que je retiens', () => E.n < E.tours.length - 1 ? tour(E.n + 1) : fini()); };
    if (q.course && q.scene.poursuite) R.course({ ...q.scene.poursuite }).then(apres); else apres();
  }
  function faux(t) { E.erreurs++; Son.oups(); dit(t, 'aide'); dire(t, 'note'); }

  function fini() {
    const e = ENQUETES[E.i], i = E.i; E.n = E.tours.length; E.attend = 'fini'; points(); ecris(s => { const a = s[9] = s[9] || {}; a.faites = a.faites || []; if (!a.faites.includes(i)) a.faites.push(i); });
    let adresse = ''; try { if (window.Paquet) adresse = window.Paquet.donner('7', 'safari-3d-9-mission-' + (i + 1)) || ''; } catch (x) {}
    pose(e.retenir, 'fin'); Son.bravo(); const z = $('eqZone'), v = el('div', 'vrai'); z.innerHTML = ''; v.append(el('h3', '', 'Essaie en vrai'), el('p', '', typo(e.vrai))); z.append(v); z.hidden = false;
    if (adresse) { const a = el('a', 'gros cadeau', 'Ouvrir mon paquet de cartes'); a.href = adresse; z.append(a); }
    const suit = ENQUETES.findIndex((_, k) => !faites().includes(k)); suite(suit < 0 ? 'Toutes les enquêtes' : 'Enquête suivante', () => suit < 0 ? carte() : commence(suit));
  }

  // ---------------------------------------------------------------- les façons de répondre
  const POSE = {
    calcul(q, r) {
      const v = el('output', '', ''), u = el('span', '', q.unite), h = el('div', 'nombre'); h.append(v, u); r.append(h); const k = el('div', 'pave' + (q.virgule ? ' virgule' : ''));
      const ecrit = () => { v.textContent = E.saisie || '?'; v.classList.toggle('vide', !E.saisie); ok.disabled = !E.saisie || E.saisie === ','; };
      for (const c of ['1', '2', '3', '4', '5', ...(q.virgule ? [','] : []), 'efface', '6', '7', '8', '9', '0', 'ok']) {
        const b = bouton(c === 'ok' ? 'ok' : c === 'efface' ? 'efface' : '', c === 'ok' ? 'OK' : c === 'efface' ? '' : c, () => {
          if (E.attend !== 'calcul') return; Son.pret(); if (c === 'ok') return valide(q); Son.toc(); if (c === 'efface') E.saisie = E.saisie.slice(0, -1); else if (c === ',' ? !E.saisie.includes(',') && E.saisie : E.saisie.length < 6) E.saisie = (E.saisie === '0' && c !== ',' ? '' : E.saisie) + c; ecrit(); });
        b.dataset.c = c; if (c === 'efface') { b.setAttribute('aria-label', 'Effacer'); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6h11v12H9l-6-6zM12 9.500l5 5M17 9.500l-5 5" fill="none"/></svg>'; } k.append(b);
      }
      const ok = k.lastChild; r.append(k); ecrit(); E.ecrit = ecrit;
    },
    choix(q, r) {
      for (const [t, non] of q.libre ? q.rep : melange(q.rep)) { const b = bouton('', typo(t), () => { if (E.attend !== 'choix') return; Son.pret(); if (!non) { b.classList.add('juste'); juste(); return; } b.disabled = true; b.classList.add('faux'); faux(non); }); if (!non) b.dataset.bon = 1; r.append(b); }
    },
    ordre(q, r) {
      r.append(el('p', 'rangs', 'Touche-les dans l’ordre, du premier au dernier.')); const remet = () => { E.choisi = []; for (const b of r.querySelectorAll('button')) { b.disabled = false; b.querySelector('b').textContent = ''; } };
      for (const id of melange(q.ordre)) {
        const b = bouton('', '', () => { if (E.attend !== 'ordre' || b.disabled) return; Son.pret(); Son.toc(); E.choisi.push(id); b.disabled = true; b.querySelector('b').textContent = E.choisi.length; if (E.choisi.length < q.ordre.length) return;
          if (E.choisi.every((x, i) => x === q.ordre[i])) return juste(); const j = E.jeton; E.attend = 'attente'; faux(E.erreurs < 2 ? q.aide : 'Le premier, c’est celui dont les empreintes sont toujours dessous : ' + q.noms[q.ordre[0]].toLowerCase() + '.'); setTimeout(() => { if (j !== E.jeton) return; remet(); E.attend = 'ordre'; }, 900); });
        b.dataset.id = id; const im = el('img'); im.src = R.empreinte(id); im.alt = ''; b.append(el('b'), im, el('span', '', PASSANTS[id])); r.append(b);
      }
    },
    route(q, r) {
      const c = q.scene.carte, long = el('p', 'rangs'), egal = (a, b) => a && b && a[0] === b[0] && a[1] === b[1], dessine = () => { R.chemin(E.route); const k = E.route.length - 1; long.textContent = k ? k + (k > 1 ? ' côtés' : ' côté') : 'Pars du camp, la tente rouge.'; }; E.route = [c.camp];
      r.append(long, bouton('', 'Reculer', () => { if (E.attend !== 'route') return; Son.toc(); if (E.route.length > 1) E.route.pop(); dessine(); }), bouton('', 'Recommencer', () => { if (E.attend !== 'route') return; Son.toc(); E.route = [c.camp]; dessine(); }));
      E.noeud = p => {
        const d = E.route[E.route.length - 1]; if (egal(p, d)) return; if (egal(p, E.route[E.route.length - 2]) && !egal(d, c.puits)) { E.route.pop(); Son.toc(); dessine(); return; }
        if (p[0] !== d[0] && p[1] !== d[1]) return dit('On suit les lignes : avance tout droit, puis tourne.', 'aide');
        const x = Math.sign(p[0] - d[0]), y = Math.sign(p[1] - d[1]), l = []; for (let a = d; !egal(a, p);) { a = [a[0] + x, a[1] + y]; if (c.fermes.some(f => egal(f, a))) { Son.oups(); return dit('Attention, le sable est trop mou par là. Contourne la croix.', 'aide'); } l.push(a); }
        Son.toc(); $('eqAide').hidden = true; E.route.push(...l); dessine(); if (!egal(p, c.oasis)) return; if (!E.route.some(a => egal(a, c.puits))) return faux('Il faut remplir les gourdes au puits avant l’oasis. Recule et passe par la goutte bleue.');
        const k = E.route.length - 1; if (k === q.bon) return juste(); faux('Ton chemin fait ' + k + ' côtés. Il en existe un plus court !'); if (E.erreurs >= 3) { E.route = [...parcours(c.camp, c.puits, [...c.fermes, c.oasis]), ...parcours(c.puits, c.oasis, c.fermes).slice(1)]; dessine(); juste('Regarde, en voici un : ' + q.fait.charAt(0).toLowerCase() + q.fait.slice(1)); }
      }; dessine();
    },
    barres(q, r) { r.append(bouton('verifie', 'Mon graphique est fini', () => { if (E.attend !== 'barres') return; Son.pret(); const i = q.bon.findIndex((b, k) => E.vus[k] !== b); if (i < 0) { dessineBarres(q, q.bon); return juste(); } E.h = i; R.heure(i); faux(E.vus[i] === undefined ? 'Il manque une heure : ' + q.heures[i] + ' h. Va voir, et compte.' : E.erreurs < 2 ? 'À ' + q.heures[i] + ' h, la barre ne va pas. Touche chaque zèbre pour les compter.' : 'À ' + q.heures[i] + ' h, il y a ' + q.bon[i] + (q.bon[i] > 1 ? ' zèbres.' : ' zèbre.')); dessineBarres(q); })); E.h = 0; E.vus = {}; dessineBarres(q); }
  };
  function valide(q) {
    const x = parseFloat(E.saisie.replace(',', '.')); if (isNaN(x)) return; if (Math.abs(x - q.bon) < 1e-6) return juste();
    if (E.erreurs >= 2) { E.erreurs++; Son.oups(); return juste('La réponse est ' + nb(q.bon) + '. ' + q.fait); }
    const p = q.pieges[x]; faux(p && !E.dits.has(x) ? p : q.aide); E.dits.add(x); E.saisie = ''; E.ecrit();
  }

  // ---------------------------------------------------------------- les graphiques
  const svg = (l, h, t, nom) => `<svg viewBox="0 0 ${l} ${h}" role="img" aria-label="${nom}">${t}</svg>`, txt = (x, y, t, a = 'middle', c = '') => `<text x="${x}" y="${y}" text-anchor="${a}"${c ? ` class="${c}"` : ''}>${t}</text>`;
  function graphe(q) {
    const s = q.scene, z = $('eqZone'); z.innerHTML = ''; z.className = ''; if (s.barres) { dessineBarres(q, s.barres); return; }
    if (s.savane && !s.cachee) { E.an = Math.max(E.an, s.an); dessineSavane(s); } else if (s.courbe) { E.lu = null; dessineCourbe(s.courbe); }
  }
  /** Les barres : on visite une heure, on règle sa barre ; une fois finies, on ne voit plus que l'axe pour les lire. */
  function dessineBarres(q, finies) {
    const z = $('eqZone'), H = q.scene.heures, max = Math.max(10, Math.ceil(Math.max(...(finies || q.bon)) / 2) * 2), W = 300, y = v => 128 - v / max * 112; let t = '';
    for (let v = 0; v <= max; v += 2) t += `<path class="g" d="M26 ${y(v)}H${W}"/>` + txt(20, y(v) + 4.5, v, 'end'); H.forEach((h, i) => { const v = finies ? finies[i] : E.vus[i] || 0, x = 40 + i * 66; if (v) t += `<path class="zebres" d="M${x} 128V${y(v) + 4}q0-4 4-4h32q4 0 4 4V128z"/>`; if (finies) t += txt(x + 20, 146, h + ' h'); });
    z.innerHTML = svg(W, finies ? 152 : 132, t, 'Les zèbres à la mare, heure par heure'); z.hidden = false; z.className = 'barres';
    if (finies) return; const l = el('div', 'heures'); H.forEach((h, i) => { const b = bouton(i === E.h ? 'ici' : '', h + ' h', () => { Son.toc(); E.h = i; if (E.vus[i] === undefined) E.vus[i] = 0; R.heure(i); dessineBarres(q); cadre(); }); b.dataset.h = i; l.append(b); }); z.append(l);
    const r = el('div', 'regle'), plus = (d, n) => { const b = bouton('', d > 0 ? '+' : '−', () => { Son.toc(); E.vus[E.h] = Math.max(0, Math.min(max, (E.vus[E.h] || 0) + d)); dessineBarres(q); }); b.setAttribute('aria-label', n); return b; }; r.append(plus(-1, 'Un zèbre de moins'), el('b', '', String(E.vus[E.h] || 0)), plus(1, 'Un zèbre de plus'), el('span', '', 'à ' + H[E.h] + ' h')); z.append(r);
  }
  /** Les années : une courbe pour les zèbres, et au-dessous, à part, une pour l'herbe. */
  function dessineSavane(s) {
    const z = $('eqZone'), L = s.savane, W = 300, x = a => 30 + a / 15 * 258, y = v => 122 - v / 40 * 106, an = E.an, l = L.slice(0, an + 1); let t = '';
    for (let v = 0; v <= 40; v += 10) t += `<path class="g" d="M30 ${y(v)}H288"/>` + txt(24, y(v) + 4.5, v, 'end'); for (let a = 0; a <= 15; a += 5) t += txt(x(a), 138, a ? 'an ' + a : 'début', a ? 'middle' : 'start');
    if (s.herbe) for (const p of s.avec) t += `<circle class="avec" cx="${x(p.an)}" cy="${y(p.z)}" r="2.600"/>`;
    t += `<path class="lz" d="${l.map((p, i) => (i ? 'L' : 'M') + x(p.an).toFixed(1) + ' ' + y(p.z).toFixed(1)).join('')}"/><circle class="pz" cx="${x(an)}" cy="${y(L[an].z)}" r="5.500"/>`;
    let g = svg(W, 142, t, 'Les zèbres, année après année'); if (s.herbe) g += '<p class="nom herbe">L’herbe</p>' + svg(W, 46, `<path class="g" d="M30 42H288"/><path class="lh" d="${L.map((p, i) => (i ? 'L' : 'M') + x(p.an).toFixed(1) + ' ' + (42 - p.h / 60 * 38).toFixed(1)).join('')}"/>`, 'L’herbe, année après année');
    z.innerHTML = '<p class="nom zebre">Les zèbres, sans les lions</p>' + (s.herbe ? '<p class="nom gris">Avec les lions</p>' : '') + g; z.hidden = false; z.className = 'savane'; R.annee(an);
    const r = el('div', 'regle'), va = (d, n) => { const b = bouton('', d > 0 ? '+' : '−', () => { Son.toc(); E.an = Math.max(0, Math.min(15, E.an + d)); dessineSavane(s); }); b.disabled = d > 0 ? an === 15 : !an; b.setAttribute('aria-label', n); return b; };
    r.append(va(-1, 'Une année de moins'), el('b', 'an', an ? 'Année ' + an : 'Début'), va(1, 'Une année de plus'), el('span', '', L[an].z + ' zèbres')); z.append(r);
  }
  /** La vraie courbe de la banquise : on touche une année pour la lire. */
  function dessineCourbe(c) {
    const z = $('eqZone'), V = GLACE.v, n = V.length - 1, x = a => 22 + (a - GLACE.de) / n * 268, y = v => 134 - v / 8 * 120, lu = E.lu; let t = '';
    for (let v = 0; v <= 8; v += 2) t += `<path class="g" d="M22 ${y(v)}H290"/>` + txt(17, y(v) + 4.5, v, 'end'); for (const a of [1980, 2000, 2020]) t += txt(x(a), 149, a);
    t += `<path class="lg" d="${V.map((v, i) => (i ? 'L' : 'M') + x(GLACE.de + i).toFixed(1) + ' ' + y(v).toFixed(1)).join('')}"/>`; for (const a of c.reperes) t += `<circle class="pg" cx="${x(a).toFixed(1)}" cy="${y(glace(a)).toFixed(1)}" r="5.500"/>`;
    if (lu) t += `<path class="curseur" d="M${x(lu).toFixed(1)} 10V134"/><circle class="pz" cx="${x(lu).toFixed(1)}" cy="${y(glace(lu)).toFixed(1)}" r="5.500"/>`;
    z.innerHTML = '<p class="nom glace">La banquise en septembre, en millions de km²</p>' + svg(300, 154, t, 'La banquise de l’Arctique en septembre, de 1979 à 2026'); z.hidden = false; z.className = 'courbe';
    const g = z.querySelector('svg'), lis = ev => { const r = g.getBoundingClientRect(), a = Math.round(GLACE.de + ((ev.clientX - r.left) / r.width * 300 - 22) / 268 * n); E.lu = Math.max(GLACE.de, Math.min(GLACE.de + n, a)); const p = c.reperes.find(q => Math.abs(q - E.lu) <= 1); if (p) E.lu = p; dessineCourbe(c); }; g.onpointerdown = ev => { Son.pret(); lis(ev); };
    const r = el('div', 'regle'), va = (d, m) => { const b = bouton('', d > 0 ? '+' : '−', () => { Son.toc(); E.lu = E.lu ? Math.max(GLACE.de, Math.min(GLACE.de + n, E.lu + d)) : c.reperes[0]; dessineCourbe(c); }); b.setAttribute('aria-label', m); return b; }, k = v => c.rond ? Math.round(v) : glace(lu); r.append(va(-1, 'Une année de moins'), el('b', 'an', lu ? String(lu) : 'Touche la courbe'), va(1, 'Une année de plus')); if (lu) r.append(el('span', '', nb(k(GLACE.v[lu - GLACE.de])) + ' millions de km²')); z.append(r);
  }

  // ---------------------------------------------------------------- le doigt sur le terrain, les boutons
  function touche(x, y) { if (E.attend === null) return; const r = R.touche(x, y); if (!r) return; Son.pret(); if (r.noeud) { if (E.attend === 'route') E.noeud(r.noeud); } else Son.toc(); }
  for (const [id, d] of [['eqMoins', -1], ['eqPlus', 1]]) $(id).onclick = () => { const n = Math.max(1, Math.min(4, niveau() + d)); Son.pret(); Son.toc(); niveau(n); commence(E.i, E.n >= 0 && E.attend !== 'fini'); };
  $('eqPhotos').onclick = () => { Son.toc(); photos(); };
  return { E, carte, commence, tour, touche, cadre, faites, niveau, ferme: () => { E.jeton++; E.attend = null; R.ferme(); }, releves: R };
}
