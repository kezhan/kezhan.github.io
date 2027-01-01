// La ruche en 3D — « Les grandes enquêtes » à l'écran : la carte des dix enquêtes, le panneau des questions, et les façons de répondre (compter, toucher, tourner, chronométrer…).
// Les questions viennent de grands.js, la scène de releves.js. Une bonne réponse du premier coup deux fois de suite : un cran de plus ; deux erreurs de suite : un cran de moins.
// L'enfant peut toujours choisir lui-même. Rien n'est fermé, rien n'est retiré ; à la troisième erreur, la réponse est donnée et expliquée.
import { ENQUETES, FAMILLES, nb, longueur, ordres } from './grands.js';
import { creeReleves } from './releves.js';

const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };
/** Un « ! » ou un « : » ne se retrouve jamais seul au début d'une ligne. */
const typo = t => t.replace(/ ([!?:;»%×÷=°])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
const J = f => { try { return window.Joueurs && f(window.Joueurs); } catch (e) { return null; } };
const TROP = 3;                                            // à la troisième erreur, on montre

export function creeEnquetes({ $, monde, sons, dire, taire, audio, montrer, garde, sauver, calme }) {
  const R = creeReleves(monde, $('eqMarques'), calme), E = { i: 0, tours: [], n: 0, attend: null, saisie: '', erreurs: 0, jeton: 0, tic: null };
  const el = (t, c, h) => { const x = document.createElement(t); if (c) x.className = c; if (h !== undefined) x.textContent = h; return x; };
  const bouton = (c, t, f) => { const b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; };
  const G = garde.grandes, toc = () => { audio(); sons.touche(); };
  function niveau(n) {                                     // gardé comme un mot : joueurs.js compte les nombres qui montent comme des réussites
    if (n) { G.niveau = String(n); sauver(); return n; }
    if (+G.niveau >= 1 && +G.niveau <= 4) return +G.niveau; const d = J(x => x.difficulte()); return !d || d < 8.5 ? 1 : d < 9.5 ? 2 : d < 10.5 ? 3 : 4;
  }

  // ---------------------------------------------------------------- la carte : l'ensemble d'abord
  function carte() {
    taire(); ferme(); const z = $('eqFamilles'); z.textContent = '';
    FAMILLES.forEach((q, k) => {
      const d = el('div', 'eqFamille'); d.style.setProperty('--c', q.c); d.append(el('h3', '', q.mot));
      ENQUETES.forEach((e, i) => { if (e.famille !== k) return; const f = G.faites.includes(e.id), b = bouton('enquete' + (f ? ' faite' : ''), '', () => { toc(); commence(i); }); b.dataset.i = i; b.append(el('b', '', String(i + 1)), el('span', '', typo(e.titre)), el('i', '', f ? '★' : '')); d.append(b); });
      z.append(d);
    });
    montrer('enquetes');
  }

  // ---------------------------------------------------------------- le panneau
  const cases = ['eqDit', 'eqLignes', 'eqZone', 'eqAide', 'eqRep', 'eqSuite'];
  function pose(t, sorte = '') { for (const c of cases) $(c).hidden = true; $('eqDit').textContent = typo(t); $('eqDit').hidden = false; $('enquete').dataset.sorte = sorte; $('eqCorps').scrollTop = 0; dire(t); }
  function suite(t, f) { const b = $('eqSuite'); b.textContent = t; b.hidden = false; b.onclick = () => { if (b.hidden) return; toc(); b.hidden = true; f(); }; cadre(); }
  function dit(t, sorte) { const a = $('eqAide'); a.textContent = typo(t); a.className = sorte; a.hidden = false; a.style.animation = 'none'; void a.offsetWidth; a.style.animation = ''; cadre(); requestAnimationFrame(() => a.scrollIntoView({ block: 'nearest' })); }
  function cran() { const n = niveau(); [...$('eqCrans').children].forEach((x, i) => x.classList.toggle('mis', i < n)); $('eqCrans').setAttribute('aria-label', 'Difficulté : ' + n + ' sur 4'); $('eqMoins').disabled = n === 1; $('eqPlus').disabled = n === 4; }
  function points() { const z = $('eqPas'); z.textContent = ''; E.tours.forEach((_, i) => z.append(el('i', i < E.n ? 'fait' : i === E.n ? 'ici' : ''))); }
  function cadre() {                                       // la scène se cadre dans ce que le panneau laisse libre
    if ($('enquete').hidden) return; const p = $('eqPanneau').getBoundingClientRect(), h = $('maison').getBoundingClientRect().bottom + 6; if (p.left > innerWidth * .3) R.libre(8, h, p.left - 8, innerHeight - 8); else R.libre(6, h, innerWidth - 6, p.top - 6);
  }

  function commence(i, direct) {
    const e = ENQUETES[i]; taire(); E.i = i; E.n = -1; E.jeton++; E.attend = null; E.tic = null; E.bon = E.faux = 0; E.tours = e.tours(niveau(), Math.random);
    montrer('enquete'); $('eqTitre').textContent = typo(e.titre); $('enquete').style.setProperty('--c', FAMILLES[e.famille].c); cran(); points(); R.montre(E.tours[0].scene);
    if (direct) { tour(0); return; }
    pose(e.question, 'question'); E.attend = 'question'; suite('Je commence', () => tour(0));
  }
  function tour(n) {
    const q = E.tours[n]; E.n = n; E.q = q; E.erreurs = 0; E.saisie = ''; E.dits = new Set(); E.tic = null; E.jeton++; points(); R.montre(q.scene); pose(q.dit, q.t);
    if (q.lignes && q.lignes.length) { const z = $('eqLignes'); z.textContent = ''; z.className = q.lignes.length > 4 ? 'serre' : ''; for (const [a, b] of q.lignes) { const l = el('p'); l.append(el('span', '', a), el('b', '', b)); z.append(l); } z.hidden = false; }
    const r = $('eqRep'); r.textContent = ''; r.className = q.t; r.hidden = false; POSE[q.t](q, r); E.attend = q.t; cadre();
  }

  // ---------------------------------------------------------------- juste ou pas
  function juste(t) {
    const premier = !E.erreurs; t = t || E.q.fait; E.attend = null; E.tic = null; $('eqRep').hidden = true; $('eqLignes').hidden = true; sons.bravo(); dit(t, 'bravo'); dire(t); J(x => x.resultat(premier));
    if (premier) { E.faux = 0; if (++E.bon >= 2 && niveau() < 4) { E.bon = 0; niveau(niveau() + 1); } } else { E.bon = 0; if (++E.faux >= 2 && niveau() > 1) { E.faux = 0; niveau(niveau() - 1); } } cran();
    suite(E.n < E.tours.length - 1 ? 'Continuer' : 'Ce que je retiens', () => E.n < E.tours.length - 1 ? tour(E.n + 1) : fini());
  }
  function faux(t) { E.erreurs++; sons.oups(); dit(t, 'aide'); dire(t); }
  /** Encore raté : une aide, ou, à la troisième fois, la réponse et son explication. */
  function rate(t, montre, solution) { if (E.erreurs < TROP - 1) return faux(t); E.erreurs++; if (montre) montre(); juste(solution || E.q.fait); }

  function fini() {
    const e = ENQUETES[E.i]; E.n = E.tours.length; E.attend = 'fini'; points(); if (!G.faites.includes(e.id)) { G.faites.push(e.id); sauver(); }
    let adresse = ''; try { if (window.Paquet) adresse = window.Paquet.donner('7', 'ruche-3d-grandes-' + e.id) || ''; } catch (x) { /* pas de cartes : tant pis */ }
    pose(e.retenir, 'fin'); sons.fete(); const z = $('eqZone'), v = el('div', 'vrai'); z.textContent = ''; z.className = ''; v.append(el('h3', '', 'Essaie en vrai'), el('p', '', typo(e.vrai))); z.append(v); z.hidden = false;
    if (adresse) { const a = el('a', 'eqGros cadeau', 'Ouvrir mon paquet de cartes'); a.href = adresse; z.append(a); }
    const suit = ENQUETES.findIndex(x => !G.faites.includes(x.id)); suite(suit < 0 ? 'Toutes les enquêtes' : 'Enquête suivante', () => suit < 0 ? carte() : commence(suit));
  }

  // ---------------------------------------------------------------- les façons de répondre
  const POSE = {
    calcul(q, r) {
      const v = el('output', '', ''), u = el('span', '', q.unite), h = el('div', 'nombre'); h.append(v, u); r.append(h); const k = el('div', 'pave' + (q.virgule ? ' virgule' : ''));
      const ecrit = () => { v.textContent = E.saisie || '?'; v.classList.toggle('vide', !E.saisie); ok.disabled = !E.saisie || E.saisie === ','; };
      for (const c of ['1', '2', '3', '4', '5', ...(q.virgule ? [','] : []), 'efface', '6', '7', '8', '9', '0', 'ok']) {
        const b = bouton(c === 'ok' ? 'ok' : c === 'efface' ? 'efface' : '', c === 'ok' ? 'OK' : c === 'efface' ? '' : c, () => {
          if (E.attend !== 'calcul') return; if (c === 'ok') return valide(q); toc(); if (c === 'efface') E.saisie = E.saisie.slice(0, -1); else if (c === ',' ? !E.saisie.includes(',') && E.saisie : E.saisie.length < 6) E.saisie = (E.saisie === '0' && c !== ',' ? '' : E.saisie) + c; ecrit(); });
        b.dataset.c = c; if (c === 'efface') { b.setAttribute('aria-label', 'Effacer'); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6h11v12H9l-6-6zM12 9.500l5 5M17 9.500l-5 5" fill="none"/></svg>'; } k.append(b);
      }
      const ok = k.lastChild; r.append(k); ecrit(); E.ecrit = ecrit;
    },
    choix(q, r) {                                          // chaque réponse se voit : la scène montre ce qu'elle donne, juste ou non
      for (const [t, non, vue] of melange(q.rep)) { const b = bouton('', typo(t), () => { if (E.attend !== 'choix') return; audio(); R.montre(vue); if (!non) { b.classList.add('juste'); juste(); return; } b.disabled = true; b.classList.add('faux'); faux(non); }); if (!non) b.dataset.bon = 1; r.append(b); }
    },
    cases(q) {                                             // toucher des alvéoles, ou des abeilles de l'arbre
      const faits = new Set(), reste = () => q.bons.filter(b => !faits.has(b.join()));
      E.doigt = p => {
        const id = q.scene.arbre ? p.bete : p.cel; if (!id) return; const c = id.join(); if (faits.has(c)) return;
        if (!q.bons.some(b => b.join() === c)) { if (q.scene.arbre ? id[0] !== q.d.v : R.etat(...id) === 'ferme' && !q.une || q.une && !(c in q.scene.pose)) return; rate(q.aide, () => { for (const b of reste()) q.scene.arbre ? R.joie(b) : R.signale(...b); }); return; }
        faits.add(c); if (q.une) { R.signale(...id); juste(); return; } if (q.scene.arbre) R.joie(id); else R.remplit(...id, q.pose); $('eqAide').hidden = true; sons.compte(faits.size); if (!reste().length) juste();
      };
    },
    gouttes(q, r) {
      E.doigt = p => { const g = R.gouttes[p.goutte]; if (!g || p.goutte === null) return; if (!g.eau) return dit('Ça, c’est du sucre : il ne s’envole pas.', 'aide'); if (g.parti) return; sons.goutte(); R.goutte(p.goutte, 1); };
      const remet = () => R.gouttes.forEach((g, i) => { if (g.parti) R.goutte(i, 0); });
      r.append(bouton('valide', 'Le miel est prêt', () => {
        if (E.attend !== 'gouttes') return; audio(); const e = R.gouttes.filter(g => g.eau && !g.parti).length, s = q.scene.parts.sucre; if (e === q.bon) return juste();
        rate(e > q.bon ? 'Encore trop liquide : ' + s + ' parts de sucre pour ' + e + ' d’eau. ' + q.aide : 'Trop sec ! ' + q.aide + ' Remets de l’eau.', () => { let k = 0; R.gouttes.forEach((g, i) => { if (g.eau) R.goutte(i, k++ < q.bon ? 0 : 1); }); });
      }), bouton('', 'Remettre l’eau', () => { if (E.attend !== 'gouttes') return; toc(); remet(); }));
    },
    boussole(q, r) {
      let a = 0, part = false; const met = x => { a = ((Math.round(x / q.pas) * q.pas) % 360 + 360) % 360; E.cap = a; R.fleche(a); }; met(0);
      const z = $('eqZone'); z.innerHTML = danse(q.danse, q.pas); z.className = 'danse'; z.hidden = false;
      E.doigt = (p, glisse) => { if (part || p.cap === undefined) return; if (!glisse) toc(); met(p.cap); };
      const t = (d, nom, trait) => { const b = bouton('tourne', '', () => { if (E.attend !== 'boussole' || part) return; toc(); met(a + d); }); b.setAttribute('aria-label', nom); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + trait + '" fill="none"/></svg>'; return b; };
      r.append(t(-q.pas, 'Tourner vers la gauche', 'M19 17a7.500 7.500 0 1 0-13.500-6M5 5v6h6'), bouton('valide', 'Envoyer l’abeille', () => {
        if (E.attend !== 'boussole' || part) return; part = true; sons.aspire(); const j = E.jeton;
        R.envoie(a).then(() => { if (j !== E.jeton) return; part = false; if (a === q.bon) return juste(); const so = q.scene.soleil, c = x => ((x % 360) + 360) % 360;
          rate(a === c(so - q.danse) ? 'C’est le bon angle, mais de l’autre côté du soleil. ' + q.aide : a === c(q.danse) && so ? 'Tu as tourné depuis le haut de l’écran. Dans le pré, il faut partir du soleil !' : q.aide, () => { met(q.bon); R.envoie(q.bon); }); });
      }), t(q.pas, 'Tourner vers la droite', 'M5 17a7.500 7.500 0 1 1 13.500-6M19 5v6h-6'));
    },
    danseuse(q) { const T = q.scene.danses.map(d => d.T), bon = T[0] > T[1] ? 0 : 1; E.doigt = p => { if (p.danse === null || p.danse === undefined) return; if (p.danse === bon) return juste(); rate(q.aide); }; },
    chrono(q, r) {
      const v = el('output', 'chrono', '0,0'), h = el('div', 'nombre'), m = R.chrono(0); h.append(v, el('span', '', 's')); let va = false;
      const b = bouton('valide', 'Lancer le chronomètre', () => {
        if (E.attend !== 'chrono') return; audio(); if (!va) { va = true; R.lance(); sons.goutte(); b.textContent = 'Arrêter'; b.classList.add('rouge'); $('eqAide').hidden = true; return; }
        const t = Math.round(R.arrete() * 10) / 10; va = false; b.textContent = 'Lancer le chronomètre'; b.classList.remove('rouge'); v.textContent = nb(t); const ecart = 'Tu as mesuré ' + nb(t) + ' secondes. ';
        if (Math.abs(t - q.bon) <= q.marge + .05) return juste(ecart + q.fait); rate(ecart + (t < q.bon ? 'C’est trop court. ' : 'C’est trop long. ') + q.aide, null, 'Son frétillement dure ' + nb(q.bon) + ' secondes. Ce n’est pas facile : les savants le mesurent sur un film, au ralenti.');
      });
      r.append(h, b); E.tic = () => { if (va) v.textContent = nb(Math.round(m.vu * 10) / 10); };
    },
    tournee(q, r) {
      const s = q.scene, F = s.fleurs.map(f => [f.u, f.v]), long = el('p', 'rangs'); let l = [], clos = false;
      const dessine = () => { R.tracer(l.map(i => F[i]), clos); const k = l.length ? longueur(s.nid, l.map(i => F[i])) : 0; long.textContent = clos ? 'Ton tour : ' + k + ' mètres' : l.length ? 'Fleurs visitées : ' + l.length + ' sur ' + F.length : 'Touche la première fleur.'; }, remet = () => { l = []; clos = false; R.nidBourdon(); dessine(); };
      E.doigt = p => {
        if (p.fleur === null || p.fleur === undefined || p.fleur === F.length) return; if (clos) remet(); if (l.includes(p.fleur)) return; toc(); l.push(p.fleur); R.vole(F[p.fleur]); if (l.length < F.length) return dessine();
        clos = true; R.vole(s.nid); dessine(); const k = longueur(s.nid, l.map(i => F[i])); if (k === q.bon) return juste();
        rate('Ton tour fait ' + k + ' mètres. Il en existe un plus court ! ' + q.aide, () => { const m = ordres(F).find(o => longueur(s.nid, o) === q.bon); R.nidBourdon(); for (const p of [...m, s.nid]) R.vole(p); R.tracer(m, true); }, 'Regarde, en voici un : il fait ' + q.bon + ' mètres, et il n’y en a pas de plus court.');
      };
      r.append(long, bouton('', 'Reculer', () => { if (E.attend !== 'tournee') return; toc(); if (clos || l.length < 2) return remet(); l.pop(); R.nidBourdon(); for (const i of l) R.vole(F[i]); dessine(); }), bouton('', 'Recommencer', () => { if (E.attend !== 'tournee') return; toc(); remet(); })); dessine();
    },
    chaleur(q, r) {
      const long = el('p', 'rangs', 'Touche une alvéole.'); let n = 0, avant = null; r.append(long);
      E.doigt = p => {
        if (!p.cel) return; const t = R.mesure(...p.cel); sons.touche(); n++; if (t >= 33) { R.ouvre(); return juste(); }
        long.textContent = avant === null ? 'Ici, il fait ' + nb(t) + ' °C. Essaie ailleurs.' : t > avant ? 'Plus chaud ! Continue par là.' : t < avant ? 'Moins chaud. Ce n’est pas par là.' : 'Pareil. Essaie une autre direction.'; avant = t; if (n === 12) { dit(q.aide, 'aide'); dire(q.aide); } cadre();
      };
    }
  };
  function valide(q) {
    audio(); const x = parseFloat(E.saisie.replace(',', '.')); if (isNaN(x)) return; if (Math.abs(x - q.bon) < 1e-6) return juste();
    if (E.erreurs >= TROP - 1) { E.erreurs++; return juste('La réponse est ' + nb(q.bon) + '. ' + q.fait); }
    const p = q.pieges[x]; faux(p && !E.dits.has(x) ? p : q.aide); E.dits.add(x); E.saisie = ''; E.ecrit();
  }
  /** La danse, en petit dans le panneau : le même cadran que sur le rayon, le soleil en haut. */
  function danse(a, pas) {
    const c = (d, r) => { const t = d * Math.PI / 180; return (60 + Math.sin(t) * r).toFixed(1) + ' ' + (64 - Math.cos(t) * r).toFixed(1); }; let t = ''; for (let k = 0; k < 360; k += pas) t += `<path class="${k ? 't' : 't h'}" d="M${c(k, k % 90 ? 43 : 39)}L${c(k, 48)}"/>`;
    return `<svg viewBox="0 0 120 116" role="img" aria-label="La danse, sur le rayon"><circle cx="60" cy="64" r="50" class="f"/>${t}<path class="v" d="M${c(0, 4)}L${c(0, 38)}"/><path class="d" d="M${c(a + 180, 20)}L${c(a, 37)}"/><circle cx="60" cy="7" r="5" class="s"/><g transform="translate(60 64) rotate(${a})"><g class="abeille"><ellipse cx="-5" cy="1" rx="5" ry="8" transform="rotate(35 -5 1)" class="a"/><ellipse cx="5" cy="1" rx="5" ry="8" transform="rotate(-35 5 1)" class="a"/><ellipse cx="0" cy="3" rx="4.600" ry="9"/><path d="M-4.200 1h8.400M-4.400 5h8.800" class="r"/><circle cx="0" cy="-7" r="3.600" class="r"/></g></g></svg>`;
  }

  // ---------------------------------------------------------------- le doigt dans la scène, les boutons
  const GESTES = ['cases', 'gouttes', 'boussole', 'danseuse', 'tournee', 'chaleur'];
  function touche(x, y, glisse) { if (!GESTES.includes(E.attend) || glisse && E.attend !== 'boussole') return false; const p = R.touche(x, y); if (!p) return false; audio(); E.doigt(p, glisse); return true; }
  for (const [id, d] of [['eqMoins', -1], ['eqPlus', 1]]) $(id).onclick = () => { const n = Math.max(1, Math.min(4, niveau() + d)); toc(); niveau(n); commence(E.i, E.n >= 0 && E.attend !== 'fini'); };
  function ferme() { E.jeton++; E.attend = null; E.tic = null; R.ferme(); }
  return { E, carte, commence, tour, touche, cadre, niveau, ferme, releves: R, tic: () => { if (E.tic) E.tic(); } };
}
