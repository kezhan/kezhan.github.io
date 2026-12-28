/* « Et avec tes briques ? » : ce que l'on vient de jouer continue sur la vraie table. UN SEUL FICHIER dit quels essais existent, et quel jeu parle de la même idée ; l'essai lui-même se joue dans jeu-briques (pile.js, essais.js).
 *   LISTE : i, m la matière, n la question (carte de jeu-briques), t l'invitation après un jeu (une phrase), sans ce qui remplace les briques gratuitement, jeux ceux qui parlent de cette idée.
 *   EssaisBriques.proposer(j, jeu) : appelé par joueurs.js au retour au sommaire ou à l'île, après trois réussites, à la place de la phrase pour réfléchir, jamais en plus, jamais pendant un jeu.
 *     Rare : une fois par jour au plus, un essai déjà proposé ne revient pas avant trois semaines, un essai fait ne revient pas ; deux « non merci » de suite : plus rien pendant deux semaines.
 *   EssaisBriques.pour(jeu) : l'essai de ce jeu, ou null. fil.js s'en sert : un bouton dans « La grande question », que l'enfant ouvre s'il veut.
 * Gardé dans joueurs-briques-ID : { vu: { essai: date }, non: combien de refus de suite, d: date de la dernière proposition }. Un essai fait est dans briques-v1 (jeu-briques) ; un parent le valide comme les autres (missions.js, « labo/briques/… »). */
(function (R) {
  'use strict';
  var JOUR = 864e5, CLE = 'joueurs-briques-', LISTE = [
    { i: 'pile', m: 'Physique', n: 'Jusqu’où une pile peut-elle pencher ?', t: 'Une pile peut-elle dépasser de la table sans tomber ? Devine, puis essaie pour de vrai !', sans: 'Des livres pareils, ou des dominos : c’est même mieux que des briques.', jeux: ['jeu-ponts', 'jeu-3d-chantier', 'jeu-3d-luxembourg'] },
    { i: 'boulier', m: 'Nombres', n: 'Un nombre avec peu de briques', t: 'Montre un grand nombre avec quelques briques seulement. Tu veux essayer sur la table ?', sans: 'Des haricots secs, des boutons ou des bouchons.', jeux: ['jeu-calcul', 'jeu-monnaie', 'jeu-3d-sentier'] },
    { i: 'rang', m: 'Calcul', n: 'Dix paquets, moins un', t: 'Neuf fois huit, sans rien apprendre par cœur : dix briques suffisent. Tu veux voir ?', sans: 'Des morceaux de sucre en rangs, ou des carreaux dessinés.', jeux: ['jeu-tables', 'jeu-fractions'] },
    { i: 'pyramide', m: 'Histoire', n: 'Combien de briques pour une pyramide ?', t: 'Combien de briques pour une pyramide de trois étages ? Devine, puis construis-la !', sans: 'Des morceaux de sucre, ou des boîtes toutes pareilles.', jeux: ['jeu-3d-egypte', 'jeu-formes', 'jeu-3d-cubes'] },
    { i: 'corde', m: 'Musique', n: 'Une boîte qui chante', t: 'Une boîte et un élastique, et voilà un instrument. Tu veux le fabriquer avec un grand ?', sans: 'Une boîte à chaussures sans couvercle, et un gros crayon à la place des briques.', jeux: ['jeu-instruments', 'jeu-son', 'jeu-melodies', 'jeu-notes', 'jeu-ensemble'] },
    { i: 'dos', m: 'Français', n: 'Dos à dos', t: 'Fais construire quelqu’un avec tes mots seulement, dos à dos. Tu veux essayer ?', sans: 'Du papier et des crayons : fais dessiner des ronds et des carrés.', jeux: ['jeu-robot', 'jeu-atelier-robot', 'jeu-codes', 'jeu-moulin'] }
  ];
  function pour(jeu) { return LISTE.filter(function (e) { return e.jeux.indexOf(jeu) >= 0; })[0] || null; }
  function objet(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function lire(id) { var o = objet(CLE + id); return { vu: o.vu && typeof o.vu === 'object' && !Array.isArray(o.vu) ? o.vu : {}, non: Math.max(0, Math.floor(+o.non)) || 0, d: +o.d || 0 }; }
  function ecrire(id, o) { try { localStorage.setItem(CLE + id, JSON.stringify(o)); return true; } catch (e) { return false; } }
  function fait(i) { var f = objet('briques-v1').faits; return !!(f && f['e-' + i]); }
  // l'essai à proposer maintenant, ou null. t : l'heure (pour les robots)
  function choisir(id, jeu, t) {
    var e = pour(jeu), o = lire(id); t = t || Date.now(); if (!e || fait(e.i)) return null; if (o.d > t) o.d = 0;      // une date future (horloge changée) ne bloque pas tout
    if (o.d && (new Date(o.d).toDateString() === new Date(t).toDateString() || o.non >= 2 && t - o.d < 14 * JOUR)) return null;
    return +o.vu[e.i] <= t && t - o.vu[e.i] < 21 * JOUR ? null : e;
  }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1'); }
  function proposer(j, jeu) {
    var D = document, e = j && choisir(j.id, jeu), o, h, r, q, avant = D.activeElement, voix = null; if (!e || D.getElementById('briques-carte')) return null;
    o = lire(j.id); o.vu[e.i] = o.d = Date.now(); o.non++; if (!ecrire(j.id, o)) return null;      // compté comme un « non » tant que l'enfant n'a pas dit oui ; si la mémoire est refusée, on ne propose rien : ce serait à chaque fois
    var ici = R.Joueurs && R.Joueurs.ICI || '../joueurs/'; h = D.createElement('div'); h.id = 'briques-carte'; h.style.cssText = 'position:fixed;left:0;right:0;bottom:0;z-index:2147482000;pointer-events:none'; r = h.attachShadow ? h.attachShadow({ mode: 'open' }) : h;
    r.innerHTML = '<style>*{box-sizing:border-box;margin:0;font-family:"Baloo 2",Nunito,system-ui,sans-serif}.c{pointer-events:auto;width:min(640px,calc(100vw - 20px));max-height:calc(100dvh - 20px);overflow:auto;margin:0 auto max(10px,env(safe-area-inset-bottom));padding:14px 18px;border:3px solid #1d2340;border-radius:28px;background:#fff8ec;color:#1d2340;box-shadow:0 12px 34px rgba(29,35,64,.35);display:grid;grid-template-columns:auto 1fr;gap:4px 16px;align-items:center;animation:m .4s ease-out}img{width:132px;height:99px;object-fit:cover;border-radius:18px;border:3px solid #1d2340;background:#f3d9b1}h2{font-size:18px;font-weight:700;color:#8a4b08;line-height:1.15}p{font-size:22px;font-weight:800;line-height:1.18}.s{grid-column:1/-1;margin-top:6px;font-size:17px;font-weight:600;line-height:1.25}.b{grid-column:1/-1;display:flex;flex-wrap:wrap;gap:10px;margin-top:10px}'
      + 'button,a{min-height:50px;padding:0 18px;border:3px solid #1d2340;border-radius:20px;background:#fff;color:inherit;font-size:19px;font-weight:800;cursor:pointer;text-decoration:none;display:inline-flex;align-items:center;justify-content:center}a{flex:1;background:#ffe08a;white-space:nowrap}.e{padding:0;width:54px}button:focus-visible,a:focus-visible{outline:4px solid #2f8fd0;outline-offset:2px}@keyframes m{from{transform:translateY(60px);opacity:0}}@media(max-width:480px){img{width:92px;height:80px}p{font-size:19px}button,a{padding:0 12px;font-size:18px}}@media(max-height:430px){.c{padding:8px 14px}img{width:92px;height:69px}p{font-size:18px}.s{font-size:16px;margin-top:2px}.b{margin-top:6px}}@media(prefers-reduced-motion:reduce){.c{animation:none}}</style>'
      + '<div class="c" role="dialog" aria-label="Et avec tes briques ?"><img alt=""><div><h2></h2><p></p></div><div class="s"></div><div class="b"><button type="button" class="e" aria-label="Écouter"><svg viewBox="0 0 24 24" width="28" height="28" fill="none" stroke="#1d2340" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 9.500h3.500L12 5.500v13l-4.500-4H4z" fill="#1d2340"/><path d="M15.500 9a4 4 0 0 1 0 6M18 6.500a7.600 7.600 0 0 1 0 11"/></svg></button><a class="o">Je veux bien</a><button type="button" class="n">Non merci</button></div></div>';
    q = function (s) { return r.querySelector(s); }; q('img').src = ici + '../jeu-briques/images/essai-' + e.i + '.webp?v=1'; q('img').onerror = function () { this.remove(); }; q('h2').textContent = insec('Et avec tes briques ?'); q('p').textContent = insec(e.t); q('.s').textContent = insec('Pas de briques ? ' + e.sans); q('.o').href = ici + '../jeu-briques/?essai=' + e.i;
    q('.o').onclick = function () { var x = lire(j.id); x.non = 0; ecrire(j.id, x); }; q('.n').onclick = fermer;
    function taire() { if (voix) try { voix = null; speechSynthesis.cancel(); } catch (x) { /* rien */ } }
    function parler() { try { speechSynthesis.cancel(); voix = new SpeechSynthesisUtterance(e.t + ' Pas de briques ? ' + e.sans); voix.lang = 'fr-FR'; voix.rate = 0.93; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); })[0]; if (v) voix.voice = v; speechSynthesis.speak(voix); } catch (x) { /* on lit */ } }
    function touche(x) { if (x.key === 'Escape') fermer(); } function fermer() { taire(); D.removeEventListener('keydown', touche); h.remove(); if (avant && avant.focus) avant.focus(); }
    if (R.speechSynthesis) q('.e').onclick = parler; else q('.e').remove(); D.addEventListener('keydown', touche); R.addEventListener('pagehide', taire); D.body.appendChild(h); if (+j.age <= 6) parler(); return e;
  }
  R.EssaisBriques = { LISTE: LISTE, pour: pour, choisir: choisir, proposer: proposer };
  if (typeof module === 'object' && module.exports) module.exports = R.EssaisBriques;
})(typeof window === 'undefined' ? globalThis : window);
