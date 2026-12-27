/*
 * L'Île aux mots — le lecteur : tout ce qui est écrit se dit, pour l'enfant qui ne lit pas encore.
 * Il regarde l'écran et dit à la suite, en les montrant, les consignes, les messages et les réponses écrites
 * que le jeu n'a pas dits. Rien n'est coupé, sauf par un toucher (Ile.say, js/common.js).
 * Niveau 3 (celui qui sait lire) : il dit les consignes et les messages ; les mots à lire, seulement si l'on touche 🔊.
 * Un jeu peut taire un élément avec data-tait, ou donner un autre texte à dire avec data-dit.
 */
(function () {
  'use strict';
  const PAUSE = 350;
  // Pas pour l'enfant, déjà dit autrement, ou mot à trou.
  const TAIT = '.progress, .pinyin, .mel-pinyin, .genre-prefixe, .sr-only, .speak, .treasure, .game-card__place, .game-card__meta, .lang-bar, .topbar, .footer, .lettre-mot, .dictee-phrase, [class*="trou"], [aria-hidden="true"], [data-tait], svg, script, style';
  const plat = (s) => String(s).toLowerCase().replace(/[^\p{L}\p{N}]/gu, '');
  const sommaire = () => !document.getElementById('jeu');

  function lisible(s) {
    const fleches = Ile.t('fleches');
    return String(s).replace(/\u00AD/g, '')
      .replace(/([➡⬇⬅⬆↘↗↙↖])\uFE0F?/gu, (m, f) => ' ' + (fleches[f] || '') + ' ')
      .replace(/(\d+)\s*\/\s*(\d+)/g, (m, a, b) => a + Ile.t('surTotal') + b)
      .replace(/\d\uFE0F?\u20E3|[\p{Extended_Pictographic}\p{RI}\u200D\uFE0F\u20E3✓✔➜→←★☆]/gu, ' ')
      .replace(/[“”„«»]/g, '').replace(/_+/g, ' ')
      .replace(/(^|[^\p{L}])(\p{Lu}{2,})(?!\p{L})/gu, (m, a, b) => a + b.toLowerCase())
      .replace(/\s+([.,!?])/g, '$1').replace(/\s+/g, ' ').trim();
  }

  // Ce qui est écrit à l'écran : { b (élément), t (texte à dire), genre : 'message' | 'consigne' | 'mot' | 'reponse' | 'outil' | 'ecoute' }
  function blocs() {
    const fin = document.querySelector('.result:not([hidden])');
    const zone = fin || document.getElementById('jeu') || document.body;
    const l = [];
    const vus = new Set();
    zone.querySelectorAll('*').forEach((n) => {
      const ecoute = n.ileTexte && !n.hidden;
      if (!ecoute && !n.dataset.dit && !Array.from(n.childNodes).some((x) => x.nodeType === 3 && x.data.trim())) return;
      const b = ecoute ? n : n.closest('[data-dit], button, a') || n.closest('p, h2, h3, li, legend, label, .ct-mot, .rm-mot, div') || n;
      if (vus.has(b) || b === zone || (!ecoute && (b.closest(TAIT) || n.closest(TAIT)))) return;
      const r = b.getBoundingClientRect();
      if (!r.width || getComputedStyle(b).visibility === 'hidden') return;
      if (sommaire() && !fin && (r.bottom < 0 || r.top > window.innerHeight)) return;
      vus.add(b);
      const bouton = !!b.closest('button, a');
      let brut = ecoute ? n.ileTexte() : b.dataset.dit;
      if (!brut) {
        const c = b.cloneNode(true);
        c.querySelectorAll(TAIT + (bouton ? '' : ', button, p, li, legend, label')).forEach((x) => x.remove());
        c.querySelectorAll('br, p, h3, div').forEach((x) => x.after(b.matches('.game-card') ? '. ' : ' '));
        brut = c.textContent;
      }
      const t = lisible(brut);
      if (!/\p{L}{2}|\p{Script=Han}/u.test(t) && !(/\p{L}/u.test(t) && (bouton || b.closest('[aria-live]')))) return;
      const genre = ecoute ? 'ecoute' : b.closest('[aria-live], .feedback') ? 'message'
        : bouton ? (/\p{Extended_Pictographic}|[✓➜]/u.test(b.textContent) || b.closest('.actions, .result') ? 'outil' : 'reponse')
          : b.matches('.consigne, p, h2, h3, legend') && !b.querySelector('.genre-mot, .mot-affiche') ? 'consigne' : 'mot';
      l.push({ b, t, genre });
    });
    // le message qui répond à l'enfant d'abord ; les boutons d'outil à la fin
    const rang = { message: 0, consigne: 1, mot: 1, ecoute: 1, reponse: 1, outil: 2 };
    return l.map((x, i) => [x, i]).sort((a, b) => rang[a[0].genre] - rang[b[0].genre] || a[1] - b[1]).map((x) => x[0]);
  }

  let tour = 0;
  let lit = false;
  let avant = '';
  let stable = 0;
  let lus = new Set();
  let boutons = new WeakMap();
  let aide = false;
  let mesure = '';
  let messages = new WeakMap();
  function neuf() { tour++; lit = false; lus = new Set(); boutons = new WeakMap(); aide = false; avant = ''; mesure = ''; stable = performance.now(); Ile.dites.length = 0; }
  document.addEventListener('ile:partie', neuf);
  // un toucher arrête la lecture ; ce qui n'a pas été dit le sera après la réponse au toucher
  let reste = [];
  const TOUCHER = '\u0000';
  window.addEventListener('pointerdown', () => {
    tour++; lit = false;
    reste.forEach((x) => { lus.delete(plat(x.t)); if (x.b) { boutons.delete(x.b); messages.delete(x.b); } });
    if (reste.length) mesure = '';
    reste = [];
    Ile.dites.push(TOUCHER);
  }, true);
  // un message réécrit, même identique (« Pas une paire… » deux fois de suite), se redit
  const versions = new WeakMap();
  let version = 0;
  new MutationObserver((l) => l.forEach((m) => {
    const n = m.target.nodeType === 1 ? m.target : m.target.parentElement;
    const live = n && n.closest('[aria-live], .feedback');
    if (live) versions.set(live, ++version);
  })).observe(document.documentElement, { childList: true, characterData: true, subtree: true });
  const etat = (x) => x.t + (x.genre === 'message' ? '#' + (versions.get(x.b.closest('[aria-live], .feedback')) || 0) : '');

  const attendre = (ms) => new Promise((r) => setTimeout(r, ms));
  const dire = (t) => new Promise((r) => { if (!Ile.say(t, { file: true, fin: r })) r(); });
  async function lire(liste) {
    const moi = ++tour;
    lit = true;
    reste = liste.slice();
    for (const x of liste) {
      while (Ile.parle() && moi === tour) await attendre(70);
      if (moi !== tour) return;
      const fin = document.querySelector('.result:not([hidden])');
      if (x.b && ((fin && !fin.contains(x.b)) || !x.b.isConnected || !x.b.getClientRects().length)) { reste.shift(); continue; }
      const montre = x.b && x.genre !== 'ecoute' ? x.b : null;
      if (montre) montre.classList.add('lu-voix');
      reste.shift();
      await dire(x.t);
      if (montre) montre.classList.remove('lu-voix');
    }
    if (moi === tour) lit = false;
  }
  // la voix a été refusée avant le premier toucher : tout sera redit après lui
  document.addEventListener('ile:refus', () => { neuf(); messages = new WeakMap(); mesure = ''; });
  // déjà dit : la phrase entière, ou une phrase de réussite qui n'ajoute qu'un petit mot (« Yes! It’s a rocket. »)
  function deja(t, genre) {
    const p = plat(t);
    if (genre === 'reponse') return false;
    const d0 = Ile.dites;
    const recentes = genre === 'message' ? d0.slice(d0.lastIndexOf(TOUCHER) + 1) : d0.filter((d) => d !== TOUCHER).slice(-4);
    return recentes.some((d) => { const q = plat(d); return q === p || (q.length > p.length && p.length > 7 && q.includes(p)) || (genre === 'mot' && q.endsWith(p)) || (genre === 'message' && q.length > 2 && p.includes(q) && p.length < q.length + 16); });
  }

  setInterval(() => {
    const appel = Ile.voixRefusee && !Ile.isMuted();
    document.querySelectorAll('.reecouter').forEach((b) => b.classList.toggle('appel', appel));
    if (document.hidden || Ile.isMuted() || !Ile.canSpeak || appel || lit) return;
    if (Ile.parle()) {
      stable = performance.now();
      // l'enfant a touché pendant la phrase et le jeu lui répond : la réponse n'attend pas la fin de la consigne
      if (Ile.coupable && blocs().some((x) => x.genre === 'message' && messages.get(x.b) !== etat(x))) Ile.taire();
      return;
    }
    const l = blocs();
    const cle = l.map(etat).join('|');
    const t0 = performance.now();
    if (cle !== avant) { avant = cle; stable = t0; return; }
    if (cle === mesure || t0 - Math.max(stable, Ile.finVoix) < PAUSE) return;
    const niveau = Ile.getLevel();
    const seul = niveau === 3 && !sommaire() && !document.querySelector('.result:not(.settings)');
    const reponses = l.filter((x) => x.genre === 'reponse');
    const aDire = [];
    l.forEach((x) => {
      const p = plat(x.t);
      if (x.genre === 'message') {
        if (messages.get(x.b) === etat(x)) return;
        messages.set(x.b, etat(x));
        if (!deja(x.t, 'message')) aDire.push(x);
        return;
      }
      if (sommaire() && x.genre !== 'consigne') return; // la liste des jeux : avec 🔊
      if (x.genre === 'consigne' || x.genre === 'outil') {
        if (lus.has(p)) return;
        lus.add(p);
        if (!deja(x.t)) aDire.push(x);
        return;
      }
      if (boutons.get(x.b) === x.t) return;
      boutons.set(x.b, x.t);
      if (x.genre === 'ecoute') { // le mot que le jeu sait dire : au premier niveau, il le dit de lui-même
        if (niveau === 1 && !deja(x.t) && !l.some((y) => y !== x && y.genre !== 'ecoute' && plat(x.t).includes(plat(y.t)))) aDire.push(x);
        return;
      }
      if (seul) {
        if (!aide) { aide = true; aDire.push({ t: Ile.t('lisSeul') }); }
        return;
      }
      if (x.genre === 'reponse' && reponses.length > 12) return; // une grille
      if (!deja(x.t, x.genre)) aDire.push(x);
    });
    mesure = cle;
    if (aDire.length) lire(aDire);
  }, 130);

  // 🔊 : redit tout ce qui est écrit à l'écran (et le mot que le jeu sait dire).
  Ile.relire = function () {
    if (Ile.isMuted()) Ile.setMuted(false);
    Ile.taire();
    const l = blocs();
    const textes = l.filter((x) => x.genre !== 'ecoute').map((x) => plat(x.t));
    const liste = l.filter((x) => {
      if (x.genre === 'message') messages.set(x.b, etat(x)); else if (x.genre === 'consigne' || x.genre === 'outil') lus.add(plat(x.t)); else boutons.set(x.b, x.t);
      return x.genre !== 'ecoute' || !textes.some((y) => y && plat(x.t).includes(y));
    });
    mesure = avant = l.map(etat).join('|');
    lire(liste);
  };
})();
