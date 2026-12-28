/* Le moteur de l'expérience, le même pour toutes les découvertes : l'énigme, le pari, on change une seule chose, on mesure, on compare, on change d'avis.
 * Plateau.decouverte('terre', {
 *   depart: { ville: 'syene', … },            les réglages au début
 *   cam: fonction(L, H, E),                   la caméra de la scène
 *   peint: fonction(g, t, E, cam),            E.r : les réglages ; E.p : où en est la mesure (0 à 1) ; E.cours : { r, res } la mesure en cours ou la dernière ; E.enigme : vrai pendant l'énigme
 *   mesure: fonction(r, hasard, E),           rend le résultat, ou { rate: 'phrase' } si l'on ne peut pas mesurer
 *   duree: fonction(r, res),                  en secondes
 *   dit: fonction(r, res),                    rend [les réglages, le résultat] en quelques mots, pour le carnet
 *   but: fonction(cle, ici, avant, E),        facultatif : le but atteint, ou { dit: 'phrase' } s'il manque quelque chose
 *   geste: fonction(E, suite) })              facultatif : la dernière main, qui appelle suite() quand c'est réussi
 * Une mesure est comparée à la dernière qui avait d'autres réglages. Si deux réglages ont changé, elle ne prouve rien : on le dit. */
(function (R) {
  'use strict';
  var K = R.Plateau, C = R.Corps, S = K.S, V = K.V, el = K.el, $ = K.$;
  function pareils(a, b) { return Object.keys(a).filter(function (k) { return a[k] !== b[k]; }); }
  // un personnage qui respire
  K.perso = function (habit, o, t) { var p = C.pose(o.pose || {}), b = K.calme() ? 0 : 1; p.py += 0.006 * Math.sin(t * 1.8 + (o.x || 0) * 4) * b; p.hy += 0.05 * Math.sin(t * 0.7 + (o.x || 0) * 3) * b; return { habit: R.Gens[habit], pose: p, x: o.x, y: o.y || 0, z: o.z || 0, tour: o.tour || 0, e: o.e || 1, mine: o.mine || 'neutre', ombre: o.ombre }; };
  K.GESTE = { montre: { md: [0.42, -0.04, 0.2], cd: [0.5, -0.7, 0], dd: 0.9 }, pense: { md: [0.06, 0.03, 0.17], cd: [1, -0.6, 0.1], dd: 0.2, mg: [0.06, -0.27, 0.17], cg: [-1, -0.4, 0], hr: 0.1, hp: 0.05 }, bravo: { mg: [-0.34, 0.3, 0.08], md: [0.34, 0.3, 0.08], cg: [-1, 0, 0], cd: [1, 0, 0], dg: 1, dd: 1 }, ouvre: { mg: [-0.34, -0.22, 0.16], md: [0.34, -0.22, 0.16], cg: [-1, -0.7, 0], cd: [1, -0.7, 0], dg: 1, dd: 1 }, tient: { mg: [-0.09, -0.24, 0.25], md: [0.1, -0.22, 0.25], cg: [-1, -0.7, 0], cd: [1, -0.7, 0], dg: 0.6, dd: 0.6, hp: 0.16 }, penche: { lz: 0.34, hp: 0.12, mg: [-0.1, -0.28, 0.28], md: [0.12, -0.26, 0.3], cg: [-1, -0.5, 0], cd: [1, -0.5, 0], dg: 0.6, dd: 0.6 } };
  K.humeur = function (E) { return E.etape === 'vu' || E.etape === 'savoir' ? ['fier', 'bravo'] : E.p < 1 ? ['surprise', 'montre'] : E.etape === 'enigme' || E.etape === 'question' ? ['neutre', 'pense'] : ['sourire', 'montre']; };

  function scene(id, D, enigme) {
    var E = K.E = { id: id, r: {}, p: 1, cours: null, hist: [], buts: {}, vus: {}, etape: '', enigme: enigme, glisse: {} }, k; for (k in D.depart) E.r[k] = D.depart[k]; if (D.debut) D.debut(E);
    // le résultat ne se voit que si les réglages n'ont pas bougé depuis la mesure
    E.montre = function () { return !!E.cours && !pareils(E.cours.r, E.r).length; };
    E.va = function (e) { E.etape = K.etape = e; V.sale = true; };
    E.vers = function (nom, but, t, v) { var q = E.glisse[nom]; if (!q) q = E.glisse[nom] = { v: but, t: t }; q.v = K.vers(q.v, but, Math.min(0.1, Math.max(0, t - q.t)), v || 6); q.t = t; return q.v; };
    V.anime = function () { return !K.calme() || E.p < 1 || !!E.bouge; };
    V.peint = function (g, t) { if (E.p < 1) { E.p = Math.min(1, (t - E.t0) / E.duree); if (E.p >= 1 && !E.fin) { E.fin = true; setTimeout(function () { if (K.E === E && E.arrive) { var f = E.arrive; E.arrive = null; f(); } }, 0); } } if (E.peint) { E.peint(g, t); return; } var c = D.cam(V.W, V.h, E); D.peint(g, t, E, c); };
    return E;
  }

  K.decouverte = function (id, D) {
    var t = K.T[id], cles = Object.keys(t.regl), buts = Object.keys(t.buts);
    function nomDe(k, v) { return t.regl[k][1][v]; }

    /* ---------- l'énigme, puis le pari ---------- */
    function enigme() {
      var E = scene(id, D, true); E.va('enigme'); K.dit(t.enigme); K.outils([K.bouton('Et alors ?', 'un large', question, 'alors')]); K.viser('alors');
      function question() { E.va('question'); K.dit(t.question); K.outils(Object.keys(t.paris).map(function (k) { var b = K.bouton(t.paris[k][0], 'large pari', function () { parie(k); }); b.dataset.pari = k; if (K.carnet.paris[id] === k) b.setAttribute('aria-pressed', 'true'); return b; }), 'paris'); K.viserPremier(); }
      function parie(k) { K.carnet.paris[id] = k; delete K.carnet.avis[id]; K.garde(); E.va('note'); S.bruit('pose', 0.4); K.fait('enigme'); K.dit(['C’est noté dans ton carnet : « ' + t.paris[k][0] + ' ». On va voir !', 'C’est noté dans ton carnet : « ' + t.paris[k][0] + ' ». Un vrai savant parie avant de regarder. Maintenant, on essaie !']); K.outils([K.bouton('Je fais l’expérience', 'un large', function () { K.aller('essai'); }, 'apres')]); K.viser('apres'); }
    }

    /* ---------- l'expérience ---------- */
    function essai() {
      var E = scene(id, D, false), sel = cles[0]; E.va('consigne'); K.dit(t.essai); K.outils([K.bouton('J’essaie', 'un large', table, 'jessaie')]); K.viser('jessaie');
      function reste() { return buts.filter(function (b) { return !E.buts[b]; }); }
      function table(dire) { E.va('essai'); var r = reste(); if (dire !== false) K.dit(r.length ? 'À faire : ' + bas(t.buts[r[0]]) + '.' : 'Essaie encore ce que tu veux, ou continue.'); boutons(); }
      function boutons() {
        var o = $('#outils'), l1 = el('div', 'reglages'), l2 = el('div', 'valeurs'), l3 = el('div', 'ligne'), vals = t.regl[sel], n = Object.keys(vals[1]).length, m, occupe = E.p < 1; o.innerHTML = ''; o.className = 'table';
        if (cles.length > 1) { l1.style.gridTemplateColumns = 'repeat(' + cles.length + ',minmax(0,1fr))'; cles.forEach(function (k) { var b = el('button', 'regl' + (k === sel ? ' la' : '')); b.type = 'button'; b.dataset.regl = k; b.setAttribute('aria-pressed', String(k === sel)); b.appendChild(el('small', '', t.regl[k][0])); b.appendChild(el('b', '', nomDe(k, E.r[k]))); b.onclick = function () { sel = k; boutons(); refocus('[data-regl="' + k + '"]'); }; l1.appendChild(b); }); o.appendChild(l1); }
        l2.style.gridTemplateColumns = 'repeat(' + (n === 5 ? 6 : n) + ',minmax(0,1fr))'; l2.className = 'valeurs v' + n; l2.setAttribute('role', 'group'); l2.setAttribute('aria-label', vals[0]);
        Object.keys(vals[1]).forEach(function (v) { var b = K.bouton(vals[1][v], 'val', function () { if (E.p < 1) return; if (E.r[sel] !== v) { E.r[sel] = v; E.p = 1; if (D.change) D.change(E, sel); S.bruit('toc', 0.3); V.sale = true; } boutons(); refocus('[data-val="' + v + '"]'); }); b.dataset.val = v; b.setAttribute('aria-pressed', String(E.r[sel] === v)); b.disabled = occupe; l2.appendChild(b); }); o.appendChild(l2);
        m = K.bouton(D.verbe || 'Mesurer', 'un', mesurer, 'mesurer'); m.disabled = occupe; l3.appendChild(m); l3.appendChild(K.compteur(D.nombre ? D.nombre(E) : buts.length - reste().length, D.total || buts.length, 'Comparaisons')); if (!reste().length) l3.appendChild(K.bouton('Continuer', '', apres, 'suite')); o.appendChild(l3);
        V.ok = mesurer; if (D.gestes) D.gestes(E, boutons, mesurer); else V.bas = mesurer;
      }
      function refocus(s) { var b = $('#outils ' + s); if (b) b.focus({ preventScroll: true }); }
      function mesurer() {
        if (E.p < 1 || E.etape !== 'essai') return; var foc = document.activeElement && document.activeElement.id === 'mesurer', r = {}, k; for (k in E.r) r[k] = E.r[k]; var res = D.mesure(r, K.alea, E); if (res.rate) { S.bruit('non', 0.3); K.dit(res.rate); return; }
        E.cours = { r: r, res: res }; E.p = 0; E.fin = false; E.t0 = S.ici(); E.duree = K.calme() ? 0.05 : Math.max(0.3, D.duree ? D.duree(r, res) : 1.2); if (D.bruit) D.bruit(E); S.taire(); E.arrive = function () { note(foc); }; V.sale = true; boutons();
      }
      function note(foc) {
        var ici = E.cours, avant = E.hist.filter(function (h) { return pareils(h.r, ici.r).length; }).slice(-1)[0] || null, encore = E.hist.length && !pareils(E.hist[E.hist.length - 1].r, ici.r).length, ch = avant ? pareils(avant.r, ici.r) : [], msg = '', but = null; E.hist.push(ici);
        var l = D.dit(ici.r, ici.res), M = K.carnet.mesures[id] = (K.carnet.mesures[id] || []).concat([l]).slice(-6); K.garde(); K.mesures(M);
        if (ch.length > 1) msg = ['Deux choses ont changé ! Laquelle a compté ? Change une seule chose.', 'Deux choses ont changé d’un coup. Laquelle a compté ? On ne peut pas le savoir. Repars de là, et change une seule chose.'][K.court() ? 0 : 1];
        else { var q = D.but ? D.but(ch[0] || null, ici, avant, E) : ch[0] || null; if (q && q.dit) msg = K.long(q.dit); else but = q; }
        S.bruit('pose', 0.3); V.sale = true;
        if (but && t.buts[but] && !E.buts[but]) { E.buts[but] = 1; vu(but); return; } if (but && t.vu[but] && !E.vus[but]) { vu(but); return; }
        boutons(); if (foc) refocus('#mesurer'); var r = reste(); K.dit(msg || (encore ? 'Même expérience, et le nombre change un peu tout seul. C’est normal !' : !r.length ? 'Essaie encore ce que tu veux, ou continue.' : E.hist.length === 1 ? 'C’est noté ! Maintenant : ' + bas(t.buts[r[0]]) + '.' : 'À faire : ' + bas(t.buts[r[0]]) + '.'), !msg && E.hist.length > 1);
      }
      function vu(b) { E.vus[b] = 1; E.va('vu'); S.bruit('oui', 0.4); K.dit(t.vu[b]); K.outils([K.bouton(reste().length ? 'Autre chose à essayer' : 'Continuer', 'un large', function () { if (reste().length) { var r = reste()[0]; if (t.regl[r]) sel = r; table(); K.viser('mesurer'); } else apres(); }, 'suite')]); K.viser('suite'); }
      function apres() { E.p = 1; if (D.geste && !E.finGeste) { E.va('geste'); D.geste(E, function (mot) { E.finGeste = true; E.va('gagne'); S.bruit('oui', 0.45); K.dit(mot); V.bas = V.bouge = V.haut = V.fleche = V.ok = null; K.outils([K.bouton('Continuer', 'un large', comparer, 'suite')]); K.viser('suite'); }); } else comparer(); }

      /* ---------- le pari, à nouveau ---------- */
      function comparer() {
        var p = K.carnet.paris[id]; E.va('comparer'); V.bas = V.bouge = V.haut = V.fleche = V.ok = null; K.mesures(K.carnet.mesures[id] || []); K.dit((p ? 'Tu avais parié : « ' + t.paris[p][0] + ' ». Et maintenant ? ' : 'Et maintenant, qu’en penses-tu ? ') + K.long(t.question));
        K.outils(Object.keys(t.paris).map(function (k) { var b = K.bouton(t.paris[k][0], 'large pari' + (p === k ? ' avant' : ''), function () { choisir(k, b, p); }); b.dataset.pari = k; return b; }), 'paris'); K.viserPremier();
      }
      function choisir(k, b, p) {
        if (k !== t.juste) { b.disabled = true; S.bruit('non', 0.3); K.dit(t.paris[k][1] + ' Regarde tes mesures, et choisis encore.'); K.viserPremier(true); return; }
        K.carnet.avis[id] = k; K.garde(); E.va('avis'); S.bruit('oui', 0.45); K.dit((!p ? '' : p === k ? 'Tu avais vu juste, et maintenant tu sais pourquoi. ' : 'Tu as changé d’avis : bravo, c’est ce que font les vrais savants ! ') + t.paris[k][1]); K.outils([K.bouton('Continuer', 'un large', function () { E.va('savoir'); K.mesures([]); K.fini(t.savoir); E.etape = 'savoir'; V.sale = true; }, 'suite')]); K.viser('suite');
      }
    }
    function bas(x) { return x.charAt(0).toLowerCase() + x.slice(1); }
    K.A[id] = { actes: [['enigme', 'L’énigme'], ['essai', 'L’expérience']], enigme: enigme, essai: essai, D: D, vignette: function (g, W, H) { var E = { r: {}, p: 1, cours: null, hist: [], glisse: {}, enigme: false, vignette: true, etape: 'essai', buts: {}, montre: function () { return !!E.cours; }, vers: function (n, b) { return b; } }, k; for (k in D.depart) E.r[k] = D.depart[k]; if (D.debut) D.debut(E); if (D.vignette) D.vignette(E); D.peint(g, 1.2, E, D.cam(W, H, E)); } };
  };
  K.viserPremier = function (force) { var b = $('#outils button:not(:disabled)'), a = document.activeElement; if (b && (force || !a || a === document.body || !document.contains(a))) b.focus({ preventScroll: true }); };
  // les dernières mesures, comme dans un carnet (deux ou trois sur un petit écran : le style cache les plus anciennes)
  K.mesures = function (l) { var z = $('#mesures'); z.innerHTML = ''; l.slice().reverse().forEach(function (m) { var p = el('p'); p.appendChild(el('span', '', m[0])); p.appendChild(el('b', '', m[1])); z.appendChild(p); }); };
})(window);
