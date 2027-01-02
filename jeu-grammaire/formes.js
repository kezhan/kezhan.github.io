// Le cirque des mots : les numéros où l'on fait quelque chose. Quatre gestes, écrits en une ligne par exercice dans annees.js (français) et english.js (anglais) :
//   ranger  des cartes à mettre dans des malles                    boites: [{ t, pq }], cartes: [[…], […]]     carte : 'mot', 'mot*3' (image en trois), ['mot', 'précision pour {w}'] ; *…* surligne
//   etiq    des étiquettes à coller dans une phrase                'S:Le lion|V:dort|.'  (groupes)   ou   'Le lion[ne] dort[pas].'  (creux ; [] : un creux piège) ; « a/à ! » au début : les étiquettes de cette phrase
//   roues   des mots à faire tourner jusqu'à ce que tout s'accorde  'Hier, il {est tombé*/tombe}.'  (* : la bonne forme)
//   ordre   une phrase à remettre en ordre                         'Le lion dort.'  ou  ['phrase', 'autre ordre permis']
//   Avec `colle` (etiq), un creux sans espace autour de lui est dans le mot : 'un bat[eau]'. Avec `aideOrdre(mots posés, nombre de justes)` (ordre), la fiche explique elle-même l'erreur.
// Ces gestes servent aussi à La chasse aux mots (../jeu-orthographe/socle.js) : ce fichier et gestes.js ne connaissent donc pas le jeu qui les emploie.
// Au bout d'une ligne : « #lion » (le dessin), « #lion*3 » (trois dessins). Une ligne peut être un tableau : [ligne, explication de la 1re réponse, de la 2e…].
// Chaque réponse a son explication : celle de la ligne, sinon celle de la réponse (pq), où {} est le mot en question et {w} la précision.
(function (racine) {
  'use strict';
  var D = typeof module !== 'undefined' && module.exports ? require('./grands.js') : racine.Cirque, melange = D.melange, FICHES = {};
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function image(s) { var a = (s || '').split('*'); return a[0] ? { img: a[0], n: +a[1] || 1 } : null; }
  function remplir(t, x, w) { return String(t || '').replace(/\{w\}/g, w || '').replace(/\{M\}/g, maj(x)).replace(/\{\}/g, x); }

  /* ───────────── lire une ligne ───────────── */
  function couper(l) { var s = Array.isArray(l) ? l[0] : l, i = s.lastIndexOf(' #'); return { s: i < 0 ? s : s.slice(0, i), img: i < 0 ? null : image(s.slice(i + 2)), pq: Array.isArray(l) ? l.slice(1) : [] }; }
  // les morceaux d'une phrase à étiqueter : { t } du texte, { t, e } un groupe à toucher (e : son étiquette, '' si aucune), { creux, e } un creux
  function etiquettes(f, l) {
    var c = couper(l), s = c.s, noms = f.noms, m = /^(\S+) ! /.exec(s), out = [], k = 0;
    if (m) { noms = m[1].split('/'); s = s.slice(m[0].length); }
    if (f.groupes) s.split('|').forEach(function (g) {
      var a = /^([A-Z]):(.*)$/.exec(g); if (/^[.,!?;:…]$/.test(g)) { out[out.length - 1].apres = g; return; } out.push(a ? { t: a[2], e: a[1] } : { t: g, e: '' });
    });
    else s.split(/(\[[^\]]*\])/).forEach(function (g, i) {
      var d = out[out.length - 1];
      if (i % 2) { out.push({ creux: true, e: g.slice(1, -1), c: !!(f.colle && d && d.t && !d.espace) }); return; }
      if (!g) return;
      if (f.colle) { if (g.trim()) out.push({ t: g.trim(), c: i > 0 && !/^ /.test(g), espace: / $/.test(g) }); else if (d) d.espace = true; return; }
      if (!f.partout) { if (g.trim()) out.push({ t: g.trim() }); return; }
      g.split(' ').forEach(function (w, j) { if (j && w && out.length && !out[out.length - 1].creux) out.push({ creux: true, e: '' }); if (w) out.push({ t: w }); });
    });
    out.forEach(function (x) { if (x.e) x.pq = c.pq[k++]; });
    // dans un mot à trous, {} est le mot entier : « bateau » pour « un bat[eau] »
    if (f.colle) out.forEach(function (x, i) {
      if (!x.creux) return; var w = x.e, j, p;
      for (j = i; j > 0 && out[j].c; j--) { p = out[j - 1].creux ? out[j - 1].e : out[j - 1].t; w = p.split(/[ ’]/).pop() + w; if (/[ ’]/.test(p)) break; }
      for (j = i + 1; j < out.length && out[j].c; j++) { p = out[j].creux ? out[j].e : out[j].t; w += p.split(' ')[0]; if (/ /.test(p)) break; }
      x.mot = w.replace(/[.,!?:;”“]/g, '').trim();
    });
    return { morceaux: out, noms: noms, img: c.img };
  }
  function roues(l) {
    var c = couper(l), k = 0, a = c.s.split(' => ');
    return { avant: a[1] ? a[0] : '', img: c.img, morceaux: a[a.length - 1].split(/(\{[^}]*\})/).map(function (g, i) {
      if (i % 2 === 0) return { t: g };
      var o = g.slice(1, -1).split('/'), b = o.findIndex(function (x) { return /\*$/.test(x); }); o = o.map(function (x) { return x.replace(/\*$/, ''); });
      return { o: o, bonne: b, pq: c.pq[k] || c.pq[c.pq.length - 1], k: k++ };
    }).filter(function (x) { return x.o || x.t; }) };
  }
  function phraseRoues(r) { return r.morceaux.map(function (x) { return x.o ? x.o[x.bonne] : x.t; }).join(''); }
  // la phrase entière, étiquettes posées : une espace entre les morceaux, sauf devant un point ou une virgule, après une apostrophe ou un signe ouvrant
  function phraseEtiq(f, e) {
    var s = '', grand = false;
    e.morceaux.forEach(function (x) {
      var t = x.creux ? x.e : x.t; if (!t) return; if (grand && !x.creux) { t = maj(t); grand = false; } if (f.capitales && x.e) t = maj(t);
      var colle = !s || x.c || (x.creux && f.serre) || /^[.,)”;]/.test(t) || /^[:!?]/.test(t) && f.anglais || /(’|“|\()$/.test(s) && /[“(]$|n’$/.test(s);
      s += (colle ? '' : ' ') + t + (x.apres || ''); if (x.creux && f.majuscule && x.e === '.') grand = true;
    });
    return s;
  }

  /* ───────────── les questions ───────────── */
  var Q = {
    ranger: function (it) {
      var f = FICHES[it.f];
      var cartes = it.l.map(function (x) {
        var c = f.cartes[x[0]][x[1]], t = Array.isArray(c) ? c[0] : c, w = Array.isArray(c) ? c[1] : '', im = f.images ? image(t) : null, nom = im ? (f.nom ? f.nom(im.img, im.n) : im.img) : t.replace(/\*/g, '');
        return { t: im ? (f.sansNom ? '' : nom) : t, img: im && im.img, n: im ? im.n : 1, b: x[0], nom: nom, dire: f.dicter ? f.dicter(im.img, f.boites[x[0]]) : nom, aide: remplir(f.boites[x[0]].pq, nom, w) };
      });
      return { consigne: f.consigne, dire: f.dire, boites: f.boites, cartes: cartes, scene: f.scene, options: f.boites, bonne: -1, permis: cartes.length > 4 ? 1 : 0, bilan: f.bilan || D.T('Tout est à sa place !', 'Everything is in its place!') };
    },
    etiq: function (it) {
      var f = FICHES[it.f], e = etiquettes(f, f.lignes[it.i]), vus = {}, noms = [], attendues = 0;
      e.noms && Object.keys(e.noms).forEach(function (k) { var n = e.noms[k]; if (!vus[n]) { vus[n] = 1; noms.push(n); } });
      var ph = f.bilan ? f.bilan(e) : phraseEtiq(f, e);
      e.morceaux.forEach(function (x) {
        if (x.e === undefined) return;
        if (x.e) { attendues++; x.nom = Array.isArray(e.noms) ? x.e : e.noms[x.e]; }
        x.aide = x.e ? remplir(x.pq || f.pq[x.e], x.t || x.mot || '', verbeDe(e)) : remplir(f.piege, x.t || '');
      });
      return { consigne: f.consigne, dire: f.dire, morceaux: e.morceaux, noms: noms, img: e.img, guide: e.morceaux.every(function (x) { return x.e !== ''; }), serre: f.serre, majuscule: f.majuscule, groupes: f.groupes, gros: f.gros,
        options: noms.length > 1 ? noms : e.morceaux.filter(function (x) { return x.e !== undefined; }), bonne: -1, attendues: attendues, permis: attendues > 4 ? 1 : 0, bilan: ph };
    },
    roues: function (it, rng) {
      var f = FICHES[it.f], r = roues(f.lignes[it.i]), tot = 1;
      r.morceaux.forEach(function (x) { if (x.o) { var bon = x.o[x.bonne]; x.o = melange(x.o, rng); x.bonne = x.o.indexOf(bon); x.ici = Math.floor(rng() * x.o.length); x.aide = x.pq || remplir(f.pq, bon); tot *= x.o.length; } });
      var rs = r.morceaux.filter(function (x) { return x.o; }); if (rs.every(function (x) { return x.ici === x.bonne; })) rs[0].ici = (rs[0].ici + 1) % rs[0].o.length;
      return { consigne: f.consigne, dire: f.dire, morceaux: r.morceaux, avant: r.avant, img: r.img, options: { length: tot }, bonne: -1, permis: 0, bilan: phraseRoues(r) };
    },
    ordre: function (it, rng) {
      var f = FICHES[it.f], c = couper(f.lignes[it.i]), mots = c.s.split(' '), m = mots, n = 0;
      while (n++ < 9 && m.join(' ') === c.s) m = melange(mots, rng);
      return { consigne: f.consigne, dire: f.dire, mots: m, justes: [c.s].concat(c.pq), img: c.img, options: { length: 6 }, bonne: -1, permis: 0, bilan: f.bilan ? f.bilan(mots) : c.s };
    },
    // trois images, une seule convient : tout est dit
    trio: function (it, rng) {
      var f = FICHES[it.f], x = f.trio(f.lignes[it.i], rng), o = melange([x.bon].concat(x.autres), rng), n = f.nom;
      return { forme: 'choix', style: 'images', consigne: x.consigne, dire: x.dire + ' ' + o.map(function (i) { return n(i); }).join(', ') + D.T(' ?', '?'), support: x.support, options: o.map(function (i) { return { img: i, t: n(i) }; }), bonne: o.indexOf(x.bon), aide: x.aide, bilan: x.bilan };
    }
  };
  function verbeDe(e) { var v = e.morceaux.filter(function (x) { return x.e === 'V'; })[0]; return v ? v.t : ''; }
  Object.keys(Q).forEach(function (k) { D.Q[k] = function (it, rng) { var q = Q[k](it, rng || Math.random); q.forme = q.forme || k; return q; }; });

  /* ───────────── les fiches ───────────── */
  // des cartes de chaque malle, sans jamais reprendre la même tant qu'il en reste
  function tirerCartes(f, rng, n) {
    var nb = f.boites.length, piles = f.cartes.map(function () { return []; }), out = [], q, k, b, l, ordre;
    function une(b) { if (!piles[b].length) piles[b] = melange(f.cartes[b].map(function (_, i) { return i; }), rng); return piles[b].pop(); }
    for (q = 0; q < n; q++) {
      l = []; ordre = melange(f.boites.map(function (_, i) { return i; }), rng);
      for (k = 0; k < f.parTour; k++) { b = k < nb ? ordre[k] : Math.floor(rng() * nb); var c = [b, une(b)], g = 0; while (g++ < 40 && l.some(function (x) { return String(f.cartes[x[0]][x[1]]) === String(f.cartes[c[0]][c[1]]); })) { if (k >= nb) b = Math.floor(rng() * nb); c = [b, une(b)]; } l.push(c); }
      out.push({ k: 'ranger', f: f.cle, l: melange(l, rng), c: 'r' });
    }
    return out;
  }
  // geste, série, identifiant (jamais changé : il est gardé), titre, sous-titre, image de l'affiche, le contenu, ce qu'on retient
  function fiche(geste, serie, id, titre, sous, icone, f, retenir) {
    f.cle = serie + '-' + id; FICHES[f.cle] = f; f.geste = geste;
    var m = D.mission(serie, id, titre, sous, icone, null, retenir); m.serie = serie; m.fiche = f;
    if (geste === 'ranger') {
      f.parTour = f.parTour || 6;
      m.base = function () { var l = [], out = []; f.cartes.forEach(function (c, b) { c.forEach(function (_, i) { l.push([b, i]); }); }); for (var i = 0; i < l.length; i += f.parTour) out.push({ k: 'ranger', f: f.cle, l: l.slice(i, i + f.parTour), c: 'r' }); return out; };
      m.tirage = function (rng, n) { return tirerCartes(f, rng, n); };
      m.regle = f.regle || { objectif: 3, total: 4, lot: 4 };
    } else {
      m.base = function () { return f.lignes.map(function (_, i) { return { k: geste, f: f.cle, i: i, c: f.cat ? f.cat(f.lignes[i]) : '' }; }); };
      m.tirage = function (rng, n) { return D.equilibre(m.base(), n, rng); };
      m.regle = f.regle || (geste === 'trio' ? D.REGLES[4] : { objectif: 4, total: 5, lot: 5 });
    }
    return m;
  }
  D.T = function (fr) { return fr; };
  D.fiche = fiche; D.FICHES = FICHES; D.lireEtiquettes = etiquettes; D.lireRoues = roues; D.couper = couper;
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
