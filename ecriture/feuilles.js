/* Les feuilles de papier photographiées : ce que l'enfant écrit pour de vrai (jeu-ecriture/feuille.html), et ce qu'il dessine (jeu-dessin/papier.html).
 *   Feuilles.ecrits(qui) / dessins(qui)   ses feuilles, les plus récentes d'abord (promesse) ; qui : le numéro du joueur, ou 'seul'
 *   Feuilles.range(f), ote(sorte, id)     garder, enlever ; sorte 'ecrit' ou 'dessin'
 *   Feuilles.pente(im)                    la pente de la ligne écrite (0,1 = monte de 10 cm sur un mètre), ou null quand on ne sait pas
 *   Feuilles.cadreEncre(im)               ce que l'encre occupe sur la feuille blanchie
 *   Feuilles.zip(fichiers)                une archive .zip : [{ nom, octets }] ; Feuilles.paquet(liste, nom) la remplit avec les photos et leur description
 * Tout reste dans la base du navigateur : rien n'est envoyé. Un parent peut tout enregistrer ou partager lui-même (joueurs/parents.html). */
(function (g) {
  'use strict';
  var BASES = { ecrit: ['ecriture-papier', 'feuilles'], dessin: ['dessins-papier', 'dessins'] };
  function base(sorte, mode, f) {
    return new Promise(function (oui, non) {
      var B = BASES[sorte], r; try { r = g.indexedDB.open(B[0], 1); } catch (e) { non(e); return; }
      r.onupgradeneeded = function () { r.result.createObjectStore(B[1], { keyPath: 'id' }).createIndex('qui', 'qui'); }; r.onerror = function () { non(r.error); };
      r.onsuccess = function () { var b = r.result, t = b.transaction(B[1], mode), q = f(t.objectStore(B[1])); t.oncomplete = function () { b.close(); oui(q && q.result); }; t.onerror = t.onabort = function () { b.close(); non(t.error); }; };
    });
  }
  function liste(sorte, qui) { return base(sorte, 'readonly', function (s) { return s.index('qui').getAll(qui); }).then(function (l) { return l.sort(function (a, b) { return b.id - a.id; }); }); }

  /* ---------- ce que l'on peut mesurer sans se tromper ---------- */
  // l'encre, sans les lignes imprimées du cahier : une ligne imprimée traverse la feuille d'un bord à l'autre
  function encre(im) {
    var w = im.w, h = im.h, d = im.d, e = new Uint8Array(w * h), bx = Math.round(w * 0.03), by = Math.round(h * 0.03), x, y, i, a, n;
    for (y = by; y < h - by; y++) for (x = bx; x < w - bx; x++) { i = 4 * (y * w + x); if (d[i] + d[i + 1] + d[i + 2] < 420) e[y * w + x] = 1; }
    for (y = by; y < h - by; y++) for (x = bx; x < w - bx; x++) if (e[y * w + x]) { a = x; n = 0; while (x < w - bx && n < 4) { n = e[y * w + x] ? 0 : n + 1; x++; } if (x - a > w * 0.3) for (i = a; i < x; i++) e[y * w + i] = 0; }
    return e;
  }
  function cadreEncre(im, e) {
    e = e || encre(im); var w = im.w, h = im.h, L = new Uint32Array(h), C = new Uint32Array(w), n = 0, x, y; for (y = 0; y < h; y++) for (x = 0; x < w; x++) if (e[y * w + x]) { L[y]++; C[x]++; n++; }
    if (n < w * h * 0.0004) return null; function bout(t, sens) { var s = 0, i = sens > 0 ? 0 : t.length - 1; for (; i >= 0 && i < t.length; i += sens) { s += t[i]; if (s > n * 0.003) return i; } return 0; }
    return { x0: bout(C, 1), x1: bout(C, -1), y0: bout(L, 1), y1: bout(L, -1), n: n };
  }
  function milieu(l) { l.sort(function (a, b) { return a - b; }); return l[l.length >> 1]; }
  // le bas des lettres, colonne par colonne ; la droite du milieu (Theil-Sen) ne se laisse pas tirer par les jambes des g et des p. Seulement s'il n'y a qu'une ligne.
  function pente(im) {
    var e = encre(im), b = cadreEncre(im, e), w = im.w, x, y, i, j, l = [], p = [], pas; if (!b || b.x1 - b.x0 < w * 0.25) return null; pas = Math.max(3, Math.round((b.x1 - b.x0) / 70));
    for (x = b.x0; x + pas <= b.x1; x += pas) { var bas = -1; for (y = b.y1; y >= b.y0 && bas < 0; y--) { var n = 0; for (i = 0; i < pas; i++) n += e[y * w + x + i]; if (n > 1) bas = y; } if (bas >= 0) l.push([x + pas / 2, bas]); }
    if (l.length < 24) return null;
    function droite(q) { var i, j, p = [], m; for (i = 0; i < q.length; i++) for (j = i + 1; j < q.length; j++) if (q[j][0] - q[i][0] > (b.x1 - b.x0) / 4) p.push((q[i][1] - q[j][1]) / (q[j][0] - q[i][0])); m = p.length ? milieu(p) : 0; return m; }
    var m = droite(l), haut = b.y1 - b.y0 - Math.abs(m) * (b.x1 - b.x0), N = 8, k; if (haut > (b.x1 - b.x0) * 0.6) return null;
    // on ne parle que si l'on est sûr : en cachant un morceau du mot, puis un autre, la pente doit rester la même
    var M = []; for (k = 0; k < N; k++) M.push(droite(l.filter(function (q) { return Math.floor((q[0] - b.x0) * N / (b.x1 - b.x0 + 1)) !== k; })));
    if (Math.max.apply(null, M) - Math.min.apply(null, M) > 0.05) return null;
    // et la plupart des lettres doivent toucher cette ligne
    var bas = l.map(function (q) { return q[1] + m * q[0]; }), c = milieu(bas.slice()), pose = bas.filter(function (z) { return Math.abs(z - c) < Math.max(4, haut * 0.07); }).length; return pose < l.length * 0.55 ? null : m;
  }

  /* ---------- tout emporter ---------- */
  var T = null; function crc(o) { var c, i, k; if (!T) { T = new Uint32Array(256); for (i = 0; i < 256; i++) { c = i; for (k = 0; k < 8; k++) c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1; T[i] = c; } } c = 0xffffffff; for (i = 0; i < o.length; i++) c = T[(c ^ o[i]) & 255] ^ (c >>> 8); return (c ^ 0xffffffff) >>> 0; }
  function zip(L) {      // sans compression : les photos sont déjà comprimées
    var out = [], fin = [], pos = 0, enc = new TextEncoder(), D = new Date(), heure = D.getHours() << 11 | D.getMinutes() << 5 | D.getSeconds() >> 1, jour = (D.getFullYear() - 1980) << 9 | (D.getMonth() + 1) << 5 | D.getDate();
    function bloc(l) { var o = new Uint8Array(l.reduce(function (s, x) { return s + x[0]; }, 0)), v = new DataView(o.buffer), p = 0; l.forEach(function (x) { if (x[0] === 2) v.setUint16(p, x[1], true); else v.setUint32(p, x[1], true); p += x[0]; }); return o; }
    L.forEach(function (f) {
      var n = enc.encode(f.nom), t = [[2, 20], [2, 0x800], [2, 0], [2, heure], [2, jour], [4, crc(f.octets)], [4, f.octets.length], [4, f.octets.length], [2, n.length], [2, 0]];
      out.push(bloc([[4, 0x04034b50]].concat(t)), n, f.octets); fin.push(bloc([[4, 0x02014b50], [2, 20]].concat(t, [[2, 0], [2, 0], [2, 0], [4, 0], [4, pos]])), n); pos += 30 + n.length + f.octets.length;
    });
    var long = fin.reduce(function (s, x) { return s + x.length; }, 0); return new Blob(out.concat(fin, [bloc([[4, 0x06054b50], [2, 0], [2, 0], [2, L.length], [2, L.length], [4, long], [4, pos], [2, 0]])]), { type: 'application/zip' });
  }
  function octets(url) { var b = atob(url.split(',')[1] || ''), o = new Uint8Array(b.length), i; for (i = 0; i < b.length; i++) o[i] = b.charCodeAt(i); return o; }
  function nomDe(f) { var d = new Date(f.d), z = function (n) { return ('0' + n).slice(-2); }; return d.getFullYear() + '-' + z(d.getMonth() + 1) + '-' + z(d.getDate()) + '-' + z(d.getHours()) + 'h' + z(d.getMinutes()) + '-' + String(f.m || f.nom || 'feuille').replace(/[\\\/:*?"<>|\s.]+/g, '-').replace(/^-+|-+$/g, '').slice(0, 40) + '-' + String(f.id).slice(-4); }
  function image(f, quoi) { return new File([octets(f[quoi || 'net'])], nomDe(f) + '.jpg', { type: 'image/jpeg' }); }
  function paquet(l, qui) {
    var F = [], D = l.map(function (f) { var n = nomDe(f); ['net', 'brut'].forEach(function (k) { if (f[k]) F.push({ nom: n + (k === 'net' ? '-feuille-blanchie.jpg' : '-photo.jpg'), octets: octets(f[k]) }); }); return { fichier: n, date: new Date(f.d).toISOString(), sorte: f.m ? 'écriture' : 'dessin', modele: f.m || f.nom, langue: f.l || undefined, outil: f.o || undefined, pente: f.pente === undefined ? undefined : f.pente, relu: f.soi, notes: f.notes, mot_du_parent: f.mot || undefined }; });
    F.unshift({ nom: 'feuilles.json', octets: new TextEncoder().encode(JSON.stringify({ joueur: qui, feuilles: D }, null, 1)) }); return zip(F);
  }
  g.Feuilles = { ecrits: function (q) { return liste('ecrit', q); }, dessins: function (q) { return liste('dessin', q); }, range: function (f) { return base('ecrit', 'readwrite', function (s) { return s.put(f); }); }, note: function (sorte, f) { return base(sorte, 'readwrite', function (s) { return s.put(f); }); }, ote: function (sorte, id) { return base(sorte, 'readwrite', function (s) { return s.delete(id); }); },
    encre: encre, cadreEncre: cadreEncre, pente: pente, zip: zip, paquet: paquet, image: image, nomDe: nomDe };
})(window);
