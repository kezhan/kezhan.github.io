// Les pages gravées d'une chanson, rangées serrées dans son fichier : un <script class="gravures" type="text/plain"> en base64
// (gzip), écrit par outils/graver.py. Ici on les déplie à la même place, au caractère près, avant que partitions.js les lise.
// Tout est fait ici, sans l'aide du navigateur : les tablettes anciennes ne savent pas décompresser, et la suite attend les pages.
(function () {
  'use strict';
  var L0 = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258], LX = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0];
  var D0 = [1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577];
  var ORDRE = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15];

  // un fichier gzip simple (RFC 1951 et 1952), sans nom ni commentaire
  function gonfle(b) {
    var p = 10, n = 0, nb = 0, q = 0, f = b.length - 4, out = new Uint8Array((b[f] | b[f + 1] << 8 | b[f + 2] << 16 | b[f + 3] << 24) >>> 0);
    function bits(k) { while (nb < k) { n |= b[p++] << nb; nb += 8; } var v = n & (1 << k) - 1; n >>>= k; nb -= k; return v; }
    function table(l) {   // un code de Huffman : combien de codes par longueur, et leurs symboles dans l'ordre
      var c = new Uint16Array(16), s = new Uint16Array(l.length), d = new Uint16Array(16), i;
      for (i = 0; i < l.length; i++) c[l[i]]++;
      c[0] = 0;
      for (i = 1; i < 16; i++) d[i] = d[i - 1] + c[i - 1];
      for (i = 0; i < l.length; i++) if (l[i]) s[d[l[i]]++] = i;
      return { c: c, s: s };
    }
    function lis(t) {
      for (var code = 0, premier = 0, i = 0, k = 1; k < 16; k++) { code |= bits(1); var c = t.c[k]; if (code - c < premier) return t.s[i + code - premier]; i += c; premier = premier + c << 1; code <<= 1; }
      throw new Error('partition abîmée');
    }
    for (var dernier = 0; !dernier;) {
      dernier = bits(1);
      var genre = bits(2), tl, td, i, l, s, k, x, d, e;
      if (genre === 0) { n = nb = 0; l = b[p] | b[p + 1] << 8; p += 4; out.set(b.subarray(p, p + l), q); q += l; p += l; continue; }
      if (genre === 3) throw new Error('partition abîmée');
      l = [];
      if (genre === 1) { for (i = 0; i < 288; i++) l.push(i < 144 ? 8 : i < 256 ? 9 : i < 280 ? 7 : 8); tl = table(l); for (l = [], i = 0; i < 30; i++) l.push(5); td = table(l); }
      else {
        var nl = bits(5) + 257, nd = bits(5) + 1, nc = bits(4) + 4, v = [];
        for (i = 0; i < 19; i++) l.push(0);
        for (i = 0; i < nc; i++) l[ORDRE[i]] = bits(3);
        var tc = table(l);
        while (v.length < nl + nd) { s = lis(tc); if (s < 16) v.push(s); else { x = s === 16 ? v[v.length - 1] : 0; for (k = s === 16 ? 3 + bits(2) : s === 17 ? 3 + bits(3) : 11 + bits(7); k; k--) v.push(x); } }
        tl = table(v.slice(0, nl)); td = table(v.slice(nl));
      }
      for (;;) {
        s = lis(tl);
        if (s < 256) { out[q++] = s; continue; }
        if (s === 256) break;
        s -= 257; l = L0[s] + bits(LX[s]); d = lis(td); e = D0[d] + bits(d < 4 ? 0 : (d >> 1) - 1);
        for (; l; l--, q++) out[q] = out[q - e];
      }
    }
    return out;
  }

  var ici = document.currentScript, sac = ici.previousElementSibling, brut = atob(sac.textContent), b = new Uint8Array(brut.length);
  for (var i = 0; i < brut.length; i++) b[i] = brut.charCodeAt(i);
  sac.insertAdjacentHTML('beforebegin', new TextDecoder().decode(gonfle(b)));
  sac.remove(); ici.remove();
})();
