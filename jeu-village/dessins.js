/* Les dessins du village : Olive la tortue, les habitants, les lieux, les objets. Tout est à nous, en SVG. Chaque scène tient dans 360 × 300 ; le décor continue autour. Rien à télécharger. */
(function (R) {
  'use strict';
  var D = {}, E = D.E = '#2a2350';
  function n(v) { return Math.round(v * 10) / 10; }
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function S(w) { return ' stroke="' + E + '" stroke-width="' + w + '" stroke-linejoin="round" stroke-linecap="round"'; }
  var S3 = D.S3 = S(3), S2 = D.S2 = S(2.2);
  var p = D.p = function (d, f, o) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (o || '') + '/>'; }, t = D.t = function (d, l, c, o) { return '<path d="' + d + '" fill="none" stroke="' + (c || E) + '" stroke-width="' + l + '" stroke-linecap="round" stroke-linejoin="round"' + (o || '') + '/>'; },
    c = D.c = function (x, y, r, f, o) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (o || '') + '/>'; }, e = D.e = function (x, y, a, b, f, o) { return '<ellipse cx="' + n(x) + '" cy="' + n(y) + '" rx="' + n(a) + '" ry="' + n(b) + '" fill="' + f + '"' + (o || '') + '/>'; },
    r = D.r = function (x, y, l, h, q, f, o) { return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(Math.max(0, h)) + '" rx="' + q + '" fill="' + f + '"' + (o || '') + '/>'; }, x = D.x = function (a, b, s, m, o) { return '<text x="' + n(a) + '" y="' + n(b) + '" font-size="' + s + '" text-anchor="middle"' + (o || ' fill="' + E + '"') + '>' + insec(m) + '</text>'; };
  D.n = n; D.insec = insec;
  D.svg = function (b, s, k) { return '<svg viewBox="' + b + '" class="' + (k || '') + '" aria-hidden="true" focusable="false">' + s + '</svg>'; };
  var a = D.a = function (X, Y, s, k, rot) { return '<g transform="translate(' + n(X) + ' ' + n(Y) + ')' + (rot ? ' rotate(' + n(rot) + ')' : '') + (k && k !== 1 ? ' scale(' + k + ')' : '') + '">' + s + '</g>'; };
  // une partie qui se touche ; une pièce que l'on prend (posée en X, Y) ; un endroit où la poser
  D.g = function (id, nom, s, o) { return '<g data-g="' + id + '" role="button" tabindex="0" aria-label="' + insec(nom) + '"' + (o || '') + '>' + s + '</g>'; };
  D.piece = function (id, nom, X, Y, s, l, h) { l = l || 48; h = h || 48; return '<g data-p="' + id + '" data-x="' + n(X) + '" data-y="' + n(Y) + '" transform="translate(' + n(X) + ' ' + n(Y) + ')" role="button" tabindex="0" aria-label="' + insec(nom) + '"><rect class="prise" x="' + -l / 2 + '" y="' + -h / 2 + '" width="' + l + '" height="' + h + '" rx="12" fill="#fff" fill-opacity="0"/>' + s + '</g>'; };
  D.zone = function (id, nom, X, Y, l, h, s) { return '<g data-z="' + id + '" role="button" tabindex="0" aria-label="' + insec(nom) + '">' + (s || '') + '<rect class="cible" x="' + n(X) + '" y="' + n(Y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="12" fill="#fff" fill-opacity="0"/></g>'; };
  D.couper = function (m, max) { var l = [''], i; m.split(' ').forEach(function (w) { i = l.length - 1; if (/^[?!:;»]/.test(w) || !l[i]) l[i] += (l[i] ? ' ' : '') + w; else if ((l[i] + ' ' + w).length > max) l.push(w); else l[i] += ' ' + w; }); return l; };
  D.ecrit = function (X, Y, s, m, max, o) {      // une autre langue : la phrase se traduit entière, avant d'être coupée en lignes (le guetteur ne connaît pas les morceaux)
    var L = typeof window !== 'undefined' && window.Langues; if (L && L.active) { m = L.t(m); o = (o || ' fill="' + E + '"') + ' translate="no"'; } var l = D.couper(m, max); return l.map(function (q, i) { return x(X, Y + s * 0.36 + (i - (l.length - 1) / 2) * s * 1.08, s, q, o); }).join(''); };
  D.defs = function () {
    function lin(id, u, v, h) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="' + (h ? 1 : 0) + '" y2="' + (h ? 0 : 1) + '"><stop offset="0" stop-color="' + u + '"/><stop offset="1" stop-color="' + v + '"/></linearGradient>'; }
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' + lin('vCiel', '#8fd3f4', '#fdf1d2') + lin('vSoir', '#1d2157', '#6b5aa8') + lin('vPre', '#a8dc78', '#6fb65a') + lin('vPre2', '#8ccb68', '#5aa356') + lin('vLoin', '#bfe3c0', '#9bd09a') + lin('vEau', '#6fc7ea', '#3b93cf') + lin('vBois', '#d49a5c', '#a96a35') + lin('vPierre', '#fbf3e2', '#e6d5b6') + lin('vToit', '#f07f5a', '#d2553f') + lin('vToitB', '#6d8fd6', '#4864b0') + lin('vPapier', '#fffdf5', '#fcecc8') + lin('vOr', '#ffe28a', '#eea62a') + lin('vEcaille', '#8fc06a', '#4f8a4d') + lin('vMur', '#fff4dc', '#f8dfae') + lin('vSol', '#e6b981', '#c98f55') + lin('vRideau', '#6f63c9', '#4a3f9c', 1)
      + '<radialGradient id="vHalo"><stop offset="0" stop-color="#ffe69a" stop-opacity=".9"/><stop offset="1" stop-color="#ffe69a" stop-opacity="0"/></radialGradient></defs></svg>';
  };

  /* ---------- Olive, la tortue maire ---------- */
  D.olive = function (h) {
    var b = h === 'bravo', q = h === 'cherche';
    function oeil(X) { return b ? t('M' + (X - 6) + '-37q6-9 12 0', 3.4) : e(X, -38, 6, 7.5, '#fff', S2) + c(X + (q ? 2 : 0.5), -37 + (q ? -2 : 0), 3.8, E) + c(X + (q ? 3.4 : 2), -39 + (q ? -2 : 0), 1.4, '#fff'); }
    return D.svg('-72 -84 144 156', e(0, 66, 46, 5, 'rgba(30,20,60,.2)') + e(-22, 60, 15, 8, '#7fb35c', S2) + e(22, 60, 15, 8, '#7fb35c', S2)
      + p('M-46 20C-48-16-26-26 0-26S48-16 46 20C44 48 26 60 0 60S-44 48-46 20Z', 'url(#vEcaille)', S3) + p('M-30 18C-30-8-18-14 0-14S30-8 30 18C30 42 18 52 0 52S-30 42-30 18Z', '#f4e6b4', S2) + t('M-28 12H28M-28 28H28M0-13V51', 2, '#dcc684')
      // l'écharpe de maire
      + '<g>' + p('M-37-10L-27-18L34 32L27 43Z', '#2f57b8', S2) + p('M-34-13L-30-16L32 36L29 40Z', '#fff') + p('M-29-17L-23-20L36 27L32 34Z', '#e0463f') + t('M-27-19L35 29', 2.2) + '</g>'
      + (b ? t('M-42 8Q-62-6-58-26M42 8Q62-6 58-26', 13, E) + t('M-42 8Q-62-6-58-26M42 8Q62-6 58-26', 8.6, '#8dc268') : t('M-42 10Q-58 18-54 34M42 10Q58 ' + (q ? '-2 40-14' : '18 54 34'), 13, E) + t('M-42 10Q-58 18-54 34M42 10Q58 ' + (q ? '-2 40-14' : '18 54 34'), 8.6, '#8dc268'))
      + p('M-26-36C-28-66 28-66 26-36C26-16 14-8 0-8S-26-16-26-36Z', '#9ccf74', S3) + e(-15, -24, 5.5, 3.6, '#f29a8b', ' opacity=".75"') + e(15, -24, 5.5, 3.6, '#f29a8b', ' opacity=".75"') + oeil(-10) + oeil(10) + (b ? p('M-9-25Q0-10 9-25Z', '#a5313e', S2) : t(q ? 'M-5-20q5-4 10 0' : 'M-7-23q7 7 14 0', 3))
      + p('M-19-58C-22-80 22-80 19-58Q0-65-19-58Z', '#f6d58a', S2) + p('M-31-54Q0-70 31-54Q24-48 0-55Q-24-48-31-54Z', '#f6d58a', S2) + t('M-19-60Q0-67 19-60', 4.4, '#e0463f'), 'olive');
  };

  /* ---------- les habitants : pieds en (0, 0), une centaine de haut ---------- */
  var B = D.BETES = {
    souris: { nom: 'la souris', c: '#b4b7cf', f: '#8d90b0', v: '#eeedf6', t: 0.74, hab: '#e8607a' }, lapin: { nom: 'le lapin', c: '#f4e3c8', f: '#d8bd94', v: '#fffaf0', t: 0.92, hab: '#4a8fd6' }, ours: { nom: 'l’ours', c: '#b0764a', f: '#85532f', v: '#ecc79b', t: 1.2, hab: '#3fa38c' }, canard: { nom: 'le canard', c: '#ffd34f', f: '#e5a92a', v: '#fff0b8', t: 0.84, hab: '#d8597f' },
    renard: { nom: 'le renard', c: '#f0863f', f: '#c65f22', v: '#fff3e2', t: 0.98, hab: '#7657c4' }, chat: { nom: 'le chat', c: '#8f86c4', f: '#6a61a0', v: '#e6e1f7', t: 0.92, hab: '#f2a93b' }, grenouille: { nom: 'la grenouille', c: '#7fc95f', f: '#549a3d', v: '#e2f5c8', t: 0.8, hab: '#e8684a' }, loup: { nom: 'le loup', c: '#7a84a3', f: '#565f7e', v: '#dfe4ef', t: 1.12, hab: '#c2483d' }, poule: { nom: 'la poule', c: '#fff1dc', f: '#e2c79e', v: '#ffffff', t: 0.86, hab: '#2b8f86' }
  };
  D.nom = function (k) { return B[k].nom; };
  D.bete = function (k, h, o) {
    var q = B[k], C = q.c, F = q.f, V = q.v, s = '', bec = k === 'canard' || k === 'poule', haut = h === 'bravo'; o = o || {};
    function bras(g) { var d = haut ? 'M' + g * 19 + '-34Q' + g * 34 + '-44 ' + g * 32 + '-60' : 'M' + g * 19 + '-34Q' + g * 31 + '-26 ' + g * 26 + '-14'; return t(d, 13, E) + t(d, 8.4, C); }
    s += e(0, 0, 25, 4, 'rgba(30,20,60,.18)');
    if (k === 'renard' || k === 'loup' || k === 'chat') s += p('M16-10C40-6 46-26 36-42C34-30 26-24 16-24Z', C, S2) + (k === 'renard' ? p('M36-42C43-33 42-24 38-19Q32-24 32-33Z', V) : '');
    if (k === 'souris') s += t('M16-8Q40-2 40-24', 3.4, F);
    s += e(-10, -2, 9, 5, bec ? '#f08a2c' : F, S2) + e(10, -2, 9, 5, bec ? '#f08a2c' : F, S2) + bras(-1) + bras(1)
      + p('M-21-20C-22-42-12-50 0-50S22-42 21-20C20-6 10-3 0-3S-20-6-21-20Z', C, S3) + p('M-20.500-24C-21-42-12-48 0-48S21-42 20.500-24Q0-17-20.500-24Z', o.hab || q.hab) + t('M-20-24Q0-17 20-24', 2.2) + e(0, -12, 10, 7, V);
    // les oreilles, derrière la tête
    if (k === 'souris') s += c(-21, -88, 13, C, S3) + c(21, -88, 13, C, S3) + c(-21, -88, 7, '#f3b6c0') + c(21, -88, 7, '#f3b6c0');
    if (k === 'lapin') s += [-1, 1].map(function (g) { return a(g * 10, -88, e(0, -20, 7.500, 23, C, S3) + e(0, -18, 3.400, 15, '#f7bfc0'), 1, g * 9); }).join('');
    if (k === 'ours') s += c(-20, -89, 10, C, S3) + c(20, -89, 10, C, S3) + c(-20, -88, 5, V) + c(20, -88, 5, V);
    if (k === 'renard' || k === 'loup' || k === 'chat') s += p('M-25-74L-24-107L-3-91ZM25-74L24-107L3-91Z', C, S3) + p('M-20-82L-20-98L-9-89ZM20-82L20-98L9-89Z', k === 'chat' ? '#f3b6c0' : F);
    if (k === 'poule') s += p('M-10-90C-16-106-4-108-3-98C-2-112 10-110 7-98C14-106 18-96 10-88Z', '#e0463f', S2);
    if (k === 'canard') s += t('M0-92Q-4-104 6-106M0-92Q8-100 13-99', 4, F);
    s += p('M-28-68C-29-90-14-96 0-96S29-90 28-68C27-50 14-45 0-45S-27-50-28-68Z', C, S3);
    if (k === 'renard') s += p('M-26-66C-16-70-6-62 0-56C6-62 16-70 26-66C24-50 12-47 0-47S-24-50-26-66Z', V);
    if (k === 'loup') s += p('M-26-62C-14-66-8-58 0-58S14-66 26-62C22-50 12-47 0-47S-22-50-26-62Z', V);
    if (k === 'ours' || k === 'lapin' || k === 'souris' || k === 'chat') s += e(0, -58, 12, 8.500, V);
    if (k === 'grenouille') s += c(-14, -92, 11, C, S3) + c(14, -92, 11, C, S3) + p('M-22-86H22V-78H-22Z', C);
    var Y = k === 'grenouille' ? -92 : -73, X = k === 'grenouille' ? 14 : 12;
    [-1, 1].forEach(function (g) { s += haut || h === 'content2' ? t('M' + (g * X - 5) + ' ' + (Y + 2) + 'q5-8 10 0', 3) : h === 'dort' ? t('M' + (g * X - 5) + ' ' + Y + 'q5 5 10 0', 3) : (k === 'grenouille' ? c(g * X, Y, 7, '#fff') : '') + e(g * X, Y, h === 'oh' ? 4.600 : 3.700, h === 'oh' ? 5.800 : 5, E) + c(g * X + 1.400, Y - 2, 1.500, '#fff') + (h === 'triste' ? t('M' + (g * X - 6 * g) + ' ' + (Y - 10) + 'l' + g * 9 + ' 4', 2.600) : h === 'ruse' ? t('M' + (g * X - 6 * g) + ' ' + (Y - 5) + 'l' + g * 11 + '-5', 3) : ''); });
    s += e(-19, -62, 4, 2.800, '#f28a86', ' opacity=".6"') + e(19, -62, 4, 2.800, '#f28a86', ' opacity=".6"');
    if (bec) s += p(k === 'canard' ? 'M-12-64Q0-71 12-64Q9-54 0-54T-12-64Z' : 'M-6-67H6L0-56Z', '#f08a2c', S2) + (k === 'canard' ? t('M-9-62Q0-59 9-62', 1.800) : p('M-3-56Q0-48 3-56Z', '#e0463f', S2)) + (h === 'triste' ? t('M-16-55q-1 4 1 6', 2.600, '#5db5e8') : '');
    else { if (k !== 'grenouille') s += e(0, -64, 4, 2.900, k === 'souris' || k === 'lapin' ? '#ee7f92' : E); s += h === 'triste' ? t('M-5-53q5-5 10 0', 2.600) : h === 'oh' ? e(0, -54, 3.400, 4.400, '#8d2c3c', S2) : haut ? p('M-7-58Q0-46 7-58Z', '#a5313e', S2) : k === 'grenouille' ? t('M-12-62Q0-52 12-62', 2.800) : t('M0-61v3M-5-57q2.500 3.500 5 0q2.500 3.500 5 0', 2.200); if (h === 'triste') s += p('M-17-64q-4 7 0 8q4-1 0-8Z', '#5db5e8'); }
    return s;
  };
  D.tete = function (k, h, z) { return a(0, 0, a(0, 72, D.bete(k, h)), z || 0.5); };      // centrée sur le visage
  D.hab = function (k, X, Y, z, h, o) { return a(X, Y, D.bete(k, h, o), z * B[k].t); };

  /* ---------- le décor ---------- */
  D.nuage = function (X, Y, k) { return a(X, Y, p('M-34 8C-48 8-46-10-31-8C-28-24-6-26 0-14C10-24 31-16 27-4C43-6 43 8 31 8Z', '#fff', ' opacity=".9"'), k); };
  D.arbre = function (X, Y, k, f) { return a(X, Y, e(0, 0, 18, 4, 'rgba(30,20,60,.16)') + p('M-5 0L-3-26H3L5 0Z', '#94602f', S2) + p('M0-78C20-78 26-60 22-52C34-44 28-22 10-22H-10C-28-22-34-44-22-52C-26-60-20-78 0-78Z', f || '#5fae57', S2) + p('M-12-62Q-4-72 6-70M-18-42Q-14-50-6-50', 'none', ' stroke="#fff" stroke-opacity=".45" stroke-width="4" stroke-linecap="round"'), k); };
  D.fleurs = function (l) { return l.map(function (q, i) { return c(q[0], q[1], 2.600, ['#fff', '#ffd34d', '#f59ab0'][i % 3]) + c(q[0], q[1], 1, '#e8872a'); }).join(''); };
  D.dehors = function (sol, soir) {
    sol = sol || 190; return r(-700, -560, 1760, 1000, 0, soir ? 'url(#vSoir)' : 'url(#vCiel)') + (soir ? [[20, 30], [70, 12], [130, 38], [205, 16], [262, 40], [330, 18], [-60, 50], [420, 44], [-140, 12], [490, 8], [60, -80], [280, -110], [170, -60]].map(function (q, i) { return c(q[0], q[1], i % 3 ? 1.600 : 2.400, '#fff3c0'); }).join('') + c(306, 46, 20, '#fff1c2') + c(298, 40, 18, '#2b2c69') : c(312, 42, 40, 'url(#vHalo)') + c(312, 42, 20, '#ffd75e') + D.nuage(70, 44, 0.9) + D.nuage(214, 26, 0.7) + D.nuage(-90, 20, 1.200) + D.nuage(450, 80, 1.100) + D.nuage(120, -90, 1.300) + D.nuage(300, -190, 1))
      + p('M-700 ' + (sol - 6) + 'C-400 ' + (sol - 80) + '-200 ' + (sol - 16) + ' 0 ' + (sol - 40) + 'S200 ' + (sol - 58) + ' 360 ' + (sol - 26) + 'S800 ' + (sol - 70) + ' 1060 ' + (sol - 16) + 'V900H-700Z', soir ? '#3d4585' : 'url(#vLoin)') + p('M-700 ' + (sol + 10) + 'C-300 ' + (sol - 26) + '-100 ' + (sol + 10) + ' 120 ' + (sol - 4) + 'S500 ' + (sol - 14) + ' 1060 ' + (sol + 8) + 'V900H-700Z', soir ? '#2f4a6e' : 'url(#vPre)');
  };
  D.dedans = function () { return r(-700, -560, 1760, 800, 0, 'url(#vMur)') + [-7, -6, -5, -4, -3, -2, -1, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13].map(function (i) { return r(i * 48 + 6, -560, 14, 796, 0, '#fff', ' opacity=".28"'); }).join('') + r(-700, 236, 1760, 700, 0, 'url(#vSol)') + r(-700, 230, 1760, 9, 0, '#fff8e8', S2); };
  D.panneau = function (X, Y, l, m, f, k) { return a(X, Y, r(-l / 2, -14, l, 28, 9, f || 'url(#vPapier)', S2) + x(0, 5.500, k || 15, m)); };
  D.pancarte = function (X, Y, l, h, f) { return r(X + l / 2 - 5, Y + h, 10, 30, 2, 'url(#vBois)', S2) + r(X, Y, l, h, 12, f || 'url(#vPapier)', S3); };
  D.fiche = function (l, h, f) { return r(-l / 2 + 2, -h / 2 + 4, l, h, 10, 'rgba(40,25,60,.22)') + r(-l / 2, -h / 2, l, h, 10, f || 'url(#vPapier)', S2); };
  D.coche = function (X, Y, ok, q) { q = q || 11; return c(X, Y, q, ok ? '#2c9a55' : '#d5452f', S2) + (ok ? t('M' + n(X - q * 0.45) + ' ' + n(Y + q * 0.05) + 'l' + n(q * 0.33) + ' ' + n(q * 0.36) + 'l' + n(q * 0.6) + ' ' + n(-q * 0.75), 3, '#fff') : t('M' + n(X - q * 0.38) + ' ' + n(Y - q * 0.38) + 'l' + n(q * 0.76) + ' ' + n(q * 0.76) + 'm0 ' + n(-q * 0.76) + 'l' + n(-q * 0.76) + ' ' + n(q * 0.76), 3, '#fff')); };
  D.drapeau = function (X, Y, k, l) { l = l || ['#2f57b8', '#fff', '#e0463f']; return a(X, Y, t('M0 0V-46', 3.400, '#7d7264') + p('M1-46Q8-49 14-46V-28Q8-31 1-28Z', l[0]) + p('M14-46Q20-43 26-46V-28Q20-25 14-28Z', l[1]) + p('M26-46Q32-49 39-46V-28Q32-31 26-28Z', l[2]) + p('M1-46Q8-49 14-46T26-46T39-46V-28Q32-31 26-28T14-28T1-28Z', 'none', S2), k); };

  /* ---------- les lieux : posés sur (0, 0), 90 de large environ ---------- */
  function fen(X, Y, on, l, h) { l = l || 13; h = h || 16; return r(X, Y, l, h, 3, on === 0 ? '#3c4a7c' : on ? '#ffe07a' : '#a9dcf2', S2) + t('M' + (X + l / 2) + ' ' + Y + 'v' + h, 1.500); }
  D.maison = function (X, Y, k, on, f, tt) { return a(X, Y, e(0, 1, 36, 5, 'rgba(30,20,60,.16)') + r(14, -66, 9, 20, 1, '#c98f6a', S2) + r(-27, -40, 54, 41, 3, f || 'url(#vMur)', S3) + p('M-35-37L0-70L35-37Z', tt || 'url(#vToit)', S3) + fen(-19, -28, on) + p('M4 0V-20Q11-28 18-20V0Z', '#9a6236', S2) + c(14.500, -10, 1.400, '#ffd34d'), k); };
  D.LIEUX = {
    ecole: function () { return e(0, 1, 50, 6, 'rgba(30,20,60,.16)') + r(-44, -40, 88, 41, 3, '#ffe6b8', S3) + p('M-52-37L-38-58H38L52-37Z', 'url(#vToitB)', S3) + r(-14, -74, 28, 36, 3, '#ffe6b8', S3) + p('M-20-72L0-90L20-72Z', 'url(#vToitB)', S3) + c(0, -60, 7, '#fff', S2) + t('M0-64V-60H3', 1.800) + fen(-36, -30) + fen(24, -30) + p('M-10 0V-22Q0-32 10-22V0Z', '#c25a34', S2) + t('M0-26V0', 1.600); },
    phare: function () { return e(0, 1, 30, 6, 'rgba(30,20,60,.16)') + c(0, -80, 40, 'url(#vHalo)') + p('M-18 0L-11-66H11L18 0Z', '#fff', S3) + p('M-16.500-14L-15-30H15L16.500-14ZM-13.200-46L-12-60H12L13.200-46Z', '#e8607a') + p('M-18 0L-11-66H11L18 0Z', 'none', S3) + r(-14, -72, 28, 7, 2, '#5b4a86', S2) + r(-9, -90, 18, 18, 3, '#ffe27a', S2) + p('M-13-89L0-102L13-89Z', '#5b4a86', S2) + p('M-5 0V-11Q0-16 5-11V0Z', '#5b4a86', S2); },
    mairie: function () { return e(0, 1, 52, 6, 'rgba(30,20,60,.16)') + r(-46, -46, 92, 46, 3, 'url(#vPierre)', S3) + p('M-54-44L0-76L54-44Z', 'url(#vPierre)', S3) + c(0, -56, 7.500, '#fff', S2) + t('M0-60V-56L3-54', 1.800) + [-36, -20, 13, 29].map(function (q) { return r(q, -40, 8, 34, 2, '#fff', S2); }).join('') + p('M-9 0V-24Q0-34 9-24V0Z', '#7a5a9c', S2) + r(-50, -5, 100, 7, 2, '#fff8e8', S2) + D.drapeau(0, -74, 0.7); },
    pont: function () { return p('M-60 6C-50-6-30-2-10 4S40 0 60 6V16H-60Z', 'url(#vEau)', S2) + p('M-54 0C-40-30 40-30 54 0H40C28-14-28-14-40 0Z', '#d9b27c', S3) + t('M-48-8V-22M-24-22V-36M0-26V-40M24-22V-36M48-8V-22M-48-22Q0-56 48-22', 3.200, '#8a5a30') + t('M-40 9q8-4 16 0M16 10q8-4 16 0', 2.400, '#e2f5ff') + a(0, -52, D.coffre(1), 0.62); },
    place: function () { return e(0, 2, 48, 10, '#f3dcae', S2) + e(0, -4, 30, 10, '#e6d5b6', S3) + e(0, -6, 24, 7, 'url(#vEau)', S2) + p('M-4-6L-3-30H3L4-6Z', 'url(#vPierre)', S2) + e(0, -31, 14, 5, '#e6d5b6', S2) + t('M0-34Q-3-48-14-46M0-34Q3-48 14-46M0-34V-52', 3, '#7fd0f0') + D.hab('lapin', -40, 6, 0.34, 'bravo') + D.hab('ours', 42, 8, 0.32, 'bravo') + D.hab('souris', -20, 14, 0.34, 'bravo'); }
  };
  D.coffre = function (plein) { return e(0, 2, 34, 5, 'rgba(30,20,60,.18)') + r(-30, -26, 60, 28, 5, 'url(#vBois)', S3) + p('M-30-26C-30-46 30-46 30-26Z', '#b97a40', S3) + (plein ? p('M-22-26C-16-36 16-36 22-26Z', '#ffd34d', S2) : '') + r(-30, -28, 60, 6, 2, '#8a5a30', S2) + r(-6, -26, 12, 13, 3, 'url(#vOr)', S2) + c(0, -20, 2, E); };
  D.piecette = function (k, s) { return a(0, 0, c(0, 1.500, 12, '#b8761a') + c(0, 0, 12, 'url(#vOr)', S2) + c(0, 0, 8, 'none', ' stroke="#c98a1c" stroke-width="1.600"') + (s === undefined ? p('M0-4.500l1.300 3 3.200.3-2.400 2.100.7 3.100L0 2.400-2.800 4l.7-3.100-2.400-2.100 3.200-.3Z', '#b8761a') : x(0, 4.500, 12, s)), k); };

  /* ---------- les petits objets, dans un carré de -22 à 22 ---------- */
  var O = D.O = {
    eau: function () { return p('M-11-16H11L8 17H-8Z', '#e6f7ff', S2) + p('M-10-6Q0-10 10-6L8 17H-8Z', '#62bdea') + p('M-11-16H11L8 17H-8Z', 'none', S2); },
    repas: function () { return e(0, 9, 20, 7, '#fff', S2) + p('M-14 6C-14-8 14-8 14 6Z', '#f0a24a', S2) + t('M-6-10q-3-4 0-8M4-10q-3-4 0-8', 2.400, '#b9a9c9') + c(-5, 1, 2.600, '#e0463f') + c(5, 0, 2.600, '#5fae57'); },
    toit: function () { return a(0, 19, D.maison(0, 0, 0.56)); },
    soin: function () { return r(-18, -9, 36, 25, 5, '#fff', S2) + t('M-7-9V-15H7V-9', 3) + p('M-3.500-4H3.500V1H8.500V8H3.500V13H-3.500V8H-8.500V1H-3.500Z', '#2c9a55'); },
    livre: function () { return p('M0-10C-7-16-16-15-20-12V13C-15 10-7 10 0 15C7 10 15 10 20 13V-12C16-15 7-16 0-10Z', '#fff', S2) + t('M0-10V15M-15-6q6-1 10 1M-15 1q6-1 10 1M15-6q-6-1-10 1M15 1q-6-1-10 1', 1.900, '#7a86c0'); },
    ballon: function () { return c(0, 0, 17, '#fff', S2) + p('M-17 0A17 17 0 0 1-6-16Q-1 0-6 16A17 17 0 0 1-17 0Z', '#e8607a') + p('M17 0A17 17 0 0 0 6-16Q1 0 6 16A17 17 0 0 0 17 0Z', '#4a8fd6') + c(0, 0, 17, 'none', S2); },
    calin: function () { return p('M0 17C-30-2-18-20-8-17Q-2-15 0-9Q2-15 8-17C18-20 30-2 0 17Z', '#ee5f7b', S2) + t('M-11-9q-3 4-1 8', 3, '#ffc2cd'); },
    couronne: function () { return p('M-18 13L-20-10L-9 0L0-15L9 0L20-10L18 13Z', 'url(#vOr)', S2) + c(-20, -11, 3, '#e0463f', S2) + c(0, -16, 3, '#4a8fd6', S2) + c(20, -11, 3, '#e0463f', S2); },
    tele: function () { return r(-21, -14, 42, 27, 4, '#3b3566', S2) + r(-17, -10, 34, 19, 2, '#8fd3f4') + p('M-4-6L7-0.500L-4 5Z', '#fff') + t('M-9 17H9', 4); },
    bonbons: function () { return [[-9, 6, '#e8607a'], [9, 7, '#f2a93b'], [0, -8, '#7657c4']].map(function (q) { return a(q[0], q[1], p('M-7 0L-14-5V5ZM7 0L14-5V5Z', q[2], S2) + c(0, 0, 7.500, q[2], S2) + t('M-3-3q3-2 5 0', 2, '#fff')); }).join(''); },
    nom: function () { return r(-20, -13, 40, 26, 6, '#fff', S2) + r(-20, -13, 40, 9, 5, '#e8607a', S2) + t('M-12 5q3-7 6 0t6 0t6 0t6-2', 2.600); },
    repos: function () { return p('M8-17A18 18 0 1 0 17 8A14 14 0 0 1 8-17Z', '#ffd75e', S2) + x(11, 0, 13, 'z', ' fill="#6a61a0"'); },
    parole: function () { return p('M-19-14H19Q22-14 22-10V6Q22 10 18 10H0L-9 18V10H-18Q-22 10-22 6V-10Q-22-14-19-14Z', '#fff', S2) + c(-9, -2, 2.600, E) + c(0, -2, 2.600, E) + c(9, -2, 2.600, E); },
    abri: function () { return p('M0-19L17-12C17 4 11 13 0 19C-11 13-17 4-17-12Z', '#4a8fd6', S2) + p('M0-19L17-12C17 4 11 13 0 19Z', '#7fb4ea') + p('M0-19L17-12C17 4 11 13 0 19C-11 13-17 4-17-12Z', 'none', S2) + p('M0 8C-10 0-6-8 0-3C6-8 10 0 0 8Z', '#fff'); },
    lampe: function () { return c(0, -3, 24, 'url(#vHalo)') + t('M-6-15Q0-23 6-15', 2.600) + r(-10, -15, 20, 5, 2, '#5b4a86', S2) + r(-9, -10, 18, 20, 4, '#ffe27a', S2) + p('M0-7Q7 1 0 7Q-7 1 0-7Z', '#f08a2c') + r(-11, 10, 22, 6, 2, '#5b4a86', S2); },
    caisse: function () { return r(-20, -12, 40, 24, 2, 'url(#vBois)', S2) + t('M-20-4H20M-20 4H20M-12-12V12M12-12V12', 1.800, '#8a5a30'); },
    sac: function () { return p('M-12 16C-18-4-10-14-6-14H6C10-14 18-4 12 16Q0 20-12 16Z', '#d9b27c', S2) + p('M-7-14Q0-22 7-14Z', '#b98a50', S2) + t('M-8-10H8', 2.600, '#8a5a30'); },
    cache: function () { return p('M-18 16C-22-2-12-4-8-8C-4-16 6-16 9-7C18-6 21 4 17 16Z', '#5fae57', S2) + e(-5, 3, 2.600, 3.600, E) + e(6, 3, 2.600, 3.600, E); },
    parchemin: function () { return p('M-15-16H15V16H-15Z', 'url(#vPapier)', S2) + r(-18, -20, 36, 8, 4, '#f3d9a2', S2) + r(-18, 12, 36, 8, 4, '#f3d9a2', S2) + t('M-9-6H9M-9 0H9M-9 6H3', 2, '#8a7a5c'); },
    piscine: function () { return p('M-20-2H20V14Q0 18-20 14Z', 'url(#vEau)', S2) + t('M-16 5q4-4 8 0t8 0t8 0t8 0', 2.200, '#e2f5ff') + t('M-4-2V-15Q-1-19 3-16M8-2V-15Q11-19 15-16M-4-8H8', 2.800); },
    cine: function () { return r(-19, -6, 38, 22, 3, '#3b3566', S2) + p('M-19-7L16-17L18-10L-17 0Z', '#fff', S2) + p('M-10-9.500L-4-11.500L-4-4L-11-2ZM4-13.500L10-15.500L11-8L5-6Z', '#3b3566') + p('M-4 0L7 6L-4 12Z', '#ffd75e'); },
    note: function () { return t('M-8 12V-13L13-17V8', 4) + p('M-8-13L13-17V-10L-8-6Z', E) + e(-12, 12, 6.500, 5, E) + e(9, 8, 6.500, 5, E); },
    devise: function () { return r(-21, -14, 42, 28, 3, 'url(#vPierre)', S2) + ['#2f57b8', '#9a8fb0', '#e0463f'].map(function (k, i) { return t('M-14 ' + (-7 + i * 7) + 'H14', 3.400, k); }).join(''); },
    marianne: function () { return p('M-14 20C-14 9-6 9-5 4H6C7 9 15 9 15 20Z', '#f4f1fa', S2) + p('M-9-5C-9 6-4 9 1 9S10 5 10-5Z', '#fff', S2) + p('M-9 1C-16-4-14-14-11-17C-7-24 8-22 14-13C17-9 13-6 10-8C6-7-5-7-9-3Z', '#e0463f', S2) + c(-7, -12, 3, '#2f57b8') + c(-7, -12, 1.400, '#fff') + c(-1.500, 0, 1.200, E) + c(5, 0, 1.200, E) + t('M0 5q2 1.500 4 0', 1.500); },
    fete: function () { var s = '', i, g; for (i = 0; i < 10; i++) { g = i * Math.PI / 5; s += t('M' + n(Math.cos(g) * 6) + ' ' + n(Math.sin(g) * 6 - 2) + 'L' + n(Math.cos(g) * 15) + ' ' + n(Math.sin(g) * 15 - 2), 3, ['#2f57b8', '#f2a93b', '#e0463f'][i % 3]) + c(Math.cos(g) * 19, Math.sin(g) * 19 - 2, 2, ['#2f57b8', '#f2a93b', '#e0463f'][i % 3]); } return s; },
    croissant: function () { return p('M-19 11C-22-8-10-15 0-15S22-8 19 11C16 14 12 11 11 7C9 0 5-1 0-1S-9 0-11 7C-12 11-16 14-19 11Z', '#e09a3c', S2) + t('M-8-13L-6-1M8-13L6-1M-17-4L-10 3M17-4L10 3', 2, '#9c5a1c'); },
    valise: function () { return t('M-7-10V-16H7V-10', 3) + r(-19, -10, 38, 25, 4, '#c98a4c', S2) + t('M-10-10V15M10-10V15', 2.600, '#8a5a30'); },
    pot: function () { return ''; },
    foret: function () { return p('M-9 16V8H-19L-9-14L1 8H-7V16Z', '#3f9150', S2) + p('M8 17V9H-1L8-10L18 9H11V17Z', '#5fae57', S2); }
  };
  D.objet = function (k, X, Y, z) { return a(X, Y, O[k](), z); };
  D.bulletin = function (k, z) { return a(0, 0, r(-15, -18, 30, 36, 3, 'url(#vPapier)', S2) + a(0, 0, O[k](), 0.56), z); };
  D.urne = function (nb) { var s = '', i; for (i = 0; i < Math.min(nb, 9); i++) s += a(-24 + (i * 19) % 50, -9 - Math.floor(i / 3) * 11, r(-9, -6, 18, 12, 2, i % 2 ? '#fff' : '#fdeecb', S(1.500)), 1, (i * 47) % 50 - 25); return e(0, 3, 46, 6, 'rgba(30,20,60,.18)') + r(-40, -56, 80, 58, 5, '#dff3fb') + s + r(-40, -56, 80, 58, 5, '#bfe6f7', S3 + ' fill-opacity=".35"') + r(-44, -64, 88, 11, 4, '#4a56a8', S3) + r(-14, -61, 28, 4, 2, '#1f1a44') + t('M-32-46V-20', 4, '#fff', ' opacity=".8"'); };
  R.Dessins = D; if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
