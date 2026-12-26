// La poste des petits facteurs : les dessins. Tout est tracé ici, en SVG, dans un carré de 100 sur 100.
// Aucune image, aucun logo : la poste de Plume n'existe que dans ce jeu.
(function (racine) {
  'use strict';
  var E = '#2c3a5e';                                    // l'encre des contours
  var S = ' stroke="' + E + '" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round"';
  var F = ' fill="none"' + S;
  var C = { rouge: '#ea5b52', bleu: '#4a9fe0', vert: '#5fbf7a', jaune: '#ffc94d', violet: '#a07bd6', orange: '#f5923e', rose: '#f48fb1', kraft: '#d3a368', kraft2: '#b98548', nuit: '#2f4a8a', ciel: '#dff0fb', papier: '#fffaf0' };
  var num = 0;

  function svg(dedans, vb) { return '<svg viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
  function g(t, dedans) { return '<g transform="' + t + '">' + dedans + '</g>'; }

  /* ───────── Plume, le pigeon facteur ───────── */
  function plume(humeur) {
    var oeil = humeur === 'joie' ? '<path d="M59 31q4-5 8 0"' + F + '/>' :
      humeur === 'oups' ? '<circle cx="63" cy="31" r="4.6" fill="#fff"' + S + '/><circle cx="63.5" cy="31.5" r="1.8" fill="' + E + '"/><path d="M57 23l10 2"' + F + '/>' :
        '<circle cx="63" cy="31" r="3.4" fill="' + E + '"/><circle cx="64.2" cy="29.8" r="1.1" fill="#fff"/>';
    var aile = humeur === 'joie' ? '<path d="M34 58C22 50 16 38 18 28c10 4 20 14 24 26z" fill="#7f99c4"' + S + '/>' : '<path d="M28 58c8-8 24-6 29 5-6 9-22 10-29-5z" fill="#7f99c4"' + S + '/>';
    return '<ellipse cx="50" cy="94" rx="24" ry="3.5" fill="#1d2a4a" opacity=".12"/>' +
      '<path d="M43 82v9m-5 0h9M57 82v9m-5 0h9" fill="none" stroke="#f08a2c" stroke-width="3.2" stroke-linecap="round"/>' +
      '<path d="M26 66l-14 7 15 4z" fill="#7f99c4"' + S + '/>' +
      '<ellipse cx="48" cy="62" rx="25" ry="22" fill="#abc1e2"' + S + '/>' +
      '<ellipse cx="53" cy="68" rx="15" ry="13" fill="#f1f5fc"/>' +
      '<path d="M74 32l12 4-12 4z" fill="#f6a43a"' + S + '/>' +
      '<circle cx="58" cy="33" r="17" fill="#abc1e2"' + S + '/>' +
      (humeur === 'joie' ? '<circle cx="70" cy="38" r="3.4" fill="#f48fb1" opacity=".7"/>' : '') + oeil +
      '<path d="M40 27c1-17 35-17 36 0z" fill="' + C.nuit + '"' + S + '/><path d="M72 27c7-2 13-1 17 3H72z" fill="#22386c"' + S + '/><circle cx="58" cy="20" r="3.4" fill="' + C.jaune + '"/>' +
      aile +
      '<path d="M40 46l24 24" fill="none" stroke="#a8502b" stroke-width="3.2" stroke-linecap="round"/>' +
      '<rect x="55" y="64" width="22" height="16" rx="3.5" fill="#dd7a43"' + S + '/><path d="M55 70h22"' + F + '/><rect x="63.500" y="67.500" width="5" height="6" rx="1.2" fill="' + C.jaune + '" stroke="' + E + '" stroke-width="1.6"/>';
  }
  function tetePlume(humeur) { return svg(g('translate(-62 -12) scale(1.75)', plume(humeur).replace(/<ellipse cx="50" cy="94"[^>]*>/, '')), '0 0 100 100'); }

  /* ───────── le courrier ───────── */
  function enveloppe(coul, pastille) {
    return '<rect x="10" y="26" width="80" height="52" rx="5" fill="' + (coul || C.papier) + '"' + S + '/><path d="M11 30l39 26 39-26"' + F + '/>' +
      (pastille ? '<circle cx="50" cy="60" r="9" fill="' + pastille + '"' + S + '/>' : '');
  }
  function colisBoite(x, y, w, h) {
    return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="4" fill="' + C.kraft + '"' + S + '/>' +
      '<rect x="' + (x + w / 2 - 6) + '" y="' + y + '" width="12" height="' + h + '" fill="#f3dfb8" stroke="' + E + '" stroke-width="1.6"/>' +
      '<path d="M' + (x + 7) + ' ' + (y + h - 14) + 'h' + Math.min(18, w / 3) + 'm-' + Math.min(18, w / 3) + ' 6h' + Math.min(12, w / 4) + '" fill="none" stroke="' + C.kraft2 + '" stroke-width="2.4" stroke-linecap="round"/>';
  }
  function boite(coul) {
    return '<rect x="44" y="60" width="12" height="34" fill="#8892a8"' + S + '/><ellipse cx="50" cy="94" rx="20" ry="3.5" fill="#1d2a4a" opacity=".12"/>' +
      '<path d="M18 66V38c0-16 12-24 32-24s32 8 32 24v28z" fill="' + coul + '"' + S + '/>' +
      '<rect x="30" y="34" width="40" height="8" rx="4" fill="' + E + '"/><rect x="38" y="50" width="24" height="10" rx="2" fill="#fff" opacity=".85"/>';
  }
  function timbre(coul, motif) {
    var m = motif === 'coeur' ? '<path d="M50 64C36 54 34 44 41 40c4-2 8 0 9 4 1-4 5-6 9-4 7 4 5 14-9 24z" fill="#fff"/>' :
      motif === 'etoile' ? '<path d="M50 34l5 11 12 1-9 8 3 12-11-6-11 6 3-12-9-8 12-1z" fill="#fff"/>' :
        motif === 'fleur' ? '<circle cx="50" cy="40" r="7" fill="#fff"/><circle cx="40" cy="50" r="7" fill="#fff"/><circle cx="60" cy="50" r="7" fill="#fff"/><circle cx="50" cy="60" r="7" fill="#fff"/><circle cx="50" cy="50" r="5" fill="' + C.jaune + '"/>' :
          '<path d="M30 60c8-14 16-20 24-22-2 6-1 10 2 12 4-2 8-2 12 0-8 10-22 14-38 10z" fill="#fff"/><circle cx="57" cy="42" r="1.6" fill="' + E + '"/>';
    var dents = '', i;
    for (i = 0; i < 7; i++) dents += '<circle cx="' + (23 + i * 9) + '" cy="16" r="3.2"/><circle cx="' + (23 + i * 9) + '" cy="84" r="3.2"/><circle cx="16" cy="' + (23 + i * 9) + '" r="3.2"/><circle cx="84" cy="' + (23 + i * 9) + '" r="3.2"/>';
    return '<rect x="14" y="14" width="72" height="72" fill="#fff"' + S + '/><g fill="#eef2f8">' + dents + '</g><rect x="24" y="24" width="52" height="52" rx="3" fill="' + coul + '"/>' + m;
  }
  function timbreValeur(v) {
    var coul = { 10: C.vert, 20: C.bleu, 50: C.orange, 100: C.rouge }[v] || C.violet, t = v >= 100 ? (v / 100) + ' €' : v + ' c';
    return timbre(coul, 'rien').replace(/<path d="M30 60[^>]*><circle[^>]*>/, '') + '<text x="50" y="59" text-anchor="middle" font-family="\'Baloo 2\', system-ui, sans-serif" font-weight="800" font-size="24" fill="#fff">' + t + '</text>';
  }

  /* ───────── les maisons, la rue ───────── */
  function maison(mur, toit) {
    return '<path d="M16 46h68v46H16z" fill="' + (mur || '#fff3dc') + '"' + S + '/><path d="M8 48L50 12l42 36z" fill="' + (toit || C.rouge) + '"' + S + '/>' +
      '<rect x="64" y="16" width="10" height="16" fill="' + (toit || C.rouge) + '"' + S + '/>';
  }
  function poste() {
    return '<path d="M12 44h76v48H12z" fill="#fff3dc"' + S + '/><path d="M6 46l10-26h68l10 26z" fill="' + C.nuit + '"' + S + '/>' +
      '<rect x="40" y="62" width="20" height="30" rx="2" fill="#dd7a43"' + S + '/><rect x="18" y="58" width="16" height="14" rx="2" fill="' + C.ciel + '"' + S + '/><rect x="66" y="58" width="16" height="14" rx="2" fill="' + C.ciel + '"' + S + '/>' +
      g('translate(35 22) scale(.3)', '<rect x="10" y="26" width="80" height="52" rx="5" fill="#fff" stroke="' + E + '" stroke-width="6"/><path d="M11 30l39 26 39-26" fill="none" stroke="' + E + '" stroke-width="6"/>');
  }

  /* ───────── les objets (avec leur forme, pour les emballer) ───────── */
  // forme : les morceaux qui font la silhouette ; detail : ce qu'on voit quand l'objet est déballé
  var OBJ = {
    ballon: { nom: 'un ballon', forme: '<circle cx="50" cy="52" r="34"/>',
      detail: '<circle cx="50" cy="52" r="34" fill="#fff"' + S + '/><path d="M50 38l12 9-4.500 14h-15L38 47z" fill="' + E + '"/><path d="M50 38V22M62 47l15-6M57.500 61l9 14M42.500 61l-9 14M38 47l-15-6"' + F + '/>' },
    livre: { nom: 'un livre', forme: '<rect x="22" y="16" width="56" height="70" rx="4"/>',
      detail: '<rect x="22" y="16" width="56" height="70" rx="4" fill="' + C.vert + '"' + S + '/><rect x="22" y="16" width="10" height="70" rx="3" fill="#3f9a59"' + S + '/><rect x="40" y="28" width="28" height="18" rx="2" fill="#fff"' + S + '/><path d="M40 58h28M40 66h20" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round"/>' },
    guitare: { nom: 'une guitare', forme: '<rect x="44" y="6" width="12" height="46"/><circle cx="50" cy="52" r="17"/><circle cx="50" cy="72" r="22"/><rect x="41" y="4" width="18" height="12" rx="3"/>',
      detail: '<rect x="41" y="4" width="18" height="12" rx="3" fill="#8a5a33"' + S + '/><rect x="45" y="14" width="10" height="36" fill="#8a5a33"' + S + '/><circle cx="50" cy="52" r="17" fill="#e9a04b"' + S + '/><circle cx="50" cy="72" r="22" fill="#e9a04b"' + S + '/><circle cx="50" cy="51" r="18" fill="#e9a04b"/><circle cx="50" cy="62" r="8" fill="' + E + '"/><rect x="42" y="78" width="16" height="5" rx="2" fill="#8a5a33"/><path d="M47 14v66M53 14v66" stroke="#fff" stroke-width="1.2"/>' },
    parapluie: { nom: 'un parapluie', forme: '<path d="M8 50C10 26 28 10 50 10s40 16 42 40z"/><path d="M47 48h6v30a12 12 0 0 1-24 0h6a6 6 0 0 0 12 0z"/><rect x="47.500" y="4" width="5" height="8" rx="2"/>',
      detail: '<rect x="47.500" y="4" width="5" height="8" rx="2" fill="' + E + '"/><path d="M50 48v30a9 9 0 0 1-18 0" fill="none" stroke="#8a5a33" stroke-width="5" stroke-linecap="round"/><path d="M8 50C10 26 28 10 50 10s40 16 42 40z" fill="' + C.rouge + '"' + S + '/><path d="M36 50c0-18 6-32 14-40 8 8 14 22 14 40"' + F + '/>' },
    ours: { nom: 'un ours en peluche', forme: '<circle cx="30" cy="18" r="9"/><circle cx="70" cy="18" r="9"/><circle cx="50" cy="32" r="23"/><ellipse cx="50" cy="68" rx="24" ry="24"/><circle cx="22" cy="58" r="10"/><circle cx="78" cy="58" r="10"/><circle cx="34" cy="88" r="10"/><circle cx="66" cy="88" r="10"/>',
      detail: '<g fill="#c98d52"' + S + '><circle cx="30" cy="18" r="9"/><circle cx="70" cy="18" r="9"/><circle cx="22" cy="58" r="10"/><circle cx="78" cy="58" r="10"/><circle cx="34" cy="88" r="10"/><circle cx="66" cy="88" r="10"/><ellipse cx="50" cy="68" rx="24" ry="24"/><circle cx="50" cy="32" r="23"/></g><ellipse cx="50" cy="70" rx="13" ry="14" fill="#f0d2a4"/><ellipse cx="50" cy="39" rx="10" ry="8" fill="#f0d2a4"/><circle cx="41" cy="28" r="2.800" fill="' + E + '"/><circle cx="59" cy="28" r="2.800" fill="' + E + '"/><ellipse cx="50" cy="35.500" rx="3.600" ry="2.600" fill="' + E + '"/><path d="M45 41q5 4 10 0"' + F + '/>' },
    raquette: { nom: 'une raquette', forme: '<ellipse cx="50" cy="34" rx="24" ry="28"/><path d="M44 60h12l2 34H42z"/>',
      detail: '<path d="M45 60h10l2 34H43z" fill="' + C.bleu + '"' + S + '/><ellipse cx="50" cy="34" rx="24" ry="28" fill="#fff"' + S + '/><ellipse cx="50" cy="34" rx="18" ry="22" fill="#eef6fd" stroke="' + C.rouge + '" stroke-width="3"/><path d="M38 20v28M46 14v40M54 14v40M62 20v28M33 26h34M32 34h36M33 42h34" stroke="#9fb3cc" stroke-width="1.300"/>' },
    cerfvolant: { nom: 'un cerf-volant', forme: '<path d="M50 6l30 34-30 46-30-46z"/>',
      detail: '<path d="M50 86q-10 4-6 10" fill="none" stroke="' + E + '" stroke-width="2"/><path d="M50 6l30 34-30 46-30-46z" fill="' + C.jaune + '"' + S + '/><path d="M50 6v80M20 40h60"' + F + '/><path d="M50 6l30 34H50z" fill="' + C.orange + '"/><path d="M20 40h30v46z" fill="' + C.rouge + '" opacity=".85"/><path d="M50 6l30 34-30 46-30-46z"' + F + '/>' }
  };
  function paquet(id) {
    var o = OBJ[id], n = 'pq' + (++num);
    return '<clipPath id="' + n + '">' + o.forme + '</clipPath>' +
      '<g fill="' + E + '" stroke="' + E + '" stroke-width="6" stroke-linejoin="round">' + o.forme + '</g><g fill="' + C.kraft + '">' + o.forme + '</g>' +
      '<g clip-path="url(#' + n + ')"><path d="M-5 30L105 76M-5 78L105 28" stroke="#f3dfb8" stroke-width="5"/><path d="M22 0l-14 100M70 0l16 100" stroke="' + C.kraft2 + '" stroke-width="1.500" opacity=".5"/></g>' +
      '<rect x="60" y="56" width="22" height="14" rx="2" fill="#fff" stroke="' + E + '" stroke-width="1.800" transform="rotate(-8 71 63)"/><path d="M64 62l13-2M65 66l8-1" stroke="#9fb3cc" stroke-width="1.600" stroke-linecap="round"/>';
  }

  /* ───────── les visages ───────── */
  function visage(o) {
    var cheveux = o.chignon ? '<circle cx="50" cy="16" r="11" fill="' + o.cheveux + '"' + S + '/><path d="M22 48c-4-34 60-34 56 0-6-14-14-20-28-20s-22 6-28 20z" fill="' + o.cheveux + '"' + S + '/>' :
      o.longs ? '<path d="M20 78c-8-70 68-70 60 0l-10-2V46H30v30z" fill="' + o.cheveux + '"' + S + '/>' :
        o.calvitie ? '<path d="M22 50c-6-10-2-18 4-18M78 50c6-10 2-18-4-18" fill="' + o.cheveux + '"' + S + '/>' :
          '<path d="M22 50c-6-38 62-38 56 0-4-12-12-18-22-18-4 6-22 6-34 18z" fill="' + o.cheveux + '"' + S + '/>';
    return (o.longs ? cheveux : '') +
      '<path d="M30 84c0-10 40-10 40 0v12H30z" fill="' + o.habit + '"' + S + '/>' +
      '<circle cx="50" cy="52" r="28" fill="' + o.peau + '"' + S + '/>' + (o.longs ? '<path d="M24 46c8-20 44-20 52 0-14-8-38-8-52 0z" fill="' + o.cheveux + '"' + S + '/>' : cheveux) +
      '<circle cx="40" cy="54" r="3" fill="' + E + '"/><circle cx="60" cy="54" r="3" fill="' + E + '"/><path d="M42 65q8 7 16 0"' + F + '/>' +
      '<circle cx="34" cy="62" r="4" fill="#f48fb1" opacity=".55"/><circle cx="66" cy="62" r="4" fill="#f48fb1" opacity=".55"/>' +
      (o.lunettes ? '<circle cx="40" cy="54" r="8"' + F + '/><circle cx="60" cy="54" r="8"' + F + '/><path d="M48 54h4"' + F + '/>' : '') +
      (o.moustache ? '<path d="M38 63q6-5 12 0 6-5 12 0-6 5-12 1-6 4-12-1z" fill="' + o.cheveux + '" stroke="' + E + '" stroke-width="1.600"/>' : '');
  }

  /* ───────── tout le reste ───────── */
  var G = {
    plume: function () { return plume(''); },
    plumeJoie: function () { return plume('joie'); },
    enveloppe: function () { return enveloppe(C.papier); },
    envRouge: function () { return enveloppe(C.rouge); }, envBleu: function () { return enveloppe(C.bleu); }, envVert: function () { return enveloppe(C.vert); }, envJaune: function () { return enveloppe(C.jaune); },
    pasRouge: function () { return enveloppe(C.papier, C.rouge); }, pasBleu: function () { return enveloppe(C.papier, C.bleu); }, pasVert: function () { return enveloppe(C.papier, C.vert); }, pasJaune: function () { return enveloppe(C.papier, C.jaune); },
    carte: function () { return '<rect x="12" y="24" width="76" height="54" rx="4" fill="#fff"' + S + '/><rect x="18" y="30" width="32" height="42" rx="2" fill="' + C.ciel + '"/><circle cx="40" cy="40" r="6" fill="' + C.jaune + '"/><path d="M18 72l12-16 8 9 5-5 7 12z" fill="' + C.vert + '"/><path d="M58 50h24M58 58h24M58 66h16" stroke="#9fb3cc" stroke-width="2.400" stroke-linecap="round"/><rect x="72" y="30" width="10" height="12" fill="' + C.rouge + '"/>'; },
    colis: function () { return colisBoite(16, 28, 68, 56); },
    colisLong: function () { return colisBoite(6, 40, 88, 36); },
    tube: function () { return '<rect x="8" y="38" width="84" height="26" rx="13" fill="' + C.kraft + '"' + S + '/><ellipse cx="82" cy="51" rx="8" ry="13" fill="#f3dfb8"' + S + '/><path d="M24 39v24M36 39v24" stroke="' + C.kraft2 + '" stroke-width="2"/>'; },
    boiteRouge: function () { return boite(C.rouge); }, boiteBleu: function () { return boite(C.bleu); }, boiteVert: function () { return boite(C.vert); }, boiteJaune: function () { return boite(C.jaune); }, boiteNuit: function () { return boite(C.nuit); },
    panier: function () { return '<path d="M26 50c0-26 48-26 48 0" fill="none" stroke="#a8502b" stroke-width="4" stroke-linecap="round"/><path d="M18 50h64l-7 36H25z" fill="#e9b96f"' + S + '/><path d="M22 62h56M24 74h52M36 50l3 36M50 50v36M64 50l-3 36" stroke="#b98548" stroke-width="2"/>'; },
    chariot: function () { return '<path d="M8 20h12l6 46h58" fill="none" stroke="' + E + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/><rect x="24" y="28" width="64" height="38" rx="4" fill="' + C.bleu + '"' + S + '/><path d="M40 28v38M56 28v38M72 28v38" stroke="#fff" stroke-width="2" opacity=".6"/><circle cx="36" cy="82" r="8" fill="#fff"' + S + '/><circle cx="76" cy="82" r="8" fill="#fff"' + S + '/>'; },
    sac: function () { return '<path d="M26 34c0-26 48-26 48 0" fill="none" stroke="#a8502b" stroke-width="5" stroke-linecap="round"/><rect x="16" y="34" width="68" height="52" rx="8" fill="#dd7a43"' + S + '/><path d="M16 52h68"' + F + '/><rect x="43" y="46" width="14" height="14" rx="3" fill="' + C.jaune + '"' + S + '/>' + g('translate(54 14) scale(.36) rotate(12)', enveloppe('#fff')); },
    plumeLegere: function () { return '<path d="M20 88C22 50 40 18 78 10c6 30-10 58-44 66z" fill="#cfe6f8"' + S + '/><path d="M18 92C30 62 48 36 74 16"' + F + '/><path d="M40 60l14-2M48 48l14-3M56 36l12-3" stroke="' + E + '" stroke-width="1.800" stroke-linecap="round"/>'; },
    baudruche: function () { return '<path d="M50 70q-8 12 2 24" fill="none" stroke="' + E + '" stroke-width="2"/><ellipse cx="50" cy="40" rx="26" ry="31" fill="' + C.rose + '"' + S + '/><path d="M46 70h8l-4 6z" fill="' + C.rose + '"' + S + '/><path d="M36 28q4-9 12-10" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>'; },
    haltere: function () { return '<rect x="26" y="44" width="48" height="12" fill="#8892a8"' + S + '/><rect x="8" y="26" width="20" height="48" rx="5" fill="' + E + '"/><rect x="72" y="26" width="20" height="48" rx="5" fill="' + E + '"/><rect x="2" y="36" width="8" height="28" rx="3" fill="#56617d"/><rect x="90" y="36" width="8" height="28" rx="3" fill="#56617d"/>'; },
    livres: function () { return '<rect x="14" y="68" width="72" height="18" rx="3" fill="' + C.rouge + '"' + S + '/><rect x="20" y="50" width="64" height="18" rx="3" fill="' + C.bleu + '"' + S + '/><rect x="12" y="32" width="70" height="18" rx="3" fill="' + C.vert + '"' + S + '/><rect x="22" y="14" width="58" height="18" rx="3" fill="' + C.jaune + '"' + S + '/><path d="M22 77h20M28 59h20M20 41h20M30 23h18" stroke="#fff" stroke-width="3" stroke-linecap="round"/>'; },
    pasteque: function () { return '<ellipse cx="50" cy="54" rx="40" ry="32" fill="#4fae62"' + S + '/><path d="M26 30c-8 16-8 34 0 48M42 23c-6 20-6 42 0 62M58 23c6 20 6 42 0 62M74 30c8 16 8 34 0 48" fill="none" stroke="#2f7d43" stroke-width="4" stroke-linecap="round"/>'; },
    timbre: function () { return timbre(C.rouge, 'oiseau'); },
    timbreCoeur: function () { return timbre(C.rose, 'coeur'); }, timbreEtoile: function () { return timbre(C.nuit, 'etoile'); }, timbreFleur: function () { return timbre(C.vert, 'fleur'); },
    t10: function () { return timbreValeur(10); }, t20: function () { return timbreValeur(20); }, t50: function () { return timbreValeur(50); }, t100: function () { return timbreValeur(100); },
    bouton: function () { return '<circle cx="50" cy="50" r="34" fill="' + C.bleu + '"' + S + '/><circle cx="50" cy="50" r="24" fill="none" stroke="#fff" stroke-width="2.500" opacity=".7"/><circle cx="42" cy="42" r="4.500" fill="' + E + '"/><circle cx="58" cy="42" r="4.500" fill="' + E + '"/><circle cx="42" cy="58" r="4.500" fill="' + E + '"/><circle cx="58" cy="58" r="4.500" fill="' + E + '"/>'; },
    piece: function () { return '<circle cx="50" cy="50" r="34" fill="' + C.jaune + '"' + S + '/><circle cx="50" cy="50" r="25" fill="none" stroke="#e19c1c" stroke-width="3"/><path d="M50 34l4.500 10 11 1-8 7.500 2.500 11-10-6-10 6 2.500-11-8-7.500 11-1z" fill="#e19c1c"/>'; },
    maison: function () { return maison(); },
    poste: poste,
    soleil: function () { var r = '', i; for (i = 0; i < 8; i++) r += '<path d="M50 8v12" transform="rotate(' + i * 45 + ' 50 50)" stroke="' + C.orange + '" stroke-width="6" stroke-linecap="round"/>'; return r + '<circle cx="50" cy="50" r="24" fill="' + C.jaune + '"' + S + '/><circle cx="42" cy="46" r="2.600" fill="' + E + '"/><circle cx="58" cy="46" r="2.600" fill="' + E + '"/><path d="M42 56q8 7 16 0"' + F + '/>'; },
    coeur: function () { return '<path d="M50 86C16 62 8 38 24 24c10-8 22-4 26 8 4-12 16-16 26-8 16 14 8 38-26 62z" fill="' + C.rouge + '"' + S + '/><path d="M26 36q2-8 10-9" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>'; },
    gateau: function () { return '<path d="M50 14v14" stroke="' + C.bleu + '" stroke-width="5" stroke-linecap="round"/><path d="M50 4q5 5 0 10-5-5 0-10z" fill="' + C.orange + '"/><rect x="18" y="52" width="64" height="34" rx="5" fill="#f3c98c"' + S + '/><path d="M24 28h52a6 6 0 0 1 6 6v18H18V34a6 6 0 0 1 6-6z" fill="' + C.rose + '"' + S + '/><path d="M18 46q8 9 16 0t16 0 16 0 16 0" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/><circle cx="34" cy="68" r="3.500" fill="' + C.rouge + '"/><circle cx="50" cy="72" r="3.500" fill="' + C.rouge + '"/><circle cx="66" cy="68" r="3.500" fill="' + C.rouge + '"/>'; },
    fleur: function () { var p = '', i; for (i = 0; i < 6; i++) p += '<ellipse cx="50" cy="20" rx="10" ry="14" transform="rotate(' + i * 60 + ' 50 38)" fill="' + C.violet + '"' + S + '/>'; return '<path d="M50 50v44"' + F + '/><path d="M50 78c-14 2-20-6-22-14 12 0 20 4 22 14zM50 84c12 0 18-6 20-12-10 0-18 4-20 12z" fill="' + C.vert + '"' + S + '/>' + p + '<circle cx="50" cy="38" r="9" fill="' + C.jaune + '"' + S + '/>'; },
    etoile: function () { return '<path d="M50 8l12.500 26 28.500 3.500-21 19.500 5.500 28L50 71 24.500 85l5.500-28L9 37.500 37.500 34z" fill="' + C.jaune + '"' + S + '/><circle cx="43" cy="46" r="2.600" fill="' + E + '"/><circle cx="57" cy="46" r="2.600" fill="' + E + '"/><path d="M44 55q6 5 12 0"' + F + '/>'; },
    arcenciel: function () { return '<path d="M8 76a42 42 0 0 1 84 0" fill="none" stroke="' + C.rouge + '" stroke-width="8"/><path d="M16 76a34 34 0 0 1 68 0" fill="none" stroke="' + C.jaune + '" stroke-width="8"/><path d="M24 76a26 26 0 0 1 52 0" fill="none" stroke="' + C.vert + '" stroke-width="8"/><path d="M32 76a18 18 0 0 1 36 0" fill="none" stroke="' + C.bleu + '" stroke-width="8"/><circle cx="14" cy="78" r="10" fill="#fff"' + S + '/><circle cx="26" cy="80" r="8" fill="#fff"' + S + '/><circle cx="86" cy="78" r="10" fill="#fff"' + S + '/><circle cx="74" cy="80" r="8" fill="#fff"' + S + '/><rect x="8" y="78" width="26" height="10" fill="#fff"/><rect x="68" y="78" width="26" height="10" fill="#fff"/>'; },
    mamie: function () { return visage({ peau: '#fbd3b0', cheveux: '#d9dce6', habit: C.violet, chignon: 1, lunettes: 1 }); },
    papi: function () { return visage({ peau: '#f3c9a0', cheveux: '#d9dce6', habit: C.vert, calvitie: 1, moustache: 1 }); },
    copain: function () { return visage({ peau: '#c98f62', cheveux: '#3b2a25', habit: C.orange }); },
    copine: function () { return visage({ peau: '#fbd3b0', cheveux: '#e3a13c', habit: C.bleu, longs: 1 }); },
    maitresse: function () { return visage({ peau: '#e9b98c', cheveux: '#6b3f2a', habit: C.rouge, longs: 1, lunettes: 1 }); },
    vBoite: function () { return g('translate(8 10) scale(.84)', boite(C.nuit)) + g('translate(50 4) scale(.4) rotate(14)', enveloppe('#fff')) + '<path d="M70 34q-6 10-14 10" fill="none" stroke="' + C.orange + '" stroke-width="3" stroke-linecap="round" stroke-dasharray="1 6"/>'; },
    vLevee: function () { return g('translate(-6 4) scale(.7)', boite(C.nuit)) + g('translate(42 34) scale(.6)', G.sac()) + g('translate(30 40) scale(.26) rotate(-12)', enveloppe('#fff')); },
    vTri: function () { return '<path d="M8 40l20-14v14l20-14v14l20-14v14h24v50H8z" fill="#e6ecf6"' + S + '/><rect x="16" y="50" width="68" height="14" rx="2" fill="' + C.nuit + '"/><text x="50" y="61.500" text-anchor="middle" font-family="\'Baloo 2\', system-ui, sans-serif" font-weight="800" font-size="12" fill="#fff">TRI</text><rect x="12" y="76" width="76" height="8" rx="4" fill="#56617d"/>' + g('translate(16 62) scale(.2)', enveloppe('#fff')) + g('translate(40 62) scale(.2)', enveloppe(C.jaune)) + g('translate(64 62) scale(.2)', enveloppe('#fff')); },
    vCamion: function () { return '<rect x="6" y="30" width="56" height="44" rx="4" fill="' + C.nuit + '"' + S + '/><path d="M62 44h18l12 14v16H62z" fill="' + C.jaune + '"' + S + '/><path d="M68 49h10l8 9H68z" fill="' + C.ciel + '"' + S + '/><circle cx="24" cy="78" r="10" fill="' + E + '"/><circle cx="24" cy="78" r="4" fill="#fff"/><circle cx="74" cy="78" r="10" fill="' + E + '"/><circle cx="74" cy="78" r="4" fill="#fff"/>' + g('translate(18 34) scale(.32)', '<rect x="10" y="26" width="80" height="52" rx="5" fill="#fff"/><path d="M11 30l39 26 39-26" fill="none" stroke="' + E + '" stroke-width="5"/>'); },
    vAvion: function () { return '<path d="M8 56l10-4 8 6h44c12 0 22 4 24 8-2 4-12 6-24 6H22c-8 0-12-8-14-16z" fill="#fff"' + S + '/><path d="M46 60L34 30h10l22 30zM50 72l-8 18h9l17-18z" fill="' + C.nuit + '"' + S + '/><path d="M10 56L6 38h8l10 16z" fill="' + C.rouge + '"' + S + '/><path d="M74 62h10" stroke="' + C.bleu + '" stroke-width="4" stroke-linecap="round"/><path d="M12 20q8-8 16 0M70 16q8-8 16 0" fill="none" stroke="#bcd3ea" stroke-width="3" stroke-linecap="round"/>'; },
    vFacteur: function () { return g('translate(-4 2) scale(.62)', maison()) + g('translate(36 28) scale(.7)', plume('joie')) + g('translate(20 54) scale(.22) rotate(-10)', enveloppe('#fff')); },
    vVelo: function () { return '<circle cx="24" cy="68" r="16" fill="none" stroke="' + E + '" stroke-width="4"/><circle cx="76" cy="68" r="16" fill="none" stroke="' + E + '" stroke-width="4"/><path d="M24 68l16-28h24l12 28M40 40l10 28h-26M64 40L50 68M34 36h12M60 32h10" fill="none" stroke="' + C.rouge + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>'; },
    vFusee: function () { return '<path d="M50 6c14 12 18 34 14 56H36C32 40 36 18 50 6z" fill="#fff"' + S + '/><circle cx="50" cy="34" r="8" fill="' + C.bleu + '"' + S + '/><path d="M36 50l-12 16 14-2zM64 50l12 16-14-2z" fill="' + C.rouge + '"' + S + '/><path d="M42 64h16l-3 12 3 8-8 10-8-10 3-8z" fill="' + C.orange + '"/>'; },
    vBateau: function () { return '<path d="M10 62h80l-10 20H20z" fill="' + C.rouge + '"' + S + '/><path d="M48 12v48"' + F + '/><path d="M52 16c14 8 22 22 24 40H52z" fill="#fff"' + S + '/><path d="M44 24c-10 8-16 18-18 32h18z" fill="' + C.ciel + '"' + S + '/><path d="M4 90q8-6 16 0t16 0 16 0 16 0 16 0 16 0" fill="none" stroke="' + C.bleu + '" stroke-width="4" stroke-linecap="round"/>'; },
    vRecu: function () { return '<path d="M12 44l38-28 38 28v42H12z" fill="#fff"' + S + '/><rect x="24" y="24" width="52" height="46" rx="3" fill="' + C.papier + '"' + S + '/><path d="M50 58C36 48 36 38 43 36c3-1 6 1 7 4 1-3 4-5 7-4 7 2 7 12-7 22z" fill="' + C.rouge + '"/><path d="M12 44l38 26 38-26v42H12z" fill="#fff"' + S + '/><path d="M12 86l30-24M88 86L58 62"' + F + '/>'; },
    balance: function () { return '<rect x="14" y="52" width="72" height="38" rx="8" fill="' + C.bleu + '"' + S + '/><rect x="24" y="60" width="52" height="20" rx="4" fill="#fff"' + S + '/><rect x="46" y="40" width="8" height="12" fill="#8892a8"' + S + '/><rect x="10" y="32" width="80" height="9" rx="4.500" fill="#d9dce6"' + S + '/>'; },
    crayon: function () { return '<rect x="14" y="18" width="52" height="68" rx="4" fill="#fff"' + S + '/><path d="M24 34h30M24 46h30M24 58h20" stroke="#9fb3cc" stroke-width="3" stroke-linecap="round"/><path d="M84 18l8 8-34 40-12 4 4-12z" fill="' + C.jaune + '"' + S + '/><path d="M50 58l8 8"' + F + '/>'; },
    plan: function () { return '<path d="M8 22l28-8 28 8 28-8v64l-28 8-28-8-28 8z" fill="#eaf5e4"' + S + '/><path d="M36 14v64M64 22v64"' + F + '/><path d="M16 60q16-22 30-6t34-20" fill="none" stroke="' + C.orange + '" stroke-width="4" stroke-linecap="round" stroke-dasharray="2 8"/><path d="M78 26c-6 0-9 4-9 8 0 6 9 14 9 14s9-8 9-14c0-4-3-8-9-8z" fill="' + C.rouge + '"' + S + '/>'; },
    invitation: function () { return '<rect x="14" y="18" width="72" height="66" rx="5" fill="#fff"' + S + '/><path d="M26 66h48M26 74h30" stroke="#9fb3cc" stroke-width="3" stroke-linecap="round"/>' + g('translate(30 22) scale(.4)', G.gateau()); },
    pendule: function () { return '<circle cx="50" cy="50" r="38" fill="#fff"' + S + '/><path d="M50 18v6M50 76v6M18 50h6M76 50h6" fill="none"' + S + '/><path d="M50 50V29M50 50l15 9" fill="none" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round"/><circle cx="50" cy="50" r="4" fill="' + E + '"/>'; },
    horloge: function () { return '<rect x="10" y="20" width="80" height="66" rx="6" fill="#fff"' + S + '/><rect x="10" y="20" width="80" height="18" rx="6" fill="' + C.rouge + '"' + S + '/><path d="M28 12v14M72 12v14"' + F + '/><g fill="#c7d3e6"><rect x="20" y="46" width="12" height="10" rx="2"/><rect x="36" y="46" width="12" height="10" rx="2"/><rect x="68" y="46" width="12" height="10" rx="2"/><rect x="20" y="62" width="12" height="10" rx="2"/><rect x="52" y="62" width="12" height="10" rx="2"/></g><rect x="52" y="46" width="12" height="10" rx="2" fill="' + C.vert + '"/><rect x="36" y="62" width="12" height="10" rx="2" fill="' + C.jaune + '"/>'; },
    bulles: function () { return '<path d="M8 14h54v34H30l-12 10V48H8z" fill="#fff"' + S + '/><path d="M40 44h52v34H82v10L70 78H40z" fill="' + C.jaune + '"' + S + '/><path d="M18 26h34M18 35h22M50 56h32M50 65h20" stroke="' + E + '" stroke-width="2.600" stroke-linecap="round" opacity=".55"/>'; },
    cadenas: function () { return '<path d="M34 46V34a16 16 0 0 1 32 0v12" fill="none" stroke="' + E + '" stroke-width="6" stroke-linecap="round"/><rect x="24" y="46" width="52" height="40" rx="8" fill="#b9c3d6"' + S + '/><circle cx="50" cy="62" r="5" fill="' + E + '"/><path d="M50 64v10" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/>'; }
  };
  Object.keys(OBJ).forEach(function (id) { G[id] = function () { return OBJ[id].detail; }; G['pq-' + id] = function () { return paquet(id); }; });

  function un(id) { var f = G[id]; return svg(f ? f() : ''); }

  var Dessins = { G: G, OBJ: OBJ, C: C, E: E, un: un, svg: svg, plume: function (h) { return svg(plume(h)); }, tete: tetePlume, maison: function (mur, toit) { return svg(maison(mur, toit)); }, timbre: function (v) { return svg(timbreValeur(v)); },
    COULEURS: [C.rouge, C.jaune, C.vert, C.bleu, C.violet, C.orange] };
  if (typeof module !== 'undefined' && module.exports) module.exports = Dessins; else racine.Dessins = Dessins;
})(typeof window !== 'undefined' ? window : this);
