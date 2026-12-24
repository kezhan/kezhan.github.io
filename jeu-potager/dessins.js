// Le potager des saisons : tous les dessins, en SVG écrit à la main. Aucune image extérieure.
// Les légumes, les bêtes et les objets tiennent dans un cadre 100 × 100 ; les plantes qui poussent sont calculées
// (Dessins.plante) : le même code dessine la graine, la pousse, la fleur et le fruit, selon l'âge t de la plante (de 0 à 1).
(function (racine) {
  'use strict';
  var VERT = '#5aa845', VERT2 = '#3f8a3a', VERT3 = '#8fd06a', TERRE = '#8a5a34', TERRE2 = '#6b4326', SOL = 182;
  function r1(x) { return Math.round(x * 10) / 10; }
  function rep(n, f) { var s = ''; for (var i = 0; i < n; i++) s += f(i); return s; }
  function seg(t, a, b) { return t <= a ? 0 : t >= b ? 1 : (t - a) / (b - a); }
  function doux(x) { return x * x * (3 - 2 * x); }
  function mel(a, b, k) {                                   // mélange deux couleurs #rrggbb
    k = Math.max(0, Math.min(1, k));
    var x = parseInt(a.slice(1), 16), y = parseInt(b.slice(1), 16), s = '#';
    [16, 8, 0].forEach(function (d) { var v = Math.round(((x >> d) & 255) * (1 - k) + ((y >> d) & 255) * k); s += (v < 16 ? '0' : '') + v.toString(16); });
    return s;
  }
  function g(x, y, e, quoi, rot) { return '<g transform="translate(' + r1(x) + ' ' + r1(y) + ')' + (rot ? ' rotate(' + r1(rot) + ')' : '') + ' scale(' + r1(e * 100) / 100 + ')">' + quoi + '</g>'; }
  var OMBRE = '<ellipse cx="50" cy="92" rx="26" ry="4.500" fill="#3b2a14" opacity=".13"/>';

  /* ───────── légumes, fruits et fleurs, cadre 100 × 100 ───────── */
  var FANES = '<path d="M50 38q-6-20-20-26q2 16 12 26zM49 38q-2-24 3-32q7 16 1 32zM52 38q6-18 20-22q-3 16-14 24z" fill="' + VERT + '"/><path d="M50 38q-3-16-10-22M51 38q0-16 2-24M53 38q5-12 12-17" stroke="' + VERT2 + '" stroke-width="1.6" fill="none" stroke-linecap="round" opacity=".6"/>';
  var POMME = '<path d="M50 34c10-8 30-4 30 18 0 20-14 36-22 36-4 0-5-2-8-2s-4 2-8 2c-8 0-22-16-22-36 0-22 20-26 30-18z" fill="#e5483a"/><path d="M50 34c10-8 30-4 30 18 0 20-14 36-22 36 8-10 14-24 12-38-1-8-8-14-20-16z" fill="#c9362c"/><ellipse cx="34" cy="48" rx="5" ry="8" fill="#fff" opacity=".35" transform="rotate(20 34 48)"/><path d="M50 36c0-8 2-14 6-18" stroke="#7a4a22" stroke-width="4" stroke-linecap="round" fill="none"/><path d="M56 22c6-10 18-10 24-6-4 8-14 12-24 6z" fill="' + VERT + '"/>';
  var SALADE = '<ellipse cx="50" cy="62" rx="38" ry="28" fill="' + VERT2 + '"/><path d="M14 60c-4-16 6-28 20-26 2-12 22-14 28-2 14-4 28 8 24 24-2 18-18 28-36 28S16 76 14 60z" fill="' + VERT + '"/><path d="M28 58c0-12 10-20 22-20s22 8 22 20-10 22-22 22-22-10-22-22z" fill="' + VERT3 + '"/><path d="M38 58c0-8 5-12 12-12s12 4 12 12-5 14-12 14-12-6-12-14z" fill="#b9e88a"/><path d="M50 50v18M43 56q7 4 14 0" stroke="' + VERT + '" stroke-width="2" fill="none" stroke-linecap="round"/>';
  var TOURNESOL = rep(16, function (i) { return '<ellipse cx="50" cy="16" rx="7" ry="15" fill="' + (i % 2 ? '#ffc93c' : '#f7b21e') + '" transform="rotate(' + i * 22.5 + ' 50 50)"/>'; }) +
    '<circle cx="50" cy="50" r="21" fill="#7a4a22"/><circle cx="50" cy="50" r="13" fill="#5c3616"/>' + rep(12, function (i) { var a = i * Math.PI / 6; return '<circle cx="' + r1(50 + Math.cos(a) * 17) + '" cy="' + r1(50 + Math.sin(a) * 17) + '" r="1.500" fill="#a8703a"/>'; });
  var I = {
    carotte: OMBRE + FANES + '<path d="M36 40q14-9 28 0q5 24-14 54q-19-30-14-54z" fill="#f28c28"/><path d="M50 35q14 1 14 5q5 24-14 54z" fill="#de7418"/><path d="M40 52h9M54 64h7M44 74h7" stroke="#c9621a" stroke-width="2.4" stroke-linecap="round"/>',
    radis: OMBRE + FANES + '<path d="M50 96q-2-10 0-16" stroke="#f3c6d3" stroke-width="3" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="60" rx="23" ry="25" fill="#e8436f"/><path d="M50 35c13 0 23 11 23 25S63 85 50 85c8-8 10-16 10-25s-2-18-10-25z" fill="#cf2f5c"/><path d="M36 76q14 12 28 0q-6 9-14 9t-14-9z" fill="#fff" opacity=".85"/><ellipse cx="38" cy="52" rx="4" ry="7" fill="#fff" opacity=".4" transform="rotate(20 38 52)"/>',
    pommeDeTerre: OMBRE + '<path d="M18 56c0-18 16-30 34-28 20 2 32 14 30 32-2 16-18 26-36 24-18-2-28-12-28-28z" fill="#d9aa62"/><path d="M52 28c20 2 32 14 30 32-2 16-18 26-36 24 16-6 24-18 24-30 0-10-6-20-18-26z" fill="#c4914a"/><g fill="#8a6230"><ellipse cx="36" cy="50" rx="3" ry="2"/><ellipse cx="56" cy="66" rx="3" ry="2"/><ellipse cx="62" cy="44" rx="2.500" ry="1.800"/><ellipse cx="42" cy="72" rx="2.500" ry="1.800"/></g><ellipse cx="34" cy="42" rx="7" ry="4" fill="#fff" opacity=".3" transform="rotate(-25 34 42)"/>',
    oignon: OMBRE + '<path d="M50 30q-3-14 2-24M46 30q-8-10-8-18M54 30q8-8 12-16" stroke="' + VERT + '" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M50 28c8 6 30 14 30 36 0 16-14 26-30 26S20 80 20 64c0-22 22-30 30-36z" fill="#d98a3a"/><path d="M50 28c8 6 30 14 30 36 0 16-14 26-30 26 10-8 14-18 14-28 0-14-8-24-14-34z" fill="#bf7128"/><path d="M40 44q-8 12-4 30M50 36v52" stroke="#f3c07a" stroke-width="2.400" fill="none" stroke-linecap="round" opacity=".8"/><path d="M42 90q8 5 16 0" stroke="#8a5a34" stroke-width="3" fill="none" stroke-linecap="round"/>',
    poireau: OMBRE + '<g transform="rotate(18 50 50)"><path d="M44 46q-14-22-22-40q16 10 26 34zM50 44q-2-26 2-42q10 20 4 42zM56 46q10-22 24-30q-4 20-18 34z" fill="' + VERT2 + '"/><path d="M46 46q-8-20-10-30q12 12 14 28zM54 46q6-18 12-24q0 14-8 26z" fill="' + VERT + '"/><path d="M42 44h16l-1 42q-7 5-14 0z" fill="#f7f4e4"/><path d="M42 44h16l-.500 18q-8-4-15 0z" fill="#cfe7a8"/><path d="M50 44h8l-1 42q-3 2-7 2.500z" fill="#000" opacity=".06"/><path d="M44 88l-2 8M48 89v8M52 89l1 8M56 88l3 7" stroke="#d9c9a0" stroke-width="1.800" stroke-linecap="round"/></g>',
    salade: OMBRE + SALADE,
    mache: OMBRE + rep(8, function (i) { return '<ellipse cx="50" cy="38" rx="9" ry="22" fill="' + (i % 2 ? VERT : VERT2) + '" transform="rotate(' + (i * 45 + 10) + ' 50 60)"/>'; }) + rep(5, function (i) { return '<ellipse cx="50" cy="48" rx="6" ry="13" fill="' + VERT3 + '" transform="rotate(' + (i * 72) + ' 50 60)"/>'; }),
    epinard: OMBRE + '<path d="M50 94q-2-20 0-30M38 92q2-16 6-24M62 92q-2-16-6-24" stroke="' + VERT3 + '" stroke-width="4" fill="none" stroke-linecap="round"/><path d="M50 70C30 62 28 30 50 8c22 22 20 54 0 62z" fill="' + VERT2 + '"/><path d="M40 74C22 72 10 52 20 30c16 8 26 26 20 44z" fill="' + VERT + '"/><path d="M60 74c18-2 30-22 20-44-16 8-26 26-20 44z" fill="' + VERT + '"/><path d="M50 66V20M40 70q-4-16-14-28M60 70q4-16 14-28" stroke="#2f6e2e" stroke-width="1.800" fill="none" stroke-linecap="round" opacity=".6"/>',
    courgette: OMBRE + '<g transform="rotate(-28 50 55)"><rect x="12" y="40" width="72" height="30" rx="15" fill="#4f9a3e"/><path d="M27 40h42a15 15 0 0 1 15 15v0q-36-8-72 0v0a15 15 0 0 1 15-15z" fill="#62b04c"/><path d="M24 50h46M22 60h50" stroke="#b9e08a" stroke-width="2" stroke-dasharray="6 5" stroke-linecap="round" opacity=".7"/><path d="M82 48l10-4 3 12-10 6z" fill="#8a7a3a"/><circle cx="12" cy="55" r="3" fill="#d9c46a"/></g>',
    citrouille: OMBRE + '<path d="M50 30q-2-12 8-18" stroke="#6f8a2e" stroke-width="7" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="60" rx="40" ry="31" fill="#f08a24"/><ellipse cx="50" cy="60" rx="24" ry="31" fill="#f59a34"/><ellipse cx="50" cy="60" rx="9" ry="31" fill="#f8ab4c"/><path d="M26 34c-14 8-18 34-4 50M74 34c14 8 18 34 4 50" stroke="#d6701a" stroke-width="2.400" fill="none" stroke-linecap="round" opacity=".7"/><ellipse cx="30" cy="48" rx="5" ry="9" fill="#fff" opacity=".3" transform="rotate(25 30 48)"/>',
    fraise: OMBRE + '<path d="M50 28c16-8 32 2 32 20 0 20-18 36-32 42C36 84 18 68 18 48c0-18 16-28 32-20z" fill="#ef4b5d"/><path d="M50 28c16-8 32 2 32 20 0 20-18 36-32 42 12-12 20-26 20-40 0-10-8-18-20-22z" fill="#d93650"/><g fill="#ffe08a"><ellipse cx="34" cy="48" rx="2" ry="3"/><ellipse cx="46" cy="60" rx="2" ry="3"/><ellipse cx="58" cy="46" rx="2" ry="3"/><ellipse cx="38" cy="68" rx="2" ry="3"/><ellipse cx="62" cy="64" rx="2" ry="3"/><ellipse cx="50" cy="76" rx="2" ry="3"/><ellipse cx="68" cy="52" rx="2" ry="3"/></g><path d="M50 30c-6-10-16-12-24-8 6 2 8 6 10 10-6 0-10 2-12 6 10-2 18 0 26-4 8 4 16 2 26 4-2-4-6-6-12-6 2-4 4-8 10-10-8-4-18-2-24 8z" fill="' + VERT + '"/><path d="M50 30c0-8 2-14 6-18" stroke="' + VERT2 + '" stroke-width="4" stroke-linecap="round" fill="none"/>',
    pomme: OMBRE + POMME,
    poire: OMBRE + '<path d="M50 22c8 0 12 8 13 18 1 10 15 16 15 32 0 12-12 20-28 20s-28-8-28-20c0-16 14-22 15-32 1-10 5-18 13-18z" fill="#c9d84a"/><path d="M50 22c8 0 12 8 13 18 1 10 15 16 15 32 0 12-12 20-28 20 10-6 14-14 12-26-2-10-8-14-8-26 0-6-1-12-4-18z" fill="#aebd32"/><path d="M50 24c0-8 3-12 7-15" stroke="#7a4a22" stroke-width="4" stroke-linecap="round" fill="none"/><path d="M56 14c6-8 16-8 22-4-4 7-13 10-22 4z" fill="' + VERT + '"/><ellipse cx="36" cy="66" rx="5" ry="9" fill="#fff" opacity=".3" transform="rotate(15 36 66)"/>',
    cerise: OMBRE + '<path d="M34 62C36 40 46 22 62 12M68 66C70 44 68 26 62 12" stroke="#6f8a2e" stroke-width="3.500" fill="none" stroke-linecap="round"/><path d="M62 12c8-8 22-6 28 0-8 8-20 8-28 0z" fill="' + VERT + '"/><circle cx="32" cy="72" r="18" fill="#d92b45"/><circle cx="68" cy="76" r="18" fill="#c21f3a"/><ellipse cx="25" cy="66" rx="4" ry="6" fill="#fff" opacity=".4" transform="rotate(25 25 66)"/><ellipse cx="61" cy="70" rx="4" ry="6" fill="#fff" opacity=".35" transform="rotate(25 61 70)"/>',
    tomate: OMBRE + '<ellipse cx="50" cy="58" rx="36" ry="32" fill="#e5483a"/><path d="M50 26c20 0 36 14 36 32S70 90 50 90c12-8 20-18 20-32S62 34 50 26z" fill="#c9362c"/><ellipse cx="30" cy="48" rx="6" ry="9" fill="#fff" opacity=".35" transform="rotate(25 30 48)"/><path d="M50 30c-4-6-14-8-20-4 6 0 10 4 12 8-6 0-8 4-8 8 6-6 12-6 16-8 4 2 10 2 16 8 0-4-2-8-8-8 2-4 6-8 12-8-6-4-16-2-20 4z" fill="' + VERT2 + '"/><path d="M50 30q0-10 4-14" stroke="' + VERT2 + '" stroke-width="4" stroke-linecap="round" fill="none"/>',
    haricot: OMBRE + '<path d="M22 22q-10 34 16 64" stroke="' + VERT2 + '" stroke-width="11" fill="none" stroke-linecap="round"/><path d="M48 14q-8 36 12 72" stroke="' + VERT + '" stroke-width="11" fill="none" stroke-linecap="round"/><path d="M74 20q-2 30 12 60" stroke="#6fbb52" stroke-width="10" fill="none" stroke-linecap="round"/><path d="M47 22q-4 30 10 58" stroke="#b9e08a" stroke-width="2" fill="none" stroke-linecap="round" opacity=".7"/>',
    petitPois: OMBRE + '<path d="M8 54q42-40 84 0q-42 40-84 0z" fill="' + VERT2 + '"/><path d="M14 54q36-26 72 0q-36 26-72 0z" fill="#3a7a34"/><g fill="#9bd25a"><circle cx="28" cy="54" r="9"/><circle cx="43" cy="54" r="10"/><circle cx="59" cy="54" r="10"/><circle cx="74" cy="54" r="9"/></g><g fill="#fff" opacity=".45"><circle cx="25" cy="51" r="2.500"/><circle cx="40" cy="50" r="2.800"/><circle cx="56" cy="50" r="2.800"/><circle cx="71" cy="51" r="2.500"/></g><path d="M92 54q6-6 6-14" stroke="' + VERT + '" stroke-width="3" fill="none" stroke-linecap="round"/>',
    mais: OMBRE + '<path d="M50 96C30 84 22 60 30 36q8 30 20 60zM50 96c20-12 28-36 20-60q-8 30-20 60z" fill="' + VERT + '"/><path d="M36 30c0-14 6-22 14-22s14 8 14 22v34c0 14-6 22-14 22s-14-8-14-22z" fill="#f7c531"/>' + rep(7, function (j) { return rep(3, function (i) { return '<rect x="' + (38.5 + i * 8) + '" y="' + (14 + j * 10) + '" width="7" height="8" rx="3" fill="' + ((i + j) % 2 ? '#ffd95a' : '#f0b21e') + '"/>'; }); }) + '<path d="M50 96C36 80 34 62 36 50q6 28 14 46zM50 96c14-16 16-34 14-46q-6 28-14 46z" fill="' + VERT3 + '"/>',
    chouFleur: OMBRE + '<path d="M10 60c-4-20 8-32 20-30l20 28 20-28c12-2 24 10 20 30-4 18-20 30-40 30S14 78 10 60z" fill="' + VERT + '"/><path d="M50 58 70 30c12-2 24 10 20 30-4 18-20 30-40 30z" fill="' + VERT2 + '"/><g fill="#f7f1dc"><circle cx="36" cy="50" r="13"/><circle cx="62" cy="50" r="13"/><circle cx="50" cy="38" r="14"/><circle cx="42" cy="64" r="12"/><circle cx="59" cy="64" r="12"/></g><g fill="#e3dcc0"><circle cx="50" cy="52" r="5"/><circle cx="38" cy="46" r="3"/><circle cx="62" cy="46" r="3"/><circle cx="46" cy="66" r="3"/><circle cx="58" cy="62" r="3"/><circle cx="52" cy="36" r="3"/></g>',
    artichaut: OMBRE + '<path d="M50 96V70" stroke="' + VERT2 + '" stroke-width="9" stroke-linecap="round"/><ellipse cx="50" cy="48" rx="30" ry="34" fill="#6f9a5a"/>' + rep(4, function (j) { return rep(4 - (j % 2), function (i) { var x = 26 + i * 16 + (j % 2) * 8, y = 66 - j * 15; return '<path d="M' + (x - 10) + ' ' + (y + 8) + 'q10-26 20 0q-10 8-20 0z" fill="' + ((i + j) % 2 ? '#86b36c' : '#7aa862') + '"/>'; }); }) + '<path d="M40 20q10-14 20 0q-10 6-20 0z" fill="#9a7fb0"/>',
    asperge: OMBRE + rep(3, function (i) { var x = 30 + i * 20, y = i === 1 ? 6 : 16; return '<path d="M' + (x - 7) + ' 94V' + (y + 22) + 'q0-16 7-22q7 6 7 22V94z" fill="' + (i === 1 ? '#7fbf5a' : '#6fae4e') + '"/><path d="M' + (x - 7) + ' ' + (y + 22) + 'q0-16 7-22q7 6 7 22q-7-8-14 0z" fill="#8a6fa8"/><path d="M' + (x - 5) + ' ' + (y + 44) + 'l5-7 5 7M' + (x - 5) + ' ' + (y + 62) + 'l5-7 5 7" fill="none" stroke="#4f8a3a" stroke-width="2" stroke-linecap="round"/>'; }) + '<rect x="18" y="66" width="64" height="9" rx="4" fill="#d9a13a"/>',
    betterave: OMBRE + '<path d="M50 34q-8-18-22-22q4 14 14 24zM50 34q-2-20 2-28q8 14 2 28zM52 34q8-16 20-18q-4 14-14 22z" fill="' + VERT + '"/><path d="M50 36q-6-14-16-18M51 36q0-14 2-22M53 36q6-10 14-14" stroke="#b0305a" stroke-width="2.200" fill="none" stroke-linecap="round"/><path d="M50 34c16 0 28 10 28 26 0 14-14 22-22 28l-6 8-6-8c-8-6-22-14-22-28 0-16 12-26 28-26z" fill="#9c2752"/><path d="M50 34c16 0 28 10 28 26 0 14-14 22-22 28l-6 8c2-12 12-22 12-36 0-10-4-20-12-26z" fill="#7f1c40"/><ellipse cx="36" cy="52" rx="4" ry="7" fill="#fff" opacity=".25" transform="rotate(20 36 52)"/>',
    ail: OMBRE + '<path d="M50 30q-2-14 4-22" stroke="#d9cfa8" stroke-width="6" fill="none" stroke-linecap="round"/><path d="M50 26c6 10 30 18 30 40 0 14-12 24-30 24S20 80 20 66c0-22 24-30 30-40z" fill="#f4eedc"/><path d="M50 26c6 10 30 18 30 40 0 14-12 24-30 24 8-6 12-14 12-24 0-14-6-28-12-40z" fill="#e2d9bf"/><path d="M36 50q-6 14-2 32M50 40v50" stroke="#c9b8d6" stroke-width="2.400" fill="none" stroke-linecap="round"/><path d="M40 90q10 6 20 0" stroke="#a8946a" stroke-width="3" fill="none" stroke-linecap="round"/>',
    tournesol: TOURNESOL,
    tulipe: OMBRE + '<path d="M50 94V46" stroke="' + VERT2 + '" stroke-width="5" stroke-linecap="round"/><path d="M50 92C30 84 22 62 26 46q18 14 24 46zM50 92c20-8 28-30 24-46q-18 14-24 46z" fill="' + VERT + '"/><path d="M30 14q-6 30 20 36q26-6 20-36l-10 10-10-14-10 14z" fill="#e5483a"/><path d="M50 10l10 14 10-10q6 30-20 36z" fill="#c9362c"/>',
    pommier: '<path d="M44 94q6-20 2-40h10q-4 20 2 40z" fill="#8a5a34"/><circle cx="50" cy="36" r="28" fill="' + VERT + '"/><circle cx="28" cy="48" r="18" fill="' + VERT2 + '"/><circle cx="72" cy="48" r="18" fill="' + VERT2 + '"/><circle cx="42" cy="28" r="14" fill="' + VERT3 + '"/><g fill="#e5483a"><circle cx="30" cy="46" r="5"/><circle cx="52" cy="40" r="5"/><circle cx="70" cy="50" r="5"/><circle cx="60" cy="22" r="5"/><circle cx="40" cy="60" r="5"/></g>'
  };

  /* ───────── les petites bêtes ───────── */
  var COCCI = '<ellipse cx="50" cy="56" rx="30" ry="27" fill="#e5362c"/><path d="M50 29v54" stroke="#2a2420" stroke-width="2.600"/><path d="M28 38a30 27 0 0 1 44 0q-8-16-22-16T28 38z" fill="#2a2420"/><g fill="#2a2420"><circle cx="35" cy="52" r="5.500"/><circle cx="65" cy="52" r="5.500"/><circle cx="40" cy="70" r="4.500"/><circle cx="60" cy="70" r="4.500"/><circle cx="50" cy="42" r="3"/></g><g fill="#fff"><circle cx="42" cy="28" r="3.400"/><circle cx="58" cy="28" r="3.400"/></g><path d="M44 22q-4-8-10-8M56 22q4-8 10-8" stroke="#2a2420" stroke-width="2.400" fill="none" stroke-linecap="round"/><ellipse cx="36" cy="44" rx="4" ry="7" fill="#fff" opacity=".3" transform="rotate(30 36 44)"/>';
  var ABEILLE = '<g class="ailes"><ellipse cx="38" cy="30" rx="13" ry="20" fill="#dff3ff" opacity=".9" transform="rotate(-24 38 30)"/><ellipse cx="60" cy="28" rx="13" ry="20" fill="#c9e8fa" opacity=".9" transform="rotate(18 60 28)"/></g><ellipse cx="50" cy="60" rx="30" ry="22" fill="#ffc93c"/><path d="M40 39q-5 21 0 42M54 38q-5 22 0 44M67 42q-4 18 0 36" stroke="#3a2c20" stroke-width="7" fill="none" stroke-linecap="round"/><path d="M80 60l10 0" stroke="#3a2c20" stroke-width="4" stroke-linecap="round"/><circle cx="26" cy="56" r="4.500" fill="#3a2c20"/><circle cx="24.500" cy="54.500" r="1.500" fill="#fff"/><path d="M20 66q5 5 11 2" stroke="#3a2c20" stroke-width="2.400" fill="none" stroke-linecap="round"/><path d="M26 40q-6-10-12-8M32 38q-2-10-8-12" stroke="#3a2c20" stroke-width="2.400" fill="none" stroke-linecap="round"/>';
  var LIMACE = '<path d="M10 74q8-22 38-22 20 0 30 12l6-18q2-6 6-4 4 2 2 8l-6 22q-2 10-16 10H18q-10 0-8-8z" fill="#c9824a"/><path d="M18 82h52q14 0 16-10l1-4q-6 8-20 8H12q0 6 6 6z" fill="#a8663a"/><path d="M82 46l-6-14M90 48l2-14" stroke="#c9824a" stroke-width="3.400" stroke-linecap="round"/><circle cx="76" cy="31" r="3.600" fill="#2a2420"/><circle cx="92" cy="33" r="3.600" fill="#2a2420"/><path d="M26 64q10-6 24-4" stroke="#e3a878" stroke-width="3" fill="none" stroke-linecap="round" opacity=".8"/>';
  var CHENILLE = rep(5, function (i) { return '<circle cx="' + (22 + i * 13) + '" cy="' + (66 - (i % 2) * 7) + '" r="11" fill="' + (i % 2 ? '#8fd06a' : '#6fbb52') + '"/>'; }) + '<circle cx="86" cy="56" r="12" fill="#5aa845"/><circle cx="90" cy="53" r="2.600" fill="#2a2420"/><path d="M85 62q4 3 8 0" stroke="#2a2420" stroke-width="2" fill="none" stroke-linecap="round"/><path d="M84 45q-2-8-7-9M92 45q3-7 8-7" stroke="#2a2420" stroke-width="2.200" fill="none" stroke-linecap="round"/><g fill="#f7c531"><circle cx="22" cy="64" r="2.400"/><circle cx="35" cy="57" r="2.400"/><circle cx="48" cy="64" r="2.400"/><circle cx="61" cy="57" r="2.400"/><circle cx="74" cy="64" r="2.400"/></g>';
  var PUCERON = '<ellipse cx="50" cy="56" rx="24" ry="19" fill="#9bd25a"/><ellipse cx="50" cy="60" rx="24" ry="15" fill="#7fbf48"/><circle cx="74" cy="48" r="11" fill="#9bd25a"/><circle cx="78" cy="46" r="2.600" fill="#2a2420"/><path d="M80 40q4-10 12-10M72 38q0-10-6-14" stroke="#4f8a2e" stroke-width="2.400" fill="none" stroke-linecap="round"/><path d="M36 72l-6 12M50 75v12M64 72l6 12" stroke="#4f8a2e" stroke-width="3" stroke-linecap="round"/>';
  var pucerons = '<path d="M50 98V6" stroke="' + VERT + '" stroke-width="9" stroke-linecap="round"/><path d="M50 60C30 60 16 50 12 34q24-4 38 26zM50 40c20 0 34-10 38-26q-24-4-38 26z" fill="' + VERT3 + '"/>' +
    [[42, 24], [56, 34], [43, 46], [57, 58], [44, 70], [56, 80], [50, 14]].map(function (p) { return g(p[0] - 9, p[1] - 9, .18, PUCERON); }).join('');
  Object.assign(I, {
    coccinelle: OMBRE + COCCI,
    abeille: OMBRE + ABEILLE,
    verDeTerre: OMBRE + '<path d="M14 74q4-30 24-30t22 22q2 14 14 14t10-16" stroke="#e58a8a" stroke-width="15" fill="none" stroke-linecap="round"/><path d="M40 44q8 2 12 8M22 60q-2 6-3 12M60 68q4 8 10 10" stroke="#c96a6a" stroke-width="2.400" fill="none" stroke-linecap="round"/><path d="M27 49q6-4 12-4" stroke="#f3b0a8" stroke-width="6" fill="none" stroke-linecap="round"/><circle cx="83" cy="62" r="2.400" fill="#2a2420"/><path d="M80 68q3 2 6 0" stroke="#2a2420" stroke-width="1.800" fill="none" stroke-linecap="round"/>',
    herisson: OMBRE + '<path d="M14 76C8 44 30 22 56 26c18 2 28 16 30 34l-30 18z" fill="#7a5a3a"/><path d="M20 40l-8-8M30 30l-4-11M44 24l0-12M58 25l5-11M70 32l9-8M16 54l-11-3M14 68l-10 2" stroke="#5c4028" stroke-width="5" stroke-linecap="round"/><path d="M30 46l-4-8M42 40l-1-9M54 40l3-9M36 58l-6-6M48 54l-2-8M28 68l-8-3" stroke="#a8845a" stroke-width="3.400" stroke-linecap="round"/><path d="M44 80c0-18 16-28 30-24 8 2 16 12 22 20-4 6-12 8-20 8H50q-6 0-6-4z" fill="#e3c39a"/><circle cx="96" cy="76" r="4" fill="#2a2420"/><circle cx="76" cy="66" r="3" fill="#2a2420"/><ellipse cx="60" cy="62" rx="5" ry="6" fill="#c9a274"/><path d="M52 86v6M68 86v6" stroke="#c9a274" stroke-width="5" stroke-linecap="round"/>',
    mesange: OMBRE + '<path d="M22 70l-14 12 20-4z" fill="#3f78c4"/><ellipse cx="46" cy="62" rx="27" ry="23" fill="#ffd447"/><path d="M24 50c4-10 16-12 28-6 8 6 10 18 4 28-14 2-28-6-32-22z" fill="#5b9ad6"/><circle cx="66" cy="38" r="18" fill="#fff"/><path d="M48 36a18 18 0 0 1 36 0q-18-10-36 0z" fill="#3f78c4"/><path d="M49 38h34" stroke="#26397a" stroke-width="3.400" stroke-linecap="round"/><circle cx="72" cy="38" r="2.800" fill="#1e2440"/><path d="M83 40l11 3-11 4z" fill="#3a3a3a"/><path d="M62 54q5 5 10 0" stroke="#26397a" stroke-width="3" fill="none" stroke-linecap="round"/><path d="M42 84v8M54 84v8" stroke="#6b5a4a" stroke-width="3" stroke-linecap="round"/>',
    crapaud: OMBRE + '<path d="M12 78q-2-34 38-36 40 2 38 36-38 14-76 0z" fill="#8a9a4a"/><path d="M20 82q30 8 60 0-30 12-60 0z" fill="#d9cf9a"/><circle cx="32" cy="40" r="11" fill="#8a9a4a"/><circle cx="68" cy="40" r="11" fill="#8a9a4a"/><circle cx="32" cy="38" r="6" fill="#f7c531"/><circle cx="68" cy="38" r="6" fill="#f7c531"/><ellipse cx="32" cy="38" rx="4" ry="2" fill="#2a2420"/><ellipse cx="68" cy="38" rx="4" ry="2" fill="#2a2420"/><path d="M34 62q16 8 32 0" stroke="#4f5a26" stroke-width="3" fill="none" stroke-linecap="round"/><g fill="#6f7f36"><circle cx="24" cy="62" r="3"/><circle cx="76" cy="60" r="3"/><circle cx="50" cy="50" r="2.400"/><circle cx="62" cy="72" r="2.400"/><circle cx="38" cy="74" r="2.400"/></g><path d="M12 78q-6 6 2 10h14M88 78q6 6-2 10H74" fill="#8a9a4a"/>',
    puceron: OMBRE + PUCERON,
    limace: OMBRE + LIMACE,
    escargot: OMBRE + '<path d="M8 82q0-12 14-12h50q8 0 10-12l2-10q2-6 6-4t3 8l-5 24q-2 10-14 10H16q-8 0-8-4z" fill="#d9b88a"/><path d="M84 46l-5-13M92 48l2-13" stroke="#d9b88a" stroke-width="3.400" stroke-linecap="round"/><circle cx="78" cy="31" r="3.400" fill="#2a2420"/><circle cx="94" cy="33" r="3.400" fill="#2a2420"/><circle cx="42" cy="52" r="27" fill="#b9773a"/><path d="M42 52m-18 0a18 18 0 1 0 36 0a14 14 0 1 0-28 0a9 9 0 1 0 18 0a5 5 0 1 0-10 0" fill="none" stroke="#7a4a22" stroke-width="3.400" stroke-linecap="round"/><ellipse cx="30" cy="40" rx="5" ry="8" fill="#fff" opacity=".25" transform="rotate(35 30 40)"/>',
    chenille: OMBRE + CHENILLE,
    // les scènes où un ami du jardin est attendu
    scPucerons: pucerons,
    scFleur: '<path d="M50 98V52" stroke="' + VERT + '" stroke-width="7" stroke-linecap="round"/><path d="M50 84C34 84 24 76 20 64q20-2 30 20zM50 74c16 0 26-8 30-20q-20-2-30 20z" fill="' + VERT3 + '"/>' + rep(6, function (i) { return '<ellipse cx="50" cy="16" rx="11" ry="17" fill="' + (i % 2 ? '#ff9ec4' : '#ff86b4') + '" transform="rotate(' + i * 60 + ' 50 38)"/>'; }) + '<circle cx="50" cy="38" r="11" fill="#ffd447"/><g fill="#f0a81e"><circle cx="46" cy="35" r="2"/><circle cx="54" cy="36" r="2"/><circle cx="50" cy="42" r="2"/></g>',
    scTerre: '<rect x="6" y="30" width="88" height="64" rx="10" fill="' + TERRE + '"/><path d="M6 44q22-8 44 0t44 0V40a10 10 0 0 0-10-10H16A10 10 0 0 0 6 40z" fill="#6fbb52"/><path d="M18 74q10-16 24-8t22-6 16 8" stroke="#4a2c14" stroke-width="9" fill="none" stroke-linecap="round" opacity=".55"/><g fill="#b98a5a"><circle cx="24" cy="56" r="3"/><circle cx="74" cy="84" r="3"/><circle cx="52" cy="86" r="2.400"/><circle cx="82" cy="58" r="2.400"/></g><path d="M40 30q-2-12-8-16M44 30q2-14 8-18M70 30q0-10 6-14" stroke="#5aa845" stroke-width="3" fill="none" stroke-linecap="round"/>',
    scLimaces: g(4, 10, .9, SALADE) + '<path d="M60 40q8-4 12 4-8 4-12-4zM26 70q6-6 12 0-6 6-12 0z" fill="#fff8e6"/>' + g(52, 58, .4, LIMACE) + g(4, 28, .36, LIMACE),
    scChenilles: g(4, 10, .9, SALADE.replace(/#5aa845/g, '#6f9fb0').replace(/#3f8a3a/g, '#4f7f92').replace(/#8fd06a/g, '#a8cdd6').replace('#b9e88a', '#d3e8ea')) + '<path d="M22 52q8-4 10 6-8 2-10-6zM66 70q8-2 8 6-8 2-8-6z" fill="#fff8e6"/>' + g(50, 20, .42, CHENILLE) + g(10, 54, .38, CHENILLE)
  });

  /* ───────── le compost et ce qu'on y met (ou pas) ───────── */
  function bac(dedans) {
    return '<path d="M14 40h72l-4 54H18z" fill="#6b4326"/>' + dedans + rep(4, function (i) { return '<rect x="' + (15 + i * .8) + '" y="' + (52 + i * 11) + '" width="' + (70 - i * 1.6) + '" height="7" rx="2" fill="' + (i % 2 ? '#c98a4a' : '#d99a5a') + '"/>'; }) + '<rect x="12" y="40" width="8" height="56" rx="2" fill="#a8703a"/><rect x="80" y="40" width="8" height="56" rx="2" fill="#a8703a"/>';
  }
  Object.assign(I, {
    epluchures: OMBRE + '<path d="M16 70q4-30 30-34 10 22-6 44z" fill="#f28c28"/><path d="M22 68q4-20 20-26" stroke="#ffc27a" stroke-width="3" fill="none" stroke-linecap="round"/><path d="M48 84q-2-28 22-40 14 18 2 42z" fill="#d9aa62"/><path d="M54 80q0-18 14-28" stroke="#f3deb0" stroke-width="3" fill="none" stroke-linecap="round"/><path d="M30 30q10-16 26-8-6 14-26 8z" fill="#c9d84a"/><path d="M64 34q8-12 22-6-6 12-22 6z" fill="#e5483a"/>',
    trognon: OMBRE + '<path d="M30 24q20-10 40 0-4 8-8 14 0 12 0 24 4 6 8 14-20 10-40 0 4-8 8-14 0-12 0-24-4-6-8-14z" fill="#f7efc9"/><path d="M30 24q20-10 40 0-3 6-6 10-14-6-28 0-3-4-6-10z" fill="#e5483a"/><path d="M30 76q20 10 40 0-3-6-6-10-14 6-28 0-3 4-6 10z" fill="#c9362c"/><path d="M50 22q0-8 4-12" stroke="#7a4a22" stroke-width="4" stroke-linecap="round" fill="none"/><ellipse cx="46" cy="48" rx="2.400" ry="4" fill="#5c3616"/><ellipse cx="54" cy="54" rx="2.400" ry="4" fill="#5c3616"/>',
    feuillesMortes: OMBRE + '<path d="M20 60Q10 40 26 24q8 8 8 16 6-6 12-4-2 10-8 14 6 2 8 8-14 8-26 2z" fill="#e8843a"/><path d="M22 58q8-14 10-30" stroke="#b9531f" stroke-width="2" fill="none" stroke-linecap="round"/><path d="M48 84q-6-22 12-38 6 10 4 18 8-4 14 0-4 10-10 12 6 4 6 10-14 6-26-2z" fill="#f2b53c"/><path d="M50 82q10-14 12-32" stroke="#c98a1e" stroke-width="2" fill="none" stroke-linecap="round"/><path d="M58 40q0-18 16-26 6 16-16 26z" fill="#d2562c"/>',
    marcCafe: OMBRE + '<path d="M14 36h72L62 90H38z" fill="#f4eedc"/><path d="M50 36h36L62 90H50z" fill="#e2d9bf"/><path d="M22 44h56L60 84H40z" fill="#5c3616"/><path d="M26 48h48l-4 10H30z" fill="#7a4a22"/><g fill="#3b2410"><circle cx="40" cy="64" r="2"/><circle cx="54" cy="70" r="2"/><circle cx="48" cy="60" r="1.600"/><circle cx="58" cy="60" r="1.600"/></g>',
    coquilleOeuf: OMBRE + '<path d="M18 62c0-22 12-40 22-40 8 0 16 10 20 24l-8 6-6-8-8 8-8-6-6 8z" fill="#f7ead2"/><path d="M18 62l6-8 6 8 8-6 8 8 6-8 8 6 2-4c2 6 2 10 2 14 0 14-10 22-24 22S18 76 18 62z" fill="#efdcb8"/><path d="M62 78c8 2 18-2 22-10 2-6 0-14-4-20l-4 6-6-4-2 8-6-2z" fill="#f7ead2"/>',
    bouteille: OMBRE + '<rect x="42" y="6" width="16" height="10" rx="3" fill="#3f78c4"/><path d="M40 16h20v8c8 6 10 12 10 20v40q0 8-8 8H38q-8 0-8-8V44c0-8 2-14 10-20z" fill="#bfe6ff" opacity=".85"/><path d="M60 16v8c8 6 10 12 10 20v40q0 8-8 8h-6q6-2 6-10V44c0-8-2-14-8-20v-8z" fill="#8fcaf0" opacity=".8"/><rect x="30" y="50" width="40" height="18" fill="#3f78c4"/><path d="M36 30q-2 6-2 14" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".8"/>',
    canette: OMBRE + '<path d="M30 20q0-8 8-8h24q8 0 8 8v62q0 8-8 8H38q-8 0-8-8z" fill="#d94a3a"/><path d="M58 12h4q8 0 8 8v62q0 8-8 8h-4z" fill="#b9362c"/><ellipse cx="50" cy="14" rx="18" ry="5" fill="#d9dde2"/><ellipse cx="50" cy="14" rx="6" ry="2" fill="#8a9098"/><path d="M30 40q20 10 40 0v14q-20 10-40 0z" fill="#fff" opacity=".9"/><path d="M36 22v8" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".6"/>',
    pile: OMBRE + '<g transform="rotate(20 50 50)"><rect x="44" y="8" width="12" height="8" rx="2" fill="#b0b6bd"/><rect x="34" y="14" width="32" height="76" rx="6" fill="#3a3a3a"/><rect x="34" y="14" width="32" height="26" rx="6" fill="#e8a02a"/><rect x="34" y="30" width="32" height="10" fill="#e8a02a"/><path d="M50 50l-7 14h6l-3 12 10-16h-6l4-10z" fill="#ffd447"/><rect x="58" y="14" width="8" height="76" rx="4" fill="#000" opacity=".2"/></g>',
    compost1: bac('<path d="M18 46q10-18 32-14 22-6 32 14z" fill="#8fd06a"/><path d="M26 40q8-12 20-6-6 10-20 6z" fill="#f28c28"/><path d="M52 36q10-10 22 0-10 8-22 0z" fill="#e5483a"/><path d="M40 30q8-8 16-2-6 8-16 2z" fill="#f2b53c"/><path d="M64 44q6-8 14-2-6 6-14 2z" fill="#d9aa62"/>'),
    compost2: bac('<path d="M18 48q10-14 32-10 22-4 32 10z" fill="#8a6a3a"/><path d="M28 44q6-8 14-4" stroke="#b98a4a" stroke-width="4" fill="none" stroke-linecap="round"/><path d="M30 38q6-8 12 0t12 0" stroke="#e58a8a" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M58 44q6-6 12 0t10-2" stroke="#f3a0a0" stroke-width="4.500" fill="none" stroke-linecap="round"/><ellipse cx="52" cy="32" rx="6" ry="4" fill="#6f6f78"/><path d="M48 32h8M50 29v6M54 29v6" stroke="#4a4a52" stroke-width="1.200"/>'),
    compost3: bac('<path d="M18 50q10-10 32-8 22-2 32 8z" fill="#3b2410"/><g fill="#5c3a1c"><circle cx="30" cy="46" r="2"/><circle cx="44" cy="44" r="2"/><circle cx="58" cy="45" r="2"/><circle cx="70" cy="47" r="2"/></g>') + '<path d="M70 6v34" stroke="#a8703a" stroke-width="5" stroke-linecap="round"/><path d="M62 30h16l-2 16q-6 6-12 0z" fill="#9aa2aa"/>',
    compost4: '<path d="M6 80q44-14 88 0v14H6z" fill="' + TERRE + '"/><path d="M26 78q24-12 48 0-24 8-48 0z" fill="#3b2410"/><path d="M50 78V30" stroke="' + VERT2 + '" stroke-width="5" stroke-linecap="round"/><path d="M50 62C36 62 26 54 22 42q18-2 28 20zM50 50c14 0 24-8 28-20q-18-2-28 20z" fill="' + VERT + '"/><circle cx="40" cy="30" r="9" fill="#e5483a"/><circle cx="60" cy="22" r="8" fill="#e5483a"/><circle cx="52" cy="38" r="7" fill="#f28c28"/><g fill="#ffd447"><path d="M14 20l2 5 5 2-5 2-2 5-2-5-5-2 5-2zM84 44l1.500 4 4 1.500-4 1.500-1.500 4-1.500-4-4-1.500 4-1.500z"/></g>'
  });

  /* ───────── les paniers où l'on trie, les outils, les signes ───────── */
  var GOUTTE = '<path d="M50 10C36 34 24 48 24 64a26 26 0 0 0 52 0c0-16-12-30-26-54z" fill="#4fb0e8"/><path d="M36 62a14 14 0 0 0 10 16" stroke="#fff" stroke-width="5" fill="none" stroke-linecap="round" opacity=".7"/>';
  var SOLEIL = '<g stroke="#ffb52e" stroke-width="7" stroke-linecap="round">' + rep(8, function (i) { return '<path d="M50 8v12" transform="rotate(' + i * 45 + ' 50 50)"/>'; }) + '</g><circle cx="50" cy="50" r="24" fill="#ffd447"/><circle cx="42" cy="46" r="3" fill="#b9762a"/><circle cx="58" cy="46" r="3" fill="#b9762a"/><path d="M42 56q8 7 16 0" stroke="#b9762a" stroke-width="3" fill="none" stroke-linecap="round"/>';
  var GRAINE = '<ellipse cx="50" cy="50" rx="20" ry="30" fill="#b9773a" transform="rotate(30 50 50)"/><ellipse cx="44" cy="44" rx="6" ry="12" fill="#e3a868" opacity=".8" transform="rotate(30 44 44)"/>';
  Object.assign(I, {
    goutte: GOUTTE, soleil: SOLEIL, graine: GRAINE,
    arrosoir: '<path d="M30 40h40v40q0 8-8 8H38q-8 0-8-8z" fill="#3f9ad6"/><path d="M58 40h12v40q0 8-8 8h-4z" fill="#2f7fb8"/><rect x="26" y="34" width="48" height="9" rx="4" fill="#5bb4ec"/><path d="M70 54q20-2 20 14t-20 12" stroke="#2f7fb8" stroke-width="6" fill="none" stroke-linecap="round"/><path d="M30 62 10 36" stroke="#3f9ad6" stroke-width="8" stroke-linecap="round"/><path d="M2 38l14-12 4 6-12 12z" fill="#5bb4ec"/><path d="M38 50v24" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".5"/>',
    sachet: '<path d="M24 14h52v76H24z" fill="#fff8e6"/><path d="M24 14h52v14H24z" fill="#e5483a"/><path d="M24 14l4 5 4-5 4 5 4-5 4 5 4-5 4 5 4-5 4 5 4-5 4 5 4-5 4 5 4-5v-4H24z" fill="#c9362c"/><rect x="24" y="14" width="52" height="76" fill="none" stroke="#d9c9a0" stroke-width="2"/>' + g(32, 34, .36, GRAINE) + g(46, 50, .3, GRAINE, 40) + g(36, 60, .26, GRAINE, -30),
    bulbe: '<path d="M50 14c10 12 28 24 28 46 0 16-12 26-28 26S22 76 22 60c0-22 18-34 28-46z" fill="#b9773a"/><path d="M50 14c10 12 28 24 28 46 0 16-12 26-28 26 10-8 14-18 14-30 0-14-6-28-14-42z" fill="#9a5f2a"/><path d="M38 86l-3 9M46 88l-1 9M54 88l1 9M62 86l3 9" stroke="#d9c9a0" stroke-width="2.400" stroke-linecap="round"/><path d="M40 40q-6 14-2 30" stroke="#e3a868" stroke-width="3" fill="none" stroke-linecap="round" opacity=".7"/>',
    thermometre: '<rect x="40" y="8" width="20" height="62" rx="10" fill="#fff" stroke="#9aa2aa" stroke-width="3"/><circle cx="50" cy="76" r="16" fill="#fff" stroke="#9aa2aa" stroke-width="3"/><circle cx="50" cy="76" r="11" fill="#e5483a"/><rect x="46" y="30" width="8" height="46" rx="4" fill="#e5483a"/><path d="M64 20h8M64 32h6M64 44h8" stroke="#9aa2aa" stroke-width="3" stroke-linecap="round"/>',
    flocon: '<g stroke="#6fb4e8" stroke-width="6" stroke-linecap="round" fill="none"><path d="M50 8v84M13.600 29l72.800 42M13.600 71l72.800-42"/><path d="M38 14l12 12 12-12M38 86l12-12 12 12M10 44l16 4-4-16M90 56l-16-4 4 16M22 70l4-16-16 4M78 30l-4 16 16-4"/></g>',
    placard: '<rect x="12" y="14" width="76" height="78" rx="6" fill="#4a3a5a"/><rect x="18" y="20" width="64" height="66" rx="3" fill="#2a2038"/><path d="M50 20v66" stroke="#4a3a5a" stroke-width="3"/><circle cx="44" cy="54" r="3" fill="#b9a8d6"/><circle cx="56" cy="54" r="3" fill="#b9a8d6"/><path d="M28 34q6-6 12 0M62 68l4 4 4-4" stroke="#6b5a8a" stroke-width="2.400" fill="none" stroke-linecap="round"/>',
    // où ça pousse
    sousTerre: '<rect x="6" y="10" width="88" height="80" rx="12" fill="' + TERRE + '"/><path d="M6 36q22-8 44 0t44 0V22a12 12 0 0 0-12-12H18A12 12 0 0 0 6 22z" fill="#bfe6ff"/><path d="M6 40q22-8 44 0t44 0v-8q-22 8-44 0t-44 0z" fill="#6fbb52"/><path d="M50 50v14M40 64l10 14 10-14" fill="none" stroke="#fff8e6" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/>',
    surTerre: '<rect x="6" y="10" width="88" height="80" rx="12" fill="#bfe6ff"/><path d="M6 70q22-8 44 0t44 0v8a12 12 0 0 1-12 12H18A12 12 0 0 1 6 78z" fill="' + TERRE + '"/><path d="M6 70q22-8 44 0t44 0v-7q-22 8-44 0t-44 0z" fill="#6fbb52"/><path d="M50 64V44" stroke="' + VERT2 + '" stroke-width="5" stroke-linecap="round"/><path d="M50 56C38 56 30 50 28 40q14-2 22 16zM50 48c12 0 20-6 22-16q-14-2-22 16z" fill="' + VERT + '"/>',
    arbre: '<rect x="6" y="10" width="88" height="80" rx="12" fill="#bfe6ff"/><path d="M6 78q44-10 88 0a12 12 0 0 1-12 12H18A12 12 0 0 1 6 78z" fill="#6fbb52"/><path d="M45 84q4-16 1-30h8q-3 14 1 30z" fill="#8a5a34"/><circle cx="50" cy="38" r="22" fill="' + VERT + '"/><circle cx="34" cy="46" r="14" fill="' + VERT2 + '"/><circle cx="66" cy="46" r="14" fill="' + VERT2 + '"/><g fill="#e5483a"><circle cx="38" cy="42" r="4"/><circle cx="56" cy="32" r="4"/><circle cx="64" cy="48" r="4"/></g>',
    // à la cuisine
    coupe: '<path d="M14 50h72q0 26-28 30v6h12v6H30v-6h12v-6Q14 76 14 50z" fill="#f7c9d6"/><path d="M50 50h36q0 26-28 30v6h12v6H50z" fill="#eaa8bd"/>' + g(14, 14, .4, POMME) + g(46, 18, .36, POMME.replace(/#e5483a/g, '#c9d84a').replace(/#c9362c/g, '#aebd32')) + g(32, 6, .34, POMME.replace(/#e5483a/g, '#f28c28').replace(/#c9362c/g, '#de7418')),
    cagette: '<path d="M30 50q-4-22-16-30 4 18 8 30zM48 50q0-26 6-36 6 16 2 36zM66 50q8-20 22-24-6 16-14 26z" fill="' + VERT + '"/><path d="M40 50q-2-16 2-26 8 10 6 26z" fill="#f28c28"/><path d="M60 52q-2-14 6-22 6 10 2 22z" fill="#e8436f"/><path d="M8 50h84l-6 40H14z" fill="#d99a5a"/><path d="M10 60h80M12 72h76" stroke="#a8703a" stroke-width="3"/><path d="M30 50l2 40M50 50v40M70 50l-2 40" stroke="#a8703a" stroke-width="3"/>',
    // amis ou gourmands
    ami: '<path d="M50 88C20 66 10 50 10 34a20 20 0 0 1 40-6 20 20 0 0 1 40 6c0 16-10 32-40 54z" fill="#6fbb52"/><path d="M36 48l10 10 20-22" fill="none" stroke="#fff" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/>',
    gourmand: '<path d="M50 94C20 84 8 54 14 22q10 6 18 4 6-10 18-16 12 6 18 16 8 2 18-4 6 32-24 44 8-4 12 2-6 2-8 8-6-8-16-6z" fill="#8fd06a"/><path d="M50 94V30" stroke="' + VERT2 + '" stroke-width="3" stroke-linecap="round"/><g fill="#fff8e6"><circle cx="78" cy="40" r="11"/><circle cx="68" cy="26" r="7"/><circle cx="26" cy="56" r="9"/><circle cx="36" cy="70" r="5"/></g>',
    bacCompost: bac('<path d="M18 46q10-14 32-10 22-4 32 10z" fill="#5c3a1c"/>') + '<path d="M38 20a12 12 0 1 1 3 16" fill="none" stroke="#5aa845" stroke-width="5" stroke-linecap="round"/><path d="M34 12v10h10" fill="none" stroke="#5aa845" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>',
    poubelle: '<path d="M22 30h56l-5 58q-1 6-7 6H34q-6 0-7-6z" fill="#8a9098"/><path d="M60 30h18l-5 58q-1 6-7 6h-6z" fill="#6f757d"/><rect x="16" y="20" width="68" height="12" rx="5" fill="#a8aeb6"/><rect x="40" y="12" width="20" height="10" rx="4" fill="#a8aeb6"/><path d="M36 42l3 40M50 42v40M64 42l-3 40" stroke="#5a6068" stroke-width="4" stroke-linecap="round"/>',
    // les six parties de la plante
    racine: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#c9965a"/><path d="M50 8v30M50 38q-4 26-18 44M50 38q4 26 18 44M50 38v52M46 56q-14 4-24 2M54 56q14 4 24 2M44 70q-8 8-10 14M56 70q8 8 10 14" stroke="#fff8e6" stroke-width="5" fill="none" stroke-linecap="round"/>',
    tige: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#d3efc0"/><path d="M50 92V8" stroke="' + VERT2 + '" stroke-width="10" stroke-linecap="round"/><path d="M50 60q-10-4-16-14M50 40q10-4 16-14" stroke="' + VERT2 + '" stroke-width="5" fill="none" stroke-linecap="round"/>',
    feuille: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#d3efc0"/><path d="M22 80C14 44 40 16 82 18 84 60 56 86 22 80z" fill="' + VERT + '"/><path d="M22 80Q50 50 76 24M40 62l-4-18M54 48l-2-16M46 56l18 4M60 42l14 2" stroke="' + VERT2 + '" stroke-width="3.400" fill="none" stroke-linecap="round"/>',
    fleur: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#fde3ee"/>' + rep(6, function (i) { return '<ellipse cx="50" cy="26" rx="11" ry="17" fill="' + (i % 2 ? '#ff9ec4' : '#ff86b4') + '" transform="rotate(' + i * 60 + ' 50 50)"/>'; }) + '<circle cx="50" cy="50" r="11" fill="#ffd447"/>',
    fruit: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#ffe7c2"/><circle cx="50" cy="54" r="30" fill="#e5483a"/><path d="M50 24a30 30 0 0 1 0 60q14-12 14-30t-14-30z" fill="#c9362c"/><ellipse cx="50" cy="54" rx="16" ry="20" fill="#f7a08a"/><g fill="#fff3c9"><ellipse cx="44" cy="46" rx="2.600" ry="4"/><ellipse cx="56" cy="48" rx="2.600" ry="4"/><ellipse cx="46" cy="60" rx="2.600" ry="4"/><ellipse cx="56" cy="62" rx="2.600" ry="4"/></g><path d="M44 22q6 6 12 0" stroke="' + VERT2 + '" stroke-width="5" fill="none" stroke-linecap="round"/>',
    graines: '<rect x="6" y="6" width="88" height="88" rx="14" fill="#f3e3c2"/>' + g(18, 14, .36, GRAINE) + g(52, 20, .4, GRAINE, 50) + g(24, 52, .42, GRAINE, -20) + g(54, 56, .34, GRAINE, 15)
  });

  /* ───────── la plante qui pousse, cadre 200 × 260, la terre vue en coupe ───────── */
  // h : hauteur ; n : feuilles ; L : longueur d'une feuille ; rond : feuille plus ou moins large ; fl : où sont les fleurs (place sur la tige, côté)
  var ESPECES = {
    haricot: { H: 122, n: 6, L: 42, rond: .42, vert: '#5aa845', petale: '#ffffff', fl: [[.5, 1], [.7, -1], [.9, 1]] },
    tomate: { H: 130, n: 7, L: 44, rond: .32, vert: '#4f9a3e', petale: '#ffd447', fl: [[.45, -1], [.66, 1], [.86, -1]] },
    tournesol: { H: 138, n: 6, L: 46, rond: .5, vert: '#5aa845', petale: '#ffc93c', fl: [] },
    radis: {}, citrouille: {}, tulipe: {}
  };
  function feuille(x, y, ang, L, l, coul, nerv) {
    if (L < 1) return '';
    return '<g transform="translate(' + r1(x) + ' ' + r1(y) + ') rotate(' + r1(ang) + ')"><path d="M0 0Q' + r1(L * .35) + ' ' + r1(-l) + ' ' + r1(L) + ' 0Q' + r1(L * .35) + ' ' + r1(l) + ' 0 0Z" fill="' + coul + '"/><path d="M1 0H' + r1(L * .8) + '" stroke="' + nerv + '" stroke-width="1.200" stroke-linecap="round" opacity=".45"/></g>';
  }
  function sol(o) {
    var s = '';
    if (o.pot) {
      s = '<path d="M36 ' + (SOL + 6) + 'h128l-14 70H50z" fill="#d9773f"/><path d="M130 ' + (SOL + 6) + 'h34l-14 70h-26z" fill="#c2622f"/><rect x="30" y="' + (SOL - 6) + '" width="140" height="16" rx="6" fill="#e88a52"/>' +
        '<path d="M56 ' + (SOL + 14) + 'h88l-9 54H65z" fill="' + (o.mouille ? TERRE2 : TERRE) + '"/><ellipse cx="100" cy="' + (SOL - 1) + '" rx="62" ry="5" fill="' + (o.mouille ? '#5a3820' : '#7a4e2c') + '"/>';
    } else {
      s = '<path d="M0 ' + SOL + 'Q50 ' + (SOL - 5) + ' 100 ' + SOL + 'T200 ' + SOL + 'V260H0Z" fill="' + (o.mouille ? TERRE2 : TERRE) + '"/><path d="M0 236Q60 226 110 236T200 232V260H0Z" fill="#000" opacity=".13"/>' +
        '<g fill="#b98a5a" opacity=".8"><circle cx="24" cy="214" r="3.500"/><circle cx="168" cy="222" r="4"/><circle cx="142" cy="246" r="3"/><circle cx="52" cy="244" r="2.600"/><circle cx="180" cy="198" r="2.400"/></g>' +
        (o.neige ? '<path d="M0 ' + (SOL + 3) + 'Q50 ' + (SOL - 2) + ' 100 ' + (SOL + 3) + 'T200 ' + (SOL + 3) + 'V' + (SOL - 8) + 'Q150 ' + (SOL - 16) + ' 100 ' + (SOL - 9) + 'T0 ' + (SOL - 9) + 'Z" fill="#fff"/>'
          : '<path d="M8 ' + (SOL - 1) + 'q-2-12-8-16 8 2 10 16zM14 ' + SOL + 'q2-14 8-18-2 8-4 18zM182 ' + SOL + 'q-2-12-8-16 8 2 10 16zM190 ' + SOL + 'q2-14 8-18-2 8-4 18z" fill="#6fbb52"/>');
    }
    if (o.trou != null) s += '<ellipse cx="' + o.trou + '" cy="' + (SOL + 4) + '" rx="13" ry="9" fill="#4a2c14"/>';
    return s;
  }
  function graineEnTerre(x, y, t) { return t < .3 ? '<ellipse cx="' + x + '" cy="' + y + '" rx="6" ry="4.200" fill="#b9773a" opacity="' + r1(1 - seg(t, .16, .3)) + '" transform="rotate(-20 ' + x + ' ' + y + ')"/>' : ''; }
  function racines(x, y, k, prof) {
    if (k <= 0) return '';
    var p = prof * k, s = '<path d="M' + x + ' ' + y + 'q3 ' + r1(p * .5) + ' -1 ' + r1(p);
    if (k > .35) s += 'M' + x + ' ' + r1(y + p * .3) + 'q' + r1(-10 * k) + ' ' + r1(6 * k) + ' ' + r1(-18 * k) + ' ' + r1(16 * k) + 'M' + x + ' ' + r1(y + p * .45) + 'q' + r1(10 * k) + ' ' + r1(5 * k) + ' ' + r1(17 * k) + ' ' + r1(14 * k);
    if (k > .7) s += 'M' + (x - 1) + ' ' + r1(y + p * .7) + 'q' + r1(-8 * k) + ' ' + r1(3 * k) + ' ' + r1(-12 * k) + ' ' + r1(9 * k);
    return s + '" stroke="#f3e3c2" stroke-width="2.200" fill="none" stroke-linecap="round"/>';
  }
  function fleurSimple(x, y, k, coul, coeur) {
    if (k <= 0) return '';
    return '<g transform="translate(' + r1(x) + ' ' + r1(y) + ') scale(' + r1(k * 100) / 100 + ')">' + rep(5, function (i) { return '<ellipse cx="0" cy="-6.500" rx="4.400" ry="6" fill="' + coul + '" transform="rotate(' + i * 72 + ')"/>'; }) + '<circle r="3.600" fill="' + (coeur || '#f7b21e') + '"/></g>';
  }
  function tete(x, y, bouton, ouvert) {                       // la fleur du tournesol : un bouton vert, puis les pétales
    var s = '';
    if (ouvert > 0) s += rep(14, function (i) { return '<ellipse cx="' + r1(x) + '" cy="' + r1(y - 10 - 12 * ouvert) + '" rx="' + r1(5.5 * ouvert) + '" ry="' + r1(13 * ouvert) + '" fill="' + (i % 2 ? '#ffc93c' : '#f7b21e') + '" transform="rotate(' + r1(i * 25.7) + ' ' + r1(x) + ' ' + r1(y) + ')"/>'; });
    s += '<circle cx="' + r1(x) + '" cy="' + r1(y) + '" r="' + r1(4 + 6 * bouton + 6 * ouvert) + '" fill="' + mel('#6fae4e', '#7a4a22', ouvert) + '"/>';
    if (ouvert > .5) s += '<circle cx="' + r1(x) + '" cy="' + r1(y) + '" r="' + r1(9 * ouvert) + '" fill="#5c3616"/>';
    return s;
  }

  function aTige(type, t, o) {
    var c = ESPECES[type], soif = o.soif || 0, pale = o.pale || 0, k = doux(seg(t, .12, .72));
    var H = c.H * (1 + pale * .4), h = H * k, x0 = o.x || 100, y0 = SOL + 2;
    var vert = mel(mel(c.vert, '#b39a4a', soif * .85), '#ece6a2', pale * .9), nerv = mel(VERT2, '#8a7a3a', Math.max(soif, pale));
    var P1 = [x0 + 5 - pale * 14, y0 - h * .55], P2 = [x0 + soif * h * .5 + pale * h * .16, y0 - h + soif * h * .34];
    function pt(u) { var a = (1 - u) * (1 - u), b = 2 * u * (1 - u), d = u * u; return [a * x0 + b * P1[0] + d * P2[0], a * y0 + b * P1[1] + d * P2[1]]; }
    var s = graineEnTerre(x0, 205, t) + racines(x0, 205, doux(seg(t, .04, .6)) * (1 - soif * .2), o.pot ? 34 : 44), i, p, a, q;
    if (t > .08) s += '<path d="M' + x0 + ' 205V' + y0 + '" stroke="#e9e6c0" stroke-width="2.600" stroke-linecap="round"/>';
    if (h < 1) return s;
    s += '<path d="M' + x0 + ' ' + y0 + 'Q' + r1(P1[0]) + ' ' + r1(P1[1]) + ' ' + r1(P2[0]) + ' ' + r1(P2[1]) + '" stroke="' + mel(vert, '#2f6e2e', .25 * (1 - pale)) + '" stroke-width="' + r1((3 + 4 * k) * (1 - pale * .45)) + '" fill="none" stroke-linecap="round"/>';
    // les deux premières petites feuilles rondes (les cotylédons), puis les vraies feuilles, une à une
    if (k < .55) { p = pt(Math.min(1, 12 / Math.max(h, 12))); a = Math.min(1, h / 12) * (1 - seg(k, .4, .55)); s += feuille(p[0], p[1], -25 + soif * 60, 12 * a, 5 * a, vert, nerv) + feuille(p[0], p[1], -155 - soif * 60, 12 * a, 5 * a, vert, nerv); }
    for (i = 0; i < c.n; i++) {
      var u = (i + 1.2) / (c.n + 1); a = doux(seg(k, u * .82, u * .82 + .3)); if (a <= 0) continue;
      p = pt(u); q = c.L * a * (1 - pale * .6) * (1 - i * .04);
      s += feuille(p[0], p[1], i % 2 ? -30 + soif * 95 + i * 2 : -150 - soif * 95 - i * 2, q, q * c.rond * (1 - soif * .35), i % 3 === 1 ? mel(vert, '#ffffff', .12) : vert, nerv);
    }
    if (type === 'tournesol') { s += tete(P2[0], P2[1] - 2, seg(t, .5, .7), doux(seg(t, .74, 1))); return s; }
    // les fleurs, puis les fruits qui prennent leur place
    var f = doux(seg(t, .6, .76)), fr = doux(seg(t, .8, .96)), mur = seg(t, .9, 1);
    if (!soif && !pale) c.fl.forEach(function (z) {
      var b = pt(z[0]), x = b[0] + z[1] * 15, y = b[1] - 4;
      if (f > 0) s += '<path d="M' + r1(b[0]) + ' ' + r1(b[1]) + 'Q' + r1(b[0] + z[1] * 8) + ' ' + r1(b[1] - 8) + ' ' + r1(x) + ' ' + r1(y) + '" stroke="' + vert + '" stroke-width="1.800" fill="none"/>';
      if (type === 'tomate') { if (fr > 0) s += '<circle cx="' + r1(x) + '" cy="' + r1(y + 7 * fr) + '" r="' + r1(10 * fr) + '" fill="' + mel('#9bc94a', '#e5483a', mur) + '"/><circle cx="' + r1(x - 3 * fr) + '" cy="' + r1(y + 4 * fr) + '" r="' + r1(2.6 * fr) + '" fill="#fff" opacity=".4"/><path d="M' + r1(x - 4 * fr) + ' ' + r1(y - 2 * fr) + 'h' + r1(8 * fr) + '" stroke="' + VERT2 + '" stroke-width="' + r1(2.6 * fr) + '" stroke-linecap="round"/>'; }
      else if (fr > 0) s += rep(2, function (j) { var dx = z[1] * (j * 7 - 2); return '<path d="M' + r1(x) + ' ' + r1(y) + 'q' + r1(dx + z[1] * 7 * fr) + ' ' + r1(14 * fr) + ' ' + r1(dx) + ' ' + r1((34 - j * 6) * fr) + '" stroke="' + mel('#c4e88a', j ? '#8fd06a' : '#a8dc74', mur) + '" stroke-width="' + r1(1.5 + 5 * fr) + '" fill="none" stroke-linecap="round"/>'; });
      s += fleurSimple(x, y, f * (1 - fr), c.petale);
    });
    return s;
  }
  function radis(t, o) {
    var x = o.x || 100, s = graineEnTerre(x, 200, t), i, k = doux(seg(t, .5, 1)), queue = doux(seg(t, .06, .6));
    if (queue > 0) s += '<path d="M' + x + ' ' + (SOL + 4) + 'q3 ' + r1(22 * queue + 14 * k) + ' -1 ' + r1(34 * queue + 30 * k) + '" stroke="#f3d6dc" stroke-width="2.400" fill="none" stroke-linecap="round"/>';
    if (k > 0) s += '<ellipse cx="' + x + '" cy="' + r1(SOL + 2 + 17 * k) + '" rx="' + r1(3 + 17 * k) + '" ry="' + r1(3 + 19 * k) + '" fill="#e8436f"/><path d="M' + r1(x - 12 * k) + ' ' + r1(SOL + 6 + 28 * k) + 'q' + r1(12 * k) + ' ' + r1(12 * k) + ' ' + r1(24 * k) + ' 0q' + r1(-12 * k) + ' ' + r1(5 * k) + ' ' + r1(-24 * k) + ' 0z" fill="#fff" opacity=".8"/><ellipse cx="' + r1(x - 7 * k) + '" cy="' + r1(SOL + 2 + 12 * k) + '" rx="' + r1(3 * k) + '" ry="' + r1(6 * k) + '" fill="#fff" opacity=".35"/>';
    var c = seg(t, .12, .3) * (1 - seg(t, .5, .7));
    s += feuille(x, SOL + 1, -40, 15 * c, 7 * c, VERT3, VERT2) + feuille(x, SOL + 1, -140, 15 * c, 7 * c, VERT3, VERT2);
    for (i = 0; i < 5; i++) { var a = doux(seg(t, .26 + i * .07, .66 + i * .07)), ang = [-90, -55, -125, -30, -150][i]; s += feuille(x, SOL + 2, ang, (58 - Math.abs(ang + 90) * .2) * a, 15 * a, i % 2 ? VERT : mel(VERT, VERT2, .5), VERT2); }
    return s;
  }
  function citrouille(t, o) {
    var x0 = 46, k = doux(seg(t, .12, .7)), k2 = seg(k, .2, 1), s = graineEnTerre(x0, 205, t) + racines(x0, 205, doux(seg(t, .04, .6)), 40), i, p, a;
    if (t > .08) s += '<path d="M' + x0 + ' 205V' + (SOL + 2) + '" stroke="#e9e6c0" stroke-width="2.600" stroke-linecap="round"/>';
    if (k <= 0) return s;
    var P1 = [x0 + 6 + 40 * k2, SOL - 40 * Math.min(1, k * 3)], P2 = [x0 + 6 + 98 * k2, SOL - 16 * Math.min(1, k * 4) + 10 * k2];
    function pt(u) { var b = (1 - u) * (1 - u), c = 2 * u * (1 - u), d = u * u; return [b * x0 + c * P1[0] + d * P2[0], b * (SOL + 2) + c * P1[1] + d * P2[1]]; }
    s += '<path d="M' + x0 + ' ' + (SOL + 2) + 'Q' + r1(P1[0]) + ' ' + r1(P1[1]) + ' ' + r1(P2[0]) + ' ' + r1(P2[1]) + '" stroke="#4f8a3a" stroke-width="' + r1(2.6 + 2.6 * k) + '" fill="none" stroke-linecap="round"/>';
    if (k < .5) { p = pt(Math.min(1, .5)); a = seg(k, 0, .15) * (1 - seg(k, .35, .5)); s += feuille(p[0], p[1], -30, 14 * a, 7 * a, VERT3, VERT2) + feuille(p[0], p[1], -150, 14 * a, 7 * a, VERT3, VERT2); }
    var fr = doux(seg(t, .8, .97)), mur = seg(t, .88, 1), f = doux(seg(t, .58, .74));
    [[.3, -1], [.52, 1], [.72, -1], [.9, 1]].forEach(function (z, j) {
      a = doux(seg(k, z[0] * .8, z[0] * .8 + .3)); if (a <= 0) return;
      p = pt(z[0]); var hx = p[0] + z[1] * 5, hy = p[1] - 24 * a - j % 2 * 6 * a, r = 17 * a;
      s += '<path d="M' + r1(p[0]) + ' ' + r1(p[1]) + 'L' + r1(hx) + ' ' + r1(hy) + '" stroke="#4f8a3a" stroke-width="2.400" stroke-linecap="round"/>' +
        '<path d="M' + r1(hx) + ' ' + r1(hy + r * .5) + 'l' + r1(-r * .25) + ' ' + r1(r * .45) + 'q' + r1(-r * 1.2) + ' ' + r1(-r * .4) + ' ' + r1(-r * .75) + ' ' + r1(-r * 1.45) + 'q' + r1(r * .5) + ' ' + r1(-r * .9) + ' ' + r1(r) + ' ' + r1(-r * .55) + 'q' + r1(r * .5) + ' ' + r1(-r * .35) + ' ' + r1(r) + ' ' + r1(r * .55) + 'q' + r1(r * .45) + ' ' + r1(r * 1.05) + ' ' + r1(-r * .75) + ' ' + r1(r * 1.45) + 'z" fill="' + (j % 2 ? '#62b04c' : '#4f9a3e') + '"/>';
    });
    // le fruit, posé par terre au bout de la tige
    if (fr > 0) {
      var cx = P2[0] + 8, cy = SOL + 3 - 21 * fr, c1 = mel('#7fb24a', '#f08a24', mur), c2 = mel('#93c45c', '#f59a34', mur), c3 = mel('#a8d470', '#f8ab4c', mur);
      s += '<ellipse cx="' + r1(cx) + '" cy="' + r1(cy) + '" rx="' + r1(27 * fr) + '" ry="' + r1(21 * fr) + '" fill="' + c1 + '"/><ellipse cx="' + r1(cx) + '" cy="' + r1(cy) + '" rx="' + r1(16 * fr) + '" ry="' + r1(21 * fr) + '" fill="' + c2 + '"/><ellipse cx="' + r1(cx) + '" cy="' + r1(cy) + '" rx="' + r1(6 * fr) + '" ry="' + r1(21 * fr) + '" fill="' + c3 + '"/><path d="M' + r1(cx) + ' ' + r1(cy - 20 * fr) + 'q' + r1(-2 * fr) + ' ' + r1(-7 * fr) + ' ' + r1(-8 * fr) + ' ' + r1(-9 * fr) + '" stroke="#6f8a2e" stroke-width="' + r1(4 * fr) + '" fill="none" stroke-linecap="round"/>';
    }
    if (f > 0 && fr < 1) { p = pt(.62); s += '<path d="M' + r1(p[0]) + ' ' + r1(p[1]) + 'l4 ' + r1(-16 * f) + '" stroke="#4f8a3a" stroke-width="2"/>' + fleurSimple(p[0] + 4, p[1] - 18 * f, f * (1 - fr) * 1.5, '#ffc93c', '#f08a24'); }
    return s;
  }
  function tulipe(t, o) {
    var x = 100, s = racines(x, 222, doux(seg(t, .04, .26)), 22) + '<path d="M' + x + ' 190q17 11 12 26q-12 8-24 0q-5-15 12-26z" fill="#b9773a"/><path d="M' + x + ' 190q17 11 12 26q-6 4-12 4q8-12 0-30z" fill="#9a5f2a"/>';
    var k = doux(seg(t, .3, .68)), h = 100 * doux(seg(t, .46, .84)), b = doux(seg(t, .68, .86)), ouv = doux(seg(t, .9, 1)), rouge = mel('#8fc86a', '#e5483a', seg(t, .76, .9));
    if (t > .26) s += '<path d="M' + x + ' 192V' + (SOL + 1) + '" stroke="#e9e6c0" stroke-width="4" stroke-linecap="round"/>';
    if (h > 0) s += '<path d="M' + x + ' ' + (SOL + 2) + 'V' + r1(SOL - h) + '" stroke="#4f9a3e" stroke-width="4.400" stroke-linecap="round"/>';
    s += feuille(x, SOL + 2, -112, 72 * k, 11 * k, '#62a85a', VERT2) + feuille(x, SOL + 2, -66, 66 * k, 10 * k, '#4f9a4a', VERT2) + feuille(x, SOL + 2, -92, 40 * k, 8 * k, '#7fbf6a', VERT2);
    if (b > 0) {
      var y = SOL - h, pet = function (rot, c) { return '<path transform="rotate(' + r1(rot) + ' ' + x + ' ' + r1(y) + ')" d="M' + x + ' ' + r1(y + 2) + 'q' + r1(-10 * b) + ' ' + r1(-12 * b) + ' 0 ' + r1(-28 * b) + 'q' + r1(10 * b) + ' ' + r1(16 * b) + ' 0 ' + r1(28 * b) + 'z" fill="' + c + '"/>'; };
      s += pet(-24 * ouv - 6, mel(rouge, '#000000', .12)) + pet(24 * ouv + 6, mel(rouge, '#000000', .12)) + pet(0, rouge);
    }
    return s;
  }

  // La plante entière. o.vide : la terre seule, avant le semis ; o.pot : dans un pot ; o.mouille : terre arrosée ; o.neige ; o.trou : x du trou ; o.soif et o.pale (de 0 à 1) : plante qui manque d'eau, de lumière.
  function plante(type, t, o) {
    o = o || {}; t = Math.max(0, Math.min(1, t));
    if (o.vide) return sol(o);
    var p = type === 'radis' ? radis(t, o) : type === 'citrouille' ? citrouille(t, o) : type === 'tulipe' ? tulipe(t, o) : aTige(type, t, o);
    return (o.sansSol ? '' : sol(o)) + p;
  }

  /* ───────── le pommier au fil des saisons, cadre 200 × 260 ───────── */
  var PLACES = [[62, 88], [100, 60], [140, 84], [78, 120], [124, 122], [100, 96], [48, 118], [154, 116], [84, 62], [122, 50]];
  function pommier(saison) {
    var ciel = { hiver: '#dfe9f7', printemps: '#d9f1fb', ete: '#bfe6ff', automne: '#fbe6c4' }[saison], herbe = { hiver: '#f4f8ff', printemps: '#8fd06a', ete: '#5aa845', automne: '#c9a352' }[saison];
    var s = '<rect width="200" height="260" fill="' + ciel + '"/><path d="M0 222q50-12 100 0t100 0v38H0z" fill="' + herbe + '"/>' +
      '<path d="M88 232q10-40 4-86h16q-6 46 4 86z" fill="#8a5a34"/><path d="M100 160 58 104M100 150l44-48M100 150V70M76 128l-30 2M124 124l34-4M100 104 80 72M100 98l22-34" stroke="#8a5a34" stroke-width="7" fill="none" stroke-linecap="round"/>';
    if (saison === 'hiver') return s + '<path d="M56 100l14 18M144 98l-14 16M98 66v22M46 128l20-1M158 118l-22 3M80 68l8 14M122 60l-9 14" stroke="#fff" stroke-width="5" stroke-linecap="round"/>' + rep(7, function (i) { return '<circle cx="' + (20 + i * 27) + '" cy="' + (30 + (i * 53) % 130) + '" r="3" fill="#fff"/>'; });
    var f = { printemps: ['#9fd873', '#8ccc62', '#b9e88a'], ete: ['#5aa845', '#3f8a3a', '#6fbb52'], automne: ['#e0a53a', '#c9762e', '#a8b84a'] }[saison];
    s += '<circle cx="64" cy="112" r="38" fill="' + f[1] + '"/><circle cx="140" cy="108" r="40" fill="' + f[1] + '"/><circle cx="100" cy="76" r="48" fill="' + f[0] + '"/><circle cx="100" cy="122" r="36" fill="' + f[0] + '"/><circle cx="78" cy="66" r="24" fill="' + f[2] + '"/><circle cx="128" cy="70" r="22" fill="' + f[2] + '"/>';
    PLACES.forEach(function (p, i) {
      if (saison === 'printemps') s += fleurSimple(p[0], p[1], 1.25, i % 2 ? '#ffffff' : '#ffd6e6', '#ffd447');
      else if (saison === 'ete') { if (i < 7) s += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="5.500" fill="#b9e06a"/>'; }
      else if (i < 8) s += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="9.500" fill="#e5483a"/><circle cx="' + (p[0] - 3) + '" cy="' + (p[1] - 3) + '" r="2.600" fill="#fff" opacity=".45"/>';
    });
    if (saison === 'automne') s += '<circle cx="52" cy="232" r="9" fill="#e5483a"/><circle cx="150" cy="238" r="9" fill="#d93a2e"/><path d="M30 60q8-6 14 2-8 6-14-2zM164 170q8-6 14 2-8 6-14-2zM24 150q8-6 14 2-8 6-14-2z" fill="#e8843a"/>';
    return s;
  }

  /* ───────── la plante à étiqueter (7 ans) : une tomate avec ses racines, cadre 200 × 260 ───────── */
  function planteEntiere() {
    var trait = function (d) { return '<path d="' + d + '" stroke="#2d3b24" stroke-width="4.600" stroke-linecap="round" fill="none"/><path d="' + d + '" stroke="#fff" stroke-width="2.200" stroke-linecap="round" fill="none"/>'; };
    return sol({}) + '<path d="M90 186q4 26-2 58M90 196q-18 8-30 30M90 198q16 10 26 34M89 212q-10 8-14 26M91 214q10 8 12 24M74 214q-10 2-18 10M104 216q10 2 16 10" stroke="#f3e3c2" stroke-width="3.600" fill="none" stroke-linecap="round"/>' +
      '<path d="M90 186Q94 110 90 50" stroke="#3f8a3a" stroke-width="8" fill="none" stroke-linecap="round"/>' +
      feuille(91, 136, -152, 60, 21, '#5aa845', VERT2) + feuille(91, 156, -24, 56, 20, '#62b04c', VERT2) + feuille(91, 104, -30, 34, 12, '#6fbb52', VERT2) + feuille(91, 82, -150, 30, 11, '#6fbb52', VERT2) +
      '<path d="M91 92q26-10 40 2" stroke="#3f8a3a" stroke-width="3.400" fill="none" stroke-linecap="round"/><circle cx="133" cy="108" r="16" fill="#e5483a"/><path d="M133 92a16 16 0 0 1 0 32q8-6 8-16t-8-16z" fill="#c9362c"/><circle cx="127" cy="102" r="3.600" fill="#fff" opacity=".4"/><path d="M126 93h14M133 90v7" stroke="#3f8a3a" stroke-width="3.400" stroke-linecap="round"/>' +
      fleurSimple(90, 44, 2.3, '#ffd447', '#f08a24') +
      // la loupe : l'intérieur du fruit, avec ses graines
      '<path d="M140 124 150 186" stroke="#2d3b24" stroke-width="2" stroke-dasharray="4 4"/><circle cx="154" cy="214" r="28" fill="#fff" stroke="#2d3b24" stroke-width="3.400"/><circle cx="154" cy="214" r="21" fill="#e5483a"/><path d="M154 199c8 0 14 6 14 15s-6 15-14 15-14-6-14-15 6-15 14-15z" fill="#f7a08a"/><path d="M154 199v30M140 214h28" stroke="#e5483a" stroke-width="3"/><g fill="#fff3c9" stroke="#c9963a" stroke-width=".800"><ellipse cx="147" cy="207" rx="2.600" ry="4"/><ellipse cx="161" cy="207" rx="2.600" ry="4"/><ellipse cx="147" cy="221" rx="2.600" ry="4"/><ellipse cx="161" cy="221" rx="2.600" ry="4"/></g>' +
      trait('M112 40H136') + trait('M48 106 58 114') + trait('M149 104h14') + trait('M62 164h24') + trait('M56 226 78 220') + trait('M168 190 163 205');
  }

  /* ───────── les fleurs à butiner (7 ans), cadre 100 × 100. etat : 'fleur' ou 'fruit' ───────── */
  function aButiner(esp, sexe, fruit) {
    var s = '<path d="M50 100V58" stroke="' + VERT + '" stroke-width="6" stroke-linecap="round"/><path d="M50 90C38 90 30 84 27 74q15-1 23 16zM50 82c12 0 20-6 23-16q-15-1-23 16z" fill="' + VERT3 + '"/>';
    if (esp === 'pommier') return s + (fruit ? g(22, 14, .56, POMME) : rep(5, function (i) { return '<ellipse cx="50" cy="22" rx="11" ry="15" fill="' + (i % 2 ? '#ffd0e2' : '#ffb3d0') + '" transform="rotate(' + i * 72 + ' 50 42)"/>'; }) + '<circle cx="50" cy="42" r="8" fill="#ffd447"/>');
    if (esp === 'fraisier') return s + (fruit ? g(24, 12, .52, I.fraise.replace(OMBRE, '')) : rep(5, function (i) { return '<circle cx="50" cy="25" r="11" fill="#fff" transform="rotate(' + i * 72 + ' 50 42)"/>'; }) + '<circle cx="50" cy="42" r="9" fill="#f7c531"/>');
    if (esp === 'tournesol') return s + (fruit ? '<circle cx="50" cy="40" r="26" fill="#7a4a22"/>' + rep(18, function (i) { var a = i * 2.4, r = 4 + i * 1.1; return '<ellipse cx="' + r1(50 + Math.cos(a) * r) + '" cy="' + r1(40 + Math.sin(a) * r) + '" rx="2.400" ry="3.600" fill="#2a2420" transform="rotate(' + r1(a * 57) + ' ' + r1(50 + Math.cos(a) * r) + ' ' + r1(40 + Math.sin(a) * r) + ')"/>'; }) + rep(10, function (i) { return '<path d="M50 12l-4-8h8z" fill="#c9a23a" transform="rotate(' + i * 36 + ' 50 40)"/>'; }) : g(12, 2, .76, TOURNESOL));
    // la courgette : fleur mâle (du pollen sur une tige fine) ou fleur femelle (une mini-courgette derrière la fleur)
    if (fruit) return s + g(8, 4, .78, I.courgette.replace(OMBRE, ''));
    var fl = rep(5, function (i) { return '<path d="M50 40q-12-16 0-34q12 18 0 34z" fill="' + (i % 2 ? '#ffc93c' : '#f7b21e') + '" transform="rotate(' + i * 72 + ' 50 40)"/>'; }) + '<circle cx="50" cy="40" r="7" fill="' + (sexe === 'm' ? '#f08a24' : '#c9d84a') + '"/>';
    return s + (sexe === 'f' ? '<rect x="42" y="56" width="16" height="30" rx="8" fill="#62b04c"/><path d="M46 62v18" stroke="#b9e08a" stroke-width="2" stroke-linecap="round"/>' : '') + fl + (sexe === 'm' ? '<g fill="#fff3a8"><circle cx="47" cy="37" r="2"/><circle cx="53" cy="38" r="2"/><circle cx="50" cy="43" r="2"/></g>' : '');
  }

  /* ───────── ce qu'on cueille (4 ans), cadre 100 × 140 : ce qui reste en place derrière, le fruit qu'on emporte (cadre 100 × 100), et la terre devant ───────── */
  Object.assign(I, {
    tomateVerte: I.tomate.replace('#e5483a', '#9bc94a').replace('#c9362c', '#7fb03a'),
    panier: '<path d="M22 44q0-32 28-32t28 32" stroke="#a8703a" stroke-width="6" fill="none" stroke-linecap="round"/><path d="M8 42h84l-8 44q-1 6-7 6H23q-6 0-7-6z" fill="#d99a5a"/><path d="M62 42h30l-8 44q-1 6-7 6H62z" fill="#c98848"/><path d="M11 56h78M14 70h72" stroke="#a8703a" stroke-width="3"/><path d="M30 42l3 50M50 42v50M70 42l-3 50" stroke="#a8703a" stroke-width="3"/><rect x="4" y="38" width="92" height="9" rx="4.500" fill="#b97a3c"/>',
    rougeGorge: OMBRE + '<path d="M22 66l-16 10 20-2z" fill="#7a5a3c"/><ellipse cx="48" cy="60" rx="29" ry="26" fill="#9a7650"/><path d="M26 52c6-12 22-14 32-4 6 8 4 22-6 30-14 0-24-10-26-26z" fill="#7a5a3c"/><circle cx="64" cy="36" r="19" fill="#9a7650"/><path d="M52 44c2-10 12-16 22-12 8 4 10 14 6 24-4 12-14 20-26 20-8-8-8-22-2-32z" fill="#f08a24"/><path d="M60 84q14-4 20-18 2 12-6 20z" fill="#f3e3c2"/><circle cx="70" cy="32" r="3.200" fill="#1e2440"/><circle cx="71" cy="31" r="1" fill="#fff"/><path d="M82 34l12 3-12 5z" fill="#3a3a3a"/><path d="M44 86v8M56 86v8" stroke="#6b5a4a" stroke-width="3" stroke-linecap="round"/>',
    terre: OMBRE + '<path d="M8 86q4-30 26-34 6-14 20-10 16-4 22 12 16 6 16 32z" fill="' + TERRE + '"/><path d="M54 42q16-4 22 12 16 6 16 32H60q10-22-6-44z" fill="' + TERRE2 + '"/><g fill="#b98a5a"><circle cx="30" cy="70" r="3.500"/><circle cx="48" cy="58" r="3"/><circle cx="68" cy="74" r="3.500"/><circle cx="44" cy="80" r="2.400"/></g><path d="M50 44V26" stroke="' + VERT2 + '" stroke-width="4" stroke-linecap="round"/><path d="M50 32C40 32 34 27 32 19q13-1 18 13zM50 28c9 0 15-5 17-13q-13-1-17 13z" fill="#6fbb52"/>',
    air: '<g stroke="#7cc8f2" stroke-width="7" fill="none" stroke-linecap="round"><path d="M10 38h46a12 12 0 1 0-12-12"/><path d="M10 56h66a12 12 0 1 1-12 12"/><path d="M10 74h30"/></g><path d="M72 30q8-6 14 2-8 6-14-2z" fill="#8fd06a"/><path d="M40 86q8-6 14 2-8 6-14-2z" fill="#e8843a"/>',
    lune: '<rect x="8" y="8" width="84" height="84" rx="16" fill="#2a2038"/><path d="M62 24a28 28 0 1 0 14 44 24 24 0 0 1-14-44z" fill="#ffe9a8"/><g fill="#fff"><circle cx="28" cy="28" r="2.600"/><circle cx="76" cy="26" r="2"/><circle cx="80" cy="78" r="2.600"/><circle cx="24" cy="72" r="2"/></g>'
  });
  function aCueillir(quoi, mur) {
    if (quoi === 'tomate') return {
      derriere: '<rect x="47" y="6" width="6" height="130" rx="3" fill="#b98a5a"/><path d="M50 136Q40 100 52 70T48 12" stroke="' + VERT2 + '" stroke-width="6" fill="none" stroke-linecap="round"/>' +
        feuille(49, 104, -150, 34, 11, '#5aa845', VERT2) + feuille(50, 84, -24, 34, 11, '#62b04c', VERT2) + feuille(52, 44, -30, 30, 10, '#6fbb52', VERT2) + feuille(50, 28, -152, 26, 9, '#6fbb52', VERT2) +
        '<path d="M50 60q-16-2-22 8" stroke="' + VERT2 + '" stroke-width="3.400" fill="none" stroke-linecap="round"/>',
      fruit: (mur ? I.tomate : I.tomateVerte).replace(OMBRE, ''), devant: ''
    };
    return { derriere: '', fruit: I.carotte.replace(OMBRE, ''), devant: '' };   // la terre des carottes est peinte par style.css, d'un bord à l'autre
  }

  var D = {
    I: I, ESPECES: ESPECES, plante: plante, pommier: pommier, planteEntiere: planteEntiere, aButiner: aButiner, aCueillir: aCueillir, seg: seg, mel: mel,
    a: function (id) { return !!I[id]; },
    svg: function (inner, vb, cls) { return '<svg viewBox="' + (vb || '0 0 100 100') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true">' + inner + '</svg>'; },
    d: function (id, cls) { return D.svg(I[id] || '', '0 0 100 100', cls || 'dessin'); },
    pousse: function (type, t, o, cls) { return D.svg(plante(type, t, o), '0 0 200 260', cls || 'dessin'); }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof window !== 'undefined' ? window : this);
