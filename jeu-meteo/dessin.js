// La station météo : tous les dessins, en SVG écrit à la main. Rien à télécharger.
// Dessin.paysage() : le grand décor ; Dessin.ic(nom) : un pictogramme 100×100 ; Dessin.tab.* : les instruments et les schémas.
(function () {
  'use strict';
  var OUEST = typeof Langues !== 'undefined' && Langues.active && Langues.langue === 'en' ? 'W' : 'O';      // la lettre de l'ouest sur les roses des vents
  var E = '#26304f';                                   // l'encre des contours
  var TR = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function svg(vb, dedans, attrs) { return '<svg viewBox="' + vb + '" ' + (attrs || '') + ' aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
  function f(n) { return Math.round(n * 10) / 10; }

  /* ───────── formes partagées ───────── */
  function nuage(cl, x, y, s) {
    return '<g class="nuage ' + cl + '" transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><g class="flot"><ellipse cx="0" cy="18" rx="72" ry="22"/><circle cx="-34" cy="4" r="26"/><circle cx="2" cy="-12" r="34"/><circle cx="40" cy="6" r="24"/></g></g>';
  }
  // Un arbre dont le feuillage suit l'attribut data-saison d'un parent (voir style.css).
  function arbre() {
    var pts = [[-42, -122], [-18, -150], [8, -172], [34, -140], [50, -112], [-6, -112], [22, -100], [-30, -92]], s = '';
    var br = 'd="M-3 -80 L-34 -126 M0 -80 L0 -152 M3 -80 L34 -130 M-20 -106 L-44 -108 M20 -108 L46 -106 M0 -120 L-16 -144" fill="none" stroke-linecap="round"';
    s += '<path ' + br + ' stroke="' + E + '" stroke-width="13"/><path class="tronc" d="M-13 0 Q-6 -40 -8 -88 H8 Q6 -40 13 0Z" ' + TR + '/><path ' + br + ' stroke="#8a5a36" stroke-width="7.5"/>';
    s += '<g class="feuillage" ' + TR + '><circle cx="-30" cy="-116" r="36"/><circle cx="30" cy="-120" r="38"/><circle cx="0" cy="-152" r="40"/><circle cx="0" cy="-104" r="34"/></g>';
    s += '<g class="feuillage sansbord"><circle cx="-30" cy="-116" r="34.5"/><circle cx="30" cy="-120" r="36.5"/><circle cx="0" cy="-152" r="38.5"/><circle cx="0" cy="-104" r="32.5"/></g>';
    s += '<g class="fleursA">' + pts.map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="6.5"/><circle class="coeur" cx="' + p[0] + '" cy="' + p[1] + '" r="2.4"/>'; }).join('') + '</g>';
    s += '<g class="fruits">' + pts.slice(0, 6).map(function (p) { return '<circle cx="' + p[0] + '" cy="' + (p[1] + 4) + '" r="6" stroke="' + E + '" stroke-width="2"/>'; }).join('') + '</g>';
    s += '<g class="neigeA"><ellipse cx="-30" cy="-126" rx="12" ry="5"/><ellipse cx="0" cy="-152" rx="9" ry="5"/><ellipse cx="30" cy="-130" rx="12" ry="5"/></g>';
    return s;
  }
  function cabane() {
    return '<g ' + TR + '><rect x="-46" y="-62" width="92" height="62" rx="4" fill="#f6e3bd"/><path d="M-46 -42 H46 M-46 -22 H46" stroke-width="1.6" opacity=".35"/>' +
      '<path class="toit" d="M-60 -60 L0 -108 L60 -60 Z" fill="#e8574a"/><rect x="-12" y="-36" width="24" height="36" rx="3" fill="#b9783f"/><circle cx="7" cy="-18" r="2" fill="' + E + '" stroke="none"/>' +
      '<circle cx="26" cy="-40" r="9" fill="#bfe6ff"/><circle cx="-26" cy="-40" r="9" fill="#bfe6ff"/></g>';
  }
  // Les quatre familles de nuages, dessinées dans un carré 100×100.
  var FORMES = {
    cumulus: '<path d="M18 70 Q8 70 10 58 Q12 46 26 48 Q26 32 42 32 Q50 18 66 26 Q82 28 80 46 Q94 48 92 62 Q90 70 80 70Z" fill="#fff"/><path d="M24 64 H70" stroke="#e1e8f2" stroke-width="4" stroke-linecap="round"/>',
    stratus: '<rect x="4" y="36" width="92" height="13" rx="6.5" fill="#b4bcc9"/><rect x="12" y="48" width="84" height="12" rx="6" fill="#9ea7b6"/><rect x="2" y="59" width="76" height="10" rx="5" fill="#c3c9d3"/><path d="M22 76 v5 M40 78 v5 M58 76 v5 M74 78 v5" stroke="#6f9fd0" stroke-width="2" stroke-linecap="round"/>',
    cirrus: '<g fill="none" stroke="#fff" stroke-width="3.6" stroke-linecap="round"><path d="M8 40 Q40 18 80 30 Q92 33 88 23"/><path d="M12 58 Q44 38 84 50 Q95 53 93 43"/><path d="M22 73 Q46 60 72 67"/></g>',
    cumulonimbus: '<path d="M5 21 Q7 10 24 10 H76 Q93 10 95 21 Q95 29 81 31 Q74 33 73 39 Q82 43 79 53 Q92 55 92 69 Q91 82 76 82 H24 Q9 82 8 69 Q8 55 21 53 Q18 43 27 39 Q26 33 19 31 Q5 29 5 21Z" fill="#7a839c"/><path d="M8 69 Q8 55 21 53 Q30 49 38 54 Q50 48 62 54 Q70 49 79 53 Q92 55 92 69 Q91 82 76 82 H24 Q9 82 8 69Z" fill="#59627b"/><path d="M5 21 Q7 10 24 10 H76 Q93 10 95 21 Q95 29 81 31 H19 Q5 29 5 21Z" fill="#d3d8e2"/><path d="M52 80 L44 91 H51 L46 99 L60 87 H53 L58 80Z" fill="#ffd23c"/><path d="M24 86 v6 M34 88 v6 M68 86 v6 M78 88 v6" stroke="#8fb8e0" stroke-width="2.2" stroke-linecap="round"/>'
  };

  /* ───────── le personnage : Lou, et tout ce qu'on peut lui mettre ───────── */
  function lou() {
    var P = '#f3c49c', s = '';
    s += '<g class="w-parapluie"><path d="M46 -96 V-262" stroke="#7d5126" stroke-width="5" stroke-linecap="round"/><path d="M-44 -250 A90 70 0 0 1 136 -250 Q121 -264 106 -250 Q91 -264 76 -250 Q61 -264 46 -250 Q31 -264 16 -250 Q1 -264 -14 -250 Q-29 -264 -44 -250Z" fill="#ff6b5a" ' + TR + '/><path d="M46 -250 V-318 M16 -250 Q22 -296 46 -318 M76 -250 Q70 -296 46 -318" fill="none" stroke="' + E + '" stroke-width="2" opacity=".5"/></g>';
    s += '<g class="w-cire"><circle cx="0" cy="-182" r="40" fill="#ffcf33" ' + TR + '/></g>';
    s += '<g ' + TR + '><rect x="-21" y="-60" width="15" height="54" rx="7" fill="' + P + '"/><rect x="6" y="-60" width="15" height="54" rx="7" fill="' + P + '"/>' +
      '<ellipse class="pied" cx="-16" cy="-5" rx="14" ry="7.5" fill="#8a5a36"/><ellipse class="pied" cx="16" cy="-5" rx="14" ry="7.5" fill="#8a5a36"/></g>';
    s += '<g class="w-bottes" ' + TR + '><path d="M-25 -42 h19 v30 q0 9 -9 11 h-17 q-4 -12 7 -13Z" fill="#e8574a"/><path d="M25 -42 h-19 v30 q0 9 9 11 h17 q4 -12 -7 -13Z" fill="#e8574a"/><path d="M-25 -36 h19 M6 -36 h19" stroke="#ffd23c"/></g>';
    s += '<path class="short" d="M-27 -94 H27 L29 -56 H3 L0 -70 L-3 -56 H-29Z" fill="#6c7fb8" ' + TR + '/>';
    s += '<g class="w-maillot"><path d="M-27 -94 H27 L29 -56 H3 L0 -70 L-3 -56 H-29Z" fill="#ff8a3c" ' + TR + '/><circle cx="-15" cy="-74" r="4" fill="#fff"/><circle cx="14" cy="-80" r="4" fill="#fff"/><circle cx="16" cy="-64" r="3.4" fill="#fff"/><circle cx="-4" cy="-84" r="3.4" fill="#fff"/></g>';
    s += '<path d="M-24 -140 L-46 -98 M24 -140 L46 -98" stroke="' + E + '" stroke-width="19" stroke-linecap="round"/><path d="M-24 -140 L-46 -98 M24 -140 L46 -98" stroke="' + P + '" stroke-width="13" stroke-linecap="round"/>';
    s += '<rect x="-27" y="-152" width="54" height="64" rx="13" fill="#fdfdfd" ' + TR + '/><path d="M-27 -122 H27 M-27 -110 H27" stroke="#6fc3e8" stroke-width="5"/><path d="M-36 -128 L-24 -148 M36 -128 L24 -148" stroke="#fdfdfd" stroke-width="15" stroke-linecap="round"/>';
    s += '<g class="w-manteau"><path d="M-25 -92 H25 L24 -10 H4 L0 -62 L-4 -10 H-24Z" fill="#4a5f8f" ' + TR + '/><path d="M-24 -140 L-46 -100 M24 -140 L46 -100" stroke="' + E + '" stroke-width="25" stroke-linecap="round"/><path d="M-24 -140 L-46 -100 M24 -140 L46 -100" stroke="#3f78c9" stroke-width="19" stroke-linecap="round"/>' +
      '<path d="M-31 -154 H31 L36 -74 H-36Z" fill="#3f78c9" ' + TR + '/><path d="M-33 -128 H33 M-35 -102 H35 M0 -154 V-74" stroke="' + E + '" stroke-width="2" opacity=".45"/><path d="M-20 -154 Q0 -140 20 -154" fill="#f6e3bd" ' + TR + '/></g>';
    s += '<g class="w-cire"><path d="M-24 -140 L-46 -100 M24 -140 L46 -100" stroke="' + E + '" stroke-width="24" stroke-linecap="round"/><path d="M-24 -140 L-46 -100 M24 -140 L46 -100" stroke="#ffcf33" stroke-width="18" stroke-linecap="round"/>' +
      '<path d="M-30 -154 H30 L38 -66 H-38Z" fill="#ffcf33" ' + TR + '/><path d="M0 -150 V-66" stroke="' + E + '" stroke-width="2" opacity=".5"/><circle cx="7" cy="-128" r="3" fill="' + E + '"/><circle cx="7" cy="-106" r="3" fill="' + E + '"/><circle cx="7" cy="-84" r="3" fill="' + E + '"/></g>';
    s += '<g ' + TR + '><circle cx="-47" cy="-95" r="8.5" fill="' + P + '"/><circle cx="47" cy="-95" r="8.5" fill="' + P + '"/></g>';
    s += '<g class="w-moufles" ' + TR + '><circle cx="-48" cy="-93" r="12.5" fill="#3fbf9f"/><circle cx="48" cy="-93" r="12.5" fill="#3fbf9f"/><circle cx="-37" cy="-99" r="5" fill="#3fbf9f"/><circle cx="37" cy="-99" r="5" fill="#3fbf9f"/><path d="M-57 -103 L-41 -107 M57 -103 L41 -107" stroke="#fff" stroke-width="4"/></g>';
    s += '<g class="tete"><circle cx="0" cy="-182" r="32" fill="' + P + '" ' + TR + '/><path class="cheveux" d="M-31 -188 Q-34 -218 0 -216 Q34 -218 31 -188 Q20 -204 4 -200 Q-14 -196 -31 -188Z" fill="#6b4226" ' + TR + '/>' +
      '<circle cx="-11" cy="-180" r="3.6" fill="' + E + '"/><circle cx="11" cy="-180" r="3.6" fill="' + E + '"/><circle cx="-20" cy="-170" r="5.5" fill="#ff9e8a" opacity=".7"/><circle cx="20" cy="-170" r="5.5" fill="#ff9e8a" opacity=".7"/>' +
      '<path class="bouche" d="M-9 -168 Q0 -158 9 -168" fill="none" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/></g>';
    s += '<g class="w-lunettes" ' + TR + '><circle cx="-12" cy="-181" r="10" fill="#2b2540"/><circle cx="12" cy="-181" r="10" fill="#2b2540"/><path d="M-2 -182 H2 M-22 -183 L-31 -187 M22 -183 L31 -187"/><path d="M-16 -185 l4 -3 M8 -185 l4 -3" stroke="#fff" stroke-width="2"/></g>';
    s += '<g class="w-echarpe" ' + TR + '><rect x="-25" y="-160" width="50" height="16" rx="8" fill="#e8574a"/><path d="M8 -150 h15 v40 h-15Z" fill="#e8574a"/><path d="M8 -122 h15 M-12 -160 v16 M0 -160 v16" stroke="#fff" stroke-width="3"/></g>';
    s += '<g class="w-bonnet" ' + TR + '><path d="M-34 -192 Q-36 -232 0 -232 Q36 -232 34 -192Z" fill="#e8574a"/><rect x="-37" y="-200" width="74" height="15" rx="7.5" fill="#fff"/><circle cx="0" cy="-238" r="10" fill="#fff"/></g>';
    s += '<g class="w-micro" ' + TR + '><path d="M47 -95 L40 -128" stroke-width="7"/><path d="M47 -95 L40 -128" stroke="#8d97ad" stroke-width="3"/><ellipse cx="38" cy="-138" rx="10" ry="12.5" fill="#59627b"/><path d="M30 -142 h16 M29.5 -135 h17" stroke="#c9d1e0" stroke-width="2"/></g>';
    s += '<g class="w-chapeau" ' + TR + '><ellipse cx="0" cy="-202" rx="54" ry="11" fill="#f2cf7a"/><path d="M-30 -204 Q-30 -240 0 -240 Q30 -240 30 -204Z" fill="#f2cf7a"/><path d="M-30 -210 Q0 -202 30 -210" stroke="#e8574a" stroke-width="7" fill="none"/></g>';
    return s;
  }

  /* ───────── le grand paysage ───────── */
  function paysage() {
    var s = '', i, a, R = ['#e8443a', '#ff8a2a', '#ffd23c', '#4fc26a', '#3aa7e8', '#4f5fd0', '#9a55c9'];
    s += '<defs><linearGradient id="gBrume" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#fff" stop-opacity="0"/><stop offset="1" stop-color="#fff" stop-opacity=".6"/></linearGradient>' +
      '<linearGradient id="gLueur" x1="0" y1="1" x2="1" y2="0"><stop offset="0" stop-color="#ffe9a0" stop-opacity=".75"/><stop offset=".55" stop-color="#ffe9a0" stop-opacity="0"/></linearGradient>' +
      '<radialGradient id="gHalo"><stop offset=".45" stop-color="#fff3b0" stop-opacity=".9"/><stop offset="1" stop-color="#fff3b0" stop-opacity="0"/></radialGradient></defs>';
    s += '<rect class="ciel" x="-3000" y="-3000" width="7200" height="6000"/><rect x="-3000" y="230" width="7200" height="340" fill="url(#gBrume)"/>';
    s += '<g class="soleil"><g transform="translate(190 132)"><circle r="118" fill="url(#gHalo)"/><g class="rayons">';
    for (i = 0; i < 12; i++) s += '<path transform="rotate(' + i * 30 + ')" d="M-8 -74 L0 -' + (i % 2 ? 98 : 110) + ' L8 -74Z" fill="#ffc93c" ' + TR + '/>';
    s += '</g><circle class="disque" r="60" fill="#ffd94f" ' + TR + '/><circle cx="-20" cy="-8" r="5" fill="' + E + '"/><circle cx="20" cy="-8" r="5" fill="' + E + '"/><path d="M-22 14 Q0 34 22 14" fill="none" ' + TR + '/><circle cx="-34" cy="12" r="8" fill="#ff9e5e" opacity=".7"/><circle cx="34" cy="12" r="8" fill="#ff9e5e" opacity=".7"/></g></g>';
    s += '<g class="arc" fill="none" stroke-width="14">';
    for (i = 0; i < 7; i++) { a = 404 - i * 14; s += '<path d="M' + (780 - a) + ' 600 A' + a + ' ' + a + ' 0 0 1 ' + (780 + a) + ' 600" class="bande" stroke="' + R[i] + '"/>'; }
    s += '</g>';
    s += '<g class="petits">' + nuage('n1', 420, 150, 0.9) + nuage('n2', 760, 96, 1.15) + nuage('n3', 1040, 190, 0.8) + '</g>';
    s += '<path class="loin" d="M-3000 520 H-200 Q0 430 220 500 T620 470 T1000 500 T1400 460 H4200 V800 H-3000Z"/>';
    s += '<g class="montagne"><path class="roc2" d="M610 560 L790 330 L960 560Z" ' + TR + '/><path class="roc" d="M748 560 L980 212 L1212 560Z" ' + TR + '/><path class="cime" d="M980 212 L1046 311 L1014 294 L992 322 L962 292 L932 316 L916 308Z" ' + TR + '/><path class="cime c2" d="M790 330 L822 371 L798 364 L782 380 L766 361Z" ' + TR + '/></g>';
    s += '<path class="colline" d="M290 590 Q430 380 600 374 Q780 380 910 590Z" ' + TR + '/>';
    // la station : cabane, mât à girouette et manche à air, anémomètre, pluviomètre
    s += '<g class="station" transform="translate(600 378)">';
    s += '<path d="M76 4 V-168 M-78 4 V-118" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/>';
    s += '<g transform="translate(76 -168)"><path d="M-22 0 H22 M0 -4 V-22" stroke="' + E + '" stroke-width="2.5"/><g class="giro"><path d="M-30 0 H22 M-30 0 l-10 -9 v18Z M34 0 L20 -8 V8Z" fill="#e8574a" ' + TR + '/></g><circle r="4.5" fill="#ffd23c" ' + TR + '/></g>';
    s += '<g transform="translate(76 -120)"><g class="manche"><path d="M0 -11 L62 -5 V5 L0 11Z" fill="#fff" ' + TR + '/><path d="M0 -11 L16 -9.5 V9.5 L0 11Z M32 -8 L47 -6.5 V6.5 L32 8Z" fill="#ff8a2a"/><path d="M0 -11 L62 -5 V5 L0 11Z" fill="none" ' + TR + '/></g></g>';
    s += '<g transform="translate(-78 -118)"><g class="anemo">';
    for (i = 0; i < 3; i++) s += '<g transform="rotate(' + i * 120 + ')"><path d="M0 0 H22" stroke="' + E + '" stroke-width="3"/><circle cx="28" cy="0" r="7.5" fill="#ffd23c" ' + TR + '/></g>';
    s += '</g><circle r="4" fill="' + E + '"/></g>';
    s += cabane() + '<g transform="translate(-100 4)" ' + TR + '><path d="M-9 -30 h18 l-3 30 h-12Z" fill="#dff3ff"/><path d="M-11 -30 h22"/><path class="eauP" d="M-7.4 -14 h14.8 l-1.4 14 h-12Z" fill="#5bb8e8" stroke="none"/></g>';
    s += '<g transform="translate(34 -44)"><rect x="-4" y="-16" width="8" height="26" rx="4" fill="#fff" ' + TR + ' stroke-width="2"/><path d="M0 6 V-6" stroke="#e8443a" stroke-width="3" stroke-linecap="round"/></g></g>';
    s += '<path class="pre" d="M-3000 566 H330 Q470 548 600 562 T900 556 T1200 548 H4200 V3000 H-3000Z"/>';
    s += '<path class="pre bord" d="M330 566 Q470 548 600 562 T900 556 T1200 548 H4200" fill="none" ' + TR + '/>';
    s += '<g class="riviereG"><path class="riviere" d="M938 468 C900 520 850 566 760 584 S560 600 480 626 S410 648 388 654"/><path class="courant" d="M938 468 C900 520 850 566 760 584 S560 600 480 626 S410 648 388 654"/></g>';
    s += '<path class="sable" d="M318 552 Q420 584 384 648 Q352 712 440 790 L440 3000" fill="none"/>';
    s += '<path class="mer" d="M-3000 548 H318 Q420 584 384 648 Q352 712 440 790 L440 3000 H-3000Z"/>';
    s += '<g class="vagues" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".75"><path d="M40 600 q14 -10 28 0 t28 0"/><path d="M190 660 q14 -10 28 0 t28 0"/><path d="M60 720 q14 -10 28 0 t28 0"/><path d="M250 590 q12 -9 24 0"/><path d="M-120 650 q14 -10 28 0 t28 0"/></g>';
    s += '<g transform="translate(150 628)"><g class="bateau"><path d="M-34 0 H34 L24 16 H-24Z" fill="#e8574a" ' + TR + '/><path d="M0 0 V-54 L30 -8 H0 M0 -46 L-22 -8 H0" fill="#fff" ' + TR + '/></g></g>';
    s += '<g class="flaqueG"><ellipse class="flaque" cx="790" cy="722" rx="62" ry="15"/><path class="givre" d="M756 720 l20 -6 M790 728 l26 -8 M800 716 l14 -4" stroke="#fff" stroke-width="3" stroke-linecap="round"/></g>';
    s += '<g class="fleurs">';
    [[470, 700, '#ff6b9a'], [520, 742, '#ffd23c'], [690, 690, '#fff'], [720, 748, '#ff6b9a'], [860, 640, '#ffd23c'], [1010, 690, '#fff'], [960, 630, '#ff6b9a'], [1170, 700, '#ffd23c'], [660, 640, '#ff6b9a'], [880, 745, '#fff']].forEach(function (p) {
      s += '<g transform="translate(' + p[0] + ' ' + p[1] + ')"><path d="M0 0 V14" stroke="#3c9b4a" stroke-width="3"/><circle cx="-5" r="4.5" fill="' + p[2] + '"/><circle cx="5" r="4.5" fill="' + p[2] + '"/><circle cy="-5" r="4.5" fill="' + p[2] + '"/><circle cy="5" r="4.5" fill="' + p[2] + '"/><circle r="3" fill="#ff9e2a"/></g>';
    });
    s += '</g><g class="tapis">';
    [[1000, 738, 20], [1050, 750, -30], [1130, 744, 50], [1160, 730, -10], [1105, 754, 0], [1020, 722, 70], [1185, 750, 30], [970, 752, -50]].forEach(function (p, k) {
      s += '<ellipse transform="translate(' + p[0] + ' ' + p[1] + ') rotate(' + p[2] + ')" rx="9" ry="4.5" fill="' + ['#e8742a', '#d9482f', '#f2b13c'][k % 3] + '"/>';
    });
    s += '</g>';
    s += '<g class="arbreG"><g transform="translate(1092 742) scale(1.3)"><g class="arbre">' + arbre() + '</g></g></g>';
    s += '<g class="banc">' + nuage('b1', 250, 92, 2.1) + nuage('b2', 620, 64, 2.5) + nuage('b3', 980, 96, 2.2) + '</g>';
    s += '<path class="eclair" d="M650 150 L596 290 L640 290 L600 420 L706 252 L660 252 L694 150Z" fill="#ffe04a" ' + TR + '/>';
    s += '<rect class="lueur" x="-3000" y="-3000" width="7200" height="6000" fill="url(#gLueur)"/>';
    s += '<g id="extra"></g>';
    s += '<g id="lou"><g transform="translate(600 746)"><g class="corps">' + lou() + '</g></g></g>';
    s += '<rect class="flashR" x="-3000" y="-3000" width="7200" height="6000" fill="#fff"/>';
    return '<svg id="paysage" viewBox="0 0 1200 760" preserveAspectRatio="xMidYMax meet" data-temps="soleil" data-saison="ete" role="img" aria-label="La colline de la station météo, la mer, la montagne et la rivière">' + s + '</svg>';
  }

  /* ───────── les pictogrammes ───────── */
  function fl(x, y, r) {   // un flocon à six branches
    var s = '', i; for (i = 0; i < 3; i++) s += '<path transform="rotate(' + i * 60 + ' ' + x + ' ' + y + ')" d="M' + (x - r) + ' ' + y + ' H' + (x + r) + '"/>';
    return s;
  }
  var NU = 'M22 58 Q10 58 12 46 Q14 36 26 38 Q28 22 46 24 Q56 12 70 22 Q84 24 82 40 Q94 42 92 52 Q90 58 80 58Z';
  var IC = {
    soleil: function () { var s = '', i; for (i = 0; i < 8; i++) s += '<path transform="rotate(' + i * 45 + ' 50 50)" d="M50 8 V20"/>'; return '<g ' + TR + ' stroke-width="5">' + s + '</g><circle cx="50" cy="50" r="22" fill="#ffd23c" ' + TR + '/>'; },
    pluie: function () { return '<path d="' + NU + '" fill="#aebdd0" ' + TR + '/><g stroke="#2e8fdc" stroke-width="6" stroke-linecap="round"><path d="M30 68 l-5 14"/><path d="M50 68 l-5 14"/><path d="M70 68 l-5 14"/></g>'; },
    neige: function () { return '<path d="' + NU + '" fill="#e9eef6" ' + TR + '/><g stroke="#4aa3df" stroke-width="3.4" stroke-linecap="round">' + fl(28, 76, 9) + fl(52, 82, 9) + fl(76, 74, 9) + '</g>'; },
    vent: function () { return '<g fill="none" stroke="#3d92c4" stroke-width="6" stroke-linecap="round"><path d="M10 36 H58 Q74 36 72 24 Q70 14 60 18"/><path d="M10 54 H76 Q92 54 90 66 Q88 76 78 72"/><path d="M10 72 H46 Q58 72 56 82 Q54 90 46 86"/></g><ellipse transform="rotate(-30 82 34)" cx="82" cy="34" rx="9" ry="5" fill="#e8742a" ' + TR + ' stroke-width="2"/>'; },
    orage: function () { return '<path d="' + NU + '" fill="#5d6783" ' + TR + '/><path d="M52 54 L36 78 H48 L40 96 L66 70 H54 L62 54Z" fill="#ffd23c" ' + TR + '/>'; },
    arc: function () { var c = ['#e8443a', '#ffd23c', '#4fc26a', '#4f5fd0'], s = '', i, r; for (i = 0; i < 4; i++) { r = 40 - i * 8; s += '<path d="M' + (50 - r) + ' 72 A' + r + ' ' + r + ' 0 0 1 ' + (50 + r) + ' 72" stroke="' + c[i] + '"/>'; } return '<g fill="none" stroke-width="8">' + s + '</g><g fill="#fff" ' + TR + ' stroke-width="2.4"><path d="M4 80 q-2 -12 10 -10 q4 -8 12 -2 q8 0 6 12Z"/><path d="M68 80 q-2 -12 10 -10 q4 -8 12 -2 q8 0 6 12Z"/></g>'; },
    maison: function () { return '<g transform="translate(50 92) scale(.78)">' + cabane() + '</g>'; },
    chapeau: function () { return '<g ' + TR + '><ellipse cx="50" cy="66" rx="44" ry="13" fill="#f2cf7a"/><path d="M24 64 Q24 26 50 26 Q76 26 76 64Z" fill="#f2cf7a"/><path d="M24 56 Q50 68 76 56" stroke="#e8574a" stroke-width="8" fill="none"/></g>'; },
    lunettes: function () { return '<g ' + TR + '><circle cx="30" cy="54" r="19" fill="#2b2540"/><circle cx="70" cy="54" r="19" fill="#2b2540"/><path d="M46 50 Q50 46 54 50 M12 48 L4 40 M88 48 L96 40" fill="none" stroke-width="4"/><path d="M22 46 l8 -6 M62 46 l8 -6" stroke="#fff"/></g>'; },
    maillot: function () { return '<g ' + TR + '><path d="M16 26 H84 L90 78 H56 L50 54 L44 78 H10Z" fill="#ff8a3c"/><path d="M16 36 H84" stroke-width="2.4"/></g><circle cx="30" cy="54" r="5" fill="#fff"/><circle cx="68" cy="48" r="5" fill="#fff"/><circle cx="74" cy="66" r="4.4" fill="#fff"/><circle cx="26" cy="70" r="4.4" fill="#fff"/>'; },
    cire: function () { return '<g ' + TR + '><path d="M30 26 L10 50 L20 60 L30 48 V88 H70 V48 L80 60 L90 50 L70 26 Q60 34 50 34 Q40 34 30 26Z" fill="#ffcf33"/><path d="M36 24 Q50 2 64 24 Q58 34 50 34 Q42 34 36 24Z" fill="#ffcf33"/><path d="M50 34 V88" stroke-width="2"/></g><circle cx="56" cy="48" r="2.6" fill="' + E + '"/><circle cx="56" cy="62" r="2.6" fill="' + E + '"/><circle cx="56" cy="76" r="2.6" fill="' + E + '"/>'; },
    bottes: function () { return '<g ' + TR + '><path d="M12 14 H40 V62 Q40 68 46 68 Q52 70 50 84 H12Z" fill="#e8574a"/><path d="M56 22 H82 V66 Q82 72 88 72 Q94 74 92 88 H56Z" fill="#e8574a"/><path d="M12 24 H40 M56 32 H82" stroke="#ffd23c" stroke-width="4"/></g>'; },
    parapluie: function () { return '<g ' + TR + '><path d="M50 42 V82 Q50 92 40 92 Q32 92 32 84" fill="none" stroke-width="5" stroke="#7d5126"/><path d="M6 48 A44 40 0 0 1 94 48 Q83 38 72 48 Q61 38 50 48 Q39 38 28 48 Q17 38 6 48Z" fill="#ff6b5a"/><path d="M50 8 V4"/></g>'; },
    bonnet: function () { return '<g ' + TR + '><path d="M16 66 Q14 22 50 22 Q86 22 84 66Z" fill="#e8574a"/><rect x="10" y="60" width="80" height="20" rx="10" fill="#fff"/><circle cx="50" cy="16" r="11" fill="#fff"/><path d="M30 62 v16 M50 62 v16 M70 62 v16" stroke-width="2" opacity=".4"/></g>'; },
    moufles: function () { return '<g ' + TR + '><path d="M14 44 Q14 20 30 20 Q44 20 44 44 V58 H14Z" fill="#3fbf9f"/><path d="M44 40 Q54 34 54 46 Q52 54 44 54" fill="#3fbf9f"/><rect x="11" y="58" width="36" height="18" rx="6" fill="#fff"/><path d="M86 50 Q86 26 70 26 Q56 26 56 50 V64 H86Z" fill="#3fbf9f"/><rect x="53" y="64" width="36" height="18" rx="6" fill="#fff"/></g>'; },
    manteau: function () { return '<g ' + TR + '><path d="M32 14 L8 34 L14 70 L26 66 V90 H74 V66 L86 70 L92 34 L68 14 Q50 26 32 14Z" fill="#3f78c9"/><path d="M36 14 Q50 30 64 14" fill="#f6e3bd"/><path d="M50 26 V90 M26 46 H74 M26 68 H74" stroke-width="2" opacity=".5"/></g>'; },
    echarpe: function () { return '<g ' + TR + '><path d="M14 30 Q50 10 86 30 Q90 44 78 48 Q50 30 22 48 Q10 44 14 30Z" fill="#e8574a"/><path d="M56 40 H78 V90 H56Z" fill="#e8574a"/><path d="M56 62 H78 M56 76 H78" stroke="#fff" stroke-width="5"/></g>'; },
    thermo: function () { return '<g ' + TR + '><path d="M42 12 Q50 4 58 12 V60 Q70 68 68 80 Q64 94 50 94 Q36 94 32 80 Q30 68 42 60Z" fill="#fff"/><path d="M50 78 V34" stroke="#e8443a" stroke-width="8"/><circle cx="50" cy="78" r="10" fill="#e8443a"/><path d="M64 24 h10 M64 38 h10 M64 52 h10" stroke-width="2.4"/></g>'; },
    girouette: function () { return '<g ' + TR + '><path d="M50 96 V30" stroke-width="5"/><path d="M34 70 H66 M50 62 V78" stroke-width="2.4"/><path d="M14 30 H78 M14 30 L4 18 V42Z M94 30 L74 20 V40Z" fill="#e8574a"/><circle cx="50" cy="30" r="6" fill="#ffd23c"/></g>'; },
    pluvio: function () { return '<g ' + TR + '><path d="M28 16 H72 L64 92 H36Z" fill="#dff3ff"/><path d="M32.5 56 H67.5 L64 92 H36Z" fill="#5bb8e8"/><path d="M22 16 H78"/><path d="M58 30 h9 M57 44 h9 M56 70 h8" stroke-width="2.4"/></g><path d="M50 2 q-5 8 0 10 q5 -2 0 -10Z" fill="#2e8fdc"/>'; },
    cycle: function () { return '<g fill="none" stroke="#2e8fdc" stroke-width="7" stroke-linecap="round"><path d="M20 62 A32 32 0 0 1 74 28"/><path d="M80 40 A32 32 0 0 1 28 76"/></g><path d="M66 18 L82 26 L70 38Z M34 86 L18 78 L30 66Z" fill="#2e8fdc"/><path d="M50 34 Q36 54 50 62 Q64 54 50 34Z" fill="#5bb8e8" ' + TR + ' stroke-width="2.4"/>'; },
    terre: function () { return '<path d="M66 8 L34 92" ' + TR + '/><circle cx="50" cy="50" r="30" fill="#3d8fe0" ' + TR + '/><path d="M38 30 q10 -6 16 2 q6 6 -2 12 q-10 4 -14 -4Z M54 56 q10 -4 12 6 q0 8 -8 8 q-8 -4 -4 -14Z" fill="#59c26a"/><circle cx="18" cy="18" r="9" fill="#ffd23c" ' + TR + ' stroke-width="2.4"/>'; },
    carte: function () { return '<rect x="8" y="14" width="84" height="72" rx="10" fill="#8fd3f4" ' + TR + '/><path d="M26 54 Q22 34 42 30 Q58 22 70 34 Q82 44 72 60 Q62 74 44 70 Q30 68 26 54Z" fill="#9bd66f" ' + TR + ' stroke-width="2.4"/><circle cx="40" cy="44" r="7" fill="#ffd23c" ' + TR + ' stroke-width="2"/><path d="M56 50 q10 -6 12 4 q-2 6 -12 4Z" fill="#fff" ' + TR + ' stroke-width="2"/>'; },
    froid: function () { return '<g stroke="#2e8fdc" stroke-width="7" stroke-linecap="round">' + fl(50, 50, 36) + '</g><g stroke="#2e8fdc" stroke-width="5" stroke-linecap="round" fill="none"><path d="M50 26 l-9 -9 M50 26 l9 -9 M50 74 l-9 9 M50 74 l9 9"/></g>'; },
    goutte: function () { return '<path d="M50 8 Q20 48 22 64 Q26 90 50 92 Q74 90 78 64 Q80 48 50 8Z" fill="#5bb8e8" ' + TR + '/><path d="M38 62 q2 14 14 16" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/>'; },
    micro: function () { return '<g ' + TR + '><rect x="36" y="8" width="28" height="48" rx="14" fill="#59627b"/><path d="M40 22 h20 M40 32 h20 M40 42 h20" stroke="#c9d1e0" stroke-width="2.6"/><path d="M26 42 q0 26 24 26 t24 -26 M50 68 v20 M34 90 h32" fill="none" stroke-width="5"/></g>'; },
    etoile: function () { return '<path d="M50 8 L61 36 L92 38 L68 58 L76 88 L50 72 L24 88 L32 58 L8 38 L39 36Z" fill="#ffd23c" ' + TR + '/>'; }
  };
  var COULEURS = { rouge: '#e8443a', jaune: '#ffd23c', vert: '#4fc26a', violet: '#9a55c9' };
  function ic(nom) {
    if (IC[nom]) return svg('0 0 100 100', IC[nom](), 'class="ic"');
    if (COULEURS[nom]) return svg('0 0 100 100', '<path d="M50 10 Q84 8 90 44 Q96 84 54 90 Q12 94 10 52 Q10 14 50 10Z" fill="' + COULEURS[nom] + '" ' + TR + '/>', 'class="ic"');
    if (FORMES[nom]) return svg('0 0 100 100', '<rect width="100" height="100" rx="16" fill="' + (nom === 'cirrus' ? '#5fb4ea' : nom === 'cumulonimbus' ? '#8a97b4' : nom === 'stratus' ? '#cfd9e6' : '#8fd3f4') + '"/>' + FORMES[nom], 'class="ic"');
    if (/^(printemps|ete|automne|hiver)$/.test(nom)) return svg('0 0 100 100', '<path class="solA" d="M4 92 Q50 80 96 92 V100 H4Z"/><g transform="translate(50 94) scale(.47)"><g class="arbre">' + arbre() + '</g></g>', 'class="ic" data-saison="' + nom + '"');
    if (nom === 'arbre') return svg('0 0 100 100', '<path class="solA" d="M4 92 Q50 80 96 92 V100 H4Z"/><g transform="translate(50 94) scale(.47)"><g class="arbre">' + arbre() + '</g></g>', 'class="ic" data-saison="ete"');
    return '';
  }

  /* ───────── les instruments et les schémas ───────── */
  var tab = {};
  function yT(t) { return 392 - (t + 20) * 5.6; }       // la hauteur d'une température sur le grand thermomètre
  tab.thermo = function (o) {
    var s = '', t, y;
    s += '<rect class="ombre" x="14" y="18" width="232" height="460" rx="26"/><rect x="14" y="10" width="232" height="460" rx="26" fill="#fff8ea" ' + TR + '/><text x="130" y="42" class="tTitre">°C</text>';
    s += '<path d="M112 56 Q130 40 148 56 V396 Q166 408 166 428 Q166 462 130 462 Q94 462 94 428 Q94 408 112 396Z" fill="#fff" ' + TR + '/>';
    s += '<rect class="liquide" x="121" y="' + f(yT(o.v)) + '" width="18" height="' + f(424 - yT(o.v)) + '" rx="6" fill="' + (o.petit ? teinte(o.v) : '#e8443a') + '"/><circle class="bulbe" cx="130" cy="428" r="25" fill="' + (o.petit ? teinte(o.v) : '#e8443a') + '"/><circle cx="121" cy="420" r="7" fill="#fff" opacity=".5"/>';
    for (t = -20; t <= 40; t++) {
      y = f(yT(t));
      s += '<path d="M150 ' + y + ' h' + (t % 10 === 0 ? 26 : t % 5 === 0 ? 18 : 10) + '" stroke="' + E + '" stroke-width="' + (t % 10 === 0 ? 3 : 1.6) + '"/>';
      if (t % 10 === 0) s += '<text x="232" y="' + (y + 7) + '" class="tNum' + (t === 0 ? ' zero' : '') + '">' + (t < 0 ? '−' + (-t) : t) + '</text>';
    }
    s += '<path d="M24 ' + yT(0) + ' H104" stroke="#3aa7e8" stroke-width="2.4" stroke-dasharray="5 5"/><g stroke="#3aa7e8" stroke-width="2.6" stroke-linecap="round">' + fl(50, yT(0) - 18, 10) + '</g>';
    if (o.petit) { s += '<g transform="translate(52 ' + f(yT(32)) + ')"><g stroke="#f2a03c" stroke-width="3.4" stroke-linecap="round">'; for (t = 0; t < 8; t++) s += '<path transform="rotate(' + t * 45 + ')" d="M0 -15 V-22"/>'; s += '</g><circle r="10.5" fill="#ffd23c" ' + TR + ' stroke-width="2.4"/></g>'; }
    if (o.repere != null) s += '<g class="repere"><path d="M70 ' + yT(o.repere) + ' L52 ' + (yT(o.repere) - 10) + ' V' + (yT(o.repere) + 10) + 'Z M70 ' + yT(o.repere) + ' H110" fill="#3aa7e8" stroke="#3aa7e8" stroke-width="3"/><text x="26" y="' + (yT(o.repere) - 16) + '" class="tPetit">matin</text></g>';
    return svg('0 0 260 480', s, 'class="t-thermo"');
  };
  function teinte(v) { return v <= 0 ? '#3f8fe0' : v < 12 ? '#36b3ad' : v < 22 ? '#f2a03c' : '#e8443a'; }
  tab.reglerThermo = function (racine, v, colore) {
    var l = racine.querySelector('.liquide'), b = racine.querySelector('.bulbe'); if (!l) return;
    l.setAttribute('y', f(yT(v))); l.setAttribute('height', f(424 - yT(v)));
    if (colore) { l.setAttribute('fill', teinte(v)); if (b) b.setAttribute('fill', teinte(v)); }
  };
  // la température montrée à une hauteur du dessin (y en unités du viewBox)
  tab.lireThermo = function (y) { return Math.round((392 - y) / 5.6 - 20); };
  tab.girouette = function (o) {
    var s = '', i, L = [['N', 0], ['E', 90], ['S', 180], [OUEST, 270]];
    s += '<circle class="ombre" cx="170" cy="178" r="158"/><circle cx="170" cy="170" r="158" fill="#fff8ea" ' + TR + '/><circle cx="170" cy="170" r="112" fill="#fff" ' + TR + ' stroke-width="2"/>';
    for (i = 0; i < 16; i++) s += '<path transform="rotate(' + i * 22.5 + ' 170 170)" d="M170 58 v' + (i % 4 === 0 ? 20 : i % 2 === 0 ? 14 : 8) + '" stroke="' + E + '" stroke-width="' + (i % 4 === 0 ? 3.4 : 2) + '"/>';
    L.forEach(function (l) { var a = l[1] * Math.PI / 180; s += '<text x="' + f(170 + 135 * Math.sin(a)) + '" y="' + f(170 - 135 * Math.cos(a) + 12) + '" class="tCard' + (l[0] === 'N' ? ' nord' : '') + '">' + l[0] + '</text>'; });
    if (o.nuages) s += '<g class="passe' + (o.nuages < 0 ? ' retour' : '') + '"><g transform="translate(170 250) scale(.5)"><g fill="#dfe7f2" ' + TR + '><ellipse cx="0" cy="18" rx="72" ry="22"/><circle cx="-34" cy="4" r="26"/><circle cx="2" cy="-12" r="34"/><circle cx="40" cy="6" r="24"/></g></g></g>';
    s += '<g transform="translate(170 170)"><g class="aiguille" style="transform:rotate(' + o.dir + 'deg)"><path d="M0 74 V-70" stroke="' + E + '" stroke-width="7" stroke-linecap="round"/><path d="M0 -98 L-20 -62 H20Z" fill="#e8574a" ' + TR + '/><path d="M-17 52 L0 40 L17 52 V88 L0 76 L-17 88Z" fill="#ffd23c" ' + TR + '/></g><circle r="11" fill="#ffd23c" ' + TR + '/></g>';
    return svg('0 0 340 340', s, 'class="t-giro"');
  };
  function jauge(x, mm, nom, large) {                   // un pluviomètre gradué de 0 à 50 mm
    var s = '', m, y, w = large ? 96 : 70, y0 = 372, pas = 6;
    s += '<path d="M' + (x - w / 2 - 14) + ' 52 H' + (x + w / 2 + 14) + ' L' + (x + w / 2) + ' 74 H' + (x - w / 2) + 'Z" fill="#dff3ff" ' + TR + '/>';
    s += '<rect x="' + (x - w / 2) + '" y="74" width="' + w + '" height="' + (y0 - 74) + '" fill="#f4fbff" ' + TR + '/>';
    if (mm > 0) s += '<rect class="eau" x="' + (x - w / 2 + 1.5) + '" y="' + (y0 - mm * pas) + '" width="' + (w - 3) + '" height="' + (mm * pas - 1.5) + '" fill="#5bb8e8"/><path d="M' + (x - w / 2 + 1.5) + ' ' + (y0 - mm * pas) + ' h' + (w - 3) + '" stroke="#2e8fdc" stroke-width="3"/>';
    for (m = 0; m <= 50; m += 5) {
      y = y0 - m * pas;
      s += '<path d="M' + (x + w / 2) + ' ' + y + ' h-' + (m % 10 === 0 ? 24 : 14) + '" stroke="' + E + '" stroke-width="' + (m % 10 === 0 ? 3 : 1.8) + '"/>';
      if (m % 10 === 0) s += '<text x="' + (x + w / 2 + 8) + '" y="' + (y + 7) + '" class="tNum g">' + (m || '') + '</text>';
    }
    s += '<rect x="' + (x - w / 2 - 10) + '" y="' + y0 + '" width="' + (w + 20) + '" height="12" rx="5" fill="#b9783f" ' + TR + '/>';
    if (nom) s += '<text x="' + x + '" y="412" class="tNom">' + nom + '</text>';
    return s;
  }
  tab.pluvio = function (o) { return svg('0 0 260 420', '<rect class="ombre" x="10" y="18" width="240" height="400" rx="26"/><rect x="10" y="10" width="240" height="400" rx="26" fill="#fff8ea" ' + TR + '/><text x="130" y="40" class="tTitre">mm</text>' + jauge(112, o.mm, '', true), 'class="t-pluvio"'); };
  tab.jours = function (o) {
    return svg('0 0 520 430', '<rect class="ombre" x="10" y="18" width="500" height="410" rx="26"/><rect x="10" y="10" width="500" height="410" rx="26" fill="#fff8ea" ' + TR + '/><text x="260" y="40" class="tTitre">mm</text>' + o.jours.map(function (j, i) { return jauge(88 + i * 164, j[1], j[0]); }).join(''), 'class="t-jours"');
  };
  function cielCarte(w, h, sombre) { return '<rect class="ombre" x="6" y="14" width="' + (w - 12) + '" height="' + (h - 12) + '" rx="26"/><rect x="6" y="6" width="' + (w - 12) + '" height="' + (h - 12) + '" rx="26" fill="' + (sombre ? '#8a97b4' : '#7ec8f2') + '" ' + TR + '/>'; }
  tab.nuage = function (o) {
    var n = o.n, haut = n === 'cirrus', s = cielCarte(440, 330, n === 'cumulonimbus' || n === 'stratus');
    s += '<path d="M8 300 Q120 276 220 292 T432 284 V310 Q432 324 418 324 H22 Q8 324 8 310Z" fill="#8fd16a"/><g transform="translate(60 304) scale(.16)"><g class="arbre">' + arbre() + '</g></g><g transform="translate(380 300) scale(.2)">' + cabane() + '</g>';
    s += '<g transform="translate(' + (n === 'cumulonimbus' ? '86 10) scale(2.7' : haut ? '70 0) scale(3' : n === 'stratus' ? '50 60) scale(3.4 2.4' : '95 70) scale(2.5') + ')">' + FORMES[n] + '</g>';
    return svg('0 0 440 330', s, 'class="t-nuage" data-saison="ete"');
  };
  tab.album = function () {
    var s = cielCarte(560, 400);
    s += '<path d="M8 372 Q150 350 280 364 T552 356 V380 Q552 394 538 394 H22 Q8 394 8 380Z" fill="#8fd16a"/>';
    s += '<path d="M40 40 V356" stroke="#fff" stroke-width="3" stroke-dasharray="2 8" stroke-linecap="round"/><text x="50" y="52" class="tAlt">très haut : plus de 6 km</text><text x="50" y="344" class="tAlt">bas : moins de 2 km</text>';
    s += '<g transform="translate(120 56) scale(1.5)">' + FORMES.cirrus + '</g><text x="196" y="186" class="tLab">Cirrus</text>';
    s += '<g transform="translate(60 204) scale(1.25)">' + FORMES.cumulus + '</g><text x="122" y="316" class="tLab">Cumulus</text>';
    s += '<g transform="translate(206 210) scale(1.5 1.15)">' + FORMES.stratus + '</g><text x="280" y="316" class="tLab">Stratus</text>';
    s += '<g transform="translate(336 106) scale(2.15)">' + FORMES.cumulonimbus + '</g><text x="444" y="350" class="tLab">Cumulonimbus</text><text x="444" y="92" class="tAlt" text-anchor="middle">de bas en très haut</text>';
    return svg('0 0 560 400', s, 'class="t-album"');
  };
  /* le bocal : la même eau, glace, liquide ou vapeur selon la température */
  function yB(t) { return 372 - (t + 20) * 2.2; }
  var ETATS = { glace: 'Solide : de la glace', liquide: 'Liquide : de l’eau', vapeur: 'Gaz : de la vapeur d’eau' };
  function etatEau(v) { return v <= 0 ? 'glace' : v < 100 ? 'liquide' : 'vapeur'; }
  tab.bocal = function (o) {
    var s = '', t, y, m = 372;
    s += '<rect class="ombre" x="6" y="14" width="548" height="412" rx="26"/><rect x="6" y="6" width="548" height="412" rx="26" fill="#fff8ea" ' + TR + '/><text x="92" y="38" class="tTitre">°C</text>';
    s += '<path d="M80 60 Q92 46 104 60 V374 Q116 381 116 392 Q116 412 92 412 Q68 412 68 392 Q68 381 80 374Z" fill="#fff" ' + TR + '/>';
    s += '<rect class="liquide" x="86" y="' + f(yB(o.v)) + '" width="12" height="' + f(390 - yB(o.v)) + '" rx="4" fill="' + teinte(o.v / 3) + '"/><circle class="bulbe" cx="92" cy="393" r="14" fill="' + teinte(o.v / 3) + '"/>';
    for (t = -20; t <= 120; t += 5) {
      y = f(yB(t));
      s += '<path d="M106 ' + y + ' h' + (t % 20 === 0 ? 20 : t % 10 === 0 ? 13 : 7) + '" stroke="' + E + '" stroke-width="' + (t % 20 === 0 ? 3 : 1.6) + '"/>';
      if (t % 20 === 0) s += '<text x="132" y="' + (y + 7) + '" class="tNum g' + (t === 0 ? ' zero' : '') + '">' + (t < 0 ? '−' + (-t) : t) + '</text>';
    }
    s += '<text class="tEtat" x="' + m + '" y="48">' + ETATS[etatEau(o.v)] + '</text>';
    s += '<g class="b-vapeur">' + [[-34, 118, 18], [8, 96, 23], [42, 124, 16], [-4, 136, 15]].map(function (p, i) { return '<circle class="bouffee" style="animation-delay:' + (-i * 0.5) + 's" cx="' + (m + p[0]) + '" cy="' + p[1] + '" r="' + p[2] + '" fill="#fff" stroke="#c9d6e6" stroke-width="2"/>'; }).join('') + '</g>';
    s += '<rect x="212" y="384" width="320" height="14" rx="6" fill="#b9783f" ' + TR + '/><path d="M' + (m - 92) + ' 384 L' + (m - 80) + ' 336 H' + (m + 80) + ' L' + (m + 92) + ' 384" fill="none" stroke="' + E + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
    s += '<g class="b-flamme" style="transform-origin:' + m + 'px 384px"><path d="M' + (m - 26) + ' 384 q-8 -20 9 -34 q0 12 8 14 q-3 -20 11 -31 q3 18 15 26 q9 9 5 25Z" fill="#ff8a2a" ' + TR + ' stroke-width="2.4"/><path d="M' + (m - 10) + ' 384 q-5 -12 8 -21 q1 9 9 13 q4 4 2 8Z" fill="#ffd23c"/></g>';
    s += '<g class="b-froid" stroke="#3aa7e8" stroke-width="3" stroke-linecap="round">' + fl(m - 116, 300, 12) + fl(m + 118, 290, 12) + fl(m - 128, 236, 8) + fl(m + 132, 226, 8) + '</g>';
    s += '<path d="M' + (m - 76) + ' 168 v146 q0 20 20 20 h112 q20 0 20 -20 V168" fill="#eef8ff" fill-opacity=".75" ' + TR + ' stroke-width="4"/>';
    s += '<g class="b-liquide"><path d="M' + (m - 74) + ' 226 q19 -9 37 0 t37 0 t37 0 t37 0 v88 q0 18 -18 18 h-112 q-18 0 -18 -18Z" fill="#5bb8e8"/><path d="M' + (m - 56) + ' 250 v46" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".5"/></g>';
    s += '<g class="b-bulles">' + [[-46, 312, 7], [-14, 322, 5], [20, 308, 8], [50, 318, 6], [0, 290, 5], [-32, 282, 6], [38, 284, 5]].map(function (p, i) { return '<circle class="bulleB" style="animation-delay:' + (-i * 0.23) + 's" cx="' + (m + p[0]) + '" cy="' + p[1] + '" r="' + p[2] + '" fill="#fff" opacity=".9"/>'; }).join('') + '</g>';
    s += '<g class="b-glace"><path d="M' + (m - 62) + ' 238 l22 -12 h80 l22 12 v76 q0 14 -14 14 h-96 q-14 0 -14 -14Z" fill="#d6eeff" stroke="#6aaee6" stroke-width="4" stroke-linejoin="round"/><path d="M' + (m - 62) + ' 238 h124 M' + (m - 40) + ' 256 v36 M' + (m + 26) + ' 276 l18 -11" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/><path d="M' + (m - 18) + ' 284 l14 18 l20 -7" fill="none" stroke="#6aaee6" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/></g>';
    return svg('0 0 560 432', s, 'class="t-bocal" data-etat="' + etatEau(o.v) + '" style="--feu:' + f(Math.max(0, Math.min(1.15, (o.v - 10) / 90))) + '"');
  };
  tab.reglerBocal = function (racine, v) {
    var sv = racine.querySelector('.t-bocal'), l = racine.querySelector('.liquide'), b = racine.querySelector('.bulbe'), n = racine.querySelector('.tEtat'); if (!sv) return;
    l.setAttribute('y', f(yB(v))); l.setAttribute('height', f(390 - yB(v))); l.setAttribute('fill', teinte(v / 3)); b.setAttribute('fill', teinte(v / 3));
    sv.setAttribute('data-etat', etatEau(v)); sv.style.setProperty('--feu', f(Math.max(0, Math.min(1.15, (v - 10) / 90)))); n.textContent = ETATS[etatEau(v)];
  };
  tab.lireBocal = function (y) { return Math.round(((372 - y) / 2.2 - 20) / 5) * 5; };

  /* les relevés de la semaine : les barres de pluie, la courbe des températures */
  var JR = ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.', 'sam.', 'dim.'];
  function cadre(titre, unite) { return '<rect class="ombre" x="6" y="14" width="548" height="392" rx="26"/><rect x="6" y="6" width="548" height="392" rx="26" fill="#fff8ea" ' + TR + '/><text x="300" y="38" class="tTitre">' + titre + '</text><text x="62" y="62" class="tNum">' + unite + '</text>'; }
  tab.barres = function (o) {
    var s = cadre('La pluie de la semaine', 'mm'), i, x, y = function (v) { return 344 - v * 13.4; };
    for (i = 0; i <= 20; i += 2) { s += '<path d="M72 ' + f(y(i)) + ' H538" stroke="' + (i ? '#dccfae' : E) + '" stroke-width="' + (i ? (i % 4 ? 1.4 : 2.4) : 3.4) + '"/>'; if (i % 4 === 0) s += '<text x="62" y="' + f(y(i) + 7) + '" class="tNum">' + i + '</text>'; }
    s += '<path d="M72 ' + f(y(20) - 6) + ' V344" stroke="' + E + '" stroke-width="3.4" stroke-linecap="round"/>';
    o.v.forEach(function (v, k) { x = 86 + k * 65; if (v) s += '<rect x="' + x + '" y="' + f(y(v)) + '" width="40" height="' + f(344 - y(v)) + '" rx="4" fill="#5bb8e8" ' + TR + '/>'; s += '<text x="' + (x + 20) + '" y="376" class="tJour">' + JR[k] + '</text>'; });
    return svg('0 0 560 412', s, 'class="t-graphe"');
  };
  tab.courbe = function (o) {
    var s = cadre('La température à 8 heures du matin', '°C'), i, pts = '', y = function (v) { return 344 - (v + 6) * 19.2; }, X = function (k) { return 106 + k * 68; };
    s += '<rect x="72" y="' + f(y(0)) + '" width="466" height="' + f(344 - y(0)) + '" fill="#d6ecff"/>';
    for (i = -6; i <= 8; i++) { s += '<path d="M72 ' + f(y(i)) + ' H538" stroke="' + (i === 0 ? '#2e8fdc' : '#dccfae') + '" stroke-width="' + (i === 0 ? 3.4 : i % 2 ? 1.2 : 2.2) + '"/>'; if (i % 2 === 0) s += '<text x="62" y="' + f(y(i) + 7) + '" class="tNum' + (i === 0 ? ' zero' : '') + '">' + (i < 0 ? '−' + (-i) : i) + '</text>'; }
    s += '<path d="M72 ' + f(y(8) - 6) + ' V344" stroke="' + E + '" stroke-width="3.4" stroke-linecap="round"/>';
    o.v.forEach(function (v, k) { pts += (k ? ' L' : 'M') + X(k) + ' ' + f(y(v)); s += '<path d="M' + X(k) + ' ' + f(y(8)) + ' V344" stroke="#e9dfc4" stroke-width="1.4"/><text x="' + X(k) + '" y="376" class="tJour">' + JR[k] + '</text>'; });
    s += '<path d="' + pts + '" fill="none" stroke="#e8443a" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
    o.v.forEach(function (v, k) { s += '<circle cx="' + X(k) + '" cy="' + f(y(v)) + '" r="8.5" fill="#fff" stroke="#e8443a" stroke-width="5"/>'; });
    return svg('0 0 560 412', s, 'class="t-graphe"');
  };
  var ORB = [['ete', 70, 190, 'été', 'fin juin'], ['automne', 280, 305, 'automne', 'fin septembre'], ['hiver', 490, 190, 'hiver', 'fin décembre'], ['printemps', 280, 75, 'printemps', 'fin mars']];
  tab.orbite = function () {
    var s = '', i, et = [[60, 40], [150, 70], [430, 36], [520, 90], [90, 330], [470, 340], [370, 60], [210, 345], [30, 150], [535, 250]];
    s += '<defs><clipPath id="cTerre"><circle r="27"/></clipPath><radialGradient id="gSol"><stop offset=".3" stop-color="#ffe46b"/><stop offset=".62" stop-color="#ffb52e"/><stop offset="1" stop-color="#ffb52e" stop-opacity="0"/></radialGradient></defs>';
    s += '<rect class="ombre" x="4" y="12" width="552" height="372" rx="26"/><rect x="4" y="4" width="552" height="372" rx="26" fill="#1c2147" ' + TR + '/>';
    et.forEach(function (p, k) { s += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (k % 3 ? 1.6 : 2.4) + '" fill="#fff" opacity=".8"/>'; });
    s += '<ellipse cx="280" cy="190" rx="210" ry="115" fill="none" stroke="#8f9bd6" stroke-width="2.4" stroke-dasharray="3 9" stroke-linecap="round"/>';
    [[131.5, 271.3, 28.7], [428.5, 271.3, -28.7], [428.5, 108.7, 208.7], [131.5, 108.7, 151.3]].forEach(function (a) { s += '<path transform="translate(' + a[0] + ' ' + a[1] + ') rotate(' + a[2] + ')" d="M10 0 L-8 -8 V8Z" fill="#c9d1ff"/>'; });
    s += '<circle cx="280" cy="190" r="62" fill="url(#gSol)"/><circle cx="280" cy="190" r="30" fill="#ffd94f" ' + TR + '/><text x="280" y="240" class="tSol">Soleil</text>';
    ORB.forEach(function (o) {
      var ombre = o[0] === 'ete' ? '<rect x="-30" y="-30" width="30" height="60" fill="#0b1030" opacity=".5"/>' : o[0] === 'hiver' ? '<rect x="0" y="-30" width="30" height="60" fill="#0b1030" opacity=".5"/>' : o[0] === 'automne' ? '<rect x="-30" y="-30" width="60" height="60" fill="#0b1030" opacity=".28"/>' : '';
      s += '<g class="terre" data-s="' + o[0] + '" transform="translate(' + o[1] + ' ' + o[2] + ')" role="button" tabindex="0" aria-label="Une position de la Terre">' +
        '<circle class="halo" r="46"/><path d="M17.2 -40.5 L-17.2 40.5" stroke="#fff" stroke-width="3" stroke-linecap="round"/><text x="22" y="-40" class="tPole">N</text>' +
        '<circle r="27" fill="#3d8fe0" stroke="#fff" stroke-width="2.4"/><g clip-path="url(#cTerre)"><path d="M-6 -22 q12 -6 18 2 q4 8 -4 12 q-12 2 -16 -6Z M-2 6 q10 -2 10 8 q-2 10 -8 10 q-8 -6 -2 -18Z M-26 -6 q8 -2 8 6 q-4 6 -8 2Z" fill="#59c26a"/>' +
        '<path d="M-24.9 10.5 L24.9 -10.5" stroke="#fff" stroke-width="1.4" stroke-dasharray="3 3" opacity=".8"/>' + ombre + '</g><circle cx="7.4" cy="-17.4" r="4.6" fill="#ff4d3d" stroke="#fff" stroke-width="1.6"/>' +
        '<g class="nomS" transform="translate(' + (o[0] === 'printemps' || o[0] === 'automne' ? '92 -62' : '0 0') + ')"><rect x="-64" y="42" width="128" height="44" rx="10" fill="#fff8ea"/><text y="60" class="tSaison">' + o[3] + '</text><text y="78" class="tMois">' + o[4] + '</text></g></g>';
    });
    return svg('0 0 560 380', s, 'class="t-orbite"');
  };
  var ZONES = { nord: [260, 96], sud: [260, 318], est: [404, 208], ouest: [116, 208], centre: [260, 208] };
  tab.carte = function () {
    var s = '', k;
    s += '<rect class="ombre" x="6" y="14" width="508" height="408" rx="26"/><rect x="6" y="6" width="508" height="408" rx="26" fill="#8fd3f4" ' + TR + '/><g fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".7"><path d="M30 60 q10 -8 20 0 t20 0"/><path d="M440 360 q10 -8 20 0 t20 0"/><path d="M36 350 q10 -8 20 0 t20 0"/></g>';
    s += '<path d="M260 30 Q360 26 420 90 Q486 150 474 220 Q470 300 392 350 Q320 400 250 386 Q150 384 86 320 Q30 262 48 190 Q52 110 130 66 Q190 30 260 30Z" fill="#f3dfa0" ' + TR + '/>';
    s += '<path d="M260 44 Q352 40 408 98 Q470 154 458 220 Q454 292 382 338 Q316 384 250 372 Q158 370 98 310 Q46 256 62 192 Q66 118 138 78 Q194 44 260 44Z" fill="#9bd66f"/>';
    s += '<g ' + TR + ' stroke-width="2.4"><path d="M204 250 L246 170 L270 208 L286 184 L322 250Z" fill="#a9a3b8"/><path d="M246 170 L258 189 L247 186 L240 194 L235 191Z M286 184 L296 201 L287 199 L281 204 L277 199Z" fill="#fff"/></g>';
    s += '<g transform="translate(462 62) scale(.8)"><circle r="34" fill="#fff8ea" ' + TR + ' stroke-width="2.4"/><path d="M0 -24 L7 0 L0 24 L-7 0Z" fill="#e8574a" ' + TR + ' stroke-width="2"/><path d="M-24 0 L0 -6 L24 0 L0 6Z" fill="#fff" ' + TR + ' stroke-width="2"/><text y="-36" class="tRose nord">N</text><text y="52" class="tRose">S</text><text x="44" y="7" class="tRose">E</text><text x="-44" y="7" class="tRose">' + OUEST + '</text></g>';
    for (k in ZONES) s += '<g class="zone" data-z="' + k + '" transform="translate(' + ZONES[k][0] + ' ' + ZONES[k][1] + ')" role="button" tabindex="0" aria-label="Une région de l’île"><circle class="prise" r="54"/><circle r="44"/><g class="picto"></g></g>';
    return svg('0 0 520 420', s, 'class="t-carte"');
  };
  tab.compte = function () {
    return '<div class="t-compte"><span class="ecl">' + ic('orage') + '</span><b id="secondes">…</b><span id="boum">L’éclair\u202f!</span><button type="button" id="rejouer"><span class="pic">↺</span> Revoir l’éclair</button></div>';
  };

  /* ───────── le cycle de l'eau : ce qu'on ajoute au paysage ───────── */
  var BOUEES = [[881, 529], [739, 588], [585, 605], [434, 641]];       // de la montagne à la mer
  function cycle() {
    var s = '';
    s += '<circle class="touche" data-c="soleil" cx="190" cy="132" r="112"/><rect class="touche" data-c="mer" x="-400" y="600" width="720" height="200"/>';
    s += '<circle class="touche" data-c="montagne" cx="980" cy="420" r="120"/><g id="cVapeurs"></g>';
    s += '<g id="cNuage" style="transform:translate(250px,150px) scale(.2);opacity:0"><g class="cDans"><g class="cPluie" stroke="#2e8fdc" stroke-width="5" stroke-linecap="round">';
    for (var i = 0; i < 9; i++) s += '<path class="g' + (i % 3) + '" d="M' + (-64 + i * 16) + ' 34 l-6 22"/>';
    s += '</g><g class="cForme" ' + TR + '><ellipse cx="0" cy="18" rx="80" ry="24"/><circle cx="-38" cy="2" r="30"/><circle cx="4" cy="-16" r="38"/><circle cx="44" cy="4" r="27"/></g><g class="cForme sansbord"><ellipse cx="0" cy="18" rx="78.5" ry="22.5"/><circle cx="-38" cy="2" r="28.5"/><circle cx="4" cy="-16" r="36.5"/><circle cx="44" cy="4" r="25.5"/></g></g><circle class="touche" data-c="nuage" r="120"/></g>';
    s += '<g id="cBouees">' + BOUEES.map(function (b, k) { return '<g class="bouee" data-c="bouee" data-k="' + k + '" transform="translate(' + b[0] + ' ' + b[1] + ')"><g class="flotte"><circle r="19" fill="#fff" ' + TR + '/><circle r="19" fill="none" stroke="#e8574a" stroke-width="9" stroke-dasharray="14.9 14.9"/><circle r="19" fill="none" ' + TR + '/><circle r="8" fill="#5bb8e8" ' + TR + ' stroke-width="2"/></g><circle class="touche" r="76"/></g>'; }).join('') + '</g>';
    s += '<circle id="cGoutte" r="11" cx="938" cy="468" fill="#2e8fdc" stroke="#fff" stroke-width="3" opacity="0"/>';
    s += '<g id="cEtiq"></g>';
    return s;
  }
  function vapeur(x) {
    return '<g class="vapeur" data-c="vapeur" style="transform:translate(' + x + 'px,560px)"><g class="ondule"><g class="vGaz" fill="none" stroke="#fff" stroke-width="7" stroke-linecap="round" opacity=".9"><path d="M-16 20 q-12 -14 0 -26 q12 -12 0 -26"/><path d="M6 24 q-12 -14 0 -26 q12 -12 0 -26"/><path d="M28 20 q-12 -14 0 -26 q12 -12 0 -26"/></g>' +
      '<g class="vGouttes" fill="#fff" ' + TR + ' stroke-width="2.4"><ellipse cx="4" cy="10" rx="40" ry="14"/><circle cx="-14" cy="0" r="17"/><circle cx="12" cy="-8" r="21"/><circle cx="30" cy="4" r="14"/></g></g><circle class="touche" r="76"/></g>';
  }

  window.Dessin = { paysage: paysage, lou: lou, ic: ic, tab: tab, cycle: cycle, vapeur: vapeur, BOUEES: BOUEES, yT: yT };
})();
