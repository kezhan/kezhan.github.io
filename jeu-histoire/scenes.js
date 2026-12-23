/* La machine à remonter le temps : les six grandes scènes (1200 x 800).
 * Le milieu (x de 300 à 900) reste toujours visible, même sur un téléphone tenu debout ;
 * sur un téléphone couché, c'est le haut du ciel qui est rogné (jamais le bas) ;
 * le sol du premier plan est dégagé pour y poser les objets des missions. */
(function () {
  'use strict';
  const D = window.Dessins;
  const ic = (id, x, y, s, cls) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><g' + (cls ? ' class="' + cls + '"' : '') + '>' + D.g(id) + '</g></g>';
  const nuage = (x, y, s, o, cls) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><g class="nuage ' + (cls || '') + '" fill="#fff" opacity="' + o + '"><ellipse cx="0" cy="10" rx="90" ry="24"/><ellipse cx="-36" cy="-4" rx="44" ry="26"/><ellipse cx="30" cy="-14" rx="54" ry="32"/></g></g>';
  const soleil = (x, y, r, c) => '<circle cx="' + x + '" cy="' + y + '" r="' + r * 3.4 + '" fill="url(#hg-halo)"/><circle class="brille" cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + c + '"/>';
  const fumee = (x, y, s, c) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')" fill="' + (c || '#fff') + '"><circle class="fumee" r="12"/><circle class="fumee f2" r="15"/><circle class="fumee f3" r="10"/></g>';
  const oiseaux = (x, y, s, c) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><g class="oiseaux" fill="none" stroke="' + (c || '#3a2a22') + '" stroke-width="3" stroke-linecap="round"><path d="M0 0q9-10 18 0q9-10 18 0"/><path d="M60 24q7-8 14 0q7-8 14 0"/><path d="M-50 30q6-7 12 0q6-7 12 0"/></g></g>';
  // un petit personnage en papier découpé (70 de haut)
  function perso(x, y, s, o) {
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')">' +
      '<path d="M-6 0V-24M6 0V-24" stroke="' + (o.bas || o.peau) + '" stroke-width="7" stroke-linecap="round"/>' +
      '<path d="M-10-46-19-26M10-46 ' + (o.leve ? '22-62' : '19-26') + '" stroke="' + (o.manche || o.peau) + '" stroke-width="5.500" stroke-linecap="round"/>' +
      '<path d="M-' + (o.robe ? 15 : 12) + ' -' + (o.robe ? 4 : 20) + 'L-10-51H10L' + (o.robe ? 15 : 12) + ' -' + (o.robe ? 4 : 20) + 'Z" fill="' + o.habit + '"/>' +
      '<circle cx="0" cy="-61" r="11" fill="' + o.peau + '"/><path d="M-11-63a11 11 0 0 1 22 0Z" fill="' + (o.cheveux || '#3a2a22') + '"/>' + (o.plus || '') + '</g>';
  }
  const touffes = (c, y0, n, g) => { let s = '', r = g; const a = () => (r = (r * 16807) % 2147483647) / 2147483647; for (let i = 0; i < n; i++) { const x = Math.round(a() * 1200), y = Math.round(y0 + a() * (790 - y0)); s += '<path d="M' + x + ' ' + y + 'q-3-18-11-24 11 5 13 24ZM' + (x + 4) + ' ' + y + 'q2-24 11-32-4 15-5 32ZM' + (x + 9) + ' ' + y + 'q7-15 16-18-9 8-11 18Z"/>'; } return '<g fill="' + c + '">' + s + '</g>'; };
  const sapin = (x, y, s, c) => '<path transform="translate(' + x + ' ' + y + ') scale(' + s + ')" d="M0-110 22-66H12L32-30H18L40 0H-40L-18-30H-32L-12-66H-22Z" fill="' + c + '"/>';
  const arbre = (x, y, s, c1, c2) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><rect x="-6" y="-50" width="12" height="52" fill="#7a5540"/><g class="balance"><circle cx="-22" cy="-66" r="30" fill="' + c2 + '"/><circle cx="24" cy="-70" r="32" fill="' + c2 + '"/><circle cx="0" cy="-92" r="38" fill="' + c1 + '"/><circle cx="-8" cy="-60" r="24" fill="' + c1 + '"/></g></g>';
  const palmier = (x, y, s) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><path d="M-6 0C-2-50 4-90 14-130L24-128C16-90 12-50 10 0Z" fill="#8a6a45"/><g class="balance" fill="#4f9a4a"><path d="M18-130C-10-150-44-146-66-124-40-134-14-132 18-130Z"/><path d="M18-130C40-158 78-160 104-142 76-146 46-142 18-130Z"/><path d="M18-130C0-164-30-178-58-172-32-166-8-152 18-130Z"/><path d="M18-130C30-166 62-182 90-178 66-168 40-152 18-130Z"/><path d="M18-130C2-116-16-96-20-72-6-96 6-112 18-130Z" fill="#3f8a3e"/><path d="M18-130C40-118 58-98 62-76 48-98 34-114 18-130Z" fill="#3f8a3e"/></g><circle cx="12" cy="-126" r="6" fill="#7a4a2a"/><circle cx="24" cy="-122" r="6" fill="#7a4a2a"/></g>';

  const defs = () => '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' +
    [['p', '#8ec5e6', '#cfe5ee', '#f9e6c6'], ['e', '#6fb9e8', '#bfe1ee', '#fbe9b4'], ['g', '#7cc4ee', '#c5e8f5', '#eef7dc'], ['m', '#74bdea', '#bfe3f4', '#e6f4ee'], ['d', '#5fb4ea', '#aedcf2', '#fdebc0'], ['t', '#93bfe2', '#cfe0ea', '#f5e6cf']]
      .map(z => '<linearGradient id="hg-' + z[0] + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + z[1] + '"/><stop offset=".6" stop-color="' + z[2] + '"/><stop offset="1" stop-color="' + z[3] + '"/></linearGradient>').join('') +
    '<linearGradient id="hg-mer" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#3f9fd0"/><stop offset="1" stop-color="#2b7fb8"/></linearGradient>' +
    '<radialGradient id="hg-halo"><stop offset="0" stop-color="#fff8d6" stop-opacity=".8"/><stop offset=".4" stop-color="#fff8d6" stop-opacity=".22"/><stop offset="1" stop-color="#fff8d6" stop-opacity="0"/></radialGradient>' +
    '<radialGradient id="hg-indice"><stop offset="0" stop-color="#fff" stop-opacity=".95"/><stop offset=".55" stop-color="#fff3c4" stop-opacity=".8"/><stop offset="1" stop-color="#f2c14e" stop-opacity="0"/></radialGradient>' +
    '<radialGradient id="hg-verre" cx=".35" cy=".3" r=".9"><stop offset="0" stop-color="#bff3ee"/><stop offset=".6" stop-color="#3fc1b0"/><stop offset="1" stop-color="#1f7f86"/></radialGradient>' +
    '</defs></svg>';

  const S = {};

  /* ---------- 1. La Préhistoire : un campement de chasseurs, au temps des mammouths ---------- */
  S.p = () => {
    const fourrure = { peau: '#d9a47a', habit: '#9a6b45', cheveux: '#4a3326' };
    return '<rect width="1200" height="800" fill="url(#hg-p)"/>' + soleil(930, 150, 54, '#fff3c4') + nuage(420, 120, 1, .85, 'n1') + nuage(760, 210, .7, .7, 'n2') + oiseaux(640, 150, 1) +
      '<path d="M0 430 120 300 200 360 330 230 450 350 560 280 700 400 820 300 960 380 1080 290 1200 380V540H0Z" fill="#b4c5db"/>' +
      '<path d="M330 230l36 36-21-7-15 14-13-12-17 9ZM560 280l27 29-18-5-11 10-12-12-11 6ZM820 300l32 26-19-3-11 10-14-12-12 5ZM1080 290l32 26-19-3-11 10-14-12-12 5ZM120 300l25 21-14-3-9 8-12-10-8 4Z" fill="#fff"/>' +
      '<path d="M0 440C200 398 380 420 560 440S960 398 1200 428V560H0Z" fill="#bccb93"/>' +
      '<g transform="translate(470 420)"><g class="derive lent">' + ic('mammouth', 0, 0, .62) + ic('mammouth', 78, 8, .5) + ic('mammouth', 150, -2, .7) + '</g></g>' +
      [870, 930, 1000, 1070, 1150].map((x, i) => sapin(x, 470 + (i % 2) * 8, .7 + (i % 3) * .14, i % 2 ? '#4f8a66' : '#3f7a5a')).join('') +
      '<path d="M1200 446C1000 450 900 468 760 468S520 452 300 462 100 476 0 478V496C140 492 300 482 520 476S860 490 1200 468Z" fill="#9fd3e6"/><path class="vague" d="M420 470h60M700 478h70M960 462h50M180 480h50" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".6"/>' +
      '<path d="M0 500C240 480 520 492 760 500S1040 486 1200 494V800H0Z" fill="#c9c57e"/><path d="M0 650C300 618 620 648 900 636S1100 644 1200 634V800H0Z" fill="#b6b869"/>' +
      // l'abri sous roche, avec ses peintures
      '<path d="M0 170C90 160 170 200 232 246 284 280 304 330 282 380 304 440 272 500 292 560L250 606H0Z" fill="#b89a78"/><path d="M0 240C70 236 130 262 180 300M0 200C40 198 80 206 110 220" fill="none" stroke="#9c8062" stroke-width="5" stroke-linecap="round"/>' +
      '<path d="M0 330C80 310 190 330 250 380 230 470 240 540 250 606H0Z" fill="#7d6450"/><path d="M0 384C70 364 150 384 190 424 180 500 190 560 200 606H0Z" fill="#54423a"/>' +
      '<g fill="none" stroke="#e8975c" stroke-width="5" stroke-linecap="round"><path d="M58 470C74 456 104 456 120 468M58 470c-8-8-6-20 6-26M58 470l-6 28M78 464l-3 30M104 464l3 30M120 468l8 26M120 468c9-3 13 5 16 12"/></g><g fill="#e8975c"><circle cx="150" cy="440" r="5"/><circle cx="164" cy="432" r="5"/><circle cx="40" cy="430" r="5"/></g>' +
      '<ellipse cx="150" cy="612" rx="170" ry="22" fill="#a88c6e"/>' +
      // les tentes en peaux, le feu, les chasseurs
      ic('tente', 1010, 508, 3) + ic('tente', 1130, 566, 1.9) +
      fumee(600, 432, 1, '#f4ede0') + ic('feu', 600, 478, 1.05) +
      perso(540, 506, 1, fourrure) + perso(664, 508, .95, Object.assign({ leve: 1, plus: '<path d="M22-62 30-96" stroke="#7a5540" stroke-width="4" stroke-linecap="round"/><path d="M30-96l-4-14 10 6Z" fill="#8f9aa1"/>' }, fourrure, { cheveux: '#2e211a' })) + perso(628, 512, .68, Object.assign({}, fourrure, { habit: '#b98a5c' })) +
      touffes('#8f9a4c', 520, 26, 7) + '<ellipse cx="70" cy="790" rx="110" ry="46" fill="#9a8f80"/><ellipse cx="1150" cy="800" rx="90" ry="40" fill="#9a8f80"/><ellipse cx="1080" cy="700" rx="34" ry="16" fill="#a89d8c"/>';
  };

  /* ---------- 2. L'Égypte ancienne : le Nil et les pyramides ---------- */
  S.e = () => {
    const lin = { peau: '#b97a4e', habit: '#fbf7ea', cheveux: '#1f1a17', robe: 1 };
    let champs = ''; for (let i = 0; i < 7; i++) champs += '<path d="M' + (10 + i * 44) + ' 566 ' + (40 + i * 40) + ' 516" stroke="#5f9a44" stroke-width="7" stroke-linecap="round"/>';
    let roseaux = ''; [[30, 800], [80, 790], [130, 806], [1090, 800], [1140, 786], [1185, 802]].forEach((p, i) => { roseaux += '<path d="M' + p[0] + ' ' + p[1] + 'q' + (i % 2 ? 8 : -8) + '-70 ' + (i % 2 ? -4 : 4) + '-130" fill="none" stroke="#4f8a3e" stroke-width="6" stroke-linecap="round"/><path transform="translate(' + (p[0] + (i % 2 ? -4 : 4)) + ' ' + (p[1] - 130) + ')" d="M0 0l-16-26M0 0l-6-32M0 0l6-32M0 0l16-26M0 0l-24-14M0 0l24-14" stroke="#7fb85a" stroke-width="3.500" stroke-linecap="round"/>'; });
    return '<rect width="1200" height="800" fill="url(#hg-e)"/>' + soleil(250, 150, 62, '#fff1b0') + nuage(980, 110, .7, .55, 'n2') + oiseaux(420, 250, .9) +
      '<path d="M900 236 1090 446H730Z" fill="#dcb866"/><path d="M900 236 1090 446H950Z" fill="#c29a48"/>' +
      '<path d="M640 146 890 446H390Z" fill="#e9c877"/><path d="M640 146 890 446H700Z" fill="#cfa550"/><path d="M586 210h100M532 276h196M478 340h300M424 404h410" stroke="#b98f3e" stroke-width="2" opacity=".5"/>' +
      '<path d="M410 300 530 446H300Z" fill="#e2c070"/><path d="M410 300 530 446H440Z" fill="#c8a04c"/>' +
      '<path d="M0 446C200 414 400 434 600 440S1000 424 1200 440V520H0Z" fill="#efd597"/>' +
      '<rect x="0" y="452" width="1200" height="20" fill="#86bd5e"/>' + palmier(320, 470, .62) + palmier(700, 468, .5) + palmier(905, 470, .66) +
      '<path d="M0 464H1200V508C900 518 300 498 0 514Z" fill="#4fa7c9"/><path class="vague" d="M120 482h60M360 492h80M640 484h60M860 494h70M1040 480h50" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".55"/>' +
      '<g transform="translate(470 468)"><g class="derive">' + ic('barque', 0, 0, 1.35, 'tangue') + '</g></g>' +
      '<path d="M0 508C300 494 900 514 1200 502V800H0Z" fill="#ecd08a"/><path d="M0 660C300 630 640 660 900 646S1100 656 1200 646V800H0Z" fill="#e2c173"/>' +
      '<path d="M0 510C100 502 220 502 300 508L330 572H0Z" fill="#8cc463"/>' + champs +
      // la maison en briques de terre
      '<rect x="36" y="372" width="216" height="140" fill="#d9b27a"/><rect x="26" y="360" width="236" height="16" rx="3" fill="#c49a60"/><rect x="120" y="436" width="44" height="76" fill="#6b4a30"/><rect x="60" y="400" width="30" height="26" fill="#5a3b28"/><rect x="198" y="400" width="30" height="26" fill="#5a3b28"/><path d="M36 404h20M110 392h30M190 470h40M50 478h36M170 420h20" stroke="#c49a60" stroke-width="3"/><path d="M252 512V430l40 82Z" fill="#c9a268"/>' +
      // le temple et l'obélisque
      '<path d="M902 300l11-24 11 24 7 210h-36Z" fill="#dcc28c"/><path d="M913 276l-11 24h22Z" fill="#f2c14e"/>' +
      '<path d="M972 330H1160L1182 510H950Z" fill="#e6cc92"/><path d="M962 322H1170V338H962Z" fill="#c9a268"/><rect x="1038" y="410" width="56" height="100" fill="#7a5a3a"/><path d="M978 360H1154M972 392H1160" stroke="#2f9f98" stroke-width="7"/><path d="M984 376H1150" stroke="#e2574c" stroke-width="5"/>' +
      perso(318, 530, .9, lin) + perso(884, 532, .85, Object.assign({}, lin, { plus: '<path d="M-19-26V-40" stroke="#8a6a45" stroke-width="4"/><circle cx="-19" cy="-44" r="9" fill="#c9773f"/>' })) +
      touffes('#d4b05e', 540, 14, 11) + roseaux;
  };

  /* ---------- 3. Gaulois et Romains : le village et la voie romaine ---------- */
  S.g = () => {
    let aqueduc = '<rect x="690" y="356" width="520" height="16" fill="#e6d6ae"/>'; for (let x = 700; x < 1200; x += 62) aqueduc += '<path d="M' + x + ' 440V372h62V440h-14V404a17 17 0 0 0-34 0V440Z" fill="#dccb9f"/>';
    let pieux = ''; for (let x = 0; x < 450; x += 15) pieux += '<path d="M' + x + ' 506V' + (466 + (x * 7 % 9)) + 'l6.500-9 6.500 9V506Z" fill="' + (x % 30 ? '#9a7550' : '#8a6644') + '"/>';
    let bles = ''; for (let x = 930; x < 1200; x += 16) for (let y = 590; y < 720; y += 34) bles += '<path d="M' + (x + (y % 3) * 4) + ' ' + y + 'v-26" stroke="#c9902a" stroke-width="3"/><ellipse cx="' + (x + (y % 3) * 4) + '" cy="' + (y - 30) + '" rx="4" ry="9" fill="#e3b53d"/>';
    let paves = ''; [[610, 760], [680, 690], [720, 730], [760, 640], [800, 600], [836, 570], [880, 530], [660, 780], [820, 650], [930, 500]].forEach(p => { paves += '<ellipse cx="' + p[0] + '" cy="' + p[1] + '" rx="' + (10 + (p[1] - 480) / 14) + '" ry="' + (4 + (p[1] - 480) / 34) + '"/>'; });
    const gaulois = { peau: '#e3b089', habit: '#3f8a6a', bas: '#a8553a', cheveux: '#c9902a', plus: '<path d="M-8-52q8 6 16 0" stroke="#c9902a" stroke-width="4" fill="none"/><path d="M-12-36H12" stroke="#e3b53d" stroke-width="3"/>' };
    const romain = { peau: '#d9a47a', habit: '#fbf7ea', cheveux: '#3a2a22', robe: 1, plus: '<path d="M-10-51 12-14" stroke="#b8402e" stroke-width="6"/>' };
    return '<rect width="1200" height="800" fill="url(#hg-g)"/>' + soleil(180, 130, 52, '#fff3b0') + nuage(520, 110, 1, .9, 'n1') + nuage(900, 190, .75, .75, 'n2') + nuage(120, 250, .5, .6, 'n1') + oiseaux(700, 220, .9) +
      '<path d="M0 420C160 360 340 380 520 410S900 350 1200 400V560H0Z" fill="#a9d3b4"/>' + aqueduc +
      '<path d="M0 452C200 424 420 440 640 452S980 430 1200 446V560H0Z" fill="#8fc77a"/>' +
      [520, 560, 610, 650].map((x, i) => arbre(x, 462, .5 + (i % 2) * .1, '#5fa552', '#4a8f48')).join('') +
      // le temple romain, ses colonnes et ses tuiles
      '<rect x="930" y="470" width="250" height="20" fill="#e8dcc0"/><rect x="944" y="372" width="222" height="100" fill="#f3ead4"/>' + [952, 996, 1040, 1084, 1128].map(x => '<rect x="' + x + '" y="372" width="18" height="100" rx="4" fill="#fffaf0"/><path d="M' + (x + 6) + ' 376v92M' + (x + 12) + ' 376v92" stroke="#d9cdb0" stroke-width="1.500"/>').join('') + '<path d="M926 372 1055 304 1184 372Z" fill="#c9653c"/><path d="M956 366 1055 318 1154 366Z" fill="#f3ead4"/><rect x="926" y="366" width="258" height="10" fill="#e8dcc0"/>' +
      '<path d="M0 492C240 474 520 486 760 494S1040 480 1200 488V800H0Z" fill="#9fd06e"/><path d="M0 652C300 622 620 650 900 638S1100 646 1200 636V800H0Z" fill="#88c15c"/>' +
      // la voie romaine pavée
      '<path d="M560 800C640 700 760 620 850 546S960 492 1000 488L1050 488C1000 500 950 536 900 596S800 720 790 800Z" fill="#d2cbbb"/><g fill="#b3ab9a">' + paves + '</g>' +
      '<path d="M925 566C1010 552 1110 556 1200 548V742C1110 750 990 748 912 736 900 680 904 620 925 566Z" fill="#e9cf7a" opacity=".7"/>' + bles +
      // le village gaulois derrière sa palissade
      fumee(180, 360, 1.1, '#f4f0e6') + ic('chaumiere', 70, 452, 1.7) + ic('chaumiere', 190, 430, 2.3) + ic('chaumiere', 350, 448, 1.9) + pieux +
      '<path d="M0 484H450" stroke="#6b4a30" stroke-width="4"/>' +
      perso(262, 548, 1, gaulois) + perso(310, 552, .7, Object.assign({}, gaulois, { habit: '#c9653c', bas: '#3f6a8a' })) + perso(952, 540, .95, romain) +
      arbre(84, 770, 2, '#6fb552', '#56a04a') + touffes('#6dab48', 520, 30, 3);
  };

  /* ---------- 4. Le Moyen Âge : le château fort, le moulin et le village ---------- */
  S.m = () => {
    const creneaux = (x, y, n, l) => { let d = 'M' + x + ' ' + y; for (let i = 0; i < n; i++) d += 'v-12h' + l + 'v12h' + l; return d; };
    const tour = (x, y, l, h, toit) => '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" fill="#d5cfc1"/><rect x="' + (x + l * .6) + '" y="' + y + '" width="' + l * .4 + '" height="' + h + '" fill="#bdb6a6"/><path d="' + creneaux(x - 4, y, 4, (l + 8) / 8) + 'V' + (y + 6) + 'H' + (x - 4) + 'Z" fill="#d5cfc1"/>' +
      (toit ? '<path d="M' + (x - 8) + ' ' + (y - 12) + 'L' + (x + l / 2) + ' ' + (y - 84) + 'L' + (x + l + 8) + ' ' + (y - 12) + 'Z" fill="#4a6f9a"/><path d="M' + (x + l / 2) + ' ' + (y - 84) + 'v-34" stroke="#3a2a22" stroke-width="3"/><path class="flotte" d="M' + (x + l / 2) + ' ' + (y - 118) + 'q16-8 30 0t30 0v20q-16 8-30 0t-30 0Z" fill="' + toit + '"/>' : '') +
      '<rect x="' + (x + l / 2 - 4) + '" y="' + (y + 34) + '" width="8" height="26" rx="4" fill="#3a2a22"/>';
    let bandes = ''; ['#b7d66a', '#e3cf6a', '#8fc45c', '#d9c060'].forEach((c, i) => { bandes += '<path d="M' + (20 + i * 62) + ' 560 ' + (70 + i * 62) + ' 500h56l-50 60Z" fill="' + c + '"/><path d="M' + (960 + i * 56) + ' 500h50l40 60h-56Z" fill="' + c + '"/>'; });
    const paysan = { peau: '#e3b089', habit: '#8a6a45', bas: '#5a4a3a', cheveux: '#7a5540', plus: '<path d="M-12-64a12 12 0 0 1 24 0l4 14h-32Z" fill="#b8402e"/>' };
    const chevalier = { peau: '#aeb7bf', habit: '#2f5fb0', bas: '#8d979f', manche: '#aeb7bf', cheveux: '#aeb7bf', plus: '<path d="M-9-62H9" stroke="#1f2428" stroke-width="3"/><path d="M0-48V-24M-7-38H7" stroke="#f2c14e" stroke-width="3"/><path d="M-30-40h16v14q-8 10-16 0Z" fill="#e2574c" stroke="#3a2a22" stroke-width="1.500"/>' };
    return '<rect width="1200" height="800" fill="url(#hg-m)"/>' + soleil(1010, 130, 50, '#fff3b0') + nuage(240, 120, 1, .9, 'n1') + nuage(820, 230, .6, .7, 'n2') + oiseaux(300, 230, .9) +
      '<path d="M0 410C180 360 360 380 540 400S900 350 1200 390V560H0Z" fill="#a5cfb6"/>' +
      (() => { let s = ''; for (let x = 0; x < 1220; x += 44) s += '<circle cx="' + x + '" cy="' + (448 - (x * 13 % 17)) + '" r="' + (26 + (x * 7 % 11)) + '" fill="' + (x % 88 ? '#4f9a5a' : '#458c52') + '"/>'; return s; })() +
      '<path d="M270 486C400 380 800 380 930 486Z" fill="#8cc068"/>' +
      // le château fort
      tour(552, 196, 96, 180, '#e2574c') +
      '<rect x="470" y="318" width="260" height="130" fill="#cbc5b6"/><path d="' + creneaux(470, 318, 9, 14.440) + 'V330H470Z" fill="#cbc5b6"/><path d="M500 360h30M660 372h34M520 410h28M676 420h30M590 344h20" stroke="#b3ac9c" stroke-width="3"/>' +
      tour(428, 262, 62, 190, '#f2c14e') + tour(710, 262, 62, 190, '#f2c14e') +
      '<path d="M572 448V398a28 28 0 0 1 56 0V448Z" fill="#4a3326"/><path d="M572 418h56M586 392v56M600 388v60M614 392v56" stroke="#6b4a30" stroke-width="3"/>' +
      '<path d="M310 476C440 448 760 448 890 476 760 504 440 504 310 476Z" fill="#6fb6dd"/><path class="vague" d="M380 474h50M760 478h56M470 488h40" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".6"/>' +
      '<path d="M568 448H632L640 500H560Z" fill="#8a5a36"/><path d="M572 448 480 380M628 448 720 380" stroke="#3a2a22" stroke-width="2" opacity=".5"/>' +
      '<path d="M0 496C240 478 520 490 760 498S1040 484 1200 492V800H0Z" fill="#96cd68"/>' + bandes +
      '<path d="M0 652C300 622 620 650 900 638S1100 646 1200 636V800H0Z" fill="#81bf58"/>' +
      '<path d="M560 498C548 580 510 680 450 800H720C690 680 652 580 640 498Z" fill="#dcc79a" opacity=".75"/>' +
      // le moulin à vent
      '<path d="M112 500 128 372H184L200 500Z" fill="#e8dcc0"/><path d="M120 372 156 330 192 372Z" fill="#8a5a36"/><rect x="146" y="456" width="20" height="44" fill="#6b4a30"/><rect x="148" y="400" width="16" height="18" fill="#6b4a30"/>' +
      '<g transform="translate(156 368)"><g class="tourne"><path d="M-4-4H4L10-104H-10ZM-4 4H4L10 104H-10ZM-4-4V4L-104 10V-10ZM4-4V4L104 10V-10Z" fill="#f6ead0" stroke="#8a5a36" stroke-width="3"/><circle r="8" fill="#8a5a36"/></g></g>' +
      // le village
      ic('chaumiere', 1010, 470, 1.6) + ic('chaumiere', 1120, 492, 2) + fumee(1120, 420, .9, '#f4f0e6') +
      '<rect x="940" y="420" width="34" height="80" fill="#d5cfc1"/><path d="M934 420l23-44 23 44Z" fill="#4a6f9a"/><path d="M957 376v-20M950 362h14" stroke="#3a2a22" stroke-width="3"/>' +
      perso(250, 548, 1, paysan) + perso(930, 552, 1.05, chevalier) +
      arbre(1118, 776, 1.9, '#63ab4e', '#4f9646') + '<ellipse cx="60" cy="790" rx="120" ry="50" fill="#5fa24a"/><ellipse cx="150" cy="800" rx="80" ry="36" fill="#6db552"/>' + touffes('#63a846', 520, 30, 5);
  };

  /* ---------- 5. Les grandes découvertes : le port et la caravelle ---------- */
  S.d = () => {
    let vagues = ''; for (let y = 350; y < 520; y += 34) { vagues += '<path class="vague' + (y % 68 ? '' : ' v2') + '" d="M' + (-40 + (y % 50)) + ' ' + y; for (let x = 0; x < 13; x++) vagues += 'q12-8 24 0t24 0m52 0'; vagues += '" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity="' + (.25 + (y - 350) / 600) + '"/>'; }
    let planches = ''; for (let x = 0; x < 1200; x += 100) planches += '<path d="M' + x + ' 540v260" stroke="#b39468" stroke-width="3"/>';
    const colombages = (x, y, l, h) => '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" fill="#f6ecd2"/><path d="M' + x + ' ' + y + 'h' + l + 'M' + x + ' ' + (y + h / 2) + 'h' + l + 'M' + (x + l / 3) + ' ' + y + 'v' + h + 'M' + (x + 2 * l / 3) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h / 2) + 'l' + l / 3 + '-' + h / 2 + 'M' + (x + l) + ' ' + (y + h / 2) + 'l-' + l / 3 + '-' + h / 2 + 'M' + x + ' ' + (y + h) + 'l' + l / 3 + '-' + h / 2 + 'M' + (x + l) + ' ' + (y + h) + 'l-' + l / 3 + '-' + h / 2 + '" stroke="#6b4a30" stroke-width="7" fill="none"/>';
    const marin = { peau: '#e3b089', habit: '#c9653c', bas: '#3f5f8a', cheveux: '#3a2a22', plus: '<path d="M-12-66h24l-3-9h-18Z" fill="#b8402e"/>' };
    return '<rect width="1200" height="800" fill="url(#hg-d)"/>' + soleil(1000, 250, 58, '#fff0a8') + nuage(300, 120, 1.1, .95, 'n1') + nuage(700, 90, .7, .8, 'n2') + nuage(1080, 140, .5, .7, 'n1') + oiseaux(480, 200, 1, '#fff') + oiseaux(820, 150, .7, '#fff') +
      '<rect y="330" width="1200" height="220" fill="url(#hg-mer)"/><path d="M0 330H1200" stroke="#fff" stroke-width="2" opacity=".5"/>' +
      '<path d="M900 332C940 296 1050 296 1110 332Z" fill="#6fae6a"/>' + palmier(1010, 312, .3) +
      '<g transform="translate(330 316)"><g class="derive lent">' + ic('caravelle', 0, 0, .7) + '</g></g>' + vagues +
      '<g transform="translate(620 392)"><g class="tangue">' + D.g('caravelle').replace('<g ', '<g transform="scale(3.300)" ') + '</g></g>' +
      '<path class="vague v2" d="M420 512q20-12 40 0t40 0 40 0 40 0 40 0 40 0 40 0 40 0 40 0 40 0V540H420Z" fill="#3f9fd0"/>' +
      // le quai
      '<rect y="528" width="1200" height="272" fill="#cdae7e"/>' + planches + '<path d="M0 600h1200M0 700h1200" stroke="#b39468" stroke-width="2" opacity=".6"/><rect y="520" width="1200" height="18" fill="#8f7a66"/>' +
      [330, 890].map(x => '<rect x="' + (x - 9) + '" y="494" width="18" height="40" rx="5" fill="#6b4a30"/><rect x="' + (x - 13) + '" y="490" width="26" height="10" rx="4" fill="#4a3326"/>').join('') +
      // la maison à colombages
      colombages(20, 300, 230, 230) + '<path d="M0 304 135 170 270 304Z" fill="#b8553a"/><path d="M40 304 135 208 230 304Z" fill="#f6ecd2"/><path d="M40 304 135 208 230 304M135 208V304" stroke="#6b4a30" stroke-width="7" fill="none"/><rect x="112" y="448" width="46" height="82" fill="#6b4a30"/><rect x="42" y="336" width="34" height="40" fill="#8fc4dc" stroke="#6b4a30" stroke-width="4"/><rect x="194" y="336" width="34" height="40" fill="#8fc4dc" stroke="#6b4a30" stroke-width="4"/>' +
      '<path d="M250 380h44" stroke="#3a2a22" stroke-width="4"/><g transform="translate(294 404) scale(.42)">' + D.g('ancre') + '</g>' +
      // caisses et tonneaux
      '<rect x="1010" y="440" width="96" height="96" fill="#b98a55" stroke="#6b4a30" stroke-width="4"/><path d="M1010 440l96 96M1106 440l-96 96" stroke="#6b4a30" stroke-width="4"/><rect x="1096" y="476" width="84" height="84" fill="#c99b6a" stroke="#6b4a30" stroke-width="4"/><path d="M1096 476l84 84" stroke="#6b4a30" stroke-width="4"/>' + ic('tonneau', 980, 560, 1) + ic('tonneau', 1150, 620, 1.2) +
      '<path d="M40 640c30-20 70-20 90 0s-20 40-50 36-60-16-40-36Z" fill="none" stroke="#b39468" stroke-width="10"/>' +
      perso(276, 600, 1.05, marin) + perso(940, 606, 1, Object.assign({}, marin, { habit: '#3f8a6a', leve: 1 }));
  };

  /* ---------- 6. Il y a cent ans : la gare, le train à vapeur et l'électricité ---------- */
  S.t = () => {
    let ville = ''; [[330, 300, 70], [400, 270, 60], [460, 310, 80], [760, 290, 70], [830, 320, 60], [890, 280, 80], [970, 310, 70], [1040, 300, 60], [1100, 330, 110]].forEach((b, i) => { ville += '<rect x="' + b[0] + '" y="' + b[1] + '" width="' + b[2] + '" height="' + (470 - b[1]) + '" fill="' + (i % 2 ? '#b9b5c4' : '#a9a6b8') + '"/><path d="M' + (b[0] - 4) + ' ' + b[1] + 'l' + (b[2] / 2 + 4) + '-22 ' + (b[2] / 2 + 4) + ' 22Z" fill="#7f7c92"/><rect x="' + (b[0] + b[2] * .7) + '" y="' + (b[1] - 26) + '" width="8" height="20" fill="#7f7c92"/>'; });
    let fenetres = ''; for (let x = 44; x < 250; x += 70) fenetres += '<path d="M' + x + ' 470V404a22 22 0 0 1 44 0V470Z" fill="#8fc4dc" stroke="#8a4a36" stroke-width="5"/><path d="M' + (x + 22) + ' 384v86" stroke="#8a4a36" stroke-width="3"/>';
    const wagon = (x, c) => '<rect x="' + x + '" y="352" width="212" height="132" rx="8" fill="' + c + '"/><rect x="' + (x - 4) + '" y="344" width="220" height="14" rx="6" fill="#3a3f44"/>' + [18, 82, 146].map(d => '<rect x="' + (x + d) + '" y="376" width="48" height="44" rx="4" fill="#cfe8f2"/>').join('') + '<path d="M' + x + ' 440h212" stroke="#f2c14e" stroke-width="4"/>' + [44, 168].map(d => '<circle cx="' + (x + d) + '" cy="494" r="22" fill="#3a3f44"/><circle cx="' + (x + d) + '" cy="494" r="8" fill="#d9483a"/>').join('');
    const lampadaire = x => '<path d="M' + x + ' 548V332q0-22 22-22" fill="none" stroke="#2a2f33" stroke-width="8" stroke-linecap="round"/><rect x="' + (x - 10) + '" y="540" width="20" height="12" rx="3" fill="#2a2f33"/><circle cx="' + (x + 26) + '" cy="322" r="40" fill="url(#hg-halo)"/><circle class="brille" cx="' + (x + 26) + '" cy="322" r="13" fill="#ffe27a" stroke="#2a2f33" stroke-width="3"/>';
    const dame = { peau: '#e3b089', habit: '#7a4a8a', cheveux: '#5a3b28', robe: 1, plus: '<ellipse cx="0" cy="-72" rx="20" ry="6" fill="#3a2a40"/><path d="M-9-72a9 9 0 0 1 18 0Z" fill="#3a2a40"/><circle cx="8" cy="-76" r="4" fill="#e2574c"/>' };
    const monsieur = { peau: '#e3b089', habit: '#3b4a5a', bas: '#2a2f33', manche: '#3b4a5a', cheveux: '#3a2a22', plus: '<ellipse cx="0" cy="-70" rx="16" ry="4" fill="#f0deaa"/><rect x="-9" y="-80" width="18" height="10" fill="#f0deaa"/><path d="M-9-73h18" stroke="#2a2f33" stroke-width="3"/>' };
    return '<rect width="1200" height="800" fill="url(#hg-t)"/>' + soleil(960, 110, 44, '#fff6d0') + nuage(240, 110, .9, .8, 'n1') + nuage(660, 160, .7, .7, 'n2') +
      '<g transform="translate(820 150)"><g class="derive lent"><g stroke="#3a2a22" stroke-width="2.500" stroke-linejoin="round"><path d="M-44-14H44v8H-44ZM-44 12H44v8H-44Z" fill="#f0deaa"/><path d="M-30-6V12M30-6V12M0-6V12" fill="none"/><path d="M-20 0H60l14-10v12L60 8H-20Z" fill="#c9653c"/></g><g class="helice"><ellipse cx="-22" cy="4" rx="3" ry="18" fill="#3a2a22"/></g></g></g>' +
      ville + '<rect x="1126" y="210" width="26" height="130" fill="#8a5a4a"/>' + fumee(1139, 196, 1.2, '#d9d5df') +
      // les poteaux et leurs fils
      [356, 648, 940].map(x => '<rect x="' + (x - 4) + '" y="250" width="8" height="250" fill="#6b4a30"/><rect x="' + (x - 26) + '" y="262" width="52" height="6" fill="#6b4a30"/>').join('') + '<path d="M0 290Q178 320 356 264 502 320 648 264 794 320 940 264 1080 320 1200 280" fill="none" stroke="#3a2a22" stroke-width="2"/>' +
      '<rect y="468" width="1200" height="60" fill="#9a8f86"/><path d="M0 512h1200" stroke="#5a5560" stroke-width="6"/>' + (() => { let s = ''; for (let x = 10; x < 1200; x += 36) s += '<rect x="' + x + '" y="514" width="12" height="10" fill="#6b4a30"/>'; return s; })() +
      // le train à vapeur
      wagon(772, '#7a3b2e') + wagon(996, '#2f6a55') + '<rect x="752" y="470" width="24" height="8" fill="#3a3f44"/>' +
      '<g transform="translate(513 286)"><circle class="fumee" r="20" fill="#fff"/><circle class="fumee f2" r="26" fill="#fff"/><circle class="fumee f3" r="18" fill="#fff"/></g>' +
      '<g transform="translate(600 414)">' + D.g('locomotive').replace('<g ', '<g transform="scale(2.900)" ') + '</g>' +
      // le quai
      '<rect y="522" width="1200" height="278" fill="#dad0bb"/><rect y="522" width="1200" height="14" fill="#f6ecd2"/><path d="M0 620h1200M0 720h1200" stroke="#c4b9a2" stroke-width="2"/>' + (() => { let s = ''; for (let x = 60; x < 1200; x += 150) s += '<path d="M' + x + ' 536l-30 264" stroke="#c4b9a2" stroke-width="2"/>'; return s; })() +
      // la gare
      '<rect x="0" y="286" width="270" height="250" fill="#e8c9a2"/><path d="M0 286h270M0 350h270" stroke="#c9a57c" stroke-width="5"/><path d="M-10 286 135 206 280 286Z" fill="#8a4a36"/><circle cx="135" cy="262" r="30" fill="#fdf6e3" stroke="#3a2a22" stroke-width="5"/><path d="M135 262V242M135 262h13" stroke="#3a2a22" stroke-width="4" stroke-linecap="round"/>' + fenetres +
      '<rect x="60" y="306" width="150" height="34" rx="5" fill="#2f5fb0"/><text x="135" y="332" text-anchor="middle" font-family="Baloo 2, sans-serif" font-weight="800" font-size="28" fill="#fff" letter-spacing="4">GARE</text><path d="M0 486h286l20 16H0Z" fill="#6b4a30"/>' +
      lampadaire(300) + lampadaire(884) +
      ic('auto', 1085, 650, 2.2) + ic('velo', 130, 650, 1.7) +
      '<rect x="964" y="560" width="50" height="34" rx="4" fill="#8a5a36" stroke="#3a2a22" stroke-width="3"/><path d="M978 560v-8h22v8" fill="none" stroke="#3a2a22" stroke-width="3"/>' +
      perso(246, 612, 1.05, dame) + perso(938, 610, 1.05, monsieur);
  };

  // Ce qui cache à moitié les objets à retrouver
  const CACHES = {
    p: '<path d="M-44 40q-4-30-18-40 20 8 24 40ZM-22 40q2-40 18-54-6 26-8 54ZM0 40q8-32 26-40-14 16-16 40ZM20 40q10-22 26-26-12 12-14 26Z" fill="#8f9a4c"/>',
    e: '<path d="M-56 40C-40 14-10 6 12 14S46 30 56 40Z" fill="#dcb968"/>',
    g: '<path d="M-44 40q-4-30-18-40 20 8 24 40ZM-22 40q2-40 18-54-6 26-8 54ZM0 40q8-32 26-40-14 16-16 40ZM20 40q10-22 26-26-12 12-14 26Z" fill="#6dab48"/>',
    m: '<path d="M-44 40q-4-30-18-40 20 8 24 40ZM-22 40q2-40 18-54-6 26-8 54ZM0 40q8-32 26-40-14 16-16 40ZM20 40q10-22 26-26-12 12-14 26Z" fill="#63a846"/>',
    d: '<path d="M-50 40V16H50V40Z" fill="#b98a55" stroke="#6b4a30" stroke-width="4"/><path d="M-50 28H50" stroke="#6b4a30" stroke-width="3"/>',
    t: '<path d="M-48 40V14q0-6 6-6h84q6 0 6 6V40Z" fill="#8a5a36" stroke="#3a2a22" stroke-width="3"/><path d="M-20 8V40M20 8V40" stroke="#c9a03a" stroke-width="5"/>'
  };
  // Où poser les objets : [x, y, taille]
  const PLACES = [[372, 606, .9], [482, 696, 1], [612, 716, 1.05], [742, 656, .95], [852, 716, 1.05], [470, 552, .8], [744, 548, .8], [360, 716, 1.05], [606, 602, .88]];

  const net = s => s.replace(/(\.\d)00\b/g, '$1');
  function scene(id, o) {
    o = o || {};
    return '<svg class="scene' + (o.mini ? ' mini' : '') + '" viewBox="' + (o.mini ? '300 100 600 600' : '0 0 1200 800') + '" preserveAspectRatio="xMidYMax slice" aria-hidden="true">' + net(S[id]()) + (o.mini ? '' : '<g class="objets"></g>') + '</svg>';
  }
  window.Scenes = { scene: scene, defs: defs, CACHES: CACHES, PLACES: PLACES };
})();
