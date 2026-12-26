/* Les gestes du dojo : des positions, sans dessin. Lu par la page et par verifier.js.
 * Unités : le karatéka mesure à peu près 1,7. Il regarde vers +z ; sa gauche est vers +x. Une pose :
 *   b bassin [x, y, z] ; a direction où il regarde ; v rotation du bassin par rapport à a (0 de face, trois quarts autrement) ; p buste penché en avant ; t regard ;
 *   pG, pD pieds [x, y, z, direction, pointe levée] ; mG, mD poings, par rapport au bassin et à a ; [x, y, z, paume (0 en bas, 1 en haut, 0.5 le pouce en haut)] ; cG, cD coude attiré vers ; gG, gD genou attiré vers ; o mains ouvertes.
 * Noms, sens et repères : lexiques et manuels de clubs shotokan (JKA de Yale, MIT, université du Michigan, JKA de Montville, okcv-karate-jka, karate-de-luca, ATSK pour les vingt temps du kata). */
(function (R) {
  'use strict';
  var L = 0.42, W = 0.13, B = 0.68;      // demi-longueur et demi-largeur de la position avant, hauteur du bassin
  function pose(x) { var p = { b: [0, 0.945, 0], a: 0, v: 0, p: 0, t: 0, pG: [0.17, 0, 0, 0.35, 0], pD: [-0.17, 0, 0, -0.35, 0], mG: [0.14, 0.02, 0.2, 0.2], mD: [-0.14, 0.02, 0.2, 0.2], cG: [0.6, 0, -0.5], cD: [-0.6, 0, -0.5], gG: null, gD: null, o: 0 }; for (var k in x) p[k] = x[k]; return p; }
  function avec(p, x) { var r = {}, k; for (k in p) r[k] = p[k]; for (k in x) r[k] = x[k]; return r; }
  function miroir(p) { function m(v) { return v && [-v[0], v[1], v[2]].concat(v.slice(3)); } function pied(v) { return [-v[0], v[1], v[2], -v[3], v[4]]; } return avec(p, { b: m(p.b), a: -p.a, v: -p.v, t: -p.t, pG: pied(p.pD), pD: pied(p.pG), mG: m(p.mD), mD: m(p.mG), cG: m(p.cD), cD: m(p.cG), gG: m(p.gD), gD: m(p.gG) }); }
  function poser(p, x, z, a) { function q(v) { return [x + v[0] * Math.cos(a) + v[2] * Math.sin(a), v[1], z - v[0] * Math.sin(a) + v[2] * Math.cos(a)]; } return avec(p, { b: q(p.b), a: p.a + a, pG: q(p.pG).concat(p.pG[3] + a, p.pG[4]), pD: q(p.pD).concat(p.pD[3] + a, p.pD[4]) }); }

  /* ---------- les bras ---------- */
  var HANCHE_D = { mD: [-0.21, 0.13, -0.08, 1], cD: [-0.15, 0.1, -1] }, HANCHE_G = { mG: [0.21, 0.13, -0.08, 1], cG: [0.15, 0.1, -1] };
  var BRAS = {      // le côté gauche agit
    garde: { mG: [0.16, 0.36, 0.36, 0.5], mD: [-0.14, 0.26, 0.24, 0.5], cG: [0.2, -1, 0], cD: [-0.3, -1, 0] },
    tsuki: { mG: [0.02, 0.41, 0.53, 0], cG: [0.3, -1, 0] }, tsukiPret: avec(HANCHE_G, { mD: [-0.02, 0.4, 0.5, 0], cD: [-0.3, -1, 0] }),
    gedan: { mG: [0.16, 0.03, 0.42, 0], cG: [0.5, 0.1, -0.4] }, gedanPret: { mG: [-0.13, 0.48, 0.27, 1], cG: [0.1, -0.6, 0.9], mD: [0.03, 0.07, 0.36, 0], cD: [-0.5, 0, 0.1] },
    age: { mG: [-0.04, 0.79, 0.37, 0], cG: [1, -0.5, 0.3] }, agePret: avec(HANCHE_G, { mD: [-0.04, 0.72, 0.44, 0], cD: [-1, -0.4, 0] }),
    soto: { mG: [0.05, 0.50, 0.40, 1], cG: [0.1, -1, 0.1] }, sotoPret: { mG: [0.42, 0.62, 0.02, 0.2], cG: [1, -0.2, -0.3], mD: [-0.02, 0.4, 0.5, 0], cD: [-0.3, -1, 0] }
  };

  /* ---------- les positions ---------- */
  var YOI = pose({}), SALUT = pose({ b: [0, 0.955, 0], pG: [0.05, 0, 0, 0.5, 0], pD: [-0.05, 0, 0, -0.5, 0], mG: [0.24, -0.02, 0.03, 0.5], mD: [-0.24, -0.02, 0.03, 0.5], cG: [0.5, 0, -1], cD: [-0.5, 0, -1], o: 1 });
  var ZEN = pose({ b: [0, B, 0.17], pG: [W, 0, L, 0.05, 0], pD: [-W, 0, -L, -0.5, 0] });      // jambe gauche devant
  var KIBA = pose({ b: [0, 0.62, 0], pG: [0.46, 0, 0, 0, 0], pD: [-0.46, 0, 0, 0, 0], gG: [0.9, 0, 0.6], gD: [-0.9, 0, 0.6] });
  function fin(bras, v) { return avec(avec(avec(ZEN, HANCHE_D), BRAS[bras]), { v: v || 0 }); }
  // le pied droit passe devant, tout près de l'autre : le bassin reste à la même hauteur
  var PASSE = avec(ZEN, { b: [0, B, 0.42], pG: [W, 0, L, 0.05, 0], pD: [-0.05, 0.03, L, -0.05, 0] });
  function finD(bras, v) { return poser(miroir(fin(bras, v)), 0, 2 * L, 0); }
  function bras2(bras) { var m = miroir(pose(avec(HANCHE_D, BRAS[bras]))); return { mG: m.mG, mD: m.mD, cG: m.cG, cD: m.cD }; }
  var DEPART = fin('gedan', -0.6), G = avec(ZEN, BRAS.garde);

  var GESTES = {
    rei: { n: 'Rei', k: '礼', s: 'le salut', f: 'position', d: 0, but: 'On dit bonjour et merci. Le karaté commence et finit par un salut.', cote: false,
      e: [[SALUT, 0.5, 'Talons joints, pointes ouvertes, mains le long du corps.'], [avec(SALUT, { p: 0.55, t: 0.1 }), 0.9, 'Penche le buste doucement, le dos bien droit.'], [avec(SALUT, { p: 0.55, t: 0.1 }), 0.6, 'Reste un instant. C’est le respect.'], [SALUT, 0.9, 'Puis redresse-toi, sans te presser.']] },
    yoi: { n: 'Yoi', k: '用意', s: 'prêt', f: 'position', d: 0, but: 'Le corps se calme, l’attention se réveille.', cote: false,
      e: [[SALUT, 0.5, 'Talons joints, tu es tranquille.'], [avec(YOI, { mG: [0.06, 0.36, 0.26, 0.2], mD: [-0.06, 0.36, 0.26, 0.2], cG: [1, -0.5, 0], cD: [-1, -0.5, 0] }), 0.7, 'Écarte les pieds, larges comme tes épaules. Les poings montent.'], [YOI, 0.8, 'Les poings descendent devant toi. Respire. Tu es prêt.']] },
    zenkutsu: { n: 'Zenkutsu dachi', k: '前屈立ち', s: 'la position avant', f: 'position', d: 1, but: 'Une position longue et solide, pour avancer.',
      e: [[YOI, 0.5, 'Pars debout, pieds larges comme les hanches.'], [avec(ZEN, { b: [0, 0.76, 0.05], pG: [W, 0.03, 0.16, 0.05, 0], pD: [-W, 0, -L, -0.5, 0], mG: HANCHE_G.mG, cG: HANCHE_G.cG, mD: HANCHE_D.mD, cD: HANCHE_D.cD }), 0.7, 'Avance un pied, loin devant toi.'], [avec(ZEN, { mG: HANCHE_G.mG, cG: HANCHE_G.cG, mD: HANCHE_D.mD, cD: HANCHE_D.cD }), 0.7, 'Plie le genou de devant. La jambe de derrière est tendue, les deux talons au sol.']] },
    kiba: { n: 'Kiba dachi', k: '騎馬立ち', s: 'la position du cavalier', f: 'position', d: 1, but: 'Comme assis sur un cheval : le ventre et les cuisses travaillent.', cote: false,
      e: [[YOI, 0.5, 'Pars debout.'], [avec(KIBA, { b: [0, 0.78, 0], mG: HANCHE_G.mG, cG: HANCHE_G.cG, mD: HANCHE_D.mD, cD: HANCHE_D.cD }), 0.7, 'Écarte beaucoup les pieds. Ils regardent tout droit.'], [avec(KIBA, { mG: HANCHE_G.mG, cG: HANCHE_G.cG, mD: HANCHE_D.mD, cD: HANCHE_D.cD }), 0.8, 'Descends, le dos droit. Pousse les genoux vers l’extérieur.']] },
    choku: { n: 'Choku zuki', k: '直突き', s: 'le coup de poing direct', f: 'poing', d: 0, but: 'On apprend à aller tout droit, et à ramener l’autre poing.',
      e: [[avec(avec(YOI, HANCHE_G), bras2('tsuki')), 0.6, 'Un bras devant, l’autre poing à la hanche, paume vers le ciel.'], [avec(YOI, { mG: [0.12, 0.27, 0.24, 0.5], cG: [0.3, -1, -0.4], mD: [-0.12, 0.27, 0.24, 0.5], cD: [-0.3, -1, -0.4] }), 0.35, 'Les deux poings se croisent, les coudes près du corps.'], [avec(avec(YOI, HANCHE_D), BRAS.tsuki), 0.18, 'Le poing tourne à la fin : le dos de la main regarde le ciel.']] },
    oi: { n: 'Oi zuki', k: '追い突き', s: 'le coup de poing en avançant', f: 'poing', d: 2, but: 'Le même côté avance : pied droit devant, poing droit devant.',
      e: [[DEPART, 0.6, 'Tu es en position avant.'], [avec(PASSE, avec(HANCHE_D, { mG: [0.02, 0.41, 0.53, 0], cG: [0.3, -1, 0] })), 0.55, 'L’autre pied passe tout près. Ta tête reste à la même hauteur.'], [finD('tsuki'), 0.3, 'Pose le pied, et frappe avec le poing du même côté.']] },
    gedan: { n: 'Gedan barai', k: '下段払い', s: 'le balayage vers le bas', f: 'blocage', d: 1, but: 'L’avant-bras balaie un coup qui arrive en bas.',
      e: [[YOI, 0.5, 'Pars debout, prêt.'], [avec(avec(ZEN, { b: [0, B + 0.06, 0], pG: [W, 0.03, 0, 0.05, 0], pD: [-W, 0, -L, -0.5, 0], v: 0.3 }), BRAS.gedanPret), 0.6, 'Un poing monte près de l’oreille opposée. L’autre bras protège en bas.'], [DEPART, 0.3, 'Avance et balaie jusqu’au-dessus du genou. L’autre poing revient à la hanche.']] },
    age: { n: 'Age uke', k: '上げ受け', s: 'le blocage vers le haut', f: 'blocage', d: 1, but: 'L’avant-bras monte et protège la tête.',
      e: [[YOI, 0.5, 'Pars debout, prêt.'], [avec(avec(ZEN, { b: [0, B + 0.06, 0], pG: [W, 0.03, 0, 0.05, 0], pD: [-W, 0, -L, -0.5, 0] }), BRAS.agePret), 0.6, 'Un bras monte devant toi, l’autre poing est à la hanche.'], [fin('age', -0.5), 0.3, 'Avance. L’avant-bras monte au-dessus du front, le coude plus bas que le poing.']] },
    soto: { n: 'Soto uke', k: '外受け', s: 'le blocage de l’extérieur', f: 'blocage', d: 2, but: 'L’avant-bras vient de l’extérieur et s’arrête devant toi. Dans certaines écoles, ce nom désigne le geste inverse.',
      e: [[YOI, 0.5, 'Pars debout, prêt.'], [avec(avec(ZEN, { b: [0, B + 0.06, 0], pG: [W, 0.03, 0, 0.05, 0], pD: [-W, 0, -L, -0.5, 0], v: 0.35 }), BRAS.sotoPret), 0.6, 'Ouvre le bras sur le côté, le poing près de l’oreille.'], [fin('soto', -0.6), 0.3, 'Avance. L’avant-bras traverse et s’arrête devant le corps, le coude plié.']] },
    mae: { n: 'Mae geri', k: '前蹴り', s: 'le coup de pied de face', f: 'pied', d: 2, but: 'Le genou d’abord ! On frappe avec l’avant de la plante du pied, les orteils relevés.',
      e: [[G, 0.6, 'Position avant, les poings en garde.'], [avec(G, { b: [0.03, 0.76, 0.36], pD: [-0.09, 0.44, 0.44, 0, 0.2], gD: [0, 1, 1] }), 0.5, 'Monte le genou bien haut, le talon près de la cuisse.'], [avec(G, { b: [0.03, 0.76, 0.38], p: -0.12, pD: [-0.06, 0.73, 1.19, 0, 0.95], gD: [0, 1, 0.3] }), 0.22, 'Tends la jambe devant toi, orteils relevés.'], [avec(G, { b: [0.03, 0.76, 0.36], pD: [-0.09, 0.44, 0.44, 0, 0.2], gD: [0, 1, 1] }), 0.25, 'Ramène tout de suite le pied, comme un élastique.'], [G, 0.6, 'Et repose-le derrière, sans tomber.']] }
  };
  Object.keys(GESTES).forEach(function (id) { GESTES[id].id = id; });

  /* ---------- Taikyoku shodan : vingt temps, deux techniques ----------
   * g ou z : gedan barai ou oi zuki ; le côté est celui de la jambe avant ; le tour est vers la gauche s'il est positif, en quarts de tour. */
  var Q = Math.PI / 2, SUITE = [['g', 'G', 1], ['z', 'D', 0], ['g', 'D', -2], ['z', 'G', 0], ['g', 'G', 1], ['z', 'D', 0], ['z', 'G', 0], ['z', 'D', 0, 1], ['g', 'G', 3], ['z', 'D', 0], ['g', 'D', -2], ['z', 'G', 0], ['g', 'G', 1], ['z', 'D', 0], ['z', 'G', 0], ['z', 'D', 0, 1], ['g', 'G', 3], ['z', 'D', 0], ['g', 'D', -2], ['z', 'G', 0]];
  function kata() {
    var c = [], a = 0, ici = YOI;      // où sont les pieds avant chaque temps
    c.push({ e: [[SALUT, 0.6], [avec(SALUT, { p: 0.55 }), 0.8], [avec(SALUT, { p: 0.55 }), 0.4], [SALUT, 0.8], [YOI, 0.9]], n: 0, dit: 'Rei, le salut. Puis yoi : prêt.' });
    SUITE.forEach(function (s, i) {
      var avant = a, g = s[1] === 'G', appui = ici[g ? 'pD' : 'pG'], but, x, z, p, mid, m; a += s[2] * Q;
      p = s[0] === 'g' ? DEPART : fin('tsuki'); if (!g) p = miroir(p); m = poser(p, 0, 0, a)[g ? 'pD' : 'pG']; x = appui[0] - m[0]; z = appui[2] - m[2]; but = poser(p, x, z, a);      // le pied d'appui ne bouge pas
      var pr = s[0] === 'g' ? BRAS.gedanPret : avec(HANCHE_G, { mD: s0(ici, i), cD: [-0.3, -1, 0] }), q = pose(avec(HANCHE_D, pr)); if (!g) q = miroir(q);
      mid = avec(ici, { a: (avant + a) / 2, v: 0, b: [appui[0] + (ici.b[0] - appui[0]) * 0.25, i ? B : 0.76, appui[2] + (ici.b[2] - appui[2]) * 0.25], mG: q.mG, mD: q.mD, cG: q.cG, cD: q.cD }); mid[g ? 'pG' : 'pD'] = decale(appui, (avant + a) / 2, g ? 1 : -1);
      mid[g ? 'pD' : 'pG'] = [appui[0], 0, appui[2], (appui[3] + but[g ? 'pD' : 'pG'][3]) / 2, 0];
      c.push({ n: i + 1, t: s[0] === 'g' ? 'gedan' : 'oi', cote: s[1], tour: s[2], kiai: !!s[3], a: a, e: [[mid, s[2] ? 0.62 : 0.5], [but, 0.28]] }); ici = but;
    });
    // yame : le pied gauche revient, on regarde de nouveau devant soi
    a += Q; var r = poser(YOI, 0, 0, a), ap = ici.pD; r = poser(YOI, ap[0] - r.pD[0], ap[2] - r.pD[2], a); c.push({ n: 0, dit: 'Yame : c’est fini. Et on salue.', e: [[r, 1], [poserSur(SALUT, r), 0.6], [avec(poserSur(SALUT, r), { p: 0.55 }), 0.8], [avec(poserSur(SALUT, r), { p: 0.55 }), 0.4], [poserSur(SALUT, r), 0.8]] }); return c;
  }
  function s0(p, i) { return i ? [-0.02, 0.41, 0.53, 0] : [-0.14, 0.02, 0.2, 0.2]; }
  function decale(ap, a, cote) { return [ap[0] + Math.cos(a) * 0.17 * cote, 0.03, ap[2] - Math.sin(a) * 0.17 * cote, a, 0]; }
  function poserSur(p, r) { return poser(p, r.b[0], r.b[2], r.a); }

  // comment la voix dit les mots : la lecture japonaise, ou à défaut une écriture que la voix française prononce à peu près
  var LECTURES = { Rei: ['れい', 'réï'], Yoi: ['ようい', 'yoï'], 'Zenkutsu dachi': ['ぜんくつだち', 'zennkoutsou datchi'], 'Kiba dachi': ['きばだち', 'kiba datchi'], 'Choku zuki': ['ちょくづき', 'tchokou zouki'], 'Oi zuki': ['おいづき', 'oï zouki'], 'Gedan barai': ['げだんばらい', 'guédane baraï'], 'Age uke': ['あげうけ', 'agué ouké'], 'Soto uke': ['そとうけ', 'soto ouké'], 'Mae geri': ['まえげり', 'maé guéri'],
    Hajime: ['はじめ', 'hadjimé'], Yame: ['やめ', 'yamé'], Dojo: ['どうじょう', 'dodjo'], Kiai: ['きあい', 'kiaï'], Hikite: ['ひきて', 'hikité'], Jodan: ['じょうだん', 'djodane'], Chudan: ['ちゅうだん', 'tchoudane'], Gedan: ['げだん', 'guédane'], Dachi: ['たち', 'datchi'], Zuki: ['つき', 'zouki'], Geri: ['けり', 'guéri'], Uke: ['うけ', 'ouké'],
    Ichi: ['いち', 'itchi'], Ni: ['に', 'ni'], San: ['さん', 'sanne'], Shi: ['し', 'chi'], Go: ['ご', 'go'], Roku: ['ろく', 'rokou'], Shichi: ['しち', 'chitchi'], Hachi: ['はち', 'hatchi'], Ku: ['く', 'kou'], Ju: ['じゅう', 'djou'] };
  var NOMBRES = [['Ichi', '一'], ['Ni', '二'], ['San', '三'], ['Shi', '四'], ['Go', '五'], ['Roku', '六'], ['Shichi', '七'], ['Hachi', '八'], ['Ku', '九'], ['Ju', '十']];
  var MOTS = [['Rei', '礼', 'Salue !'], ['Hajime', '始め', 'Commence !'], ['Yame', '止め', 'Arrête !'], ['Yoi', '用意', 'Prêt !'], ['Dojo', '道場', 'le lieu où l’on s’entraîne'], ['Kiai', '気合', 'le cri qui rassemble la force'], ['Hikite', '引き手', 'la main qui revient à la hanche'], ['Jodan', '上段', 'en haut : la tête'], ['Chudan', '中段', 'au milieu : le ventre et la poitrine'], ['Gedan', '下段', 'en bas : sous la ceinture'], ['Dachi', '立ち', 'une position'], ['Zuki', '突き', 'un coup de poing'], ['Geri', '蹴り', 'un coup de pied'], ['Uke', '受け', 'un blocage']];
  // les cinq règles que l'on récite dans beaucoup de dojos (dojo kun de la JKA), et une question sans mauvaise réponse
  var ESPRIT = [['Chercher à devenir meilleur', 'Meilleur que qui ? Que toi, hier.', 'Qu’est-ce que tu fais mieux aujourd’hui qu’il y a un mois ?'], ['Être fidèle et sincère', 'Dire vrai, tenir parole.', 'As-tu déjà dit une vérité difficile ? Comment te sentais-tu après ?'], ['Faire des efforts', 'Un geste raté cent fois finit par venir.', 'Qu’est-ce qui était trop dur avant, et qui est facile maintenant ?'], ['Respecter les autres', 'Sans partenaire, on n’apprend pas. C’est pour cela qu’on le salue.', 'Comment montres-tu à quelqu’un que tu le respectes, sans parler ?'], ['Se garder de la violence', 'Plus on est fort, plus on est calme. Le karaté ne sert pas à se battre à l’école.', 'Quelqu’un t’embête. Que peux-tu faire avant même de penser à te défendre ?']];
  // une faute glissée dans une bonne position : la voir, c'est déjà savoir se corriger
  var FAUTES = [
    { g: 'zenkutsu', x: { b: [0, 0.6, -0.02] }, f: 'La jambe de derrière est pliée.', c: 'En zenkutsu dachi, la jambe de derrière est tendue.' }, { g: 'zenkutsu', x: { pD: [-W, 0.1, -L, -0.1, -0.7] }, f: 'Le talon de derrière est levé.', c: 'Les deux pieds restent à plat, bien au sol.' }, { g: 'zenkutsu', x: { p: 0.5 }, f: 'Le dos penche en avant.', c: 'Le dos reste droit : on garde l’équilibre.' },
    { g: 'gedan', x: { mD: [-0.3, -0.12, 0.05, 0.3], cD: [-1, 0, -0.3] }, f: 'L’autre poing n’est pas à la hanche.', c: 'La main qui revient à la hanche s’appelle hikite.' }, { g: 'gedan', x: { mG: [0.1, 0.42, 0.42, 0.5], cG: [0.2, -1, 0] }, f: 'Le blocage s’arrête trop haut.', c: 'Gedan veut dire « en bas » : le poing finit au-dessus du genou.' }, { g: 'gedan', x: { p: 0.5 }, f: 'Le dos penche en avant.', c: 'Le dos reste droit, même en bloquant.' },
    { g: 'age', x: { mG: [0.14, 0.42, 0.42, 0], cG: [0.6, -1, 0] }, f: 'Le bras est trop bas : la tête n’est pas protégée.', c: 'Age veut dire « qui monte » : l’avant-bras passe au-dessus du front.' }, { g: 'age', x: { mD: [-0.3, -0.12, 0.05, 0.3], cD: [-1, 0, -0.3] }, f: 'L’autre poing n’est pas à la hanche.', c: 'La main qui revient à la hanche s’appelle hikite.' },
    { g: 'kiba', x: { p: 0.55 }, f: 'Le dos penche en avant.', c: 'On s’assoit sur un cheval : le dos est droit.' }, { g: 'kiba', x: { b: [0, 0.8, 0], gG: [0.2, 0, 1], gD: [-0.2, 0, 1] }, f: 'Il est resté trop haut.', c: 'Il faut plier les genoux et descendre.' },
    { g: 'oi', x: { mD: [-0.21, 0.13, -0.08, 1], cD: [-0.15, 0.1, -1], mG: [0.02, 0.41, 0.53, 0], cG: [0.3, -1, 0] }, f: 'Ce n’est pas le poing du bon côté.', c: 'Dans oi zuki, le poing et la jambe avant sont du même côté.' }];
  // les styles : texte, puis la hauteur montrée (1 : longue et basse, 0.5 : plus courte et plus haute)
  var STYLES = [['Le shotokan', 'Lié à Gichin Funakoshi. De longues positions très basses, et des gestes droits et puissants, de loin. C’est le style des gestes de ce dojo.', 1], ['Le wado-ryu', 'Fondé par Hironori Otsuka. Des positions courtes et naturelles : on esquive en bougeant le corps plutôt que d’arrêter le coup.', 0.45], ['Le shito-ryu', 'Fondé par Kenwa Mabuni. On se tient plus droit, et on cherche la vitesse.', 0.55], ['Le goju-ryu', 'Des gestes ronds, de près, les pieds bien enracinés dans le sol.', 0], ['Le kyokushin', 'Fondé par Mas Oyama. Il est connu pour ses combats d’adultes, où les coups portent vraiment.', 0]];
  var SORTIE = { STYLES: STYLES, GESTES: GESTES, ORDRE: ['rei', 'yoi', 'choku', 'zenkutsu', 'kiba', 'gedan', 'age', 'oi', 'soto', 'mae'], kata: kata, SUITE: SUITE, NOMBRES: NOMBRES, LECTURES: LECTURES, MOTS: MOTS, ESPRIT: ESPRIT, FAUTES: FAUTES, miroir: miroir, poser: poser, avec: avec, L: L };
  if (typeof module !== 'undefined' && module.exports) module.exports = SORTIE; else R.Gestes = SORTIE;
})(typeof window === 'undefined' ? this : window);
