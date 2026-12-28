// La ludothèque : la fiche de chaque jeu (nom, âges, ce qu'on y apprend, le coup de pouce) et la démonstration de sa
// règle. Une démonstration est une position de départ et une suite de pas : une phrase, et souvent un coup que la page
// joue toute seule sous les yeux de l'enfant. Tous ces coups sont contrôlés par verifier.js.
// Chargé par la page (window.Demos) et par node.
(function (racine) {
  'use strict';
  var R = typeof module !== 'undefined' && module.exports ? require('./regles.js') : racine.Regles;
  var D = {};
  D.AGES = { memoire: ['4', '7'], morpion: ['4', '7'], dominos: ['4', '7', '9'], chevaux: ['4', '7'], quatre: ['4', '7', '9'], dames: ['7', '9'], nim: ['7', '9'], awale: ['7', '9'], moulin: ['7', '9'] };
  D.NOMS = { memoire: 'Les paires', morpion: 'Le morpion', dominos: 'Les dominos', chevaux: 'Les petits chevaux', quatre: 'Quatre en ligne',
    dames: 'Les dames', nim: 'Le jeu de Nim', awale: 'L’awalé', moulin: 'Le moulin' };
  D.PHRASES = { memoire: 'Retrouve les deux cartes pareilles', morpion: 'Aligne trois pions', dominos: 'Les mêmes points se touchent', chevaux: 'Lance le dé et fais le tour',
    quatre: 'Aligne quatre pions qui tombent', dames: 'Saute par-dessus les pions', nim: 'Qui prendra le dernier caillou ?', awale: 'Sème tes graines et récolte', moulin: 'Trois pions sur un trait' };
  D.APPREND = {
    memoire: 'On y apprend à bien regarder et à se souvenir.',
    morpion: 'On y apprend à aligner, et à voir ce que l’autre prépare.',
    dominos: 'On y apprend à reconnaître une quantité d’un seul coup d’œil.',
    chevaux: 'On y apprend à compter les cases une par une, et à perdre un cheval avec le sourire.',
    quatre: 'On y apprend à regarder dans tous les sens avant de jouer.',
    dames: 'On y apprend à prévoir la réponse de l’autre avant de bouger.',
    nim: 'On y apprend qu’un jeu peut cacher un secret. Combien de cailloux faut-il laisser à l’autre ?',
    awale: 'On y apprend à compter vite et à prévoir où tombera la dernière graine.',
    moulin: 'On y apprend à préparer un plan en plusieurs coups.'
  };
  // le coup de pouce, dit de deux façons : « Lune commence toujours. » et « Tu commences toujours. »
  D.POUCE = {
    memoire: { 4: ['part avec une paire d’avance', 'pars avec une paire d’avance'], 7: ['part avec deux paires d’avance', 'pars avec deux paires d’avance'] },
    morpion: ['commence toujours', 'commences toujours'],
    dominos: ['a deux dominos de moins que l’autre', 'as deux dominos de moins que l’autre'],
    chevaux: ['a déjà un cheval en route', 'as déjà un cheval en route'],
    quatre: ['gagne dès trois pions alignés', 'gagnes dès trois pions alignés'],
    dames: ['a deux pions de plus que l’autre', 'as deux pions de plus que l’autre'],
    nim: ['commence, sur un tas favorable', 'commences, sur un tas favorable'],
    awale: ['part avec quatre graines d’avance', 'pars avec quatre graines d’avance'],
    moulin: ['a deux pions de plus que l’autre', 'as deux pions de plus que l’autre']
  };
  D.pouce = function (id, age, toi) { var p = D.POUCE[id]; if (!Array.isArray(p)) p = p[age === '4' ? 4 : 7]; return p[toi ? 1 : 0]; };

  function vide(n, v) { var t = []; for (var i = 0; i < n; i++) t.push(v); return t; }
  function avec(n, v, o) { var t = vide(n, v); Object.keys(o).forEach(function (k) { t[k] = o[k]; }); return t; }

  var DEMOS = {
    morpion: function () {
      return { s: R.morpion.nouveau({}), fin: true, pas: [
        { c: { a: 4 }, t: 'Chacun son tour, on pose un pion dans une case vide.' },
        { c: { a: 0 }, t: 'Soleil a posé le sien. Lune pose le sien.' },
        { c: { a: 2 }, t: 'Le but : aligner trois pions. Soleil en a deux en biais. Il manque un coin !' },
        { c: { a: 1 }, t: 'Lune regarde ailleurs… Elle aurait dû prendre le coin.' },
        { c: { a: 6 }, t: 'Trois pions alignés : Soleil a gagné !' }] };
    },
    quatre: function () {
      return { s: R.quatre.nouveau({}), fin: true, pas: [
        { c: { c: 3 }, t: 'On lâche un pion en haut d’une colonne : il tombe tout en bas.' },
        { c: { c: 3 }, t: 'Le pion de Lune se pose par-dessus.' },
        { c: { c: 2 }, t: 'Le but : aligner quatre pions, couchés, debout ou en biais.' },
        { c: { c: 2 }, t: 'Chacun son tour, un seul pion.' },
        { c: { c: 4 }, t: 'Soleil en a trois à la suite, avec une place libre de chaque côté.' },
        { c: { c: 4 }, t: 'Lune n’a pas bloqué…' },
        { c: { c: 1 }, t: 'Quatre en ligne : Soleil a gagné !' }] };
    },
    dames: function () {
      return { s: { b: avec(36, 0, { 27: 1, 30: 1, 8: 3, 5: 3 }), tour: 0, n: 0, calme: 0, der: null, f: null }, pas: [
        { c: { ch: [27, 20], pris: [] }, t: 'Un pion avance d’une case en biais, toujours sur les cases foncées.' },
        { c: { ch: [8, 13], pris: [] }, t: 'Lune avance aussi, dans l’autre sens.' },
        { c: { ch: [20, 6], pris: [13] }, t: 'Un pion de Lune juste devant, une case vide derrière : Soleil saute par-dessus et le prend. C’est obligatoire !' },
        { c: { ch: [5, 10], pris: [] }, t: 'Lune continue d’avancer.' },
        { c: { ch: [6, 1], pris: [] }, t: 'Arrivé tout au fond, le pion devient une dame : elle peut aussi reculer.' },
        { t: 'Après une prise, on saute encore si c’est possible. Celui qui n’a plus de pions, ou qui est bloqué, a perdu.' }] };
    },
    nim: function () {
      return { s: { n: 7, depart: 7, max: 3, tour: 0, der: 0, coupsJoues: 0 }, fin: true, pas: [
        { t: 'Les cailloux sont en rang. À son tour, on en prend 1, 2 ou 3, par le bout.' },
        { c: { k: 3 }, t: 'Soleil en prend 3. Il en reste 4.' },
        { c: { k: 1 }, t: 'Lune en prend 1. Qu’elle en prenne 1, 2 ou 3, il en restera pour Soleil.' },
        { c: { k: 3 }, t: 'Qui prend le dernier caillou gagne : c’est Soleil ! Son secret : laisser 4 cailloux à l’autre.' }] };
    },
    awale: function () {
      return { s: R.awale.nouveau({}), pas: [
        { t: 'Chacun a six trous devant lui, avec 4 graines dans chaque trou.' },
        { c: { a: 2 }, t: 'On prend toutes les graines d’un de ses trous, et on les sème une par une dans les trous suivants.' },
        { s: { t: [4, 4, 4, 4, 0, 2, 1, 2, 4, 4, 4, 4], gr: [5, 6], total: 48, tour: 0, n: 10, der: null, f: null }, t: 'Plus tard dans la partie… Regarde les deux graines de Soleil, tout à droite.' },
        { c: { a: 5 }, t: 'La dernière graine tombe chez Lune et fait 2 ou 3 : Soleil récolte ce trou, et celui d’avant s’il fait aussi 2 ou 3.' },
        { t: 'Gagne qui récolte plus de la moitié des graines.' }] };
    },
    moulin: function () {
      return { s: R.moulin.nouveau({}), pas: [
        { c: { de: -1, a: 0, x: -1 }, t: 'D’abord, chacun pose ses pions un par un sur les points.' },
        { c: { de: -1, a: 3, x: -1 }, t: 'Lune pose le sien.' },
        { c: { de: -1, a: 1, x: -1 }, t: 'Le but : aligner trois pions le long d’un trait. Cela s’appelle un moulin.' },
        { c: { de: -1, a: 10, x: -1 }, t: 'Lune n’a pas vu le danger…' },
        { c: { de: -1, a: 2, x: 10 }, t: 'Un moulin ! Soleil retire un pion de Lune.' },
        { s: { p: avec(24, -1, { 0: 0, 1: 0, 14: 0, 22: 0, 3: 1, 4: 1, 16: 1, 19: 1 }), main: [0, 0], reste: [4, 4], tour: 0, n: 20, calme: 0, der: null, f: null },
          t: 'Quand tous les pions sont posés, on les glisse d’un point au point voisin.' },
        { c: { de: 14, a: 2, x: 16 }, t: 'En glissant, Soleil refait un moulin et retire encore un pion.' },
        { t: 'Celui qui n’a plus que deux pions, ou qui ne peut plus bouger, a perdu.' }] };
    },
    memoire: function (age) {
      var c = age === '4' ? [0, 3, 1, 5, 2, 0, 4, 1, 3, 5, 4, 2] : [0, 3, 1, 5, 2, 0, 4, 1, 3, 5, 4, 2, 6, 7, 8, 9, 6, 7, 8, 9];
      return { s: { c: c, e: vide(c.length, 0), vu: vide(c.length, 0), o: -1, rate: null, tour: 0, sc: [0, 0], bonus: [0, 0], n: 0, der: -1 }, pas: [
        { c: { a: 0 }, t: 'À son tour, on retourne une carte…' },
        { c: { a: 2 }, t: '… puis une deuxième. Elles sont différentes : on les repose, et c’est à l’autre.' },
        { c: { a: 5 }, t: 'Lune retourne une carte. Tiens, cette image, on l’a déjà vue !' },
        { c: { a: 0 }, t: 'Lune se souvient de sa place. Deux cartes pareilles : elle les gagne, et elle rejoue.' },
        { t: 'Gagne qui trouve le plus de paires. Regarde bien chaque carte retournée !' }] };
    },
    dominos: function (age) {
      return { s: { max: age === '4' ? 4 : 6, mains: [[[2, 3], [1, 1], [0, 4]], [[3, 4], [2, 2], [0, 1]]], pioche: [[4, 4], [1, 2]], ch: [], tour: 0, passes: 0, n: 0, der: null }, pas: [
        { c: { d: 0, cote: 'd' }, t: 'Le premier joueur pose le domino qu’il veut.' },
        { c: { d: 0, cote: 'd' }, t: 'Lune pose un domino qui porte le même nombre de points qu’un bout : 3 contre 3.' },
        { c: { d: 1, cote: 'd' }, t: 'À Soleil : son 4 va contre le 4.' },
        { c: { d: 0, cote: 'g' }, t: 'Lune pose un double à l’autre bout : 2 contre 2.' },
        { c: { pioche: true }, t: 'Soleil n’a ni 2 ni 0 : il prend un domino dans la pioche.' },
        { c: { d: 1, cote: 'g' }, t: 'Le domino pioché porte un 2 : Soleil le pose.' },
        { t: 'Gagne qui pose son dernier domino le premier.' }] };
    },
    chevaux: function (age) {
      var P = age === '4' ? 16 : 24;
      return { s: { piste: P, ch: [[-1, -1], [-1, -1]], tour: 0, de: 4, n: 0, der: null }, pas: [
        { t: 'Chacun a deux chevaux dans son écurie. On lance le dé en le touchant.' },
        { c: { c: 0 }, de: 2, t: 'Le dé dit 4 : le cheval de Soleil sort et avance de 4 cases.' },
        { c: { c: 0 }, de: 3, t: 'Lune fait 2. Son cheval sort par sa porte, de l’autre côté de la piste.' },
        { s: { piste: P, ch: [[P / 2 - 2, -1], [1, -1]], tour: 0, de: 3, n: 8, der: null }, t: 'Un peu plus tard… Le cheval de Soleil est juste derrière celui de Lune.' },
        { c: { c: 0 }, de: 5, t: 'Soleil fait 3 et tombe pile sur le cheval de Lune : retour à l’écurie !' },
        { t: 'Avec un 6, on rejoue. Gagne qui fait faire le tour de la piste à ses deux chevaux.' }] };
    }
  };
  D.demo = function (id, age) { return DEMOS[id](String(age)); };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Demos = D;
})(typeof window !== 'undefined' ? window : this);
