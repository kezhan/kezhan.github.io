// Les habitants du royaume, dessinés en SVG (boîte 100x100) : chaque pièce a un visage, une silhouette bien à elle,
// et les mêmes formes en clair (ivoire) et en foncé (prune). Pieces.svg('R', 'w') rend le code SVG complet.
(function (racine) {
  'use strict';
  var TEINTES = {
    w: { corps: '#fff8e8', ombre: '#f0d6a6', trait: '#3b2d5c', joue: '#ffb3a1' },
    b: { corps: '#6a55b0', ombre: '#4b3a88', trait: '#231942', joue: '#e58bb0' }
  };
  var OR = '#ffc93c', OR2 = '#e79a1b';

  function yeux(x1, x2, y, t, r) {
    r = r || 5.6;
    function oeil(x) {
      return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#fff" stroke="' + t.trait + '" stroke-width="2"/>' +
        '<circle class="pupille" cx="' + (x + 0.8) + '" cy="' + (y + 0.8) + '" r="' + (r * 0.5) + '" fill="' + t.trait + '"/>' +
        '<circle cx="' + (x - 0.6) + '" cy="' + (y - 1) + '" r="' + (r * 0.2) + '" fill="#fff"/>';
    }
    return oeil(x1) + (x2 == null ? '' : oeil(x2));
  }
  function sourire(x, y, l, t) { return '<path d="M' + (x - l) + ' ' + y + ' q' + l + ' ' + (l * 0.9) + ' ' + (2 * l) + ' 0" fill="none" stroke="' + t.trait + '" stroke-width="2.6"/>'; }
  function joues(x1, x2, y, t) { return '<ellipse cx="' + x1 + '" cy="' + y + '" rx="4.2" ry="2.8" fill="' + t.joue + '" stroke="none" opacity=".75"/><ellipse cx="' + x2 + '" cy="' + y + '" rx="4.2" ry="2.8" fill="' + t.joue + '" stroke="none" opacity=".75"/>'; }
  function socle(t, l) {
    l = l || 31;
    return '<path d="M' + (50 - l) + ' 91 q0 -9 9 -9 h' + (2 * l - 18) + ' q9 0 9 9 q0 4 -4 4 h-' + (2 * l - 8) + ' q-4 0 -4 -4z" fill="' + t.ombre + '"/>';
  }

  var DESSINS = {
    P: function (t) {
      return socle(t, 27) +
        '<path d="M31 84 C31 68 40 64 42 54 H58 C60 64 69 68 69 84Z" fill="' + t.corps + '"/>' +
        '<path d="M36 58 h28 q4 0 4 4 t-4 4 h-28 q-4 0 -4 -4 t4 -4z" fill="' + t.ombre + '"/>' +
        '<circle cx="50" cy="37" r="20" fill="' + t.corps + '"/>' +
        yeux(42.5, 57.5, 36, t) + joues(35, 65, 43, t) + sourire(50, 44, 5, t);
    },
    R: function (t) {
      return socle(t) +
        '<path d="M31 84 L34 44 H66 L69 84Z" fill="' + t.corps + '"/>' +
        '<path d="M25 46 V17 h11 v8 h8.5 v-8 h11 v8 h8.5 v-8 h11 V46 q0 3 -3 3 H28 q-3 0 -3 -3z" fill="' + t.corps + '"/>' +
        '<path d="M27 40 h46" stroke="' + t.ombre + '" stroke-width="5"/>' +
        '<path d="M44 84 v-9 q0 -6 6 -6 t6 6 v9z" fill="' + t.ombre + '"/>' +
        yeux(42, 58, 59, t) + joues(35.5, 64.5, 65.5, t) +
        '<path d="M45 66 q5 4.5 10 0" fill="none" stroke="' + t.trait + '" stroke-width="2.6"/>';
    },
    B: function (t) {
      return socle(t, 29) +
        '<path d="M33 84 C32 74 35 68 41 62 H59 C65 68 68 74 67 84Z" fill="' + t.corps + '"/>' +
        '<path d="M36 58 h28 q4 0 4 4 t-4 4 h-28 q-4 0 -4 -4 t4 -4z" fill="' + t.ombre + '"/>' +
        '<path d="M50 11 C66 24 71 37 68 47 C66 54 60 58 50 58 C40 58 34 54 32 47 C29 37 34 24 50 11Z" fill="' + t.corps + '"/>' +
        '<path d="M58 19 L48 31" stroke="' + t.trait + '" stroke-width="4"/>' +
        '<circle cx="50" cy="9" r="5.5" fill="' + OR + '"/>' +
        yeux(43, 57, 42, t) + joues(37, 63, 48.5, t) + sourire(50, 49, 4.5, t);
    },
    N: function (t) {
      return socle(t) +
        '<path d="M33 84 C32 70 42 64 45 53 C39 56 31 60 25 57 C18 54 17 45 22 40 L39 23 L40 9 L51 19 C68 21 78 38 76 60 C75 70 72 77 71 84Z" fill="' + t.corps + '"/>' +
        '<path d="M56 17 C72 24 81 42 77 64 C75 52 70 40 60 32Z" fill="' + t.ombre + '"/>' +
        '<path d="M40 9 L51 19 L43 22Z" fill="' + t.ombre + '"/>' +
        yeux(43, null, 35, t, 6.2) +
        '<circle cx="25.5" cy="46" r="1.9" fill="' + t.trait + '" stroke="none"/>' +
        '<path d="M26 54 q7 1 11 -4" fill="none" stroke="' + t.trait + '" stroke-width="2.6"/>' +
        '<ellipse cx="46" cy="46" rx="4.2" ry="2.8" fill="' + t.joue + '" stroke="none" opacity=".75"/>';
    },
    Q: function (t) {
      return socle(t) +
        '<path d="M31 84 C35 70 28 62 29 48 H71 C72 62 65 70 69 84Z" fill="' + t.corps + '"/>' +
        '<path d="M27 50 L20 24 L36 37 L50 17 L64 37 L80 24 L73 50Z" fill="' + OR + '"/>' +
        '<circle cx="20" cy="22" r="5.2" fill="' + t.corps + '"/><circle cx="80" cy="22" r="5.2" fill="' + t.corps + '"/><circle cx="50" cy="14" r="6" fill="#ff6b8a"/>' +
        '<path d="M30 50 h40" stroke="' + OR2 + '" stroke-width="4" />' +
        yeux(42, 58, 62, t) +
        '<path d="M35 57.5 l-3.5 -2.5 M65 57.5 l3.5 -2.5" stroke="' + t.trait + '" stroke-width="2.4" fill="none"/>' +
        joues(35.5, 64.5, 68.5, t) + sourire(50, 69.5, 4.5, t);
    },
    K: function (t) {
      return socle(t) +
        '<path d="M50 4 V22 M42.5 11 H57.5" stroke="' + t.trait + '" stroke-width="10" fill="none"/>' +
        '<path d="M50 4 V22 M42.5 11 H57.5" stroke="' + OR + '" stroke-width="4.5" fill="none"/>' +
        '<path d="M31 84 C35 70 28 62 29 48 H71 C72 62 65 70 69 84Z" fill="' + t.corps + '"/>' +
        '<path d="M26 50 V27 L38 36 L50 24 L62 36 L74 27 V50Z" fill="' + OR + '"/>' +
        '<path d="M29 50 h42" stroke="' + OR2 + '" stroke-width="4"/>' +
        yeux(42, 58, 61, t) + joues(34.5, 65.5, 67.5, t) +
        '<path d="M39 70 q5.5 6 11 0 q5.5 6 11 0" fill="' + t.ombre + '" stroke="' + t.trait + '" stroke-width="2.4"/>';
    },
    X: function () {
      return '<path d="M14 84 C8 66 20 46 36 44 C40 28 62 24 70 40 C86 42 94 64 86 84Z" fill="#9aa1b8" stroke="#4a4f6a"/>' +
        '<path d="M36 44 C44 46 48 52 48 60 M70 40 C64 46 62 54 64 62" fill="none" stroke="#4a4f6a" stroke-width="3"/>' +
        '<path d="M24 78 q6 -8 14 -4 M60 76 q8 -6 16 0" fill="none" stroke="#c9cee0" stroke-width="3"/>' +
        '<path d="M10 86 q6 -12 12 0 q5 -10 10 0z M70 86 q6 -12 11 0 q5 -9 9 0z" fill="#5fbf7a" stroke="#2f7d4b" stroke-width="2.5"/>';
    }
  };

  function svg(type, couleur, classe) {
    var t = TEINTES[couleur] || TEINTES.w;
    // l'ombre au sol est dessinée ici (une ellipse) : pas de filtre CSS, qui coûte cher sur une pièce qui bouge
    return '<svg class="' + (classe || 'dessin') + '" viewBox="0 0 100 100" aria-hidden="true" focusable="false"><ellipse cx="50" cy="93.5" rx="' + (type === 'X' ? 44 : type === 'P' ? 33 : 37) + '" ry="5" fill="#2e2350" opacity=".2"/><g stroke="' + t.trait +
      '" stroke-width="3.6" stroke-linejoin="round" stroke-linecap="round">' + DESSINS[type](t) + '</g></svg>';
  }
  var ETOILE = '<svg class="dessin" viewBox="0 0 100 100" aria-hidden="true"><path d="M50 12 L61 37 L88 40 L68 58 L74 85 L50 71 L26 85 L32 58 L12 40 L39 37Z" fill="#ffc93c" stroke="#b9650a" stroke-width="5" stroke-linejoin="round"/><path d="M41 44 q9 -9 18 0" fill="none" stroke="#fff3c4" stroke-width="5" stroke-linecap="round"/></svg>';

  racine.Pieces = { svg: svg, ETOILE: ETOILE };
})(this);
