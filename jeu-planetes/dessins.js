// Mission planètes : les dessins. Chaque astre est un « autocollant » SVG dessiné sur un rayon de 100,
// puis mis à la taille voulue. Les astres eux-mêmes sont de vraies photographies de sondes et de télescopes (astres/, sources dans outils-jeux/sources.md) ; le reste est tracé ici.
(function () {
  'use strict';
  var n = 0;

  // dégradés partagés par tous les dessins de la page (posés une fois dans un svg de taille nulle)
  var DEFS =
    '<radialGradient id="d-soleil" cx=".42" cy=".4" r=".7"><stop offset="0" stop-color="#fffbd1"/><stop offset=".45" stop-color="#ffd84d"/><stop offset="1" stop-color="#ff9a2e"/></radialGradient>' +
    '<radialGradient id="d-ombre" cx=".34" cy=".3" r=".85"><stop offset="0" stop-color="#fff" stop-opacity=".3"/><stop offset=".45" stop-color="#fff" stop-opacity="0"/><stop offset=".78" stop-color="#170a3d" stop-opacity=".18"/><stop offset="1" stop-color="#170a3d" stop-opacity=".5"/></radialGradient>' +
    '<radialGradient id="d-halo" cx=".5" cy=".5" r=".5"><stop offset=".55" stop-color="#ffd84d" stop-opacity=".55"/><stop offset="1" stop-color="#ffd84d" stop-opacity="0"/></radialGradient>' +
    '<linearGradient id="d-rayons" x1="0" x2="1"><stop offset="0" stop-color="#ffe27a" stop-opacity=".5"/><stop offset="1" stop-color="#ffe27a" stop-opacity="0"/></linearGradient>' +
    '<linearGradient id="d-flamme" x1="1" x2="0"><stop offset="0" stop-color="#fff3a8"/><stop offset=".5" stop-color="#ffb02e"/><stop offset="1" stop-color="#ff5d4d" stop-opacity=".1"/></linearGradient>';

  function anneau(rx, ry, angle, couleur, ep, moitie) {
    var d = 'M' + -rx + ',0A' + rx + ',' + ry + ' 0 0 ' + (moitie === 'dos' ? 1 : 0) + ' ' + rx + ',0';
    return '<path d="' + d + '" transform="rotate(' + angle + ')" fill="none" stroke="' + couleur + '" stroke-width="' + ep + '" stroke-linecap="round"/>';
  }
  function crat(x, y, r, c) {
    return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + c + '"/><path d="M' + (x - r * .8) + ',' + (y - r * .35) + 'a' + r + ',' + r + ' 0 0 1 ' + r * 1.3 + ',-' + r * .45 + '" fill="none" stroke="#fff" stroke-opacity=".45" stroke-width="' + Math.max(2, r * .16) + '" stroke-linecap="round"/>';
  }

  // l'intérieur de chaque disque (coupé en rond ensuite)
  var CORPS = {
    soleil: function () {
      return '<circle r="100" fill="url(#d-soleil)"/>' +
        '<path d="M-55,-20q25,-22 50,-6M10,38q28,14 52,-8M-30,52q18,10 34,0" fill="none" stroke="#fff6c0" stroke-opacity=".7" stroke-width="7" stroke-linecap="round"/>';
    },
    mercure: function () {
      return '<circle r="100" fill="#ada39a"/>' + crat(-34, -30, 22, '#8f857c') + crat(30, 14, 28, '#978c83') + crat(-22, 46, 15, '#8f857c') + crat(48, -48, 12, '#978c83') + crat(-64, 14, 10, '#8f857c');
    },
    venus: function () {
      return '<circle r="100" fill="#f4b740"/>' +
        '<path d="M-110,-30q60,-50 120,-10t100,-20v40q-50,26 -100,4t-120,26z" fill="#ffd97a"/>' +
        '<path d="M-110,40q50,-36 110,-6t110,-14v36q-60,24 -110,4t-110,20z" fill="#e89a2e"/>' +
        '<path d="M-60,-66q30,-16 60,0M-20,6q26,-12 50,2M10,74q24,-10 44,0" fill="none" stroke="#fff3c9" stroke-width="9" stroke-linecap="round"/>';
    },
    terre: function () {
      return '<circle r="100" fill="#3b8fe4"/>' +
        '<path d="M-72,-58q20,-26 52,-18q22,8 12,30q-8,16 8,30q14,18 -8,36q-22,14 -34,-12q-8,-20 -26,-26q-18,-12 -4,-40z" fill="#62c67c"/>' +
        '<path d="M30,-70q30,-10 50,14q10,22 -14,26q-22,2 -30,-14q-16,-12 -6,-26z" fill="#62c67c"/>' +
        '<path d="M36,22q26,-10 40,10q8,22 -10,40q-18,12 -30,-6q-12,-24 0,-44z" fill="#62c67c"/>' +
        '<path d="M-40,74q22,-8 44,2q8,14 -14,22q-26,4 -30,-24z" fill="#f4f8ff"/>' +
        '<g fill="#fff" fill-opacity=".85"><ellipse cx="-10" cy="-78" rx="34" ry="9"/><ellipse cx="52" cy="-8" rx="30" ry="8"/><ellipse cx="-58" cy="26" rx="26" ry="7"/><ellipse cx="6" cy="52" rx="22" ry="6"/></g>';
    },
    lune: function () {
      return '<circle r="100" fill="#e2dfd8"/>' + crat(-36, -34, 24, '#c2beb5') + crat(34, -6, 18, '#cbc7be') + crat(-10, 44, 26, '#c2beb5') + crat(52, 46, 12, '#cbc7be') + crat(26, -58, 11, '#c2beb5') + crat(-66, 20, 10, '#cbc7be');
    },
    mars: function () {
      return '<circle r="100" fill="#e26b4a"/>' +
        '<path d="M-80,-10q30,-30 62,-8q22,18 56,4q30,-4 44,22q-20,26 -52,16q-28,-12 -52,6q-34,14 -58,-40z" fill="#c4533a"/>' +
        '<path d="M-30,56q26,-12 50,0q10,14 -12,22q-28,6 -38,-22z" fill="#c4533a"/>' +
        '<ellipse cx="0" cy="-96" rx="46" ry="20" fill="#fff4ea"/>';
    },
    jupiter: function () {
      return '<circle r="100" fill="#f0d7b0"/>' +
        '<path d="M-110,-70q55,-10 110,0t110,0v22q-55,10 -110,0t-110,0z" fill="#c9905f"/>' +
        '<path d="M-110,-30q55,-8 110,0t110,0v14q-55,8 -110,0t-110,0z" fill="#e3b78a"/>' +
        '<path d="M-110,4q55,-10 110,0t110,0v30q-55,10 -110,0t-110,0z" fill="#b97a4f"/>' +
        '<path d="M-110,56q55,-8 110,0t110,0v16q-55,8 -110,0t-110,0z" fill="#d6a273"/>' +
        '<ellipse cx="34" cy="22" rx="27" ry="16" fill="#d9523c"/><ellipse cx="34" cy="22" rx="15" ry="8" fill="#ee7a5c"/>';
    },
    saturne: function () {
      return '<circle r="100" fill="#f0dca0"/>' +
        '<path d="M-110,-52q55,-8 110,0t110,0v20q-55,8 -110,0t-110,0z" fill="#dcc07c"/>' +
        '<path d="M-110,0q55,-8 110,0t110,0v14q-55,8 -110,0t-110,0z" fill="#e6cc8c"/>' +
        '<path d="M-110,44q55,-8 110,0t110,0v22q-55,8 -110,0t-110,0z" fill="#d2b36c"/>';
    },
    uranus: function () {
      return '<circle r="100" fill="#9fe2e6"/><path d="M-110,-20q55,-10 110,0t110,0v36q-55,10 -110,0t-110,0z" fill="#b9eef0"/>';
    },
    neptune: function () {
      return '<circle r="100" fill="#4066dc"/>' +
        '<path d="M-110,-40q55,-10 110,0t110,0v18q-55,10 -110,0t-110,0z" fill="#5279ea"/>' +
        '<ellipse cx="-26" cy="18" rx="24" ry="14" fill="#2c48b0"/>' +
        '<path d="M-6,-6q20,-8 40,0M20,50q20,-8 44,0M-70,-58q18,-6 34,0" fill="none" stroke="#fff" stroke-opacity=".8" stroke-width="6" stroke-linecap="round"/>';
    }
  };
  // ce qui dépasse du disque : rayons du Soleil, anneaux
  var DOS = {
    soleil: function () {
      var s = '<circle r="150" fill="url(#d-halo)"/><g class="rayons">';
      for (var i = 0; i < 12; i++) s += '<path d="M-13,-104L0,-' + (i % 2 ? 126 : 138) + 'L13,-104z" transform="rotate(' + i * 30 + ')" fill="#ffb02e" stroke="#ffb02e" stroke-width="6" stroke-linejoin="round"/>';
      return s + '</g>';
    },
    saturne: function () { return anneau(172, 46, -16, '#fff6e0', 34, 'dos') + anneau(172, 46, -16, '#cdb682', 24, 'dos') + anneau(172, 46, -16, '#f1e2b4', 8, 'dos'); },
    uranus: function () { return anneau(140, 26, -78, '#e6fbfc', 7, 'dos'); }
  };
  var DEVANT = {
    saturne: function () { return anneau(172, 46, -16, '#fff6e0', 34) + anneau(172, 46, -16, '#cdb682', 24) + anneau(172, 46, -16, '#f1e2b4', 8); },
    uranus: function () { return anneau(140, 26, -78, '#e6fbfc', 7); }
  };

  // Un astre centré en (0, 0), de rayon r. opt.nu : sans le liseré d'autocollant.
  // la photo : son rayon dans l'image (cadre 400 × 400) est de 190 pour tous, sauf Saturne, montrée avec ses anneaux
  var DEMI = { saturne: 238 }, PHOTOS = { venus: 1, terre: 1, lune: 1, jupiter: 1, saturne: 1, neptune: 1, mercure: 1, uranus: 1 };
  function astre(id, r, opt) {
    opt = opt || {};
    if (PHOTOS[id] && !opt.trait) { var q = DEMI[id] || 100 * 200 / 190;
      return '<g class="astre a-' + id + '" transform="scale(' + (r / 100).toFixed(4) + ')">' + (id === 'soleil' ? '<circle r="150" fill="url(#d-halo)"/>' : '') + '<image href="astres/' + id + '.webp" x="' + -q + '" y="' + -q + '" width="' + 2 * q + '" height="' + 2 * q + '"/></g>'; }
    var c = 'da' + (++n), k = r / 100;
    return '<g class="astre a-' + id + '" transform="scale(' + k.toFixed(4) + ')">' +
      (DOS[id] ? DOS[id]() : '') +
      (opt.nu || id === 'soleil' ? '' : '<circle r="107" fill="#fff6e0"/>') +
      '<clipPath id="' + c + '"><circle r="100"/></clipPath>' +
      '<g clip-path="url(#' + c + ')">' + CORPS[id]() + (id === 'soleil' ? '' : '<circle r="100" fill="url(#d-ombre)"/>') + '</g>' +
      (DEVANT[id] ? DEVANT[id]() : '') + '</g>';
  }
  // Le même dans son propre <svg>, pour les boutons, le journal et les consignes.
  function vignette(id, cls) {
    var b = id === 'saturne' ? 215 : id === 'soleil' ? 140 : 112;
    return '<svg class="' + (cls || 'vig') + '" viewBox="' + -b + ' ' + -b + ' ' + 2 * b + ' ' + 2 * b + '" aria-hidden="true">' + astre(id, 100) + '</svg>';
  }

  // La fusée, nez vers la droite, centrée en (0, 0), longue d'environ 80.
  function fusee() {
    return '<g class="fusee">' +
      '<path class="flamme" d="M-30,-9Q-62,0 -30,9Q-40,0 -30,-9z" fill="url(#d-flamme)"/>' +
      '<path d="M-22,-13L-38,-26Q-30,-10 -26,-6zM-22,13L-38,26Q-30,10 -26,6z" fill="#ff6b57" stroke="#fff6e0" stroke-width="3" stroke-linejoin="round"/>' +
      '<path d="M-30,-12Q0,-22 26,-10Q40,-3 44,0Q40,3 26,10Q0,22 -30,12Q-34,0 -30,-12z" fill="#fff6e0" stroke="#fff6e0" stroke-width="3"/>' +
      '<path d="M22,-11.5Q38,-4 44,0Q38,4 22,11.5Q26,0 22,-11.5z" fill="#ff6b57"/>' +
      '<path d="M-30,-12Q-34,0 -30,12L-22,11Q-25,0 -22,-11z" fill="#3a2d7a"/>' +
      '<circle cx="4" cy="0" r="8.5" fill="#6fd6ff" stroke="#3a2d7a" stroke-width="3.5"/><circle cx="1.5" cy="-2.5" r="2.4" fill="#fff"/>' +
      '</g>';
  }

  // Une phase de Lune vue depuis l'hémisphère nord. phi : 0 = nouvelle Lune, 90 = premier quartier, 180 = pleine Lune.
  function phase(R, phi) {
    phi = ((phi % 360) + 360) % 360;
    var croit = phi <= 180, a = croit ? phi : 360 - phi, rx = Math.abs(Math.cos(a * Math.PI / 180)) * R;
    var d = 'M0,' + -R + 'A' + R + ',' + R + ' 0 0 1 0,' + R + 'A' + rx.toFixed(2) + ',' + R + ' 0 0 ' + (a > 90 ? 1 : 0) + ' 0,' + -R + 'z';
    return '<path d="' + d + '"' + (croit ? '' : ' transform="scale(-1,1)"') + ' fill="#f6f2e6"/>';
  }

  var ICONES = {
    doigt: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><circle cx="26" cy="22" r="13" fill="none" stroke="#ff6b57" stroke-width="4" stroke-dasharray="5 6" stroke-linecap="round"/><path d="M22,22a5,5 0 0 1 10,0v14l12,3q6,2 5,9l-2,10H29L17,44q-3,-5 2,-7l3,2z" fill="#fff6e0" stroke="#3a2d7a" stroke-width="3.5" stroke-linejoin="round"/></svg>',
    glisse: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><path d="M8,20h34M34,11l10,9l-10,9" fill="none" stroke="#ff6b57" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><path d="M22,34a5,5 0 0 1 10,0v6l12,3q6,2 5,8l-2,9H29L17,50q-3,-5 2,-7l3,2z" fill="#fff6e0" stroke="#3a2d7a" stroke-width="3.5" stroke-linejoin="round"/></svg>',
    tourne: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><path d="M50,32a18,18 0 1 1 -8,-15" fill="none" stroke="#ff6b57" stroke-width="6" stroke-linecap="round"/><path d="M44,6v13h-13" fill="none" stroke="#ff6b57" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    petitGrand: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><circle cx="10" cy="40" r="5" fill="#6fe3c1"/><circle cx="27" cy="36" r="9" fill="#6fd6ff"/><circle cx="50" cy="30" r="13" fill="#ffd84d"/><path d="M6,54h50M48,48l8,6l-8,6" fill="none" stroke="#ff6b57" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></svg>',
    fusee: '<svg class="vig ic" viewBox="-50 -50 100 100" aria-hidden="true"><g transform="rotate(-45)">' + fusee() + '</g></svg>',
    jour: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><rect x="4" y="8" width="56" height="48" rx="12" fill="#7ccbff"/><circle cx="24" cy="26" r="9" fill="#ffd84d"/><path d="M4,46q14,-8 28,0t28,0v-2a12,12 0 0 1 -12,12H16a12,12 0 0 1 -12,-12z" fill="#62c67c"/></svg>',
    nuit: '<svg class="vig ic" viewBox="0 0 64 64" aria-hidden="true"><rect x="4" y="8" width="56" height="48" rx="12" fill="#1c1a55"/><path d="M40,18a11,11 0 1 0 8,18a9,9 0 0 1 -8,-18z" fill="#f6f2e6"/><g fill="#ffd84d"><circle cx="16" cy="20" r="2"/><circle cx="24" cy="34" r="1.6"/><circle cx="50" cy="44" r="1.6"/></g></svg>'
  };

  window.Dessins = { DEFS: DEFS, astre: astre, vignette: vignette, fusee: fusee, phase: phase, ICONES: ICONES };
})();
