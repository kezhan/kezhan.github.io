// L'atelier des guirlandes : les objets à ranger (annees.js, « tri »). On glisse l'objet dans une boîte, ou on touche l'objet puis la boîte.
// Avec le banc d'essai, toucher un objet le pose entre deux pinces : la simulation du jeu dit si l'ampoule brille.
window.Tri = function (T) {
  'use strict';
  var E = ' stroke="#0a102b" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', N = ' fill="none"' + E;
  var OBJETS = {
    lampe: ['la lampe', 'La lampe a un fil : elle se branche sur une prise.', '<path d="M50 42v36M34 82h32"' + N + '/><path d="M36 14h28l12 30H24z" fill="#ffd24d"' + E + '/><path d="M50 82c14 8 26-2 40 6"' + N + '/>'],
    tele: ['la télévision', 'La télévision se branche sur une prise. Sans électricité, l’écran reste noir.', '<rect x="10" y="20" width="80" height="52" rx="7" fill="#33406f"' + E + '/><path d="M18 64l16-20 12 12 10-10 22 18z" fill="#5fe0b7"/><circle cx="68" cy="34" r="6" fill="#ffd24d"/><path d="M36 84h28M50 72v12"' + N + '/>'],
    aspi: ['l’aspirateur', 'L’aspirateur a un moteur, et un fil à brancher.', '<path d="M34 64C20 50 26 18 44 16c12 0 14 12 12 24L44 66"' + N + ' stroke-width="7"/><path d="M14 82h30" stroke="#0a102b" stroke-width="9" stroke-linecap="round"/><path d="M36 78L46 62" stroke="#0a102b" stroke-width="6"/><path d="M50 82c0-22 12-30 24-30s18 12 18 30z" fill="#ff6b5e"' + E + '/><circle cx="62" cy="82" r="8" fill="#fff4dc"' + E + '/><circle cx="84" cy="82" r="8" fill="#fff4dc"' + E + '/>'],
    ballon: ['le ballon', 'Le ballon roule quand tu le pousses : c’est toi qui donnes la force.', '<circle cx="50" cy="52" r="34" fill="#fff4dc"' + E + '/><path d="M50 38l13 10-5 15H42l-5-15z" fill="#33406f"/><path d="M50 38V19M63 48l18-6M58 63l11 16M42 63L31 79M37 48l-18-6"' + N + '/>'],
    livre: ['le livre', 'Le livre n’a besoin de rien : tu tournes les pages.', '<path d="M50 26C38 16 22 16 10 20v56c12-4 28-4 40 6 12-10 28-10 40-6V20c-12-4-28-4-40 6z" fill="#fff4dc"' + E + '/><path d="M50 26v56"' + N + '/><path d="M20 34q10-3 20 2M20 46q10-3 20 2M60 36q10-5 20-2M60 48q10-5 20-2" fill="none" stroke="#6fc3ff" stroke-width="4" stroke-linecap="round"/>'],
    ciseaux: ['les ciseaux', 'Les ciseaux coupent grâce à tes doigts.', '<path d="M30 12l26 50M70 12L44 62" stroke="#0a102b" stroke-width="11" stroke-linecap="round"/><path d="M30 12l26 50M70 12L44 62" stroke="#dfe5f2" stroke-width="6" stroke-linecap="round"/><circle cx="34" cy="76" r="12" fill="none" stroke="#ff6b5e" stroke-width="7"/><circle cx="66" cy="76" r="12" fill="none" stroke="#ff6b5e" stroke-width="7"/>'],
    torche: ['la lampe de poche', 'La lampe de poche a des piles à l’intérieur : on l’emporte partout.', '<path d="M70 30l22-12v64L70 70z" fill="#ffd24d" opacity=".75"/><path d="M52 34h6l12-8v48l-12-8h-6z" fill="#ff6b5e"' + E + '/><rect x="10" y="36" width="44" height="28" rx="6" fill="#6fc3ff"' + E + '/><rect x="26" y="30" width="14" height="8" rx="3" fill="#fff4dc"' + E + '/>'],
    telecommande: ['la télécommande', 'La télécommande marche avec des piles, cachées dans son dos.', '<rect x="32" y="8" width="36" height="84" rx="12" fill="#33406f"' + E + '/><circle cx="50" cy="24" r="6" fill="#ff6b5e"/><g fill="#fff4dc"><circle cx="42" cy="42" r="4"/><circle cx="58" cy="42" r="4"/><circle cx="42" cy="56" r="4"/><circle cx="58" cy="56" r="4"/><circle cx="42" cy="70" r="4"/><circle cx="58" cy="70" r="4"/></g>'],
    frigo: ['le frigo', 'Le frigo se branche sur une prise. Il travaille jour et nuit pour garder le froid.', '<rect x="26" y="6" width="48" height="84" rx="8" fill="#dff1ff"' + E + '/><path d="M26 36h48M34 18v10M34 46v18"' + N + '/><path d="M32 90v5M68 90v5"' + N + '/>'],
    lavelinge: ['le lave-linge', 'Le lave-linge a un gros moteur : il se branche sur une prise.', '<rect x="16" y="10" width="68" height="80" rx="8" fill="#fff4dc"' + E + '/><path d="M16 28h68"' + N + '/><circle cx="28" cy="19" r="4" fill="#ff6b5e"/><path d="M44 19h28"' + N + '/><circle cx="50" cy="59" r="22" fill="#33406f"' + E + '/><path d="M30 62q10-9 20 0t20 0a21 21 0 0 1-40 0z" fill="#6fc3ff"/>'],
    velo: ['le vélo', 'Le vélo avance quand tu pédales : ce sont tes jambes qui travaillent.', '<circle cx="24" cy="66" r="18"' + N + '/><circle cx="76" cy="66" r="18"' + N + '/><path d="M24 66l14-28h28L50 66H24M38 38l12 28M66 38l10 28M32 32h12M62 28h10l-6 10" fill="none" stroke="#ff6b5e" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/><circle cx="50" cy="66" r="5" fill="#ffd24d"' + E + '/>']
  };
  var SIGNES = {
    eclair: '<path d="M58 6L22 56h22l-6 38 40-54H54z" fill="#ffd24d"' + E + '/>',
    main: '<path d="M30 54V28a6 6 0 0 1 12 0v-8a6 6 0 0 1 12 0v6a6 6 0 0 1 12 0v10a6 6 0 0 1 12 0v28c0 18-10 28-26 28-14 0-20-6-28-20L14 56c-3-7 5-11 10-6z" fill="#e0a878"' + E + '/><path d="M42 28v20M54 26v22M66 36v14"' + N + '/>',
    prise: '<rect x="12" y="12" width="76" height="76" rx="14" fill="#fff"' + E + '/><circle cx="50" cy="50" r="27" fill="#e9dfc6"' + E + '/><circle cx="40" cy="52" r="5" style="fill:#0a102b;stroke:none"/><circle cx="60" cy="52" r="5" style="fill:#0a102b;stroke:none"/>',
    passe: '<circle cx="50" cy="44" r="27" fill="#ffd24d"' + E + '/><path d="M40 70h20v8H40zM43 82h14" fill="#dfe5f2"' + E + '/><path d="M36 46q3-14 9-4t5 0 5 0 9 4"' + N + '/>',
    bloque: '<circle cx="50" cy="44" r="27" fill="#8a93b8"' + E + '/><path d="M40 70h20v8H40zM43 82h14" fill="#dfe5f2"' + E + '/><path d="M36 46q3-14 9-4t5 0 5 0 9 4"' + N + '/>'
  };
  var tri = T.el, d = null, e = null, l = [], choix = -1, tenu = null, sens = {};
  function svg(c) { return '<svg viewBox="0 0 100 100" aria-hidden="true">' + c + '</svg>'; }
  function de(nom) { var o = OBJETS[nom] || null, s = T.S.OBJETS[nom]; return o ? { nom: o[0], dit: o[1], art: o[2] } : { nom: s.court, dit: s.dit, art: '<g transform="translate(-28 -28) scale(1.56)">' + T.ICONES[nom] + '</g>' }; }
  function signe(s) { return s === 'pile' ? '<g transform="translate(-6 -6) scale(1.12)">' + T.svgPiece(T.piece('P0'), ' vit') + '</g>' : SIGNES[s]; }

  function ouvre(partie, defi, meme) {
    d = defi.tri; e = partie; choix = -1; tenu = null;
    if (!meme) { l = d.objets.map(function (x) { x = x.split(':'); var o = de(x[0]); o.id = x[0]; o.b = x[1]; return o; }); for (var k = l.length - 1; k > 0; k--) { var j = Math.floor(Math.random() * (k + 1)), t = l[k]; l[k] = l[j]; l[j] = t; } }
    l.forEach(function (o) { o.ou = null; o.vu = !d.banc; });
    tri.className = d.banc ? 'avec-banc' : ''; tri.style.setProperty('--n', l.length); tri.style.setProperty('--b', d.boites.length);
    tri.innerHTML = (d.banc ? '<div id="banc"></div>' : '') + '<div id="boites">' + d.boites.map(function (b) { return '<button type="button" class="boite" data-b="' + b[0] + '"><span class="signe">' + svg(signe(b[2])) + '</span><b>' + b[1] + '</b><span class="ranges"></span></button>'; }).join('') + '</div><div id="objets">' +
      l.map(function (o, n) { return '<button type="button" class="obj" data-n="' + n + '" data-juste="' + o.b + '">' + svg(o.art) + '<span>' + o.nom + '</span></button>'; }).join('') + '</div>';
    T.typoDans(tri); banc(null);
  }
  function $(s) { return tri.querySelector(s); }
  function obj(n) { return $('.obj[data-n="' + n + '"]'); }
  // le banc est un vrai circuit du jeu : pile, ampoule, et l'objet entre les pinces
  function banc(o) {
    if (!d.banc) return; var plan, c = [], w = 4, res;
    plan = [['L1', 0, 0], ['A0', 1, 0], ['I1', 2, 0], ['L2', 3, 0], ['L0', 0, 1], ['P0', 1, 1], [o ? 'O0:' + o.id : '', 2, 1], ['L3', 3, 1]];
    plan.forEach(function (x) { if (!x[0]) return; var p = T.piece(x[0]); if (p.t === 'amp') p.c = 0; c[x[2] * w + x[1]] = p; }); for (var z = 0; z < 8; z++) c[z] = c[z] || null; res = T.S.simuler(w, 2, c); var on = res.cases[1].p > T.S.ALLUMEE;
    $('#banc').className = on ? 'on' : ''; $('#banc').innerHTML = '<svg viewBox="-10 -34 420 244" role="img" aria-label="Le banc d’essai">' + (on ? '<circle cx="150" cy="50" r="84" fill="url(#hal-0)"/>' : '') + Array.from(c).map(function (p, i) { if (!p) p = { t: 'objet', quoi: '', r: 0 }; var s = T.svgPiece(p, on ? p.t === 'amp' ? ' allume' : ' vit' : ''); return '<g data-c="' + i + '" transform="translate(' + i % w * 100 + ' ' + (i < w ? 0 : 100) + ')">' + (on ? s.replace(/class="(fil|lueur)"/g, 'class="$1 vif"') : s) + '</g>'; }).join('') + '</svg>';
    return on;
  }
  function choisit(n) {
    choix = n; [].forEach.call(tri.querySelectorAll('.obj'), function (b) { b.classList.toggle('choisie', +b.dataset.n === n); });
    tri.classList.toggle('attend', n >= 0);
  }
  function essaie(n) { var o = l[n], on = banc(o); o.vu = true; T.son(on ? 'allume' : 'pose'); T.message(o.dit, on ? 'oui' : 'dit'); T.dit(o.dit); }
  function range(n, b) {
    var o = l[n], el = $('.boite[data-b="' + b + '"]'); if (!o || o.ou || e.fini) return;
    if (!o.vu) { T.son('non'); var t = 'Essaie-le d’abord entre les deux pinces : touche l’objet.'; T.message(t, 'dit'); T.dit(t); return; }
    if (o.b !== b) { e.fautes++; T.son('non'); secoue(el); T.message(o.dit, 'dit'); T.dit(o.dit); aide(o.b, 1400); return; }
    o.ou = b; choisit(-1); T.son('pose'); obj(n).classList.add('partie'); obj(n).disabled = true;
    el.querySelector('.ranges').innerHTML += svg(o.art); if (!d.banc) { T.message(o.dit, 'oui'); T.dit(o.dit); }
    if (l.every(function (x) { return x.ou; })) T.fini(d.banc ? 400 : 1700);
  }
  function secoue(el) { el.classList.remove('refus'); void el.offsetWidth; el.classList.add('refus'); }
  function aide(b, ms) { var el = $('.boite[data-b="' + b + '"]'); el.classList.add('clin'); setTimeout(function () { el.classList.remove('clin'); }, ms || 3000); }
  function pouce() {
    var n = choix >= 0 ? choix : l.findIndex(function (o) { return !o.ou; }), o = l[n]; if (!o || e.fini) return; e.fautes += 2; choisit(n);
    if (!o.vu) essaie(n); else { T.message(o.dit, 'aide'); T.dit(o.dit); } aide(o.b); T.son('aide');
  }
  function sous(x, y) { var c = document.elementFromPoint(x, y); return c && c.closest('.boite'); }
  function lache() { if (tenu && tenu.f) tenu.f.remove(); tenu = null; }
  tri.addEventListener('pointerdown', function (ev) {
    var b = ev.target.closest('.obj'); if (!b || b.disabled || tenu || !e || e.fini) return; T.audio(); tenu = { n: +b.dataset.n, id: ev.pointerId, x: ev.clientX, y: ev.clientY, f: null };
  });
  tri.addEventListener('touchstart', function (ev) { if (ev.cancelable && ev.target.closest('.obj')) ev.preventDefault(); }, { passive: false });
  addEventListener('pointermove', function (ev) {
    if (!tenu || ev.pointerId !== tenu.id) return;
    if (!tenu.f) { if (Math.hypot(ev.clientX - tenu.x, ev.clientY - tenu.y) < 10) return; var b = obj(tenu.n), r = b.getBoundingClientRect(); tenu.f = document.createElement('div'); tenu.f.className = d.banc ? 'vole sombre' : 'vole'; tenu.f.innerHTML = b.querySelector('svg').outerHTML; tenu.f.style.width = tenu.f.style.height = Math.min(r.width, r.height, 130) + 'px'; document.body.appendChild(tenu.f); choisit(tenu.n); }
    tenu.f.style.left = ev.clientX + 'px'; tenu.f.style.top = ev.clientY + 'px';
    var s = sous(ev.clientX, ev.clientY); [].forEach.call(tri.querySelectorAll('.boite'), function (x) { x.classList.toggle('dessous', x === s); });
  }, { passive: true });
  addEventListener('pointerup', function (ev) {
    if (!tenu || ev.pointerId !== tenu.id) return; var t = tenu, s = sous(ev.clientX, ev.clientY), c = document.elementFromPoint(ev.clientX, ev.clientY); lache(); [].forEach.call(tri.querySelectorAll('.dessous'), function (x) { x.classList.remove('dessous'); });
    if (!e || e.fini) return;
    if (t.f) { if (s) range(t.n, s.dataset.b); else if (d.banc && c && c.closest('#banc')) essaie(t.n); } else pris(t.n);
  }, { passive: true });
  addEventListener('pointercancel', lache, { passive: true });
  function pris(n) { choisit(n); if (d.banc) essaie(n); else { T.son('tic'); T.dit(l[n].nom); } }
  tri.addEventListener('click', function (ev) {
    var b = ev.target.closest('.boite'), o = ev.target.closest('.obj'); if (!e || e.fini) return; T.audio();
    if (b) { if (choix >= 0) range(choix, b.dataset.b); else { secoue(b); T.dit(b.querySelector('b').textContent); } } else if (o && !ev.detail && !o.disabled) pris(+o.dataset.n);   // au clavier
  });
  return { ouvre: ouvre, pouce: pouce, lache: lache };
};
