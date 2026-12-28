// Le cahier de belle écriture : choisir sa langue, écrire de vrais mots, une phrase, puis la calligraphie, l'histoire d'une lettre, et ses pages gardées.
// Tout ce qui regarde le tracé est dans ../ecriture/ (Ecriture.demande) ; ici, seulement le cahier.
(function () {
  'use strict';
  var B = window.Belle, E = window.Ecriture, $ = function (id) { return document.getElementById(id); }, CLE = 'cahier-ecriture-belle';
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var etat = { langue: 'fr', son: true, lettre: 'A' }, ecran = 'ecris', dit = [], pret = false;
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && typeof lu === 'object') { if (B.FEUILLES[lu.langue]) etat.langue = lu.langue; etat.son = lu.son !== false; if (/^[A-Z]$/.test(lu.lettre)) etat.lettre = lu.lettre; } } catch (e) { /* une sauvegarde illisible : on repart */ }
  function garde() { try { if (window.Joueurs && Joueurs.possible) Joueurs.ecrire(CLE, etat); else localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { /* sans mémoire, on écrit quand même */ } }
  function niveau() { try { return window.Joueurs && Joueurs.actif() ? Joueurs.difficulte() : null; } catch (e) { return null; } }
  function petit() { var n = niveau(); return n !== null && n < 6; }
  function long() { var n = niveau(); return n === null || n >= 7.5 ? 1 : 0; }      // deux longueurs de texte
  function ech(t) { return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); }
  function image(x) { if (!x) return ''; try { return x.indexOf('a:') === 0 ? window.Anglais.dessin(x.slice(2)) : window.Images.image(x); } catch (e) { return ''; } }
  function audio(l, id) { return !id || l === 'fr' || l === 'es' ? '' : '../jeu-langues/audio/' + (/^v-/.test(id) ? 'lod' : l) + '/' + id + '.mp3'; }
  function dis(l) { dit = l; E.dis(l); }
  function styleDe(l) { return l === 'de' || l === 'en' ? 'script' : 'lie'; }

  // ---------- une page écrite, redessinée ----------
  function cadre(p) {      // ce que la page occupe, dans le repère des lettres
    var x0 = 1e9, x1 = -1e9, y0 = 1e9, y1 = -1e9; p.tr.forEach(function (t) { for (var i = 0; i < t.length; i += 3) { x0 = Math.min(x0, t[i]); x1 = Math.max(x1, t[i]); y0 = Math.min(y0, t[i + 1]); y1 = Math.max(y1, t[i + 1]); } });
    if (p.c0) return { x0: p.c0[1], y0: p.c0[2], x1: p.c0[1] + p.c0[3], y1: p.c0[2] + p.c0[3] }; if (p.s === 'zh') return { x0: 0, y0: 0, x1: Math.max(1024, (p.n || 1) * 1080 - 56), y1: 1024 };
    return { x0: Math.min(-30, x0 - 40), x1: x1 + 40, y0: Math.min(-230, y0 - 40), y1: Math.max(90, y1 + 40) };
  }
  function ligne(c, x0, y0, x1, y1, coul, ep) { c.strokeStyle = coul; c.lineWidth = ep; c.beginPath(); c.moveTo(x0, y0); c.lineTo(x1, y1); c.stroke(); }
  // dessine la page dans son canevas ; jusqu : combien de points montrer (pour revoir la main écrire)
  function peint(toile, p, jusqu) {
    var w = toile.clientWidth, h = toile.clientHeight, r = Math.min(2.5, window.devicePixelRatio || 1), c = toile.getContext('2d'), b = cadre(p), k, ox, oy, i, y; if (!w || !h) return 0;
    if (toile.width !== Math.round(w * r) || toile.height !== Math.round(h * r)) { toile.width = Math.round(w * r); toile.height = Math.round(h * r); } c.setTransform(r, 0, 0, r, 0, 0); c.clearRect(0, 0, w, h);
    k = Math.min(w / (b.x1 - b.x0), h / (b.y1 - b.y0), p.s === 'zh' || p.c0 ? 9 : 0.9); ox = (w - (b.x1 - b.x0) * k) / 2 - b.x0 * k; oy = (h - (b.y1 - b.y0) * k) / 2 - b.y0 * k;
    if (p.s === 'zh') for (i = 0; i < (p.n || 1); i++) { var a = ox + i * 1080 * k, z = 1024 * k; c.setLineDash([4, 4]); ligne(c, a + z / 2, oy, a + z / 2, oy + z, '#eab3a2', 1); ligne(c, a, oy + z / 2, a + z, oy + z / 2, '#eab3a2', 1); c.setLineDash([]); c.strokeStyle = '#cf5a43'; c.lineWidth = 1.5; c.strokeRect(a + 1, oy + 1, z - 2, z - 2); }
    else if (!p.c0) for (i = 0; i < (p.n || 1); i++) { y = oy + 620 * i * k; ligne(c, 0, y - 100 * k, w, y - 100 * k, '#cfd6f6', 1); ligne(c, 0, y, w, y, '#7f8ce0', 1.5); }
    var reste = jusqu === undefined ? 1e9 : jusqu, tot = 0; p.tr.forEach(function (t) { var n = t.length / 3; tot += n; if (reste <= 0) return; window.Encre.trait(c, reste >= n ? t : t.slice(0, 3 * Math.max(1, Math.floor(reste))), { plume: p.p, couleur: p.c, gros: Math.max(1.6, (p.ep || 9.5) * k), k: k, ox: ox, oy: oy }); reste -= n; });
    return tot;
  }
  function decor(p) { return p.c0 && B.CADRES[p.c0[0]] ? '<svg viewBox="0 0 400 400" aria-hidden="true">' + B.CADRES[p.c0[0]].svg + '</svg>' : ''; }
  function toiles(lieu, l) { [].forEach.call(lieu.querySelectorAll('canvas[data-p]'), function (t) { peint(t, l[+t.dataset.p]); }); }
  function derniere(m, langue, genre) { var l = E.pages().filter(function (p) { return p.m === m && p.l === langue && (p.g || '') === (genre || ''); }); return l[l.length - 1] || null; }

  // ---------- écrire ----------
  function ecrit(o, apres) {
    dis([]); E.demande(o).then(function (r) {
      if (!r.passe && !o.libre && window.Joueurs && Joueurs.difficulte && Joueurs.difficulte()) Joueurs.resultat(r.bien && r.essais <= 1);
      montre(ecran, true); if (apres) apres(r);
    });
  }
  function carte(x, cle, genre, langue, extra) {
    var p = derniere(x[0], langue, genre), im = image(x[2]);
    return '<button type="button" class="carte' + (p ? ' faite' : '') + '" data-k="' + cle + '" aria-label="Écrire : ' + ech(x[0]) + (x[1] ? ', ' + ech(x[1]) : '') + '">' + (im ? '<span class="im">' + im + '</span>' : '')
      + '<span class="ecrit" lang="' + langue + '">' + (p ? '<canvas data-m="' + cle + '" aria-hidden="true"></canvas>' : langue === 'zh' ? '<b class="han">' + x[0] + '</b>' : E.modele(x[0], extra || styleDe(langue))) + '</span><small>' + (langue === 'fr' || !x[1] ? '' : ech(x[1])) + '</small>' + (p ? '<i class="et" aria-hidden="true">' + '★'.repeat(p.e || 1) + '</i>' : '') + '</button>';
  }
  function cartes(lieu, donne) { [].forEach.call(lieu.querySelectorAll('canvas[data-m]'), function (t) { var p = donne(t.dataset.m); if (p) peint(t, p); }); }

  function lesFeuilles() {
    var l = etat.langue, F = B.FEUILLES[l]; $('langues').innerHTML = B.LANGUES.map(function (x) { return '<button type="button" lang="' + x[0] + '" data-l="' + x[0] + '" aria-pressed="' + (x[0] === l) + '">' + x[1] + '</button>'; }).join('');
    var on = $('langues').querySelector('[aria-pressed="true"]'), z = $('langues'); if (on) z.scrollLeft = on.offsetLeft - (z.clientWidth - on.offsetWidth) / 2;
    var muet = l !== 'lb' && !E.saitDire(l) && (l === 'es' || l === 'fr'); $('sansVoix').hidden = !muet; $('sansVoix').textContent = muet ? 'Cet appareil n’a pas de voix ' + (l === 'es' ? 'espagnole' : 'française') + ' : on écrit sans l’entendre.' : '';
    $('feuilles').innerHTML = F.map(function (f, i) { var n = f.mots.filter(function (x) { return derniere(x[0], l); }).length; return '<div class="feuille"><h2>' + f.nom + (n ? ' <em>' + n + ' sur ' + f.mots.length + '</em>' : '') + '</h2><div class="rangee">' + f.mots.map(function (x, j) { return carte(x, i + '.' + j, '', l); }).join('') + '</div></div>'; }).join('');
    cartes($('feuilles'), function (k) { return derniere(mot(k)[0], l); });
    var suite = [].filter.call($('feuilles').querySelectorAll('.carte'), function (c) { return !c.classList.contains('faite'); })[0]; if (suite) suite.classList.add('ici');
  }
  function mot(k) { k = k.split('.'); return B.FEUILLES[etat.langue][+k[0]].mots[+k[1]]; }
  $('langues').addEventListener('click', function (e) { var b = e.target.closest('[data-l]'); if (!b) return; etat.langue = b.dataset.l; garde(); lesFeuilles(); dis([['Choisis un mot, et écris-le.', 'fr']]); });
  $('feuilles').addEventListener('click', function (e) {
    var b = e.target.closest('[data-k]'), x, l = etat.langue; if (!b) return; x = mot(b.dataset.k);
    ecrit({ mot: x[0], langue: l, sens: l === 'zh' ? x[1] : l === 'fr' ? '' : x[1], image: image(x[2]), audio: audio(l, x[3]) }, function (r) { if (r.passe) return; var s = $('feuilles').querySelector('.ici'); if (s) s.scrollIntoView({ block: 'nearest', inline: 'center', behavior: CALME ? 'auto' : 'smooth' }); });
  });

  // ---------- les huit gestes de 永, et le secret des outils ----------
  var geste = 0;
  function lesHuit() {
    var z = $('huit'), D = B.HUIT; $('secrets').innerHTML = B.SECRETS.map(function (s, i) { return '<div class="feuille secret"><h2>' + s.nom + '</h2><svg viewBox="0 0 330 126" aria-hidden="true">' + s.svg + '</svg><p>' + s.dit[long()] + '</p><p class="vrai"><b>En vrai</b> ' + s.essai[long()] + '</p><button type="button" class="gros clair" data-secret="' + i + '">Écouter</button></div>'; }).join('');
    E.charge('zh', D.mot).then(function () {
      var h = window.HANZI[D.mot]; z.hidden = false; z.innerHTML = '<h2>Les huit gestes de <span lang="zh">' + D.mot + '</span></h2><p class="geste">' + D.dit[long()] + '</p><div class="grille8"><svg id="grand8" viewBox="0 0 1024 1024" role="img" aria-label="Le caractère ' + D.mot + '"><path class="croix8" d="M4 4H1020V1020H4ZM4 512H1020M512 4V1020M4 4L1020 1020M1020 4L4 1020"/><g transform="translate(0 900) scale(1 -1)">' + h.strokes.map(function (d) { return '<path class="trait8" d="' + d + '"/>'; }).join('') + '</g><g id="vif8"></g></svg><div id="les8" role="group" aria-label="Les huit gestes">'
        + D.gestes.map(function (g, i) { return '<button type="button" data-geste="' + i + '"><b lang="zh">' + g.han + '</b><span>' + g.nom + '</span></button>'; }).join('') + '</div><p id="dit8" role="status"></p></div><div class="boutons"><button type="button" class="gros" id="ecris8">J’écris <span lang="zh">' + D.mot + '</span></button><button type="button" class="gros clair" id="ecoute8">Écouter</button></div>'; choisit(geste, true);
    }).catch(function () { z.hidden = true; });
  }
  function choisit(i, muet) {
    var g = B.HUIT.gestes[i], h = window.HANZI[B.HUIT.mot], m = h.medians[g.t].slice(g.de, g.a + 1), w = g.nom === 'la glissade à droite' ? 260 : 190; geste = i; if (g.de) { var a = m[0], b = m[1], l = Math.hypot(b[0] - a[0], b[1] - a[1]) || 1; m[0] = [a[0] + (b[0] - a[0]) / l * 8, a[1] + (b[1] - a[1]) / l * 8]; }
    [].forEach.call($('les8').children, function (b, j) { b.setAttribute('aria-pressed', String(j === i)); });
    $('vif8').innerHTML = '<clipPath id="clip8"><path transform="translate(0 900) scale(1 -1)" d="' + h.strokes[g.t] + '"/></clipPath><g clip-path="url(#clip8)"><path class="encre8" pathLength="1" stroke-width="' + w + '" d="M' + m.map(function (p) { return p[0] + ' ' + (900 - p[1]); }).join('L') + '"/></g>';
    $('dit8').innerHTML = '<b>' + g.nom.charAt(0).toUpperCase() + g.nom.slice(1) + '</b> <span lang="zh-Latn">' + g.han + ' ' + g.pinyin + '</span><br>' + g.dit[long()]; if (!muet) dis([[g.han, 'zh'], [g.nom + '. ' + g.dit[long()], 'fr']]);
  }
  $('huit').addEventListener('click', function (e) { var b = e.target.closest('button'); if (!b) return; if (b.dataset.geste) choisit(+b.dataset.geste); else if (b.id === 'ecoute8') dis([[B.HUIT.mot, 'zh'], [B.HUIT.dit[long()], 'fr']]); else if (b.id === 'ecris8') ecrit({ mot: B.HUIT.mot, langue: 'zh', sens: B.HUIT.sens, plume: 'pinceau', couleur: '#1c1a1a', libre: true, genre: 'huit' }); });
  $('secrets').addEventListener('click', function (e) { var b = e.target.closest('[data-secret]'); if (!b) return; var s = B.SECRETS[+b.dataset.secret]; dis([[s.dit[long()], 'fr'], ['En vrai. ' + s.essai[long()], 'fr']]); });

  // ---------- la calligraphie ----------
  function lesPlumes() {
    $('listePlumes').innerHTML = B.PLUMES.map(function (p, i) { return '<div class="feuille"><h2>' + p.nom + '</h2><p class="geste">' + p.geste[long()] + '</p><div class="rangee">' + p.mots.map(function (m, j) { return carte([m, B.SENS[m] || ''], i + '.' + j, p.id, p.langue || 'fr', p.style); }).join('') + '</div></div>'; }).join('');
    function de(k) { k = k.split('.'); var p = B.PLUMES[+k[0]]; return derniere(p.mots[+k[1]], p.langue || 'fr', p.id); } cartes($('listePlumes'), de);
    lesHuit();
    $('lettrineDit').textContent = ['Choisis ta lettre et son cadre.', 'Dans les livres d’autrefois, la première lettre d’une page était grande et décorée. Choisis ta lettre, puis son cadre.'][long()];
    $('alphabet').innerHTML = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.split('').map(function (c) { return '<button type="button" data-c="' + c + '" aria-pressed="' + (c === etat.lettre) + '">' + c + '</button>'; }).join('');
    $('cadres').innerHTML = Object.keys(B.CADRES).map(function (k) { var p = derniere(etat.lettre, 'fr', 'lettrine-' + k); return '<button type="button" class="carte lettrine' + (p ? ' faite' : '') + '" data-k="' + k + '" aria-label="' + B.CADRES[k].nom + ', lettre ' + etat.lettre + '"><svg viewBox="0 0 400 400" aria-hidden="true">' + B.CADRES[k].svg + (p ? '' : '<g class="pale" transform="translate(200 200)">' + grande(etat.lettre) + '</g>') + '</svg>' + (p ? '<canvas data-m="' + k + '" aria-hidden="true"></canvas>' : '') + '<small>' + B.CADRES[k].nom + '</small></button>'; }).join('');
    cartes($('cadres'), function (k) { return derniere(etat.lettre, 'fr', 'lettrine-' + k); });
  }
  function grande(c) { var m = window.LettresEcrites.pose(c, 'lie'), k = Math.min(200 / (m.bas - m.haut), 210 / m.l); return m.traits.map(function (t) { return '<path d="M' + t.pts.map(function (p) { return ((p.x - m.l / 2) * k).toFixed(1) + ' ' + ((p.y - (m.haut + m.bas) / 2) * k).toFixed(1); }).join('L') + '"/>'; }).join(''); }
  $('listePlumes').addEventListener('click', function (e) {
    var b = e.target.closest('[data-k]'); if (!b) return; var k = b.dataset.k.split('.'), p = B.PLUMES[+k[0]], m = p.mots[+k[1]];
    ecrit({ mot: m, langue: p.langue || 'fr', sens: p.langue ? B.SENS[m] : p.geste[0], plume: p.plume, style: p.style, couleur: p.couleur, libre: true, genre: p.id });
  });
  $('alphabet').addEventListener('click', function (e) { var b = e.target.closest('[data-c]'); if (!b) return; etat.lettre = b.dataset.c; garde(); var y = $('alphabet').scrollLeft; lesPlumes(); $('alphabet').scrollLeft = y; dis([[etat.lettre, 'fr']]); });
  $('cadres').addEventListener('click', function (e) { var b = e.target.closest('[data-k]'); if (!b) return; ecrit({ mot: etat.lettre, langue: 'fr', sens: 'Ma lettrine', plume: 'pointue', style: 'lie', couleur: '#c0392b', libre: true, genre: 'lettrine-' + b.dataset.k, decor: { id: b.dataset.k, svg: B.CADRES[b.dataset.k].svg } }); });

  // ---------- les histoires de lettres ----------
  function lettre(c) { if (c !== 'ſ') return E.modele(c, 'script'); return '<svg viewBox="-20 -230 110 250" role="img" aria-label="s long"><path class="lg" d="M-20 0H90M-20 -100H90"/><path d="M72 -186 C60 -212 26 -208 26 -170 L26 0"/></svg>'; }
  function lesHistoires() {
    $('histoires').innerHTML = B.HISTOIRES.map(function (h, i) {
      return '<div class="feuille histoire"><h2>' + h.nom + '</h2><div class="collage">' + h.de.map(lettre).join('<b>+</b>') + '<b>→</b><span class="ne">' + lettre(h.en) + '</span></div><p>' + h.dit[long()] + '</p><div class="boutons"><button type="button" class="gros clair" data-dit="' + i + '">Écouter</button><button type="button" class="gros" data-h="' + i + '">J’écris <span lang="' + h.langue + '">' + ech(h.mot) + '</span></button></div></div>';
    }).join('');
  }
  $('histoires').addEventListener('click', function (e) { var a = e.target.closest('[data-dit]'), b = e.target.closest('[data-h]'), h; if (a) dis([[B.HISTOIRES[+a.dataset.dit].dit[long()], 'fr']]); if (b) { h = B.HISTOIRES[+b.dataset.h]; ecrit({ mot: h.mot, langue: h.langue, sens: h.sens }); } });

  // ---------- mes belles pages : d'aujourd'hui à hier, et la première fois à côté de la dernière ----------
  function cejour(d) { var a = new Date(), h = new Date(a.getTime() - 864e5), f = function (x) { return x.getFullYear() + '-' + ('0' + (x.getMonth() + 1)).slice(-2) + '-' + ('0' + x.getDate()).slice(-2); }; if (d === f(a)) return 'Aujourd’hui'; if (d === f(h)) return 'Hier'; var p = String(d).split('-'); return 'Le ' + (+p[2] === 1 ? '1er' : +p[2]) + ' ' + ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'][+p[1] - 1] + (+p[0] === a.getFullYear() ? '' : ' ' + p[0]); }
  // mes lettres : celles qui tiennent, et celle qui demande encore un peu d'attention ; un petit exercice, si l'on veut
  var REVIENT = { ouvert: 'ferme bien son rond', maigre: 'ouvre bien sa boucle', ligne: 'pose-le sur la ligne', haut: 'monte plus haut', bas: 'arrête-toi à la petite ligne', jambe: 'descends plus bas', pente: 'penche-le comme les autres', loin: 'plus près de son voisin', serre: 'laisse-lui un petit espace', taille: 'fais-le de la taille des autres', liaison: 'relie-le à son voisin', accent: 'son accent, juste au-dessus', barre: 'sa barre, en travers', sens: 'regarde dans quel sens il tourne', ordre: 'regarde par où il commence' };
  function bilanLettres() {      // { tient: [lettres], revient: [[lettre, code]] } : trois fois bien de suite, ou deux fois la même chose sur les six dernières
    var m = E.lettres(), t = [], r = []; Object.keys(m).forEach(function (ch) { var a = Array.isArray(m[ch]) && Array.isArray(m[ch][1]) ? m[ch][1] : [], f = a.slice(-3), n = {}, c = ''; a.slice(-6).forEach(function (x) { if (REVIENT[x]) { n[x] = (n[x] || 0) + 1; if (n[x] > 1 && n[x] > (n[c] || 1)) c = x; } }); if (a.length > 2 && f.every(function (x) { return !x; })) t.push([ch, m[ch][0]]); else if (c) r.push([ch, c, n[c]]); });
    return { tient: t.sort(function (a, b) { return b[1] - a[1]; }).map(function (x) { return x[0]; }), revient: r.sort(function (a, b) { return b[2] - a[2]; }).slice(0, 2) };
  }
  function mesLettres() {
    var b = bilanLettres(), z = $('mesLettres'); z.hidden = !b.tient.length && !b.revient.length; if (z.hidden) { z.innerHTML = ''; return; }
    z.innerHTML = '<h2>Mes progrès</h2>' + (b.tient.length ? '<p class="geste">Ces lettres tiennent bien.</p><div class="tiennent">' + b.tient.slice(0, 14).map(function (c) { return '<span>' + E.modele(c, window.LettresEcrites.sait(c, 'lie') ? 'lie' : 'script') + '<svg class="coche" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 13l5 5L20 6"/></svg></span>'; }).join('') + '</div>' : '')
      + b.revient.map(function (x) { return '<div class="revient"><span>' + E.modele(x[0], 'lie') + '</span><p>Ton <b>' + ech(x[0]) + '</b> : ' + REVIENT[x[1]] + '.</p><button type="button" class="gros clair" data-trois="' + ech(x[0]) + '">En écrire trois</button></div>'; }).join('');
  }
  $('mesLettres').addEventListener('click', function (e) { var b = e.target.closest('[data-trois]'); if (!b) return; var c = b.dataset.trois; dis([]); E.demande({ mot: c + c + c, langue: 'fr', sens: 'Trois, rien que pour s’entrainer.', exercice: true, petit: petit() || undefined }).then(function () { montre('pages', true); }); });
  var groupes = [], vu = -1, toutes = [];
  function lesPages() {
    mesLettres();
    toutes = E.pages(); var par = {}; groupes = []; toutes.forEach(function (p, i) { var k = p.l + '|' + (p.g || '') + '|' + p.m; if (!par[k]) { par[k] = { i: [] }; groupes.push(par[k]); } par[k].i.push(i); });
    groupes.sort(function (a, b) { return b.i[b.i.length - 1] - a.i[a.i.length - 1]; });
    var l = {}, m = E.mots(), n = Object.keys(m).length; toutes.forEach(function (p) { l[p.l] = 1; }); var nl = Object.keys(l).length;
    $('bilan').textContent = !toutes.length ? 'Ton cahier est tout neuf. Écris un mot : il viendra se ranger ici.' : [n + (n > 1 ? ' mots bien écrits' : ' mot bien écrit'), nl > 1 ? 'en ' + nl + ' langues' : ''].filter(Boolean).join(', ') + '. Touche une page pour revoir ta main écrire.';
    var jour = '', h = ''; groupes.forEach(function (g, gi) {
      var p = toutes[g.i[g.i.length - 1]]; if (p.d !== jour) { h += (jour ? '</div>' : '') + '<h2>' + cejour(p.d) + '</h2><div class="rangee large">'; jour = p.d; }
      h += '<button type="button" class="page' + (p.c0 ? ' carre' : '') + '" data-g="' + gi + '" aria-label="Revoir : ' + ech(p.m) + '"><span class="toile">' + decor(p) + '<canvas data-p="' + g.i[g.i.length - 1] + '" aria-hidden="true"></canvas></span>' + (g.i.length > 1 ? '<small>Et la première fois…</small>' : '<small lang="' + p.l + '">' + ech(p.m) + '</small>') + '</button>';
    }); $('mur').innerHTML = h + (jour ? '</div>' : ''); toiles($('mur'), toutes);
  }
  $('mur').addEventListener('click', function (e) { var b = e.target.closest('[data-g]'); if (b) ouvre(+b.dataset.g); });
  var film = 0, sur = 0;
  function ouvre(gi) {
    vu = gi; var l = groupes[gi].i.map(function (i) { return toutes[i]; }), p = l[l.length - 1]; $('vueTitre').textContent = p.m; $('vueTitre').lang = p.l; $('oter').textContent = 'Enlever'; sur = 0;
    $('vueToiles').innerHTML = l.map(function (q, i) { return '<figure><span class="toile' + (q.c0 ? ' carre' : '') + '">' + decor(q) + '<canvas data-q="' + i + '"></canvas></span><figcaption>' + (l.length > 1 && !i ? 'La première fois. ' : '') + cejour(q.d) + '</figcaption></figure>'; }).join('');
    $('refaire').hidden = !!p.g; $('vue').hidden = false; document.body.classList.add('fige'); rejoue(); $('revoir').focus({ preventScroll: true }); E.dis([[p.m, p.l]]);
  }
  function rejoue() {
    cancelAnimationFrame(film); var l = groupes[vu].i.map(function (i) { return toutes[i]; }), t = [].slice.call($('vueToiles').querySelectorAll('canvas')), n = t.map(function (c, i) { return peint(c, l[i]); }), t0 = 0; if (CALME) return;
    film = requestAnimationFrame(function pas(h) { t0 = t0 || h; var f = (h - t0) / 2600; t.forEach(function (c, i) { peint(c, l[i], f >= 1 ? undefined : f * n[i]); }); if (f < 1 && !$('vue').hidden) film = requestAnimationFrame(pas); });
  }
  function ferme() { cancelAnimationFrame(film); $('vue').hidden = true; document.body.classList.remove('fige'); E.tais(); var b = $('mur').querySelector('[data-g="' + vu + '"]'); if (b) b.focus({ preventScroll: true }); }
  $('revoir').addEventListener('click', rejoue); $('fermer').addEventListener('click', ferme); $('vue').addEventListener('click', function (e) { if (e.target === $('vue')) ferme(); }); document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !$('vue').hidden) ferme(); });
  $('refaire').addEventListener('click', function () { var g = groupes[vu], p = toutes[g.i[g.i.length - 1]], x = null; Object.keys(B.FEUILLES).forEach(function (l) { if (l === p.l) B.FEUILLES[l].forEach(function (f) { f.mots.forEach(function (m) { if (m[0] === p.m) x = m; }); }); }); ferme(); ecrit({ mot: p.m, langue: p.l, sens: x ? x[1] : '', image: x ? image(x[2]) : '', audio: x ? audio(p.l, x[3]) : '' }); });
  $('oter').addEventListener('click', function () { if (!sur) { sur = 1; $('oter').textContent = 'Oui, l’enlever'; return; } var i = groupes[vu].i.map(function (n) { return toutes[n]; }); E.ote(i); ferme(); lesPages(); });

  // ---------- passer d'une partie à l'autre ----------
  var DITS = { ecris: ['Choisis un mot, et écris-le.', 'Choisis ta langue, touche un mot, et écris-le de ta plus belle main.'], plumes: ['Prends une plume, et essaie !', 'Une plume large, une plume pointue, un pinceau : chacun change la forme des traits. Essaie !'], histoires: ['Touche « Écouter » : chaque lettre a une histoire.', 'Certaines lettres ont une drôle d’histoire. Écoute-la, puis écris la lettre.'], pages: ['Voici tes belles pages.', 'Voici tes belles pages. Les plus récentes sont en haut.'] };
  function montre(o, muet) {
    ecran = o; document.body.dataset.ecran = o; ['ecris', 'plumes', 'histoires', 'pages'].forEach(function (x) { $(x).hidden = x !== o; }); [].forEach.call($('onglets').children, function (b) { b.setAttribute('aria-pressed', String(b.dataset.o === o)); });
    if (!pret) return; ({ ecris: lesFeuilles, plumes: lesPlumes, histoires: lesHistoires, pages: lesPages })[o](); if (muet) return; window.scrollTo(0, 0); dis([[o === 'pages' && !E.pages().length ? $('bilan').textContent : DITS[o][long()], 'fr']]);
  }
  $('onglets').addEventListener('click', function (e) { var b = e.target.closest('[data-o]'); if (b) montre(b.dataset.o); });
  $('reecouter').addEventListener('click', function () { dis(dit.length ? dit : [[DITS[ecran][long()], 'fr']]); });
  function majSon() { $('son').setAttribute('aria-pressed', String(!etat.son)); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); $('reecouter').hidden = !etat.son; }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (!etat.son) E.tais(); });
  window.addEventListener('pagehide', E.tais); document.addEventListener('visibilitychange', function () { if (document.hidden) E.tais(); });
  var att = 0, large = innerWidth; window.addEventListener('resize', function () { if (innerWidth === large) return; large = innerWidth; clearTimeout(att); att = setTimeout(function () { if (!E.ouverte()) montre(ecran, true); if (!$('vue').hidden) rejoue(); }, 200); });
  window.CahierBelle = { etat: function () { return etat; }, montre: montre };
  majSon(); montre('ecris'); E.charge('fr').then(function () { pret = true; montre(ecran); }).catch(function () { $('feuilles').innerHTML = '<p class="geste">Le cahier n’a pas pu s’ouvrir. Recharge la page.</p>'; });
})();
