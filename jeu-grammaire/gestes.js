// Le cirque des mots : les quatre gestes à l'écran (ranger, étiqueter, tourner les roues, remettre en ordre). Les questions viennent de formes.js ; jeu.js donne la bulle, les sons et le compte des étoiles.
// Tout se fait au choix : toucher une carte puis sa place, ou la faire glisser avec le doigt. Une erreur ne ferme rien : elle est expliquée, et la carte revient.
//   Gestes(zone, q, o)   o : { h, G, T, son, dire(texte), faute(explication), bien(), fini(element) }      dire : ne parle que si l'enfant ne lit pas encore
(function () {
  'use strict';
  var Gestes = window.Gestes = function (zone, q, o) {
    var h = o.h, G = o.G, T = o.T, main = null, clos = false, choisie = -1, glisse = false;
    function $(s) { return zone.querySelector(s); }
    function tous(s) { return Array.prototype.slice.call(zone.querySelectorAll(s)); }
    function dessin(im) { return im ? '<span class="medaillon">' + G.img(im.img, im.n) + '</span>' : ''; }
    function riche(s) { return h(s).replace(/\*([^*]+)\*/g, '<mark>$1</mark>'); }
    function secouer(el) { if (!el) return; el.classList.remove('non'); void el.offsetWidth; el.classList.add('non'); }
    function rater(el, aide) { o.son.oups(); secouer(el); o.faute(aide); }

    /* ───────────── faire glisser ───────────── */
    // prise : ce qu'on attrape ; cible : où l'on peut lâcher ; poser(prise, cible)
    function glisser(prise, cible, prendre, poser) {
      var g = null;
      function finir() { if (!g) return; if (g.ombre) g.ombre.remove(); if (g.sur) g.sur.classList.remove('survol'); g.el.classList.remove('partie'); window.removeEventListener('pointermove', bouge); window.removeEventListener('pointerup', lache); window.removeEventListener('pointercancel', finir); g = null; }
      function sous(e) { var t = document.elementFromPoint(e.clientX, e.clientY); t = t && t.closest(cible); return t && zone.contains(t) ? t : null; }
      function bouge(e) {
        if (!g || e.pointerId !== g.id) return;
        if (!g.ombre) {
          if (Math.abs(e.clientX - g.x) + Math.abs(e.clientY - g.y) < 9) return;
          var b = g.el.getBoundingClientRect(); g.dx = g.x - b.left; g.dy = g.y - b.top; g.ombre = g.el.cloneNode(true); g.ombre.className += ' ombre'; g.ombre.removeAttribute('data-c'); g.ombre.removeAttribute('data-e'); g.ombre.style.width = b.width + 'px'; g.ombre.style.height = b.height + 'px'; zone.appendChild(g.ombre); g.el.classList.add('partie'); prendre(g.el);
        }
        g.ombre.style.left = e.clientX - g.dx + 'px'; g.ombre.style.top = e.clientY - g.dy + 'px';
        var s = sous(e); if (s !== g.sur) { if (g.sur) g.sur.classList.remove('survol'); if (s) s.classList.add('survol'); g.sur = s; }
      }
      function lache(e) {
        if (!g || e.pointerId !== g.id) return;
        var el = g.el, s = g.ombre && sous(e), vrai = !!g.ombre; finir();
        if (vrai) { glisse = true; setTimeout(function () { glisse = false; }, 60); if (s) poser(el, s); }
      }
      zone.onpointerdown = function (e) {
        var el = e.target.closest(prise); if (!el || clos || g || !o.pret()) return;
        g = { el: el, id: e.pointerId, x: e.clientX, y: e.clientY }; window.addEventListener('pointermove', bouge); window.addEventListener('pointerup', lache); window.addEventListener('pointercancel', finir);
      };
      Gestes.lacher = finir;
    }
    function toucher(f) { zone.onclick = function (e) { var b = e.target.closest('button'); if (!b || clos || glisse || !o.pret()) return; f(b); }; }
    function gagner(el) { clos = true; zone.firstElementChild.classList.add('fait'); o.fini(el); }

    /* ───────────── ranger ───────────── */
    function ranger() {
      var n = q.cartes.length, reste = n, scene = q.scene, images = !!q.cartes[0].img, phrases = o.fiche.phrases;
      zone.innerHTML = '<div class="geste ranger b' + q.boites.length + (images ? ' en-images' : '') + (phrases ? ' en-phrases' : '') + (scene ? ' en-scene' : '') + ' c' + n + '">' +
        '<div class="pile">' + q.cartes.map(function (c, i) { return '<button type="button" class="carte" data-c="' + i + '"' + (c.t ? '' : ' aria-label="' + h(c.nom) + '"') + '>' + (c.img ? G.img(c.img, c.n) : '') + (c.t ? '<span>' + riche(c.t) + '</span>' : '') + '</button>'; }).join('') + '</div>' +
        '<div class="boites">' + (scene ? G.scene() : '') + q.boites.map(function (b, i) {
          return '<button type="button" class="boite m' + i + (b.zone ? ' z-' + b.zone : '') + '" data-b="' + i + '" aria-label="' + h(b.t) + '">' + (scene ? '' : '<span class="nom">' + (b.malle ? G.malle(b.malle) : b.img ? '<span class="repere">' + G.img(b.img, b.n) + '</span>' : b.signe ? '<i class="signe">' + b.signe + '</i>' : '') + '<b>' + h(b.t) + '</b>' + (b.sous ? '<small>' + h(b.sous) + '</small>' : '') + '</span>') + '<span class="dedans"></span></button>';
        }).join('') + '</div></div>';
      function choisir(i, parle) { choisie = i; tous('.carte').forEach(function (c) { c.classList.toggle('ici', +c.dataset.c === i); }); if (i >= 0) { if (scene) o.consigne(q.cartes[i].dire); if (parle) o.dire(q.cartes[i].dire); } }
      function suivante() { var c = $('.carte:not([hidden])'); if (c) choisir(+c.dataset.c, false); }
      function poser(i, boite) {
        var c = q.cartes[i], el = $('.carte[data-c="' + i + '"]'), b = +boite.dataset.b; if (!c || el.hidden) return;
        if (b !== c.b) { choisir(i); return rater(el, c.aide); }
        el.hidden = true; el.classList.remove('ici', 'non'); var j = document.createElement('span'); j.className = 'jeton'; j.lang = o.anglais ? 'en' : 'fr'; j.innerHTML = c.img ? G.img(c.img, c.n) : riche(c.t); boite.querySelector('.dedans').appendChild(j); boite.classList.remove('recu'); void boite.offsetWidth; boite.classList.add('recu'); ajuster();
        reste--; if (!reste) return gagner(boite);
        o.bien(n - reste); suivante(); if (choisie >= 0) o.dire(q.cartes[choisie].dire);
      }
      toucher(function (b) { if (b.dataset.c !== undefined) { o.son.clic(); choisir(+b.dataset.c, true); } else if (choisie >= 0) poser(choisie, b); });
      glisser('.carte', '.boite', function (el) { choisir(+el.dataset.c, true); }, function (el, b) { poser(+el.dataset.c, b); });
      suivante();
    }

    /* ───────────── étiqueter ───────────── */
    function etiqueter() {
      var ms = q.morceaux, reste = q.attendues, seule = q.noms.length === 1, groupes = q.groupes;
      zone.innerHTML = '<div class="geste etiq' + (groupes ? ' par-groupes' : ' par-creux') + (o.fiche.colle ? ' dans-mots' : '') + (q.serre ? ' serre' : '') + (q.gros ? ' gros' : '') + '">' + dessin(q.img) + '<p class="fil">' + ms.map(function (m, i) {
        if (m.creux) return '<button type="button" class="creux' + (m.c ? ' colle' : '') + '" data-s="' + i + '" aria-label="' + T('un trou', 'a gap') + '"></button>';
        if (m.e === undefined) return m.t.split(/ (?![?!:;»])/).map(function (w, k) { return '<span class="texte' + (/^[.,…)”]/.test(w) || !k && m.c ? ' colle' : '') + '"' + (k ? '' : ' data-t="' + i + '"') + '>' + h(w) + '</span>'; }).join('');
        return '<span class="groupe"><button type="button" class="seg" data-s="' + i + '"><span class="mot-seg">' + h(m.t) + '</span><span class="pose"></span></button>' + (m.apres ? '<span class="ponct">' + h(m.apres) + '</span>' : '') + '</span>';
      }).join('') + '</p><div class="etiquettes">' + q.noms.map(function (n, i) { return '<button type="button" class="etiquette e' + i + '" data-e="' + i + '">' + h(n) + '</button>'; }).join('') + (q.guide ? '' : '<span class="reste"></span>') + '</div></div>';
      function majReste() { var r = $('.reste'); if (r) r.textContent = T(reste > 1 ? 'Encore ' + reste : 'Encore un', reste > 1 ? reste + ' left' : 'One left'); }
      function ici(i) { choisie = i; tous('[data-s]').forEach(function (b) { b.classList.toggle('ici', +b.dataset.s === i); }); }
      function prendre(e) { main = e; tous('.etiquette').forEach(function (b) { b.classList.toggle('prise', +b.dataset.e === e); }); }
      function suivant() { if (!q.guide) return ici(-1); for (var i = 0; i < ms.length; i++) if (ms[i].e && !ms[i].ok) return ici(i); }
      function poser(e, i) {
        var m = ms[i], el = $('[data-s="' + i + '"]'), nom = q.noms[e]; if (!m || m.ok) return;
        if (!m.e || m.nom !== nom) { rater(el, m.aide); if (!seule) prendre(null); if (!q.guide) ici(-1); return; }
        m.ok = true; reste--; el.classList.add('pose-faite', 'e' + e);
        if (m.creux) { var s = document.createElement('span'); s.lang = o.anglais ? 'en' : 'fr'; s.className = 'ecrit e' + e + (q.serre || /^[.,”);]$/.test(nom) || nom === ':' && o.anglais ? ' colle' : '') + (/^[“(]$|’$/.test(nom) ? ' ouvre' : ''); s.textContent = nom; el.replaceWith(s); el = s;
          if (q.majuscule && ms[i + 1]) for (var k = i + 1; k < ms.length; k++) if (ms[k].t) { var w = $('[data-t="' + k + '"]'); w.textContent = w.textContent.charAt(0).toUpperCase() + w.textContent.slice(1); w.classList.add('grandie'); break; }
        } else { el.querySelector('.pose').textContent = nom; el.disabled = true; if (o.fiche.capitales) { var t = el.querySelector('.mot-seg'); t.textContent = t.textContent.charAt(0).toUpperCase() + t.textContent.slice(1); } }
        majReste(); if (!seule) prendre(null); ajuster();
        if (!reste) { tous('.creux').forEach(function (c) { c.classList.add('fini'); }); return gagner(el); }
        o.bien(q.attendues - reste); suivant();
      }
      toucher(function (b) {
        if (b.dataset.e !== undefined) { var e = +b.dataset.e; o.son.clic(); if (q.noms[e].length > 2) o.dire(q.noms[e]); if (choisie >= 0) poser(e, choisie); else prendre(e); return; }
        if (b.dataset.s === undefined) return; var i = +b.dataset.s; if (ms[i].ok) return;
        if (main !== null) poser(main, i); else { o.son.clic(); ici(i); if (ms[i].t) o.dire(ms[i].t); }
      });
      glisser('.etiquette', '[data-s]', function (el) { prendre(+el.dataset.e); }, function (el, s) { poser(+el.dataset.e, +s.dataset.s); });
      majReste(); suivant(); if (seule) prendre(0);
    }

    /* ───────────── tourner les roues ───────────── */
    function tourner() {
      var rs = [];
      zone.innerHTML = '<div class="geste roues">' + dessin(q.img) + (q.avant ? '<p class="modele">' + h(q.avant) + '</p>' : '') + '<p class="fil">' + q.morceaux.map(function (m) {
        if (!m.o) return m.t.split(/( )/).filter(function (x) { return x.trim(); }).map(function (w) { return '<span class="texte' + (/^[.,]/.test(w) ? ' colle' : '') + (/’$/.test(w) ? ' ouvre' : '') + '">' + h(w) + '</span>'; }).join('');
        rs.push(m); var large = Math.max.apply(null, m.o.map(function (x) { return x.length; }));
        return '<button type="button" class="roue" data-r="' + (rs.length - 1) + '" style="--l:' + large + '"><i></i><b></b><i></i></button>';
      }).join('') + '</p><button type="button" class="verifier"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 13l5 5L20 6" fill="none"/></svg><span>' + T('Vérifier', 'Check') + '</span></button></div>';
      function peindre(k, sens) {
        var m = rs[k], b = $('[data-r="' + k + '"]'), n = m.o.length, l = b.children;
        l[0].textContent = n > 2 ? m.o[(m.ici + n - 1) % n] : ''; l[1].textContent = m.o[m.ici]; l[2].textContent = m.o[(m.ici + 1) % n];
        b.setAttribute('aria-label', m.o[m.ici] + T(' : tourner la roue', ': turn the reel')); b.classList.remove('faux', 'tourne'); if (sens) { void b.offsetWidth; b.classList.add('tourne'); }
      }
      rs.forEach(function (_, k) { peindre(k); });
      toucher(function (b) {
        if (b.dataset.r !== undefined) { var k = +b.dataset.r, m = rs[k]; m.ici = (m.ici + 1) % m.o.length; o.son.clic(); peindre(k, 1); o.dire(m.o[m.ici]); return; }
        if (!b.classList.contains('verifier')) return;
        var faux = rs.filter(function (m, k) { var f = m.ici !== m.bonne; if (f) $('[data-r="' + k + '"]').classList.add('faux'); return f; });
        if (faux.length) return rater(b, faux[0].aide);
        tous('.roue').forEach(function (r) { r.classList.add('juste'); }); gagner(b);
      });
      glisser('.rien', '.rien', function () {}, function () {});
    }

    /* ───────────── remettre en ordre ───────────── */
    function ordonner() {
      var mots = q.mots, place = [];
      zone.innerHTML = '<div class="geste ordre">' + dessin(q.img) + '<div class="rail"></div><div class="pile"></div></div>';
      function dessiner(non) {
        $('.rail').innerHTML = place.map(function (i) { return '<button type="button" class="carte posee" data-c="' + i + '">' + h(mots[i]) + '</button>'; }).join('') + mots.slice(place.length).map(function (_, k) { return '<span class="vide' + (k ? '' : ' ici') + '"></span>'; }).join('');
        $('.pile').innerHTML = mots.map(function (w, i) { return place.indexOf(i) >= 0 ? '' : '<button type="button" class="carte' + (non && non.indexOf(i) >= 0 ? ' non' : '') + '" data-c="' + i + '">' + h(w) + '</button>'; }).join('');
      }
      function debutJuste(juste) { var l = juste.split(' '), n = 0; while (n < place.length && mots[place[n]] === l[n]) n++; return n; }
      function mettre(i) {
        if (place.indexOf(i) >= 0) return; place.push(i); dessiner(); o.son.clic(); o.dire(mots[i]); if (place.length < mots.length) return;
        var n = Math.max.apply(null, q.justes.map(debutJuste)); if (n === mots.length) return gagner($('.rail'));
        var dit = place.map(function (k) { return mots[k]; }).join(' '), der = place.slice(n), aide;
        if (o.fiche.aideOrdre) aide = o.fiche.aideOrdre(place.map(function (k) { return mots[k]; }), n);
        else if (!n && !/^[A-ZÀÉÊ]/.test(mots[place[0]])) aide = T('Une phrase commence par une majuscule. Cherche le mot qui en a une : il va en premier.', 'A sentence starts with a capital letter. Find the word that has one: it goes first.');
        else if (!/[.!?]$/.test(mots[place[place.length - 1]])) aide = T('Le mot suivi du point va à la fin de la phrase.', 'The word with the full stop goes at the end.');
        else aide = T('Lis tout haut : « ' + dit + ' » Cela ne veut rien dire.', 'Read it aloud: “' + dit + '” It does not make sense.') + (n > 1 ? T(' Le début est juste : « ' + place.slice(0, n).map(function (k) { return mots[k]; }).join(' ') + '… »', ' The beginning is right: “' + place.slice(0, n).map(function (k) { return mots[k]; }).join(' ') + '…”') : '');
        place = place.slice(0, n); dessiner(der); rater(null, aide);
      }
      toucher(function (b) { var i = +b.dataset.c, p = place.indexOf(i); if (p < 0) return mettre(i); o.son.clic(); place = place.slice(0, p); dessiner(); });
      glisser('.pile .carte', '.rail', function () {}, function (el) { mettre(+el.dataset.c); });
      dessiner();
    }
    // tout doit tenir dans la feuille, même avec une longue explication au-dessus : on réduit un peu ce qui dépasse
    function ajuster() {
      var g = zone.firstElementChild, z = 1; if (!g || !g.classList.contains('geste') || !g.clientHeight) return; g.style.setProperty('--z', 1);
      function trop() { return g.scrollHeight > g.clientHeight + 1 || g.scrollWidth > g.clientWidth + 1 || Array.prototype.some.call(g.querySelectorAll('.boite, .dedans'), function (b) { return b.scrollHeight > b.clientHeight + 2 || b.scrollWidth > b.clientWidth + 2; }); }
      while (trop() && z > 0.56) { z -= 0.06; g.style.setProperty('--z', z.toFixed(2)); }
      // un nom plus large que sa carte (« chaussette ») : lui seul se serre
      Array.prototype.forEach.call(zone.querySelectorAll('.en-images .carte:not([hidden]) > span:not(.lot)'), function (x) { x.style.fontSize = ''; var b = x.parentNode.clientWidth - 4, l = x.scrollWidth, r = document.createRange(); r.selectNodeContents(x); l = r.getBoundingClientRect().width; if (l > b) x.style.fontSize = Math.floor(parseFloat(getComputedStyle(x).fontSize) * b / l * 10) / 10 + 'px'; });
    }
    if (Gestes.vue) Gestes.vue.disconnect(); if (window.ResizeObserver) { Gestes.vue = new ResizeObserver(ajuster); Gestes.vue.observe(zone); }
    ({ ranger: ranger, etiq: etiqueter, roues: tourner, ordre: ordonner })[q.forme]();
    // un point ou une virgule ne passe jamais seul à la ligne : il reste avec ce qui précède
    tous('.fil > .colle').forEach(function (t) { var a = t.previousElementSibling, g; if (!a) return; g = document.createElement('span'); g.className = 'groupe soude'; a.before(g); g.appendChild(a); g.appendChild(t); });
    ajuster();
  };
  window.Gestes.lacher = function () {};
})();
