/* Les quatre gestes ajoutés avec les étapes : semer en comptant, doser l'eau, planter à la bonne distance, mesurer et noter.
 * Gestes(O) reçoit les outils de jeu.js et rend { semis, arrosage, cordeau, mesure }, appelés comme les autres jeux : (m, fin). */
(function () {
  'use strict';
  window.GestesPotager = function (O) {
    const { $, $$, D, P, sons, info, cacherInfo, consigne, secouer, plusTard, gros, nb, dire, maj, leDe, nomDe, audio, calme } = O;
    const NOMBRES = ['Un', 'Deux', 'Trois', 'Quatre', 'Cinq', 'Six'];
    const file = (n, k) => '<div class="file">' + Array.from({ length: n }, (z, j) => '<i class="' + (j < k ? 'fait' : j === k ? 'ici' : '') + '"></i>').join('') + '</div>';
    const fois = (n, f) => Array.from({ length: n }, (z, i) => f(i)).join('');

    const image = id => id === 'plant' ? O.pousse : D.d(id);      // un jeune plant, pas encore reconnaissable

    /* ---------- Semer : le bon nombre de graines dans chaque trou ---------- */
    function semis(m, fin) {
      const scene = O.scene(); let k = -1;
      function rang() {
        k++; if (k >= m.rangs.length) { fin(); return; }
        const r = m.rangs[k], n = Array(r.trous).fill(0); let clos = false;
        scene.className = 'table sc-semis';
        scene.innerHTML = file(m.rangs.length, k) + '<div class="etiquette-semis"><i>' + D.d(r.dessin) + '</i><b>' + r.par + '</b>' + fois(r.par, () => '<i class="grain">' + D.d('graine') + '</i>') + '</div>' +
          '<div class="sillon" style="--n:' + r.trous + '">' + fois(r.trous, i => '<button type="button" class="trou" data-i="' + i + '"><span class="trou-pousse"></span><span class="trou-dedans"></span></button>') + '</div>' + gros('recouvrir', 'Recouvrir');
        const montrer = i => {
          const b = $('.trou[data-i="' + i + '"]', scene); $('.trou-dedans', b).innerHTML = fois(n[i], () => '<i>' + D.d('graine') + '</i>');
          b.setAttribute('aria-label', 'Trou ' + (i + 1) + ', graines : ' + n[i]);
        };
        n.forEach((z, i) => montrer(i)); consigne(r.consigne, D.d(r.dessin));
        $$('.trou', scene).forEach(b => {
          b.onclick = () => {
            if (clos) return; audio(); const i = +b.dataset.i; b.classList.remove('manque');
            if (n[i] >= r.par) {                 // une graine de trop : le rouge-gorge la mange, le trou garde son compte
              sons.oups(); secouer(b); b.insertAdjacentHTML('beforeend', '<i class="gourmand-trou">' + D.d('rougeGorge') + '</i>'); plusTard(() => { const o = $('.gourmand-trou', b); if (o) o.remove(); }, 1500);
              info('Une graine de trop ! Le rouge-gorge la mange. Regarde l’étiquette : elle dit combien de graines il faut.', 'aide-txt'); return;
            }
            n[i]++; montrer(i); sons.plop(); cacherInfo(); dire(NOMBRES[n[i] - 1] + ' !');
          };
        });
        $('#recouvrir').onclick = () => {
          if (clos) return; audio(); const vide = n.findIndex(z => z < r.par);
          if (vide >= 0) {
            const b = $('.trou[data-i="' + vide + '"]', scene); sons.oups(); secouer($('#recouvrir')); b.classList.add('manque');
            info('Pas encore : il manque des graines dans le trou qui brille.', 'aide-txt'); return;
          }
          clos = true; sons.creuse(); $$('.trou', scene).forEach(b => { b.disabled = true; b.classList.add('couvert'); }); $('#recouvrir').style.visibility = 'hidden';
          plusTard(() => { sons.pousse(); $$('.trou', scene).forEach(b => { $('.trou-pousse', b).innerHTML = fois(r.par, () => '<i>' + O.pousse + '</i>'); b.classList.add('leve'); }); }, calme.matches ? 100 : 800);
          info(r.fini, 'ok', false, rang, 3000);
        };
      }
      rang();
    }

    /* ---------- Arroser : chaque plante a sa dose, et la pluie compte ---------- */
    function arrosage(m, fin) {
      const scene = O.scene(); let k = -1;
      function jour() {
        k++; if (k >= m.jours.length) { fin(); return; }
        const j = m.jours[k], recu = j.plantes.map(() => j.pluie); let clos = false;
        scene.className = 'table sc-arrosage' + (j.pluie ? ' pluie-nuit' : '');
        scene.innerHTML = file(m.jours.length, k) + '<div class="soifs">' + j.plantes.map((p, i) => '<button type="button" class="soif" data-i="' + i + '"><span class="soif-dose"><b>' + p[1] + '</b><i>' + D.d('goutte') + '</i></span><span class="soif-plante">' + D.d(p[0]) + '</span><span class="soif-arrosoir">' + D.d('arrosoir') + '</span><span class="soif-terre"></span><span class="soif-nom">' + nb(nomDe(p[0])) + '</span></button>').join('') + '</div>' + gros('arrose-fini', 'J’ai fini');
        const montrer = i => {
          const b = $('.soif[data-i="' + i + '"]', scene), p = j.plantes[i];
          $('.soif-terre', b).innerHTML = fois(recu[i], g => '<i class="' + (g < j.pluie ? 'de-pluie' : '') + '">' + D.d('goutte') + '</i>'); b.style.setProperty('--eau', Math.min(1, recu[i] / 5));
          b.setAttribute('aria-label', nomDe(p[0]) + ', gouttes reçues : ' + recu[i]);
        };
        recu.forEach((z, i) => montrer(i)); consigne(j.consigne, D.d(j.pluie ? 'goutte' : 'arrosoir'));
        $$('.soif', scene).forEach(b => {
          b.onclick = () => {
            if (clos || b.classList.contains('noyee')) return; audio(); const i = +b.dataset.i; b.classList.remove('manque');
            recu[i]++; montrer(i); sons.plop(); b.classList.remove('verse'); void b.offsetWidth; b.classList.add('verse');
            if (recu[i] > j.plantes[i][1]) {       // une flaque : on laisse sécher, la dose repart de ce que la pluie avait donné
              b.classList.add('noyee'); sons.oups(); secouer(b);
              info('Trop d’eau ! Dans une terre noyée, les racines ne peuvent plus respirer. La terre sèche, et tu recommences.', 'aide-txt');
              plusTard(() => { b.classList.remove('noyee'); recu[i] = j.pluie; montrer(i); }, calme.matches ? 700 : 1900); return;
            }
            cacherInfo(); dire(NOMBRES[recu[i] - 1] + ' !');
          };
        });
        $('#arrose-fini').onclick = () => {
          if (clos || $('.soif.noyee', scene)) return; audio(); const i = recu.findIndex((z, q) => z < j.plantes[q][1]);
          if (i >= 0) { const b = $('.soif[data-i="' + i + '"]', scene); sons.oups(); secouer(b); b.classList.add('manque'); info(maj(leDe(j.plantes[i][0])) + ' a encore soif. Compte ses gouttes, et regarde son étiquette.', 'aide-txt'); return; }
          clos = true; sons.bon(); $$('.soif', scene).forEach(b => { b.disabled = true; b.classList.add('contente'); }); $('#arrose-fini').style.visibility = 'hidden';
          info(j.fini, 'ok', false, jour, 2800);
        };
      }
      jour();
    }

    /* Un curseur que l'on tire du doigt, ou que l'on pousse avec − et + : poser(valeur) est appelé à chaque changement. */
    function tirer(zone, lire, clos) {
      let tient = false; const suit = e => { if (tient && !clos()) lire(e.clientX, e.clientY); };
      zone.addEventListener('pointerdown', e => { if (clos() || (e.button && e.button !== 0)) return; tient = true; try { zone.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } audio(); suit(e); });
      zone.addEventListener('pointermove', suit); ['pointerup', 'pointercancel'].forEach(t => zone.addEventListener(t, () => { tient = false; }));
    }
    const plusMoins = (moins, plus) => '<button type="button" class="cran-moins" aria-label="' + moins + '">−</button><output class="cran-valeur"></output><button type="button" class="cran-plus" aria-label="' + plus + '">+</button>';

    /* ---------- Planter au cordeau : la même distance entre deux plantes ---------- */
    function cordeau(m, fin) {
      const scene = O.scene(); let k = -1;
      function rang() {
        k++; if (k >= m.rangs.length) { fin(); return; }
        const r = m.rangs[k]; let dernier = 0, x = 0, clos = false; const pc = v => 100 * v / r.long;
        scene.className = 'table sc-cordeau';
        scene.innerHTML = file(m.rangs.length, k) + '<div class="rang-plante" id="rang-plante" style="--n:' + (r.long / r.pas + 1) + '"><div class="rang-dedans"><span class="fil"></span><span class="ecart" id="ecart"><b></b></span><span class="plante-rang" style="left:0">' + image(r.dessin) + '</span><span class="marque" id="marque"></span>' +
          '<span class="metre">' + fois(r.long / 5 + 1, i => '<i class="' + (i % 2 ? '' : 'dix' + (r.long > 100 && i % 4 ? ' un-sur-deux' : '')) + '" style="left:' + pc(i * 5) + '%">' + (i % 2 ? '' : '<b>' + i * 5 + '</b>') + '</i>') + '</span></div></div>' +
          '<div class="commandes"><span class="pas-rang"><i>' + image(r.dessin) + '</i><b>' + nb(r.pas + ' cm') + '</b><i>' + image(r.dessin) + '</i></span>' + plusMoins('Reculer de 5 cm', 'Avancer de 5 cm') + gros('planter-ici', 'Planter') + '</div>';
        const zone = $('.rang-dedans', scene), poser = v => {
          x = Math.max(dernier, Math.min(r.long, Math.round(v / 5) * 5)); $('#marque').style.left = pc(x) + '%'; $('.cran-valeur', scene).textContent = nb(x + ' cm');
          const e = $('#ecart'); e.style.left = pc(dernier) + '%'; e.style.width = pc(x - dernier) + '%'; e.classList.remove('montre');
        };
        poser(0); consigne(r.consigne, D.d(r.fleur));
        const bouge = v => { const a = x; poser(v); if (x !== a) { sons.tic(); cacherInfo(); } };
        $('.cran-moins', scene).onclick = () => { if (!clos) { audio(); bouge(x - 5); } }; $('.cran-plus', scene).onclick = () => { if (!clos) { audio(); bouge(x + 5); } };
        tirer($('#rang-plante'), px => { const b = zone.getBoundingClientRect(); bouge((px - b.left) / b.width * r.long); }, () => clos);
        $('#planter-ici').onclick = () => {
          if (clos) return; audio(); const e = x - dernier;
          if (e !== r.pas) {
            sons.oups(); secouer($('#planter-ici'));
            if (!e) { info('Avance d’abord la marque : il y a déjà une plante ici.', 'aide-txt'); return; }
            $('#ecart b').textContent = nb(e + ' cm'); $('#ecart').classList.add('montre');
            info((e < r.pas ? 'Trop serré ! ' : 'Trop loin ! ') + 'Depuis la dernière plante, il y a ' + e + ' cm. Il en faut ' + r.pas + '.', 'aide-txt'); return;
          }
          sons.creuse(); cacherInfo(); $('.fil', scene).insertAdjacentHTML('afterend', '<span class="plante-rang pose" style="left:' + pc(x) + '%">' + image(r.dessin) + '</span>'); dernier = x; poser(x);
          if (x < r.long) return;
          clos = true; $('#marque').hidden = true; $('.commandes', scene).style.visibility = 'hidden';
          plusTard(() => { sons.pousse(); $$('.plante-rang', scene).forEach(p => { p.innerHTML = D.d(r.fleur); p.classList.add('leve'); }); }, calme.matches ? 100 : 700);
          info(r.fini, 'ok', false, rang, 3200);
        };
      }
      rang();
    }

    /* ---------- Mesurer : lire la règle, monter la barre du carnet, noter ---------- */
    const SOL = 205, HAUT = 180;                    // dans le dessin : la terre, et la longueur de la règle
    function dessinMesure(r, h, trait) {
      const y = v => SOL - HAUT * v / r.max, s = y(h), n = Math.max(1, Math.min(6, Math.round(h / r.max * 7))), tournesol = r.plante === 'tournesol';
      let d = '<rect y="' + SOL + '" width="150" height="60" fill="#8a5a34"/><rect x="3" y="' + (SOL - HAUT - 10) + '" width="45" height="' + (HAUT + 10) + '" rx="3" fill="#f7dc8f" stroke="#2d3b24" stroke-width="2"/>';
      for (let v = 0; v <= r.max; v += r.pas) { const g = v % 10 === 0; d += '<path d="M48 ' + y(v) + 'h-' + (g ? 13 : 7) + '" stroke="#2d3b24" stroke-width="' + (g ? 2 : 1.2) + '"/>' + (g && v && (r.max <= 50 || v % 20 === 0) ? '<text x="32" y="' + (y(v) + 5) + '" text-anchor="end" font-size="13.500" font-weight="800" fill="#2d3b24">' + v + '</text>' : ''); }
      d += '<path d="M100 ' + SOL + 'V' + s + '" stroke="#4f9a3e" stroke-width="' + (tournesol ? 6 : 4) + '"/>';
      for (let i = 1; i <= n; i++) { const c = SOL - (SOL - s) * i / (n + .35), l = (i % 2 ? 1 : -1), t = Math.min(24, 8 + (SOL - s) / 7); d += '<path d="M100 ' + c + 'q' + l * t * .6 + ' ' + -t * .55 + ' ' + l * t * 1.3 + ' 1q' + -l * t * .7 + ' ' + t * .45 + ' ' + -l * t * 1.3 + ' -1z" fill="' + (i % 2 ? '#6fbb52' : '#5aa845') + '"/>'; }
      d += '<path d="M93 ' + (s + 9) + 'q0-7 7-9q7 2 7 9q-7 4-14 0z" fill="' + (tournesol && h > 50 ? '#f2b53c' : '#8ed061') + '"/>';   // le sommet : sa pointe est juste à la hauteur h
      if (trait) d += '<path d="M48 ' + s + 'H132" stroke="#e5483a" stroke-width="2.500" stroke-dasharray="6 4"/>';
      return D.svg(d, '0 0 150 230', 'dessin');
    }
    function mesure(m, fin) {
      const scene = O.scene(); let k = -1;
      function releve() {
        k++; if (k >= m.releves.length) { fin(); return; }
        const r = m.releves[k]; let sem = 0, v = 0, clos = false, erreurs = 0;
        scene.className = 'table sc-mesure';
        scene.innerHTML = '<div class="mesure-plante" id="mesure-plante"></div><div class="carnet"><h3 id="semaine"></h3><div class="barres" id="barres">' + fois(5, i => '<span class="barre-sem" data-i="' + i + '"><b></b><i></i><em>' + (i + 1) + '</em></span>') + '</div></div>' +
          '<div class="commandes">' + file(m.releves.length, k) + plusMoins('Baisser la barre', 'Monter la barre') + gros('noter-mesure', 'Noter') + '</div>';
        const barre = () => $('.barre-sem[data-i="' + sem + '"]', scene);
        const poser = n => { v = Math.max(0, Math.min(r.max, Math.round(n / r.pas) * r.pas)); const b = barre(); $('i', b).style.height = 'calc((100% - 46px) * ' + v / r.max + ')'; $('b', b).textContent = v; $('.cran-valeur', scene).textContent = nb(v + ' cm'); };
        const semaine = () => { erreurs = 0; $('#semaine').textContent = 'Semaine ' + (sem + 1); $$('.barre-sem', scene).forEach((b, i) => { b.classList.toggle('ici', i === sem); b.classList.toggle('faite', i < sem); }); $('#mesure-plante').innerHTML = dessinMesure(r, r.hauteurs[sem]); poser(v); };
        semaine(); consigne(r.consigne, D.d(r.plante));
        const bouge = n => { const a = v; poser(n); if (v !== a) { sons.tic(); cacherInfo(); } };
        $('.cran-moins', scene).onclick = () => { if (!clos) { audio(); bouge(v - r.pas); } }; $('.cran-plus', scene).onclick = () => { if (!clos) { audio(); bouge(v + r.pas); } };
        tirer($('#barres'), (px, py) => { const b = barre().getBoundingClientRect(), bas = b.bottom - 22; bouge((bas - py) / (b.height - 46) * r.max); }, () => clos);
        $('#noter-mesure').onclick = () => {
          if (clos) return; audio(); const h = r.hauteurs[sem];
          if (v !== h) {
            erreurs++; sons.oups(); secouer($('#noter-mesure')); if (erreurs > 1) $('#mesure-plante').innerHTML = dessinMesure(r, h, true);
            info((v > h ? 'Ta barre est trop haute. ' : 'Ta barre est trop basse. ') + (erreurs > 1 ? 'Suis le trait rouge, du sommet de la plante jusqu’à la règle.' : 'Regarde où arrive le sommet de la plante sur la règle.'), 'aide-txt'); return;
          }
          sons.pose(); cacherInfo(); barre().classList.add('faite'); sem++;
          if (sem < r.hauteurs.length) { semaine(); return; }
          sem--; clos = true; sons.bon(); barre().classList.remove('ici'); $('.commandes', scene).style.visibility = 'hidden';
          const e = r.hauteurs.map((z, i) => i ? z - r.hauteurs[i - 1] : 0), g = e.indexOf(Math.max.apply(null, e)); $$('.barre-sem', scene).forEach((b, i) => { if (i === g || i === g - 1) b.classList.add('grand'); });
          info(r.fini, 'ok', false, releve, 4200);
        };
      }
      releve();
    }
    return { semis, arrosage, cordeau, mesure };
  };
})();
