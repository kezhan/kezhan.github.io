// Une chanson, ses niveaux : la partition du niveau choisi s'affiche. « Écouter » la joue et allume chaque note ; « À toi ! » attend que l'enfant
// joue chaque note au piano, l'entend par le micro (oreille.js) et la marque. « En rythme » attend aussi la bonne touche, et juge en plus la durée :
// une boule de Noël saute d'une note à l'autre dans le temps écrit, il faut jouer quand elle se pose. Son chemin est tracé d'avance, avec une pierre
// par temps à tenir ; un anneau se referme sur la note à jouer ; chaque note dit si elle était en avance (le lièvre) ou en retard (la tortue).
(function () {
  var C = window.CHANSON, un = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); };
  var pages = tous('.page'), boutons = tous('.niveau'), ecouter = un('.ecouter'), aToi = un('.a_toi'), enRythme = un('.en_rythme'), balle = un('.balle'), decompte = un('.decompte'), guide = un('.guide'), bravo = un('.bravo'), av = un('.av'), ap = un('.ap'), feuille = un('.feuille');
  var Sc = window.Scene, enPages = false;   // niveaux.js ; enPages : « En rythme » montre une page à la fois, sinon la partition se déroule
  var niveau = 0, page = 0, ctx = null, minuteries = [], oreille = null, etapes = [], rang = 0, ratees = 0, ratee = false;
  var rythme = false, clic = null, frappe = null, ecart = 0, temps = 0.6, tics = [];   // frappe : l'instant de la dernière note jouée ; ecart : le temps écrit jusqu'à la suivante
  var compte = null, serie = 0, meilleure = 0, places = {}, taille = 0, bx = 0, by = 0, trace = '', semis = 0;   // compte : le décompte en cours ; serie : les notes en rythme à la suite
  var NOMS = ['do', 'do♯', 'ré', 'mi♭', 'mi', 'fa', 'fa♯', 'sol', 'la♭', 'la', 'si♭', 'si'];

  // le décor du mode « En rythme », créé ici plutôt que dans chacune des pages
  function cree(balise, classe, html, avant) {
    var e = document.createElement(balise);
    e.className = classe; e.innerHTML = html || ''; e.setAttribute('aria-hidden', 'true');
    (avant ? avant.parentNode : feuille).insertBefore(e, avant || balle);
    return e;
  }
  var piste = cree('div', 'piste', '<svg><path class="trajet"/><g class="pierres"></g><circle class="cible"/></svg>'), trajet = piste.querySelector('.trajet'), pierres = piste.querySelector('.pierres'), cible = piste.querySelector('.cible');
  var fantome = cree('div', 'fantome'), eclats = cree('div', 'eclats');
  var jauge = cree('span', 'jauge', '<span class="lievre">🐇</span><span class="couloir"><i class="repere"></i></span><span class="tortue">🐢</span>', un('.entendu')), repere = jauge.querySelector('.repere');
  var suite = cree('span', 'suite', '<i>★</i><b>0</b>', un('.entendu'));
  balle.innerHTML = '<i class="boule"></i>';
  var boule = balle.firstChild, passer = un('.passer'), motPasser = passer.textContent, sobre = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : null;
  piste.hidden = fantome.hidden = true;
  function calme() { return !!(sobre && sobre.matches); }
  function rejouer(e, classe) { e.classList.remove(classe); void e.offsetWidth; e.classList.add(classe); }   // relance une animation

  function pagesDe(k) { return pages.filter(function (p) { return p.getAttribute('data-niveau') === String(k); }); }

  // les marges blanches de la feuille imprimée sont retirées : les notes sont plus grandes
  function cadrer(p) {
    var svg = p.querySelector('svg');
    if (!svg || p.cadree) return;
    var b = svg.getBBox(), m = b.width * 0.015;
    if (b.width) { svg.setAttribute('viewBox', [b.x - m, b.y - m, b.width + 2 * m, b.height + 2 * m].join(' ')); p.cadree = true; }
  }

  function montrer(i) {
    var l = pagesDe(niveau);
    page = Math.max(0, Math.min(l.length - 1, i));
    pages.forEach(function (p) { p.hidden = enPages ? p !== l[page] : l.indexOf(p) < 0; });
    feuille.classList.toggle('defile', !enPages); places = {};
    if (enPages) cadrer(l[page]); else l.forEach(cadrer);
    un('.tourner').hidden = !enPages || l.length < 2;
    un('.ou').textContent = 'Page ' + (page + 1) + ' sur ' + l.length;
    av.disabled = page === 0; ap.disabled = page === l.length - 1;
  }

  function choisir(k) {
    arreter();
    niveau = Math.max(0, Math.min(C.notes.length - 1, k));
    boutons.forEach(function (b, j) { b.setAttribute('aria-pressed', j === niveau ? 'true' : 'false'); });
    Sc.niveau(niveau);
    try { history.replaceState(null, '', '#' + boutons[niveau].getAttribute('data-adresse')); } catch (e) { /* page ouverte en fichier */ }
    montrer(0);
  }

  // l'état d'une note dessinée : 'active' (celle à jouer), 'faite', 'aidee' (trouvée après une erreur), ou rien
  function dessins(n) { return tous('[data-c="' + niveau + '"][data-n="' + n + '"]'); }
  function allumer(n, etat) {
    dessins(n).forEach(function (e) {
      e.classList.remove('active', 'prete', 'faite', 'aidee', 'non');
      if (etat) e.classList.add(etat);
    });
    Sc.touche(C.notes[niveau][n], etat);
    if (etat !== 'active' && etat !== 'prete') return;
    if (!enPages) { if (C.notes[niveau][n][3] === 0) Sc.suivre(dessins(n)[0]); return; }
    var p = dessins(n)[0].closest('.page'), i = pagesDe(niveau).indexOf(p);
    if (i !== page) montrer(i);
  }
  function eteindre() { tous('.active, .prete, .faite, .aidee, .non').forEach(function (e) { e.classList.remove('active', 'prete', 'faite', 'aidee', 'non'); }); }

  function bouton(b, signe, mot, joue) { b.classList.toggle('joue', joue); b.querySelector('.signe').textContent = signe; b.querySelector('.mot').textContent = mot; }

  function repos() { bouton(aToi, '🎹', 'À toi !', false); bouton(enRythme, '🥁', 'En rythme', false); }

  function arreter(suite) {   // suite : une autre partie commence aussitôt, la pleine page reste
    minuteries.forEach(clearTimeout); minuteries = []; enPages = false;
    if (ctx) { ctx.close(); ctx = null; }
    if (oreille) { oreille.fermer(); oreille = null; }
    bouton(ecouter, '▶', 'Écouter', false); repos();
    if (clic) { clic.close(); clic = null; }
    balle.hidden = true; decompte.hidden = true; guide.hidden = true; bravo.hidden = true; eteindre();
    compte = null; piste.hidden = fantome.hidden = true; eclats.innerHTML = ''; guide.classList.remove('rythme'); passer.textContent = motPasser; places = {};
    if (suite !== true) { montrer(page); Sc.fin(); }
  }

  function jouer() {
    var muet = Sc.muet, sortie, v = Sc.vitesse, AC = window.AudioContext || window.webkitAudioContext, fin = 0, t0;
    if (!AC) return;
    arreter(true); Sc.muet = muet; montrer(0); Sc.debut('ecouter');
    ctx = new AC(); sortie = Sc.sortie(ctx); t0 = ctx.currentTime + 0.15;
    bouton(ecouter, '■', 'Arrêter', true);
    C.notes[niveau].forEach(function (n, j) {
      var t = n[0] / v, d = Math.max(n[1], 0.12) / v;
      if (!muet) Sc.son(ctx, sortie, n, t0 + t);
      fin = Math.max(fin, t + d + 0.4);
      minuteries.push(setTimeout(function () { allumer(j, 'active'); }, (t + 0.15) * 1000));
      minuteries.push(setTimeout(function () { allumer(j, 'faite'); }, (t + 0.13 + d) * 1000));
    });
    minuteries.push(setTimeout(arreter, (fin + 0.6) * 1000));
  }

  // « À toi ! » : une étape par moment de la chanson ; la note guidée est la plus haute, les autres mains l'accompagnent
  function aJouer(avecRythme) {
    arreter(true); enPages = avecRythme; montrer(0); rythme = avecRythme; Sc.debut(rythme ? 'rythme' : 'atoi');
    if (rythme) { clic = new (window.AudioContext || window.webkitAudioContext)(); clic.resume(); }   // pendant le toucher, sinon l'iPad le laisse muet
    var parTemps = {};
    C.notes[niveau].forEach(function (n, j) { (parTemps[n[0]] = parTemps[n[0]] || []).push(j); });
    etapes = Object.keys(parTemps).map(Number).sort(function (a, b) { return a - b; }).map(function (t) { return parTemps[t]; });
    rang = 0; ratees = 0; frappe = null; ecart = 0; tics = []; un('.battue').innerHTML = '';
    serie = meilleure = 0; trace = ''; guide.classList.toggle('rythme', rythme); jauge.className = 'jauge'; suivre();
    if (rythme) passer.textContent = 'Passer';
    bouton(rythme ? enRythme : aToi, '■', 'Arrêter', true); guide.hidden = false;
    if (rythme && feuille.getBoundingClientRect().bottom > window.innerHeight) feuille.scrollIntoView({ block: 'end', behavior: calme() ? 'auto' : 'smooth' });   // sur un téléphone, la partition entière sous les yeux
    un('.consigne').textContent = 'Autorise le micro pour que je t’entende.'; un('.entendu').textContent = ''; un('.passer').hidden = true;
    var la = oreille = new window.Oreille({ juste: function () { suivante(ratee ? 'aidee' : 'faite', true); }, autre: autre });
    la.ouvrir().then(function () { if (oreille !== la) return; if (rythme) compter(); else commencer(); }, function () {
      if (oreille !== la) return;
      oreille.fermer(); oreille = null; repos();
      un('.consigne').textContent = 'Je n’entends rien : le micro est bloqué. Un parent peut l’autoriser dans les réglages du navigateur.';
    });
  }
  function commencer() { un('.passer').hidden = false; etape(); }
  function debut(k) { return C.notes[niveau][etapes[k][0]][0]; }

  // la mesure et ses temps, retrouvés dans les notes : la main gauche marque les mesures, et les temps sont le découpage que la mélodie suit le mieux
  function battue() {
    if (C.battues) return { temps: C.battues[niveau].temps, nombre: C.battues[niveau].nombre };
    var deux = C.notes[C.notes.length - 1], ici = etapes.map(function (e, k) { return debut(k); }), basses = deux.filter(function (n) { return n[3]; }).map(function (n) { return n[0]; });
    var la = deux.map(function (n) { return n[0]; }).filter(function (t, i, l) { return l.indexOf(t) === i; }).sort(function (a, b) { return a - b; });
    var vus = {}, mesure = 0, mieux = null;
    basses.slice(1).forEach(function (t, i) { var d = (t - basses[i]).toFixed(1); (vus[d] = vus[d] || []).push(t - basses[i]); });
    Object.keys(vus).forEach(function (d) { if (!mesure || vus[d].length > vus[mesure].length) mesure = d; });
    if (!mesure) return { temps: 0.6, nombre: 4 };
    mesure = vus[mesure][0];
    [4, 3, 2].forEach(function (n) {
      var pas = mesure / n, sur = la.filter(function (t) { var x = (t - basses[0]) / pas; return Math.abs(x - Math.round(x)) * pas < 0.03; }).length;
      var note = 2 * sur / (la.length + (la[la.length - 1] - la[0]) / pas + 1);
      if (pas > 0.36 && pas < 1.03 && (!mieux || note > mieux.note)) mieux = { note: note, temps: pas, nombre: n };
    });
    if (!mieux) return { temps: 0.6, nombre: 4 };
    mieux.temps *= (ici[1] - ici[0]) / (la[1] - la[0]);   // la version 4 ans va parfois moins vite
    return mieux;
  }

  // un battement : si aigu que l'oreille, qui coupe les aigus, ne le prend pas pour le piano
  // Deux sons très aigus ensemble, comme un grelot.
  function tic(t, f) {
    var o = clic.createOscillator(), o2 = clic.createOscillator(), g = clic.createGain(), g2 = clic.createGain();
    o.frequency.value = f; o2.frequency.value = f * 1.51;
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.27, t + 0.008); g.gain.linearRampToValueAtTime(0, t + 0.05);
    g2.gain.setValueAtTime(0, t); g2.gain.linearRampToValueAtTime(0.08, t + 0.006); g2.gain.linearRampToValueAtTime(0, t + 0.09);
    o.connect(g); g.connect(clic.destination); o.start(t); o.stop(t + 0.06);
    o2.connect(g2); g2.connect(clic.destination); o2.start(t); o2.stop(t + 0.1);
    return { stop: function () { o.stop(); o2.stop(); } };
  }
  // les battements pendant la note, jusqu'à celui de la suivante ; puis le silence, tant qu'elle n'est pas jouée. Autant de points que de temps à tenir.
  function battre() {
    var n = Math.max(1, Math.round(ecart / temps)), i;
    tics.forEach(function (o) { try { o.stop(); } catch (e) { /* déjà fini */ } });
    tics = [];
    for (i = 1; i * temps < ecart - 0.05; i++) tics.push(tic(clic.currentTime + i * temps, 4200));
    tics.push(tic(clic.currentTime + ecart, 5200));
    un('.battue').innerHTML = '<i></i>'.repeat(n);
  }

  // « 1, 2, 3, 4 » donne la vitesse
  function compter() {
    var b = battue(), coups = b.nombre * (b.nombre * b.temps < 1.7 ? 2 : 1), t0 = clic.currentTime + 0.3, i;
    temps = b.temps;
    un('.consigne').textContent = 'Écoute la vitesse…';
    etapes[0].forEach(function (j) { allumer(j, 'prete'); });
    // une pastille au milieu, un chiffre par battement et une lumière par temps de la mesure ; pendant ce temps la boule rebondit sur la première note, à la vitesse de la chanson
    decompte.innerHTML = '<span class="rond"><b></b></span><span class="feux">' + '<i></i>'.repeat(b.nombre) + '</span>';
    var rond = decompte.firstChild, feux = tous('.decompte .feux i');
    compte = { t0: performance.now() + 300, pas: b.temps * 1000 };
    requestAnimationFrame(sauter);
    function coup(i) {
      tic(t0 + i * b.temps, i % b.nombre ? 4200 : 5200);
      minuteries.push(setTimeout(function () {
        rond.firstChild.textContent = i % b.nombre + 1; decompte.hidden = false; rejouer(rond, 'bat');
        feux.forEach(function (f, j) { f.classList.toggle('brille', j <= i % b.nombre); });
      }, (0.3 + i * b.temps) * 1000));
    }
    for (i = 0; i < coups; i++) coup(i);
    minuteries.push(setTimeout(function () { decompte.hidden = true; compte = null; commencer(); }, (0.3 + coups * b.temps) * 1000));
  }

  // le milieu et le haut d'une tête de note, dans la feuille ; gardé en mémoire, car la note qui saute change de taille
  function lieu(k) {
    if (!etapes[k]) return null;
    if (places[k]) return places[k];
    var e = dessins(guidee(k)).filter(function (d) { return d.classList.contains('tete'); })[0], r = e && e.getBoundingClientRect(), f = feuille.getBoundingClientRect();
    if (!r || !r.width) return null;
    var h = r.height / (e.classList.contains('active') ? 1.2 : 1);
    return (places[k] = { x: r.left + r.width / 2 - f.left, y: r.top + r.height / 2 - h / 2 - f.top, l: r.width, h: h });
  }
  function marge() { return Math.max(0.13, Math.min(0.35, ecart * 0.35)); }   // pour le dessin seulement : la tolérance du jugement

  // la boule : son vol dure exactement la note, puis elle attend sur la suivante. Elle s'étire en l'air et s'écrase en touchant la note.
  function sauter() {
    if (!oreille || !rythme) return;
    requestAnimationFrame(sauter);
    var t = performance.now(), vers = lieu(rang), de = lieu(rang - 1), doux = calme(), p, haut, entree = false, i;
    balle.hidden = piste.hidden = !vers;
    if (!vers) return;
    var b = Math.round(Math.max(14, Math.min(24, vers.l * 1.7))), k = b / 20, r = b / 2 + 2.5;
    if (b !== taille) { taille = b; feuille.style.setProperty('--b', b + 'px'); }
    if (compte) {
      p = (t - compte.t0) / compte.pas; p = p < 0 ? 1 : p - Math.floor(p); de = vers; haut = 26 * k;
    } else {
      p = frappe === null ? 1 : Math.min(1, (t - frappe) / 1000 / ecart); haut = Math.min(90, 30 + 50 * ecart) * k;
      if (!de || Math.abs(de.y - vers.y) > 120) { de = { x: vers.x - Math.min(80, 30 + 40 * ecart) * k, y: vers.y }; entree = true; }   // la note d'avant est sur une autre ligne ou une autre page : la boule arrive par la gauche
    }
    if (doux) haut = 0;
    var pose = p >= 1 && !compte, tard = pose && frappe !== null && (t - frappe) / 1000 - ecart > marge();
    if (pose) etapes[rang].forEach(function (j) { if (dessins(j)[0].classList.contains('prete')) allumer(j, 'active'); });
    tous('.battue i').forEach(function (e, i, l) { e.classList.toggle('plein', frappe !== null && p * l.length >= i + (p < 1 ? 0 : 1)); });
    bx = de.x + (vers.x - de.x) * p; by = de.y + (vers.y - de.y) * p - 4 * haut * p * (1 - p) - r;
    balle.classList.toggle('attend', pose); balle.classList.toggle('tard', tard);
    balle.style.transform = 'translate(' + bx.toFixed(1) + 'px,' + by.toFixed(1) + 'px)';
    balle.style.opacity = entree ? Math.min(1, p * 5) : 1;
    var u = Math.min(p, 1 - p), q = u < 0.08 ? 1 - u / 0.08 : 0, e = u < 0.08 ? 0 : Math.sin(Math.PI * (u - 0.08) / 0.42), g = 1 + 0.3 * 4 * p * (1 - p);
    boule.style.transform = doux || pose ? '' : 'scale(' + (g * (1 + 0.2 * q - 0.1 * e)).toFixed(3) + ',' + (g * (1 - 0.24 * q + 0.14 * e)).toFixed(3) + ')';
    // l'anneau se referme sur la note : il la touche quand il faut jouer, verdit quand c'est le moment, passe à l'orange quand c'est trop tard
    cible.setAttribute('cx', vers.x); cible.setAttribute('cy', vers.y + vers.h / 2);
    cible.setAttribute('r', ((vers.l / 2 + 4 * k) * (1 + (doux ? 0 : 1.5 * (1 - p)))).toFixed(1));
    cible.style.opacity = compte ? 0.5 : (0.15 + 0.85 * p * p).toFixed(2);
    cible.setAttribute('class', 'cible' + (tard ? ' tard' : pose ? ' ici' : ''));
    // le chemin de la boule, et une pierre par temps à tenir, qui s'allume quand la boule la survole
    var vol = !compte && p < 1 && frappe !== null, cle = vol ? [rang, de.x, de.y, vers.x, vers.y, haut, r].join(' ') : '';
    if (cle !== trace) {
      trace = cle; trajet.setAttribute('d', vol ? 'M' + de.x + ' ' + (de.y - r) + 'Q' + (de.x + vers.x) / 2 + ' ' + ((de.y + vers.y) / 2 - r - 2 * haut) + ' ' + vers.x + ' ' + (vers.y - r) : ''); pierres.innerHTML = '';
      for (i = 1; vol && i * temps < ecart - 0.05; i++) {
        var pi = i * temps / ecart, c = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
        c.setAttribute('cx', de.x + (vers.x - de.x) * pi); c.setAttribute('cy', de.y + (vers.y - de.y) * pi - 4 * haut * pi * (1 - pi) - r); c.setAttribute('r', 4.5 * k); c.p = pi;
        pierres.appendChild(c);
      }
    }
    [].forEach.call(pierres.childNodes, function (c) { c.setAttribute('class', p >= c.p ? 'passe' : ''); });
    if (vol && !doux && serie >= 5 && t - semis > 70) { semis = t; eclat(bx, by, 'trainee', 0, 10 * k, 500); }   // une série : la boule sème des étoiles
  }

  // les petits effets posés sur la feuille : un éclat qui s'envole, une bulle qui dit un mot
  function eclat(x, y, classe, dx, dy, duree) {
    var e = document.createElement('i');
    e.className = 'eclat ' + classe; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.setProperty('--dx', dx + 'px'); e.style.setProperty('--dy', dy + 'px');
    eclats.appendChild(e); setTimeout(function () { if (e.parentNode) e.parentNode.removeChild(e); }, duree);
  }
  function gerbe(ou) {
    if (calme() || !ou) return;
    for (var i = 0; i < 7; i++) { var a = Math.PI * (1.15 + 0.7 * i / 6), d = 20 + 14 * (i % 2); eclat(ou.x, ou.y, i % 2 ? 'point c' + i % 3 : 'etoile', Math.cos(a) * d, Math.sin(a) * d, 600); }
  }
  function bulle(x, y, classe, html) {
    tous('.bulle').forEach(function (e) { e.parentNode.removeChild(e); });
    var e = document.createElement('span'), l = feuille.clientWidth;
    e.className = 'bulle ' + classe; e.innerHTML = html; e.style.left = Math.max(70, Math.min(l - 70, x)) + 'px'; e.style.top = Math.max(guide.offsetTop + guide.offsetHeight + 42, y) + 'px';   // jamais sur le guide
    eclats.appendChild(e); setTimeout(function () { if (e.parentNode) e.parentNode.removeChild(e); }, 1400);
  }
  function suivre() {
    suite.lastChild.textContent = serie; suite.className = 'suite' + (serie >= 10 ? ' or' : serie >= 5 ? ' feu' : serie ? ' une' : '');
    balle.classList.toggle('feu', serie >= 5); balle.classList.toggle('or', serie >= 10);
  }
  // le retour à chaque note. vu : l'avance (négative) ou le retard, comptés en tolérances : entre -1 et 1 la note est en rythme
  function retour(etat, defaut, vu, ou, vol) {
    var sens = defaut ? (vu < 0 ? 'tot' : 'tard') : 'bien', dessus = ou ? ou.y - 6.2 * ou.l : 0;   // au-dessus des doigtés, qui restent lisibles
    if (vu !== null) {
      repere.style.left = (50 + Math.max(-2.1, Math.min(2.1, vu)) / 2.2 * 50).toFixed(1) + '%';
      jauge.className = 'jauge ' + sens; rejouer(repere, 'tombe');
    }
    if (etat === 'faite') {
      serie++; meilleure = Math.max(meilleure, serie); gerbe(ou);
      if (serie % 5 === 0 && ou) {
        bulle(ou.x, dessus, 'bravo-serie', '<i>★</i> ' + serie + ' à la suite !');
        if (clic) [0, 0.07, 0.16].forEach(function (d, i) { tic(clic.currentTime + 0.02 + d, 6200 + 700 * i); });   // un tintement de grelots, bien au-dessus de ce que l'oreille écoute
      }
    } else {
      serie = 0;
      if (defaut && sens === 'tot') {   // la boule était encore en l'air : son fantôme reste là où elle était
        fantome.style.transform = 'translate(' + vol.x.toFixed(1) + 'px,' + vol.y.toFixed(1) + 'px)'; fantome.hidden = false; rejouer(fantome, 'file'); setTimeout(function () { fantome.hidden = true; }, 1300);
        bulle(vol.x, Math.min(vol.y - taille, dessus), 'tot', '<i>🐇</i> Trop vite');
      } else if (defaut && ou) bulle(ou.x, dessus, 'tard', '<i>🐢</i> Trop tard');
    }
    suivre(); if (serie) rejouer(suite, 'grandit');
  }

  // le temps entre deux notes jouées, comparé au temps écrit : le retard du micro est le même pour les deux et s'annule
  function mesurer() {
    var t = performance.now(), d = frappe === null ? 0 : (t - frappe) / 1000 - ecart, marge = Math.max(0.13, Math.min(0.35, ecart * 0.35));
    frappe = t;
    return d < -marge ? 'Trop vite, tiens la note !' : d > marge ? 'Trop tard, suis la balle !' : '';
  }

  function guidee(k) { var n = C.notes[niveau]; return etapes[k].reduce(function (a, b) { return n[b][2] > n[a][2] ? b : a; }); }
  function etape() {
    ratee = false;
    etapes[rang].forEach(function (j) { allumer(j, rythme && rang ? 'prete' : 'active'); });
    var n = C.notes[niveau], g = guidee(rang), deux = n.some(function (x) { return x[3]; });
    un('.consigne').innerHTML = 'Joue <b>' + etapes[rang].slice().sort(function (a, b) { return n[a][2] - n[b][2]; }).map(function (j) { return NOMS[n[j][2] % 12]; }).join(' + ') + '</b>';
    oreille.attendre(n[g][2], deux);
  }
  function suivante(etat, jouee) {
    var defaut = '', vu = null, ou = null, vol = null;
    if (rythme) {
      if (frappe !== null && jouee) vu = ((performance.now() - frappe) / 1000 - ecart) / marge();
      ou = lieu(rang); vol = { x: bx, y: by };
      defaut = mesurer();
      if (!jouee) defaut = '';
      if (defaut) etat = 'aidee';
      ecart = rang + 1 < etapes.length ? debut(rang + 1) - debut(rang) : C.notes[niveau][guidee(rang)][1];
      battre();
    }
    etapes[rang].forEach(function (j) { allumer(j, etat); });
    if (etat !== 'faite') ratees++;
    if (rythme) retour(etat, defaut, vu, ou, vol);
    un('.entendu').textContent = defaut || (rythme && etat === 'faite' ? 'En rythme !' : '');
    un('.entendu').classList.toggle('bien', rythme && !defaut);
    if (++rang < etapes.length) etape();
    else if (rythme) { un('.passer').hidden = true; trace = ''; minuteries.push(setTimeout(feter, ecart * 1000)); }   // la dernière note se tient aussi
    else feter();
  }
  function autre(m) {
    un('.entendu').classList.remove('bien');
    ratee = true;
    un('.entendu').textContent = 'J’entends ' + NOMS[m % 12] + ', essaie encore.';
    etapes[rang].forEach(function (j) { dessins(j).forEach(function (e) { e.classList.remove('non'); void e.getBoundingClientRect(); e.classList.add('non'); }); });
    if (rythme) rejouer(balle, 'non-non');
  }
  // la fin du mode « En rythme » : quelques notes de carillon, une fois le micro fermé
  function carillon(etoiles) {
    var t = clic.currentTime + 0.05, le = clic;
    [72, 76, 79, 84, 88].slice(0, etoiles > 1 ? 2 + etoiles : 2).forEach(function (m, i) {
      [1, 2.76].forEach(function (h, j) {
        var o = le.createOscillator(), g = le.createGain(), d = t + i * 0.13;
        o.frequency.value = 440 * Math.pow(2, (m - 69) / 12) * h;
        g.gain.setValueAtTime(0, d); g.gain.linearRampToValueAtTime(j ? 0.05 : 0.2, d + 0.01); g.gain.exponentialRampToValueAtTime(0.001, d + (j ? 0.4 : 1.3));
        o.connect(g); g.connect(le.destination); o.start(d); o.stop(d + 1.4);
      });
    });
    minuteries.push(setTimeout(function () { if (clic === le) { clic.close(); clic = null; } }, 2600));
  }
  // le sapin : une lumière s'allume pour chaque part de notes en rythme, de bas en haut, et l'étoile brille quand c'est gagné
  function sapin(part, gagne) {
    var feux = [[40, 190], [64, 197], [88, 200], [112, 200], [136, 197], [160, 190], [144, 141], [122, 147], [100, 149], [78, 147], [56, 141], [72, 93], [90, 98], [110, 98], [128, 93]], n = Math.floor(feux.length * part + 0.001);
    return '<svg class="sapin" viewBox="0 0 200 250" aria-hidden="true"><rect x="88" y="205" width="24" height="26" rx="3" fill="#7a4a21"/>' +
      '<path d="M100 112 184 208H16Z" fill="#0f6b4f"/><path d="M100 66 164 158H36Z" fill="#128460"/><path d="M100 26 146 106H54Z" fill="#17a071"/>' +
      '<path d="M34 186Q100 214 166 186M52 138Q100 160 148 138M68 90Q100 106 132 90" fill="none" stroke="#063d2e" stroke-width="2"/>' +
      feux.map(function (f, i) { return '<circle class="feu' + (i < n ? ' brille c' + i % 4 : '') + '" cx="' + f[0] + '" cy="' + f[1] + '" r="7.5" style="animation-delay:' + (0.3 + i * 0.07).toFixed(2) + 's,' + (2.4 + i * 7 % 5 * 0.3).toFixed(1) + 's"/>'; }).join('') +
      '<path class="cime' + (gagne ? ' brille' : '') + '" d="M100 2l6.5 13.6 14.9 2-10.9 10.3 2.7 14.8L100 35.5 86.8 42.7l2.7-14.8L78.6 17.6l14.9-2z"/></svg>';
  }
  // le meilleur résultat de cette chanson à ce niveau, gardé dans la tablette
  function record(etoiles) {
    var cle = 'partitions.rythme.' + location.pathname.split('/').pop() + '.' + niveau, avant = {};
    try { avant = JSON.parse(localStorage.getItem(cle)) || {}; localStorage.setItem(cle, JSON.stringify({ e: Math.max(etoiles, avant.e || 0), s: Math.max(meilleure, avant.s || 0) })); } catch (e) { /* sans mémoire */ }
    return avant;
  }
  // Une chanson bien jouée (deux étoiles au moins) pose un paquet dans l'album des Cartes des sciences de l'enfant :
  // ../cartes/paquet.js le fait (absent, la chanson se joue sans), et le bouton de la bannière emmène l'ouvrir.
  if (!window.Paquet) document.head.appendChild(document.createElement('script')).src = '../cartes/paquet.js';
  function paquet() {
    var adresse = window.Paquet ? window.Paquet.donner(niveau < 3 ? '4' : '7') : '';
    return adresse ? '<p><a class="paquet" href="' + adresse + '">🎁 Tu gagnes un paquet de cartes</a></p>' : '';
  }

  function feter() {
    oreille.fermer(); oreille = null; guide.hidden = true; balle.hidden = true; piste.hidden = true;
    if (rythme) bouton(enRythme, '🥁', 'Encore !', false); else bouton(aToi, '🎹', 'Encore !', false);
    var justes = etapes.length - ratees, etoiles = justes >= etapes.length * (rythme ? 0.85 : 0.95) ? 3 : justes >= etapes.length * (rythme ? 0.6 : 0.7) ? 2 : 1;   // en rythme, deux étoiles pour gagner
    var mots = '<p class="etoiles" aria-label="' + etoiles + ' sur 3">' + '<i>★</i>'.repeat(etoiles) + '<i class="vide">★</i>'.repeat(3 - etoiles) + '</p><b>' + (!rythme ? 'Bravo !' : etoiles > 1 ? 'Gagné !' : 'Presque !') + '</b><p>' +
      (rythme ? (ratees ? justes + ' notes sur ' + etapes.length + ' en rythme.' : 'Toutes les notes en rythme.') + (etoiles > 1 ? '' : ' Écoute la chanson, puis recommence.') :
        ratees ? justes + ' notes sur ' + etapes.length + ' du premier coup.' : 'Toutes les notes du premier coup.') + '</p>' + (etoiles >= 2 ? paquet() : '');
    bravo.className = 'bravo';
    if (!rythme) { if (clic) { clic.close(); clic = null; } bravo.innerHTML = mots; if (window.Points) Points.feter(bravo, etoiles, rythme, niveau, etapes.length); bravo.hidden = false; return; }
    var avant = record(etoiles), gagne = etoiles > 1, neige = '', i;
    for (i = 0; i < 18; i++) neige += '<s style="left:' + (i * 5.7 + 1) + '%;--y:' + (i * 37 % 90 + 3) + '%;--t:' + (i * 13 % 9 + 7) + 's;--d:' + (i * 7 % 5 + 5) + 'px"></s>';
    bravo.className = 'bravo fete' + (gagne ? ' gagne' : '');
    bravo.innerHTML = '<span class="neige" aria-hidden="true">' + neige + '</span><div class="carte">' + sapin(justes / etapes.length, gagne) + '<div class="mots">' + mots +
      (meilleure > 1 ? '<p class="record"><i aria-hidden="true">★</i> Ta plus longue série : <strong>' + meilleure + '</strong> notes' + (avant.s && meilleure > avant.s ? ' <em>Nouveau record !</em>' : avant.s > meilleure ? ' <small>(record : ' + avant.s + ')</small>' : '') + '</p>' : '') +
      '<p class="choix"><button class="encore" type="button"><span aria-hidden="true">🥁</span> Encore !</button>' + (gagne ? '' : '<button class="reecouter" type="button"><span aria-hidden="true">▶</span> Écouter</button>') + '</p></div></div>';
    bravo.querySelector('.encore').addEventListener('click', function () { aJouer(true); });
    if (!gagne) bravo.querySelector('.reecouter').addEventListener('click', jouer);
    if (window.Points) Points.feter(bravo, etoiles, rythme, niveau, etapes.length);
    bravo.hidden = false;
    if (clic) carillon(etoiles);
  }

  boutons.forEach(function (b, k) { b.addEventListener('click', function () { choisir(k); }); });
  ecouter.addEventListener('click', function () { if (ctx) arreter(); else jouer(); });
  aToi.addEventListener('click', function () { if (oreille && !rythme) arreter(); else aJouer(false); });
  enRythme.addEventListener('click', function () { if (oreille && rythme) arreter(); else aJouer(true); });
  un('.passer').addEventListener('click', function () { if (oreille) suivante('aidee'); });
  bravo.addEventListener('click', function () { { bravo.hidden = true; enPages = false; montrer(0); Sc.fin(); } });
  window.addEventListener('pagehide', arreter);
  document.addEventListener('visibilitychange', function () { if (document.hidden && oreille && rythme) arreter(); });
  av.addEventListener('click', function () { montrer(page - 1); });
  ap.addEventListener('click', function () { montrer(page + 1); });
  document.addEventListener('keydown', function (e) { if (e.key === 'ArrowRight') montrer(page + 1); else if (e.key === 'ArrowLeft') montrer(page - 1); });
  var x0 = null;
  feuille.addEventListener('touchstart', function (e) { x0 = e.touches.length === 1 ? e.touches[0].clientX : null; }, { passive: true });
  feuille.addEventListener('touchend', function (e) {
    if (x0 === null) return;
    var dx = e.changedTouches[0].clientX - x0; x0 = null;
    if (Math.abs(dx) > 60) montrer(page + (dx < 0 ? 1 : -1));
  }, { passive: true });
  function duLien() { return Sc.depart(); }
  ['resize', 'dispose'].forEach(function (quand) { window.addEventListener(quand, function () { places = {}; }); });   // « dispose » : les premières notes ont changé de place (niveaux.js)
  Sc.jouer = jouer; Sc.arreter = arreter;
  window.addEventListener('hashchange', function () { choisir(duLien()); });
  choisir(duLien());
})();
