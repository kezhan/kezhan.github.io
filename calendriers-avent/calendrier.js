/* Un calendrier de l'avent des enfants : la scène 3D du moteur (`moteur/`), et derrière chaque fenêtre le mot du jour,
 * puis les jeux des enfants (Académia, l'Île aux Mots : `jeux` de mondes.json), un gros bouton à image chacun.
 *
 * Le jour vient de la date : rien ne s'ouvre avant le 1er décembre, la fenêtre N s'ouvre le N décembre (à minuit, sans
 * recharger la page, un minuteur la débloque et dit le temps jusqu'à la suivante), tout est ouvert après le 24, et le
 * calendrier revient chaque année. `?jour=N` joue le N décembre ; ouvert depuis le disque ou depuis ce PC, tout est
 * ouvert. Les fenêtres déjà ouvertes sont gardées par le navigateur, une liste par calendrier et par année. Le mot se lit en cinq langues ; le bouton d'écoute prend la voix
 * de l'appareil (français, anglais, allemand, chinois) et l'enregistrement de lod.lu pour le luxembourgeois.
 */
(function () {
  'use strict';
  var data = JSON.parse(document.getElementById('monde-data').textContent);
  var q = new URLSearchParams(location.search);
  /* opened from the disk or from this computer, everything is open, to check it all (the author, 27-11: « et en
   * local, tu peux en en sorte que je puisse tout voir ? pour vérifier ? ») */
  var local = location.protocol === 'file:' || /^(localhost|127\.0\.0\.1)$/.test(location.hostname);
  var forced = q.has('jour') || local;
  /* the day of December it is, on this device: 0 before the 1st, 25 from the 25th; the calendar comes back each year */
  function dayOf(now) { return now.getMonth() !== 11 ? 0 : Math.min(now.getDate(), 25); }
  var today = q.has('jour') ? Number(q.get('jour')) : local ? 25 : dayOf(new Date());
  var KEY = 'calendrier-avent-' + data.id + '-' + new Date().getFullYear(), opened = {};
  try { (JSON.parse(localStorage.getItem(KEY) || '[]')).forEach(function (d) { opened[d] = true; }); } catch (e) {}
  if (q.has('ouvertes')) q.get('ouvertes').split(',').filter(Boolean).forEach(function (d) { opened[Number(d)] = true; });
  function keep() { try { localStorage.setItem(KEY, JSON.stringify(Object.keys(opened).map(Number))); } catch (e) {} }

  var SAY = {overview: 'Le calendrier', hint: 'glisser pour tourner · toucher une fenêtre',
             wait: 'La fenêtre {d} s\'ouvre le {d} décembre.', open: 'Le mot du {d} décembre !'};
  var words = data.world.words || {};
  Object.keys(words).forEach(function (k) { SAY[k] = words[k].fr || words[k].en; });
  function line(k, d) { return SAY[k].split('{d}').join(d); }
  var toast = document.querySelector('.monde-toast'), timer = 0;
  function tell(text) {
    toast.textContent = text; toast.classList.add('on');
    clearTimeout(timer); timer = setTimeout(function () { toast.classList.remove('on'); }, 2600);
  }

  /* le mot du jour : l'image, le mot en grand, puis les quatre autres langues, chacune à écouter */
  var MOTS = {}; data.mots.forEach(function (m) { MOTS[m.day] = m; });
  var LANGUES = [['fr', 'Français', 'fr-FR'], ['en', 'Anglais', 'en-GB'], ['de', 'Allemand', 'de-DE'],
                 ['lb', 'Luxembourgeois', ''], ['zh', 'Chinois', 'zh-CN']];
  /* la langue de l'enfant d'abord, en grand ; les quatre autres ensuite */
  var ICI = window.Joueurs && Joueurs.langue ? Joueurs.langue() : 'fr';
  if (ICI !== 'fr' && LANGUES.some(function (l) { return l[0] === ICI; })) { LANGUES.sort(function (a, b) { return (b[0] === ICI) - (a[0] === ICI); }); if (data.world.titles) data.world.titles = data.mots.map(function (m) { return m[ICI]; }); }
  var PHRASE = ['fr', '', 'fr-FR'];      // une phrase de la page : toujours donnée en français, traduite s'il le faut par joueurs/langues.js
  var carte = document.getElementById('cal-carte');
  var dernier = null;      // ce qui vient d'être dit : le bouton « Réécouter » le redit
  function dire(m, l) {
    if (m.garder !== false) dernier = [m, l];
    if (l[0] === 'lb') { if (m.lb_audio) { var a = new Audio(m.lb_audio); a.play().catch(function () {}); } return; }
    if (!window.speechSynthesis) return;
    speechSynthesis.cancel();
    var u = new SpeechSynthesisUtterance(m[l[0]]); u.lang = l[2]; u.rate = 0.85;
    speechSynthesis.speak(u);
  }
  function montrer(d) {
    var m = MOTS[d];
    if (!m) return;
    carte.innerHTML = '';
    var tete = document.createElement('p'); tete.className = 'cal-jour'; tete.textContent = d + ' décembre'; carte.appendChild(tete);
    var img = document.createElement('div'); img.className = 'cal-image';
    if (/^#/.test(m.e)) img.style.background = m.e; else img.textContent = m.e;
    var corps = document.createElement('div'); corps.className = 'cal-corps'; carte.appendChild(corps);
    corps.appendChild(img);
    var ol = document.createElement('ol'); ol.className = 'cal-langues';
    LANGUES.forEach(function (l, i) {
      var li = document.createElement('li'); if (!i) li.className = 'is-fr';
      var b = document.createElement('button'); b.type = 'button'; b.setAttribute('aria-label', 'Écouter en ' + l[1].toLowerCase());
      b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9h4l5-4v14l-5-4H4z"/><path d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12" fill="none"/></svg>';
      if (l[0] === 'lb' && !m.lb_audio) b.disabled = true;
      b.addEventListener('click', function () { dire(m, l); });
      var mot = document.createElement('b'); mot.lang = l[0]; mot.textContent = m[l[0]];
      var nom = document.createElement('span'); nom.textContent = l[1];
      li.appendChild(b); li.appendChild(mot); li.appendChild(nom); ol.appendChild(li);
    });
    corps.appendChild(ol);
    /* after the word, the games: one picture button each, to the game published beside the calendar */
    if (data.jeux && data.jeux.length) {
      var jeux = document.createElement('nav'); jeux.className = 'cal-jeux'; jeux.setAttribute('aria-label', 'Jeux');
      data.jeux.forEach(function (j) {
        var a = document.createElement('a'); a.className = 'cal-jeu'; a.href = j.url;
        var vue = document.createElement('img'); vue.src = j.image; vue.alt = ''; vue.width = 640; vue.height = 360;
        var nom = document.createElement('b'); nom.textContent = j.nom;
        a.appendChild(vue); a.appendChild(nom);
        a.addEventListener('click', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
        jeux.appendChild(a);
      });
      corps.appendChild(jeux);
    }
    var fermer = document.createElement('button'); fermer.type = 'button'; fermer.className = 'cal-fermer'; fermer.textContent = 'Fermer';
    fermer.addEventListener('click', function () { carte.close(); });
    carte.appendChild(fermer);
    if (carte.showModal) carte.showModal(); else carte.setAttribute('open', '');
    dire(m, LANGUES[0]);
  }
  carte.addEventListener('close', function () { if (window.monde && window.monde.back) window.monde.back(); });
  carte.addEventListener('click', function (e) { if (e.target === carte) carte.close(); });

  var scene = window[data.world.mount];
  var world = scene && scene.mount(document.getElementById('monde'), data, {
    tx: function (o) { return o.fr || o.en; },
    say: function (k) { return SAY[k]; },
    state: function (d) { return opened[d] ? 'open' : d <= today ? 'ready' : 'locked'; },
    mark: function (d) {
      if (!opened[d] && !q.has('jour')) document.dispatchEvent(new CustomEvent('porte', {detail: {id: data.id, jour: d}}));   // un point pour le joueur (../joueurs/ailleurs.js)
      opened[d] = true; keep();
    },
    refuse: function (d) { tell(line('wait', d)); dire({ fr: line('wait', d) }, PHRASE); },   // à 4 ans, on ne lit pas le message
    enter: function (d) { tell(line('open', d)); montrer(d); }
  });
  window.monde = world;
  window.calendrier = {montrer: montrer, today: function () { return today; }};
  if (!world) document.body.classList.add('no-webgl');

  /* the timer: at midnight the new window opens without reloading the page, and a badge says how long until the next
   * one. Checked every twenty seconds, and again as soon as the page is looked at after a sleep. */
  var compte = document.createElement('p');
  compte.className = 'cal-compte';      // un minuteur, pas une réponse : il change chaque minute, un lecteur d'écran n'a pas à le crier
  document.body.appendChild(compte);
  function duree(ms) {
    var min = Math.ceil(ms / 60000), j = Math.floor(min / 1440), h = Math.floor(min % 1440 / 60), m = min % 60;
    return j >= 2 ? j + ' jours' : j === 1 ? (h ? '1 jour et ' + h + ' h' : '24 h') : h ? h + ' h ' + (m < 10 ? '0' : '') + m : m + ' min';
  }
  function tictac() {
    var now = new Date();
    if (!forced) {
      var d = dayOf(now);
      if (d !== today) {
        today = d;
        if (world && world.paint) world.paint();
        if (d >= 1 && d <= 24) tell('La fenêtre ' + d + ' est ouverte !');
      }
    }
    var next = today >= 24 ? null : today === 0 ? new Date(now.getFullYear(), 11, 1) : new Date(now.getFullYear(), 11, today + 1);
    if (local) { compte.textContent = 'En local : tout est ouvert, pour vérifier'; return; }
    compte.hidden = !next || forced;
    if (next && !forced) compte.textContent = (today === 0 ? 'Le calendrier s\'ouvre dans ' : 'Prochaine fenêtre dans ') + duree(next - now);
  }
  /* à 4 ans on ne lit pas : ce bouton dit quoi faire et dans combien de temps s'ouvre la prochaine fenêtre, ou redit la dernière phrase */
  var redire = document.createElement('button');
  redire.type = 'button'; redire.className = 'cal-redire'; redire.setAttribute('aria-label', 'Réécouter la consigne');
  redire.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9h4l5-4v14l-5-4H4z"/><path d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12" fill="none"/></svg>';
  redire.addEventListener('click', function () {
    if (dernier) { var d = dernier, l = d[1] === PHRASE ? PHRASE : LANGUES[0], m = { garder: false, lb_audio: d[0].lb_audio }; m[l[0]] = d[0][l[0]]; dernier = null; dire(m, l); return; }      // la fois d'après, la consigne revient
    dire({ fr: (today ? 'Touche un numéro : derrière, il y a un mot.' : 'Le calendrier dort encore.') + (local || compte.hidden || !compte.textContent ? '' : ' ' + compte.textContent.replace(/(\d) h\b/g, '$1 heures').replace(/(\d) min\b/, '$1 minutes') + '.'), garder: false }, PHRASE);
  });
  document.body.appendChild(redire);
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  tictac();
  setInterval(tictac, 20000);
  document.addEventListener('visibilitychange', function () { if (!document.hidden) tictac(); });
})();
