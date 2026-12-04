/* The ship of the Claude Code calendar: a long hull flying through deep space toward the 24th.
 *
 * The author, 02-12, on the station: « je pense que tpueux faire un vaiseeau spatila encore mieux. actuelleent, c'est
 * satellite, tu vois ? ». So not modules round a hub in orbit, but a ship on its way: a bow, decks, wings, engines lit,
 * dust streaming past, an escort. The 24 hatches run along the side the reader sees, day 1 at the stern, day 24 by
 * the bridge; one section of the ship per part of the calendar (`vaisseau_coque.js`).
 *
 * What a reader sees, as on the station: a locked day, its hatch shut, a red lamp, a dashed tag; a day that may open,
 * an amber lamp and a warm tag that pulses; a click opens the hatch and goes in, where the day's practice plays in a
 * few stops (`station_interieur.js`, `station_jNN.js`); all 24 open, the star on the bridge's mast shines.
 *
 * Built from `vaisseau_outils.js` (helpers), `vaisseau_ciel.js` (sky), `vaisseau_portes.js` (hatches),
 * `vaisseau_coque.js` (hull) and `station_vie.js` (December). Same calls as the other scenes (see
 * apercu_du_monde.js), and `inside(day, stop)`. Needs three.js r128 (global `THREE`).
 */
(function (global) {
  'use strict';

  var SITE = {
    over: {en: 'The ship', fr: 'Le vaisseau'},
    signs: [{en: 'REQUESTS IN', fr: 'ARRIVÉE DES DEMANDES'}, {en: 'TEST LAB', fr: "LABO D'ESSAIS"},
            {en: 'CARGO & LOG', fr: 'SOUTE & JOURNAL'}, {en: 'BRIDGE', fr: 'PASSERELLE'}]
  };
  var SIGN_Y = [9.6, 8.4, 8.6, 13.0];

  function mount(host, data, page) {
    var THREE = global.THREE;
    if (!THREE || !host || !data.world || !global.VaisseauOutils) return null;
    if (data.world.site) Object.keys(data.world.site).forEach(function (k) { SITE[k] = data.world.site[k]; });
    var reduced = global.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
    var renderer;
    try { renderer = new THREE.WebGLRenderer({antialias: true, powerPreference: 'high-performance'}); } catch (e) { return null; }
    renderer.setPixelRatio(Math.min(2, global.devicePixelRatio || 1));
    renderer.outputEncoding = THREE.sRGBEncoding;
    renderer.toneMapping = THREE.ACESFilmicToneMapping;
    renderer.toneMappingExposure = 1.05;
    renderer.shadowMap.enabled = true;
    renderer.shadowMap.type = THREE.PCFSoftShadowMap;
    renderer.shadowMap.autoUpdate = false;
    var canvas = renderer.domElement;
    canvas.className = 'monde-canvas';
    canvas.setAttribute('aria-hidden', 'true');
    host.appendChild(canvas);

    var scene = new THREE.Scene();
    scene.background = new THREE.Color(0x04050f);
    var camera = new THREE.PerspectiveCamera(32, 2, 0.5, 6000);
    var site = new THREE.Group();
    scene.add(site);

    /* light: a far sun high on the left, a cool rim from behind, the soft light of the nebula */
    scene.add(new THREE.HemisphereLight(0xc9d2ff, 0x3a2a60, 0.5));
    var sun = new THREE.DirectionalLight(0xfff0dc, 1.3);
    sun.position.set(-32, 46, 52); sun.target.position.set(-4, 0, 0);
    sun.castShadow = true;
    sun.shadow.mapSize.set(2048, 2048);
    sun.shadow.camera.left = -60; sun.shadow.camera.right = 60; sun.shadow.camera.top = 40; sun.shadow.camera.bottom = -40;
    sun.shadow.camera.near = 1; sun.shadow.camera.far = 220;
    sun.shadow.bias = -0.0006; sun.shadow.normalBias = 0.04;
    scene.add(sun); scene.add(sun.target);
    var rim = new THREE.DirectionalLight(0x8fb4ff, 0.55);
    rim.position.set(40, 12, -50);
    scene.add(rim);
    var warmth = new THREE.PointLight(0xffc27a, 0, 60, 2);
    warmth.position.set(0, 8, 10);
    scene.add(warmth);

    var T = global.VaisseauOutils.make(THREE, site);
    var ciel = global.VaisseauCiel.make(T, scene);
    var vie = global.StationVie.make(T);
    var weeks = data.world.villages.slice(0, 4).map(function (v, i) {
      return {def: v, i: i, hex: new THREE.Color(v.tone).getHex(), css: v.tone, days: [],
              days0: data.days.filter(function (d) { return d.band === v.id; }).slice(0, 6)};
    });
    var portes = global.VaisseauPortes.make(T, vie);
    var recs = portes.recs, byDay = portes.byDay, pickables = portes.pickables;
    var ship = global.VaisseauCoque.build(T, portes, weeks, vie);

    /* the star of the 24th, on the bridge's mast */
    var starTex = T.drawn(256, 256, function (g, w, h) {
      g.translate(w / 2, h / 2);
      for (var k = 0; k < 4; k++) {
        g.rotate(Math.PI / 4);
        var gr = g.createLinearGradient(0, 0, 0, h / 2);
        gr.addColorStop(0, 'rgba(255,255,255,1)'); gr.addColorStop(1, 'rgba(255,255,255,0)');
        g.fillStyle = gr;
        var long = k % 2 ? 0.32 : 0.5;
        g.beginPath(); g.moveTo(-6, 0); g.lineTo(0, -h * long); g.lineTo(6, 0); g.lineTo(0, h * long); g.closePath(); g.fill();
      }
    });
    var starG = T.halo(site, ship.starAt.x, ship.starAt.y, ship.starAt.z, 0xffe7a8, 9, {map: starTex, depth: false});
    var starCore = T.halo(site, ship.starAt.x, ship.starAt.y, ship.starAt.z, 0xffd36a, 3, {depth: false});
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { recs.forEach(function (r) { r.drawTag(); }); });

    /* --- states ------------------------------------------------------------------------------------------- */

    var opened = 0, dirty = 3;
    function paint() {
      opened = 0;
      recs.forEach(function (r) {
        var st = page.state(r.day);
        if (st === 'open') opened++;
        if (st === r.state && r.painted) return;
        var first = !r.painted;
        r.state = st; r.painted = true;
        r.goal = st === 'open' ? 1 : 0;
        if (first || reduced || r.goal === 0) r.t = r.goal;
        portes.pose(r);
        r.drawTag();
      });
      dirty = 3;
      if (carte) chips();
    }

    /* --- the camera: a point looked at, an angle around it, a distance --------------------------------------- */

    var AZ = [0.35, 2.8], POL = [0.4, 1.5], clamp = T.clamp;
    /* the whole ship seen from ahead of its bow, so it runs back into the depth; each section from its side */
    /* the ship between the page's heading (top left) and the map (along the bottom) */
    var VIEWS = [{t: [-9, 1.6, 0], az: 1.12, pol: 1.2, dist: 92, half: 40, tall: 17}];
    /* a section high enough that its lower hatches stay over the map */
    ship.mids.forEach(function (x) { VIEWS.push({t: [x, -1.4, 1.5], az: 1.45, pol: 1.12, dist: 29, half: 11}); });
    var cam = {t: new THREE.Vector3(), az: 1.12, pol: 1.2, dist: 80};
    var goal = {t: new THREE.Vector3(), az: 1.12, pol: 1.2, dist: 80};
    var mode = {kind: 'over', zone: -1, day: 0}, narrow = false;
    function reach(v) {
      var k = Math.tan(camera.fov * Math.PI / 360);
      return Math.max(v.dist, v.half / (k * camera.aspect), v.tall ? v.tall / k : 0);
    }
    function fly(to, instant) {
      goal.t.set(to.t[0], to.t[1], to.t[2]);
      goal.az = to.az; goal.pol = to.pol; goal.dist = reach(to);
      if (instant || reduced) { cam.t.copy(goal.t); cam.az = goal.az; cam.pol = goal.pol; cam.dist = goal.dist; }
    }
    function focus(r) {
      return {t: [r.slot.x, r.slot.y + 0.3, r.slot.z], az: clamp(Math.atan2(r.face.z, r.face.x), AZ[0], AZ[1]),
              pol: r.face.y > 0.3 ? 0.92 : 1.1, dist: 13, half: 5.6};
    }
    function again() { if (mode.kind === 'day') fly(focus(byDay[mode.day])); else fly(VIEWS[mode.zone + 1]); }
    function fit() {
      var w = host.clientWidth, h = host.clientHeight;
      if (!w || !h) return;
      renderer.setSize(w, h, false);
      camera.aspect = w / h;
      narrow = w / h < 0.9;
      camera.fov = narrow ? 42 : w / h < 1.4 ? 34 : 30;
      camera.updateProjectionMatrix();
      labels.forEach(function (l) { l.half = 0; });
      again();
      cam.dist = goal.dist;
    }
    function overview() { mode = {kind: 'over', zone: -1, day: 0}; host.setAttribute('data-mode', 'over'); fly(VIEWS[0]); chips(); }
    function toZone(i) { mode = {kind: 'zone', zone: i, day: 0}; host.setAttribute('data-mode', 'village'); fly(VIEWS[i + 1]); chips(); }
    function look(day) {
      var r = byDay[day];
      if (!r) return;
      mode = {kind: 'day', zone: r.week.i, day: day};
      host.setAttribute('data-mode', 'house');
      fly(focus(r));
      chips();
    }

    /* a click on a day: go to its hatch; open it if it may; then go in */
    var pending = [], inside = null;
    function later(fn, ms) { pending.push(setTimeout(fn, reduced ? 0 : ms)); }
    function hatchView(r) {
      return {t: [r.hatchAt.x, r.hatchAt.y, r.hatchAt.z], az: Math.atan2(r.face.z, r.face.x),
              pol: clamp(Math.acos(clamp(r.face.y, -1, 1)), 0.3, Math.PI / 2), dist: 2.6, half: 0.9};
    }
    function enterInside(day, stop, instant) {
      var r = byDay[day];
      if (!r || !global.StationInterieur) { page.enter(day); return; }
      if (inside) inside.close();
      pending.forEach(clearTimeout); pending = [];
      mode = {kind: 'inside', zone: r.week.i, day: day};
      host.setAttribute('data-mode', 'inside');
      fly(hatchView(r), instant);
      chips();
      function go() {
        inside = global.StationInterieur.open(host, {
          tx: page.tx, lang: page.tx({en: 'en', fr: 'fr'}), day: day, stop: stop || 0, ship: true, tone: r.week.css,
          read: !data.links || data.days.some(function (d) { return d.day === day && d.url; }),
          title: (data.world.titles || [])[day - 1] || '',
          onread: function () { page.enter(day); },
          onclose: function () { inside = null; if (mode.kind === 'inside' && mode.day === day) look(day); }
        });
      }
      if (instant) go(); else later(go, 900);
    }
    function knock(day) {
      var r = byDay[day];
      if (!r) return;
      pending.forEach(clearTimeout); pending = [];
      look(day);
      later(function () {
        var st = page.state(day);
        if (st === 'locked') { r.shake = 1; page.refuse(day); return; }
        if (st === 'ready') { page.mark(day); paint(); later(function () { enterInside(day); }, 1300); }
        else later(function () { enterInside(day); }, 250);
      }, 850);
    }

    /* --- the pointer ---------------------------------------------------------------------------------------- */

    var ray = new THREE.Raycaster(), ptr = new THREE.Vector2();
    var drag = null, hoverDay = 0;
    function pick(e) {
      var b = canvas.getBoundingClientRect();
      ptr.set(((e.clientX - b.left) / b.width) * 2 - 1, -((e.clientY - b.top) / b.height) * 2 + 1);
      ray.setFromCamera(ptr, camera);
      var hits = ray.intersectObjects(pickables, false);
      return hits.length ? hits[0].object.userData : null;
    }
    canvas.addEventListener('pointerdown', function (e) {
      drag = {x: e.clientX, y: e.clientY, moved: 0, az: goal.az, pol: goal.pol, id: e.pointerId, touch: e.pointerType === 'touch', held: false};
    });
    canvas.addEventListener('pointermove', function (e) {
      if (drag) {
        var dx = e.clientX - drag.x, dy = e.clientY - drag.y;
        drag.moved = Math.max(drag.moved, Math.abs(dx) + Math.abs(dy));
        if (drag.touch && !drag.held && Math.abs(dy) > Math.abs(dx) * 1.3) return;
        if (drag.moved > 6) {
          if (!drag.held) { drag.held = true; try { canvas.setPointerCapture(drag.id); } catch (err) {} }
          goal.az = clamp(drag.az + dx * 0.005, AZ[0], AZ[1]);
          goal.pol = clamp(drag.pol - dy * 0.004, POL[0], POL[1]);
          canvas.style.cursor = 'grabbing';
        }
        return;
      }
      var hit = pick(e);
      hoverDay = hit && hit.day ? hit.day : 0;
      canvas.style.cursor = hit ? 'pointer' : 'grab';
    });
    function release(e) {
      if (!drag) return;
      var wasClick = drag.moved <= 6;
      drag = null;
      canvas.style.cursor = 'grab';
      if (!wasClick) return;
      var hit = pick(e);
      if (!hit) { if (mode.kind !== 'over') overview(); return; }
      if (hit.day) knock(hit.day);
    }
    canvas.addEventListener('pointerup', release);
    canvas.addEventListener('pointercancel', function () { drag = null; });
    canvas.addEventListener('pointerleave', function () { hoverDay = 0; });
    canvas.addEventListener('wheel', function (e) {
      e.preventDefault();
      goal.dist = clamp(goal.dist * (1 + Math.sign(e.deltaY) * 0.1), 7, 200);
    }, {passive: false});

    /* --- the names of the four sections, their signs, and the chips to go to them ---------------------------- */

    var labels = [];
    weeks.forEach(function (wk, i) {
      var x = ship.mids[i];
      T.board(site, page.tx(SITE.signs[i]), x, SIGN_Y[i], 0, 0x1c2030, 4.6, {h: 0.62, lit: 0.55, ink: '#ffd36a'});
      var el = document.createElement('button');
      el.type = 'button'; el.className = 'monde-label';
      el.style.setProperty('--tone', wk.css);
      var small = document.createElement('small'); small.textContent = page.tx(wk.def.sub);
      var strong = document.createElement('b'); strong.textContent = page.tx(wk.def.name);
      el.appendChild(small); el.appendChild(strong);
      el.addEventListener('click', function () { toZone(i); });
      host.appendChild(el);
      /* the names above their sections, but the first under the stern: above it, the page's heading takes the top left */
      labels.push({el: el, at: i ? new THREE.Vector3(x, SIGN_Y[i] + 2.2, 0) : new THREE.Vector3(x - 3, -8.5, 2), zone: i});
    });
    /* the map under the scene, as on the campus: the whole ship, then a card per section with its six days */
    var carte = global.VaisseauCarte.make(host, page, weeks, SITE, {over: overview, zone: toZone});
    function chips() { carte.update(mode.kind === 'over' ? 0 : mode.zone + 1); }

    /* --- the loop ------------------------------------------------------------------------------------------ */

    var running = false, visible = true, paused = false, last = 0, clock = 0;
    var tagAt = new THREE.Vector3(), SIDE = new THREE.Vector3(1, 0, 0);
    function dress(dt) {
      /* seen from further back than the close view of a hatch, the tags grow with the distance, so they still read */
      var moving = false, far = mode.kind === 'day' ? Math.max(1, cam.dist / 16) : 1;
      recs.forEach(function (r) {
        if (r.t !== r.goal) { r.t = r.goal > r.t ? Math.min(r.goal, r.t + dt / 1.2) : r.goal; portes.pose(r); moving = true; }
        var ready = r.state === 'ready', pulse = reduced ? 0.5 : 0.5 + 0.5 * Math.sin(clock * 2.6 + r.day);
        tagAt.copy(r.at).sub(r.hatchAt).multiplyScalar(1 + (far - 1) * 0.35).add(r.hatchAt);
        if (r.shake > 0) { r.shake = Math.max(0, r.shake - dt * 1.6); tagAt.addScaledVector(SIDE, Math.sin(r.shake * 34) * 0.14 * r.shake); moving = true; }
        r.tag.position.copy(tagAt);
        r.hover += ((hoverDay === r.day ? 1 : 0) - r.hover) * Math.min(1, dt * 10);
        var size = (r.state === 'open' ? 0.66 : ready ? 0.95 + 0.06 * pulse : 0.82) * (narrow ? 1.6 : 1)
          * (mode.kind === 'over' ? 2.3 : mode.kind === 'zone' ? 1.0 : mode.day === r.day ? 0.62 * far : 0.5 * far) * (1 + r.hover * 0.22);
        r.tag.scale.set(size, size, 1);
        r.ring.position.copy(tagAt);
        r.ring.scale.set(size * 2.4, size * 2.4, 1);
        T.glowAt(r.ring, ready ? 0.3 + 0.22 * pulse : 0);
        T.glowAt(r.lampGlow, ready ? 0.25 + 0.4 * pulse : r.state === 'open' ? 0.2 : 0.12);
      });
      ship.anim.forEach(function (f) { f(clock, reduced); });
      ship.blinks.forEach(function (b, n) { T.glowAt(b, reduced ? 0.7 : 0.35 + 0.55 * Math.max(0, Math.sin(clock * 2.2 + n * 1.3))); });
      ship.plumes.forEach(function (p, n) { T.glowAt(p.h, reduced ? p.base : p.base + 0.12 * Math.sin(clock * 17 + n * 2.1) + 0.06 * Math.sin(clock * 41 + n)); });
      ship.bulbs.material.opacity = reduced ? 0.9 : 0.7 + 0.3 * Math.sin(clock * 1.7);
      vie.tick(clock, reduced);
      ciel.tick(dt, reduced);
      /* the more hatches open, the warmer the ship; all 24, and the star on the mast shines */
      warmth.intensity += (opened / 24 * 1.8 - warmth.intensity) * Math.min(1, dt * 2);
      var all = opened >= 24 ? 1 : 0, tw = reduced ? 1 : 1 + 0.08 * Math.sin(clock * 2.4);
      T.glowAt(starG, 0.2 + all * 0.75); starG.scale.set(9 * tw, 9 * tw, 1);
      T.glowAt(starCore, 0.35 + all * 0.5);
      if (moving) dirty = 2;
    }
    function tick(now) {
      if (!running) return;
      var dt = Math.min(0.1, (now - last) / 1000 || 0.016);
      last = now; clock += dt;
      var k = 1 - Math.exp(-dt * 3.2);
      cam.t.lerp(goal.t, k);
      cam.az += (goal.az - cam.az) * k; cam.pol += (goal.pol - cam.pol) * k; cam.dist += (goal.dist - cam.dist) * k;
      place();
      dress(dt);
      if (dirty > 0) { renderer.shadowMap.needsUpdate = true; dirty--; }
      renderer.render(scene, camera);
      nameZones();
      requestAnimationFrame(tick);
    }
    function place() {
      var sway = mode.kind === 'over' && !drag && !reduced ? Math.sin(clock * 0.12) * 0.05 : 0;
      var sp = Math.sin(cam.pol), az = cam.az + sway;
      camera.position.set(cam.t.x + cam.dist * sp * Math.cos(az), cam.t.y + cam.dist * Math.cos(cam.pol), cam.t.z + cam.dist * sp * Math.sin(az));
      camera.lookAt(cam.t);
    }
    var spot = new THREE.Vector3();
    function nameZones() {
      var w = host.clientWidth, h = host.clientHeight;
      labels.forEach(function (l) {
        var zone = mode.kind === 'zone' && mode.zone === l.zone;
        spot.copy(l.at).project(camera);
        var show = spot.z < 1 && (mode.kind === 'over' || zone);
        l.el.classList.toggle('off', !show);
        if (!show) return;
        var half = (l.half || (l.half = l.el.offsetWidth / 2)) + 8;
        var x = clamp((spot.x + 1) / 2 * w, half, w - half), y = Math.max(64, (1 - spot.y) / 2 * h);
        if (zone) { x = w / 2; y = 86; }
        l.el.style.transform = 'translate(-50%, -100%) translate(' + x.toFixed(1) + 'px,' + y.toFixed(1) + 'px)';
      });
    }
    function sync() {
      var should = visible && !paused && !document.hidden;
      if (should && !running) { running = true; last = performance.now(); requestAnimationFrame(tick); }
      else if (!should) running = false;
    }
    if (global.IntersectionObserver) new IntersectionObserver(function (es) { visible = es[0].isIntersecting; sync(); }, {threshold: 0.02}).observe(host);
    document.addEventListener('visibilitychange', sync);
    global.addEventListener('resize', fit);
    if (global.ResizeObserver) new ResizeObserver(fit).observe(host);

    host.setAttribute('data-mode', 'over');
    paint();
    fit();
    chips();
    canvas.style.cursor = 'grab';
    fly(VIEWS[0], true);
    sync();

    return {
      paint: paint,
      pause: function (on) { paused = on; sync(); },
      back: function () { if (inside) inside.close(); else if (mode.kind === 'day') toZone(mode.zone); },
      overview: overview, zone: toZone, knock: knock, look: look,
      views: function () { return ['station', 'aile1', 'aile2', 'aile3', 'aile4']; },
      view: function (name) { if (name === 'station') overview(); else toZone(Number(name.slice(-1)) - 1); },
      inside: function (day, stop) { enterInside(day, stop, true); return inside; },
      settle: function () {
        cam.t.copy(goal.t); cam.az = goal.az; cam.pol = goal.pol; cam.dist = goal.dist;
        recs.forEach(function (r) { r.t = r.goal; portes.pose(r); r.shake = 0; });
        if (inside) inside.settle();
        warmth.intensity = opened / 24 * 1.8; dirty = 3;
        place();
        dress(0.016);
      }
    };
  }

  global.SceneVaisseau = {mount: mount};
})(window);
