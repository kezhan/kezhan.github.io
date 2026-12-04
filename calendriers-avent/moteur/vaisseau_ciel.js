/* The ship's sky: deep space on the way, not an orbit (the author, 02-12, on the station: « actuelleent, c'est
 * satellite, tu vois ? »). Far stars, a nebula in three colours behind the ship, a ringed planet passed on the way,
 * a far sun, and the dust that streams along the hull so the ship is seen moving.
 *
 * `VaisseauCiel.make(T, scene)` builds it and returns `tick(dt, reduced)`.
 */
(function (global) {
  'use strict';

  function make(T, scene) {
    var THREE = T.THREE, TAU = T.TAU;

    /* the far stars */
    (function () {
      var pts = [], cols = [];
      for (var i = 0; i < 2600; i++) {
        var a = T.rnd() * TAU, e = Math.asin(T.rnd() * 2 - 1), r = 3000;
        pts.push(Math.cos(e) * Math.cos(a) * r, Math.sin(e) * r, Math.cos(e) * Math.sin(a) * r);
        var c = new THREE.Color().setHSL(0.6 - T.rnd() * 0.5, 0.45, 0.72 + T.rnd() * 0.28);
        cols.push(c.r, c.g, c.b);
      }
      var g = new THREE.BufferGeometry();
      g.setAttribute('position', new THREE.Float32BufferAttribute(pts, 3));
      g.setAttribute('color', new THREE.Float32BufferAttribute(cols, 3));
      scene.add(new THREE.Points(g, new THREE.PointsMaterial({size: 2.2, sizeAttenuation: false, vertexColors: true,
        transparent: true, opacity: 0.95, depthWrite: false})));
    })();

    /* the nebula: soft clouds far behind the ship, violet, teal and rose */
    var cloudTex = T.drawn(512, 512, function (g, w, h) {
      for (var i = 0; i < 90; i++) {
        var x = w / 2 + (T.rnd() - 0.5) * w * 0.7, y = h / 2 + (T.rnd() - 0.5) * h * 0.5, r = 40 + T.rnd() * 140;
        var gr = g.createRadialGradient(x, y, 0, x, y, r);
        gr.addColorStop(0, 'rgba(255,255,255,' + (0.05 + T.rnd() * 0.08) + ')'); gr.addColorStop(1, 'rgba(255,255,255,0)');
        g.fillStyle = gr; g.fillRect(x - r, y - r, r * 2, r * 2);
      }
    });
    [[-700, 380, -2500, 0x7a4cff, 2400, 0.6], [150, 220, -2600, 0x1fb3c8, 2000, 0.45], [-250, 650, -2400, 0xff5fa8, 1400, 0.4],
     [-1200, 120, -2300, 0x4f6bff, 1800, 0.4]].forEach(function (n) {
      T.glowAt(T.halo(scene, n[0], n[1], n[2], n[3], n[4], {map: cloudTex, depth: false, tall: n[4] * 0.55}), n[5]);
    });

    /* the far sun, high on the left behind the ship */
    var sunAt = T.V(-1500, 900, -1900);
    T.glowAt(T.halo(scene, sunAt.x, sunAt.y, sunAt.z, 0xfff3dc, 110, {depth: false}), 1);
    T.glowAt(T.halo(scene, sunAt.x, sunAt.y, sunAt.z, 0xffc078, 480, {depth: false}), 0.5);

    /* the ringed planet passed on the way, low on the right: bands of a gas giant, a ring of ice */
    var bands = T.drawn(64, 512, function (g, w, h) {
      var cols = ['#c98a5a', '#e2b382', '#a8653f', '#f0d3a8', '#b97a4e', '#dca06a', '#8f5236', '#e8c497'];
      for (var y = 0; y < h; y += 8 + Math.floor(T.rnd() * 22)) {
        g.fillStyle = cols[Math.floor(T.rnd() * cols.length)]; g.fillRect(0, y, w, 30);
      }
    });
    var planet = new THREE.Mesh(new THREE.SphereGeometry(200, 64, 48), new THREE.MeshStandardMaterial({map: bands, roughness: 0.9,
      emissive: 0x1a0d08, emissiveIntensity: 1}));
    planet.position.set(470, -300, -1750); planet.rotation.z = 0.32;
    scene.add(planet);
    var ringTex = T.drawn(512, 8, function (g, w) {
      for (var x = 0; x < w; x += 2) { g.fillStyle = 'rgba(230,214,190,' + (0.15 + 0.55 * T.rnd() * (x > w * 0.1 ? 1 : 0)) + ')'; g.fillRect(x, 0, 2, 8); }
    });
    var ringGeo = new THREE.RingGeometry(260, 430, 128, 1);
    var p = ringGeo.attributes.position, uv = ringGeo.attributes.uv;
    for (var i = 0; i < p.count; i++) { var r = Math.hypot(p.getX(i), p.getY(i)); uv.setXY(i, (r - 260) / 170, 0.5); }
    var ring = new THREE.Mesh(ringGeo, new THREE.MeshBasicMaterial({map: ringTex, transparent: true, side: THREE.DoubleSide, depthWrite: false}));
    ring.position.copy(planet.position); ring.rotation.set(-1.42, 0.1, 0.36);
    scene.add(ring);
    T.glowAt(T.halo(scene, planet.position.x, planet.position.y, planet.position.z, 0xffb070, 620, {depth: false}), 0.16);

    /* the dust the ship flies through: specks streaming from bow to stern, wrapping round */
    var N = 700, SPAN = 170, dust, dpos;
    (function () {
      var pts = [];
      for (var i = 0; i < N; i++) pts.push((T.rnd() - 0.5) * SPAN, (T.rnd() - 0.5) * 70, (T.rnd() - 0.5) * 110 - 10);
      var g = new THREE.BufferGeometry();
      g.setAttribute('position', new THREE.Float32BufferAttribute(pts, 3));
      dust = new THREE.Points(g, new THREE.PointsMaterial({size: 0.18, color: 0xbfd4ff, map: T.glowTex, transparent: true,
        opacity: 0.75, depthWrite: false, blending: THREE.AdditiveBlending}));
      dpos = g.attributes.position;
      scene.add(dust);
    })();

    return {
      sunAt: sunAt,
      tick: function (dt, reduced) {
        if (reduced) return;
        for (var i = 0; i < N; i++) {
          var x = dpos.getX(i) - dt * (9 + (i % 5) * 3);
          if (x < -SPAN / 2) x += SPAN;
          dpos.setX(i, x);
        }
        dpos.needsUpdate = true;
        planet.rotation.y += dt * 0.01;
      }
    };
  }

  global.VaisseauCiel = {make: make};
})(window);
