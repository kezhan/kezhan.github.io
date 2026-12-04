/* The ship: a long hull flying bow first (+x, to the reader's right), its 24 hatches along the side the reader sees
 * (+z). The days run from the stern to the bow, so they read left to right and the ship flies toward the 24th.
 *
 * One section per part of the calendar, each its own kind of place (chosen from the part's theme, as on the
 * station); nothing of a day's idea shows outside, only its number:
 *
 *   part 1  Words           the after deck, over the engines: the port where the requests come in, capsules
 *                           following the ship from behind, the fir on the deck
 *   part 2  Proof           the lab deck: two glass domes lit green, a robot arm, the red and green lights of the test
 *   part 3  Memory          the cargo spine: an open truss carrying containers, the six hatches set in six of them,
 *                           a gantry moving a crate along the top
 *   part 4  Orchestration   the command deck and the bow: the bridge with its lit windows and its mast (the star of
 *                           the 24th on top), a nose of antennas, an escort of small ships flying in formation
 *
 * `VaisseauCoque.build(T, portes, weeks, vie)` returns what the scene animates and where it looks.
 */
(function (global) {
  'use strict';

  var COS8 = Math.cos(Math.PI / 8), SIN8 = Math.sin(Math.PI / 8), D45 = Math.SQRT1_2;
  /* the sections, stern to bow: x from, x to, radius; the views of the scene look at their middles */
  var PARTS = [{x0: -36, x1: -23, r: 4.6}, {x0: -21, x1: -8, r: 4.1}, {x0: -6, x1: 7, r: 1.7}, {x0: 9, x1: 22, r: 3.6}];

  function build(T, portes, weeks, vie) {
    var THREE = T.THREE, V = T.V, site = T.site, TAU = T.TAU;
    var ship = T.grp(site);
    var anim = [], blinks = [], plumes = [], bulbPts = [], bulbCols = [];
    var hullTex = T.drawn(256, 256, function (g, w, h) {
      g.fillStyle = '#c4cad6'; g.fillRect(0, 0, w, h);
      g.strokeStyle = 'rgba(60,70,98,.45)'; g.lineWidth = 2;
      for (var y = 0; y <= h; y += h / 4) { g.beginPath(); g.moveTo(0, y); g.lineTo(w, y); g.stroke(); }
      for (var x = 0; x <= w; x += w / 2) { g.beginPath(); g.moveTo(x, 0); g.lineTo(x, h); g.stroke(); }
      for (var i = 0; i < 7; i++) { g.fillStyle = 'rgba(120,132,160,' + (0.08 + T.rnd() * 0.12) + ')'; g.fillRect(T.rnd() * w, T.rnd() * h, 20 + T.rnd() * 60, 10 + T.rnd() * 30); }
    });
    hullTex.wrapS = hullTex.wrapT = THREE.RepeatWrapping; hullTex.repeat.set(8, 3);
    var hullM = T.mat(0xffffff, {rough: 0.5, metal: 0.3, map: hullTex}), hullD = T.mat(0x9ea7b7, {rough: 0.45, metal: 0.4});
    var steel = T.mat(0x9aa3b5, {rough: 0.4, metal: 0.6}), steelD = T.mat(0x4f5668, {rough: 0.5, metal: 0.5});
    var winM = T.mat(0x2a2418, {emissive: 0xffd48a, ei: 0.85}), yellow = T.mat(0xf2b441, {rough: 0.4, metal: 0.3});
    var TONES = [0xff3b30, 0xffc233, 0x35d66b, 0x3f9bff, 0xff5fb0, 0xfff0c8];
    function band(wk) { return T.mat(wk.hex, {rough: 0.45, metal: 0.15}); }

    /* a row of lit windows along a face, skipping the hatches */
    function windows(x0, x1, y, z, tilt, skip) {
      for (var x = x0 + 0.6; x < x1 - 0.4; x += 0.85) {
        if (skip && skip.some(function (s) { return Math.abs(s - x) < 1.0; })) continue;
        T.box(ship, 0.42, 0.24, 0.06, winM, x, y, z, {rx: -tilt, shadow: false});
      }
    }
    /* the bulbs along the top edge of a section, sagging between their hooks */
    function garland(x0, x1, r) {
      var yTop = r * COS8, z = r * SIN8 + 0.25;
      for (var x = x0 + 0.3; x < x1; x += 0.45) {
        var u = ((x - x0) % 3.2) / 3.2;
        bulbPts.push(x, yTop + 0.15 - 0.45 * Math.sin(u * Math.PI), z);
        var c = new THREE.Color(TONES[bulbPts.length % TONES.length]); bulbCols.push(c.r, c.g, c.b);
      }
    }
    /* a section of hull, its rings in the part's colour, its hatches on two faces: on the side (even) and on the
     * slant above it (odd), staggered */
    function section(part, wk, xs) {
      var r = part.r, ap = r * COS8, s = ap * D45 + 0.02 * D45;
      T.hull(ship, part.x0, part.x1, r, r, hullM);
      [part.x0 + 0.35, part.x1 - 0.35].forEach(function (x) { T.hull(ship, x - 0.25, x + 0.25, r + 0.08, r + 0.08, band(wk)); });
      T.box(ship, part.x1 - part.x0 - 1.2, 0.22, 0.08, band(wk), (part.x0 + part.x1) / 2, -ap * D45 - 0.1, ap * D45 + 0.1, {rx: Math.PI / 4});
      xs.forEach(function (x, i) {
        if (i % 2) portes.door(wk, i, wk.days0[i].day, ship, x, s, s, {tilt: Math.PI / 4, drop: -1.0, win: []});
        else portes.door(wk, i, wk.days0[i].day, ship, x, 0, ap + 0.02, {drop: 1.0});
      });
      windows(part.x0, part.x1, -0.29 * r, ap + 0.01, 0, xs.filter(function (x, i) { return i % 2 === 0; }));
      windows(part.x0, part.x1, -ap * D45 - 0.35, ap * D45 - 0.35 + 0.03, -Math.PI / 4);
      garland(part.x0, part.x1, r);
    }
    function neck(x0, x1, r) {
      T.hull(ship, x0, x1, r, r, T.mat(0xb9c1ce, {rough: 0.45, metal: 0.35}));
      T.put(ship, new THREE.TorusGeometry(r + 0.15, 0.14, 6, 24), steelD, (x0 + x1) / 2, 0, 0, {ry: Math.PI / 2});
    }
    function xsOf(p) { var out = []; for (var i = 0; i < 6; i++) out.push(p.x0 + 1.6 + i * (p.x1 - p.x0 - 3.2) / 5); return out; }

    /* --- the engines and the wings, behind part 1 ------------------------------------------------------------ */
    (function () {
      T.hull(ship, -44, -36, 4.0, 4.6, hullD);
      /* the fin over the engines, and its beacon */
      var fin = new THREE.Shape();
      fin.moveTo(-44.5, 3.4); fin.lineTo(-47.2, 10.2); fin.lineTo(-43.2, 10.2); fin.lineTo(-33.5, 4.0); fin.lineTo(-44.5, 3.4);
      T.put(ship, new THREE.ExtrudeGeometry(fin, {depth: 0.36, bevelEnabled: false}), hullD, 0, 0, -0.18);
      T.box(ship, 3.6, 0.5, 0.42, T.mat(weeks[0].hex, {rough: 0.45, metal: 0.15}), -45.0, 9.2, 0);
      blinks.push(T.halo(ship, -46.8, 10.4, 0, 0xffffff, 1.4));
      [[0, 1.7, 0, 1.6], [0, -1.4, 2.0, 1.3], [0, -1.4, -2.0, 1.3]].forEach(function (n) {
        T.tubeX(ship, n[3] * 1.25, n[3], -47.6, -44, steelD, n[1], n[2], 16);
        var disc = T.put(ship, new THREE.CircleGeometry(n[3] * 1.1, 20), T.glow(0xbfe6ff), -47.65, n[1], n[2], {ry: -Math.PI / 2, shadow: false});
        disc.userData.keep = true;
        plumes.push({h: T.halo(ship, -60, n[1], n[2], 0x6fc8ff, 26, {tall: n[3] * 2.3}), base: 0.8});
        plumes.push({h: T.halo(ship, -52, n[1], n[2], 0xe0f4ff, 10, {tall: n[3] * 1.3}), base: 0.7});
        T.glowAt(T.halo(ship, -47.8, n[1], n[2], 0xe8f6ff, n[3] * 3.2), 1);
      });
      [1, -1].forEach(function (s) {
        var sh = new THREE.Shape();
        sh.moveTo(-25, s * 3.0); sh.lineTo(-37.5, s * 11.4); sh.lineTo(-44, s * 11.2); sh.lineTo(-41.5, s * 3.0); sh.lineTo(-25, s * 3.0);
        T.put(ship, new THREE.ExtrudeGeometry(sh, {depth: 0.35, bevelEnabled: false}), steel, 0, -2.6, 0, {rx: Math.PI / 2});
        T.tubeX(ship, 1.0, 0.85, -44, -33, hullM, -2.95, s * 11.2, 12);
        T.tubeX(ship, 1.25, 1.0, -45.4, -44, steelD, -2.95, s * 11.2, 12);
        blinks.push(T.halo(ship, -37.5, -2.8, s * 11.8, s > 0 ? 0x35ff7a : 0xff3b30, 1.0));
        plumes.push({h: T.halo(ship, -51, -2.95, s * 11.2, 0x7fd0ff, 12, {tall: 1.8}), base: 0.65});
        T.glowAt(T.halo(ship, -45.5, -2.95, s * 11.2, 0xcfeeff, 2.4), 0.9);
      });
    })();

    /* --- part 1, Words: the after deck, where the requests come in --------------------------------------------- */
    var capsules = [];
    (function () {
      var wk = weeks[0], p = PARTS[0], ap = p.r * COS8;
      section(p, wk, xsOf(p));
      /* the port under the deck, its lights; the capsules come up from behind, the first one wrapped as a gift */
      T.put(ship, new THREE.CylinderGeometry(1.0, 1.2, 0.5, 16), steelD, -29.5, -ap - 0.15, 0.6);
      var mouth = T.put(ship, new THREE.CircleGeometry(0.85, 20), T.mat(0x12182a, {emissive: 0x3a6fd8, ei: 0.7}), -29.5, -ap - 0.42, 0.6, {rx: Math.PI / 2, shadow: false});
      mouth.userData.keep = true;
      var from = V(-100, -16, 22), to = V(-29.5, -ap - 1.0, 0.6);
      for (var n = 0; n < 4; n++) {
        var cg = T.grp(site);
        cg.userData.keep = true;
        T.put(cg, new THREE.ConeGeometry(0.6, 1.0, 14), hullM, 0.5, 0, 0, {rz: -Math.PI / 2});
        T.put(cg, new THREE.CylinderGeometry(0.6, 0.6, 0.8, 14), steelD, -0.4, 0, 0, {rz: Math.PI / 2});
        blinks.push(T.halo(cg, -0.9, 0, 0, 0xffd36a, 0.9));
        if (n === 0) vie.gift(cg);
        capsules.push(cg);
      }
      var dir = to.clone().sub(from).normalize();
      anim.push(function (clock, reduced) {
        capsules.forEach(function (cg, n) {
          var u = reduced ? 0.2 + n * 0.2 : (clock * 0.025 + n / 4) % 1;
          cg.position.copy(from).lerp(to, u * 0.98);
          cg.quaternion.setFromUnitVectors(V(1, 0, 0), dir);
          cg.scale.setScalar(Math.max(0.01, u > 0.86 ? 1 - (u - 0.86) / 0.12 : 1));
        });
      });
      vie.tree(T.grp(ship, -29.5, ap, 0), 0);
    })();
    neck(-23, -21, 2.4);

    /* --- part 2, Proof: the lab deck ----------------------------------------------------------------------- */
    var redL, greenL;
    (function () {
      var wk = weeks[1], p = PARTS[1], ap = p.r * COS8;
      section(p, wk, xsOf(p));
      var glass = T.mat(0x8fe3c0, {rough: 0.15, metal: 0.1, emissive: 0x2fa070, ei: 0.45});
      [[-18.2, 1.7], [-11.6, 1.35]].forEach(function (d) {
        T.put(ship, new THREE.SphereGeometry(d[1], 18, 10, 0, TAU, 0, Math.PI / 2), glass, d[0], ap, 0);
        for (var k = 0; k < 4; k++) T.put(ship, new THREE.TorusGeometry(d[1] + 0.02, 0.05, 4, 20, Math.PI), steelD, d[0], ap, 0, {ry: k * Math.PI / 4});
        T.put(ship, new THREE.CylinderGeometry(d[1] + 0.15, d[1] + 0.15, 0.25, 18), steelD, d[0], ap + 0.05, 0);
      });
      /* the robot arm between the domes, turning slowly */
      var arm = T.grp(site, -14.8, ap, 0);
      arm.userData.keep = true;
      T.put(arm, new THREE.CylinderGeometry(0.45, 0.55, 0.5, 12), steelD, 0, 0.25, 0);
      var a1 = T.grp(arm, 0, 0.5, 0); a1.rotation.z = 0.5;
      T.box(a1, 0.3, 2.0, 0.3, yellow, 0, 1.0, 0);
      var a2 = T.grp(a1, 0, 2.0, 0); a2.rotation.z = -1.4;
      T.box(a2, 0.25, 1.6, 0.25, yellow, 0, 0.8, 0);
      T.ball(a2, 0.2, steelD, 0, 1.65, 0);
      /* the two lights of the test, on a mast at the back of the deck */
      T.rod(ship, [-20.2, ap, -0.8], [-20.2, ap + 2.6, -0.8], 0.06, steel);
      T.ball(ship, 0.18, T.glow(0xff4a3a), -20.2, ap + 2.6, -0.8);
      T.ball(ship, 0.18, T.glow(0x3ee07a), -20.2, ap + 2.1, -0.8);
      redL = T.halo(ship, -20.2, ap + 2.6, -0.8, 0xff4a3a, 1.6);
      greenL = T.halo(ship, -20.2, ap + 2.1, -0.8, 0x3ee07a, 1.6);
      anim.push(function (clock, reduced) {
        arm.rotation.y = reduced ? 0.4 : Math.sin(clock * 0.3) * 1.1;
        var on = reduced ? 1 : Math.sin(clock * 0.9) > -0.3 ? 1 : 0;
        T.glowAt(greenL, 0.9 * on); T.glowAt(redL, 0.9 * (1 - on));
      });
    })();
    neck(-8, -6, 2.4);

    /* --- part 3, Memory: the cargo spine ------------------------------------------------------------------- */
    (function () {
      var wk = weeks[2], p = PARTS[2];
      T.box(ship, p.x1 - p.x0, 2.2, 2.2, steelD, (p.x0 + p.x1) / 2, 0, 0);
      for (var x = p.x0; x <= p.x1; x += 1.3) T.put(ship, new THREE.TorusGeometry(1.75, 0.07, 4, 8), steel, x, 0, 0, {ry: Math.PI / 2});
      var cols = [wk.hex, 0x3f6fb0, 0xd98a3a, 0x8d95a6, 0x3f9a62, 0xc0504a, 0x6a5acd];
      function container(x, y, z, c, w) {
        T.box(ship, w, 2.3, 2.5, T.mat(c, {rough: 0.55, metal: 0.25}), x, y, z);
        var rib = T.mat(new THREE.Color(c).multiplyScalar(0.78).getHex(), {rough: 0.55, metal: 0.25});
        for (var k = -w / 2 + 0.3; k < w / 2; k += 0.45) T.box(ship, 0.08, 2.32, 2.52, rib, x + k, y, z);
      }
      [-3.6, 0.4, 4.4].forEach(function (x, i) {
        [[-1.35, 0, -0.5], [1.35, 1, 0.9]].forEach(function (row) {
          var n = i * 2 + row[1];
          container(x + row[2], row[0], 2.5, cols[n % cols.length], 3.2);
          portes.door(wk, n, wk.days0[n].day, ship, x + row[2], row[0], 3.77, {size: 0.9, drop: row[1] ? -1.05 : 1.05, win: []});
        });
        container(x + 0.4, 2.6, 0, cols[(i + 3) % cols.length], 3.0);
        container(x - 0.2, 0, -2.5, cols[(i + 5) % cols.length], 3.4);
      });
      /* the gantry along the top, moving a crate from one end to the other */
      [p.x0 + 0.3, p.x1 - 0.3].forEach(function (x) { T.box(ship, 0.25, 5.0, 0.25, steel, x, 3.7, -1.3); T.box(ship, 0.25, 5.0, 0.25, steel, x, 3.7, 1.3); });
      [-1.3, 1.3].forEach(function (z) { T.box(ship, p.x1 - p.x0, 0.25, 0.25, steel, (p.x0 + p.x1) / 2, 6.2, z); });
      var gantry = T.grp(site, 0.5, 6.2, 0);
      gantry.userData.keep = true;
      T.box(gantry, 0.4, 0.4, 3.0, yellow, 0, 0, 0);
      T.rod(gantry, [0, 0, 0], [0, -0.9, 0], 0.04, steelD);
      T.box(gantry, 1.4, 0.9, 1.1, T.mat(0xd98a3a, {rough: 0.6}), 0, -1.35, 0);
      anim.push(function (clock, reduced) { gantry.position.x = reduced ? 0.5 : 0.5 + Math.sin(clock * 0.2) * 5.2; });
    })();
    neck(7, 9, 2.4);

    /* --- part 4, Orchestration: the command deck, the bow, the escort ----------------------------------------- */
    var starAt, fleet = [], beams = [];
    (function () {
      var wk = weeks[3], p = PARTS[3], ap = p.r * COS8;
      section(p, wk, xsOf(p));
      /* the bow: a long nose, its ring of antennas, the dish under the chin */
      T.hull(ship, 22, 33, 3.6, 1.0, hullM);
      T.hull(ship, 33, 37.5, 1.0, 0.15, steel);
      T.hull(ship, 22.1, 22.6, 3.7, 3.68, band(wk));
      for (var k = 0; k < 8; k++) {
        var a = k * TAU / 8 + Math.PI / 8, rr = 1.6;
        T.rod(ship, [30.5, Math.cos(a) * rr, Math.sin(a) * rr], [34.5, Math.cos(a) * rr * 1.7, Math.sin(a) * rr * 1.7], 0.05, steel);
        blinks.push(T.halo(ship, 34.5, Math.cos(a) * rr * 1.7, Math.sin(a) * rr * 1.7, 0x7ad7ff, 0.6));
      }
      T.rod(ship, [26, -2.4, 0], [27.4, -3.8, 0], 0.18, steelD);
      var dish = T.put(ship, new THREE.SphereGeometry(1.5, 20, 8, 0, TAU, 0, Math.PI / 4.5), T.mat(0xf0f2f5, {rough: 0.35, metal: 0.3}), 27.5, -3.9, 0, {rz: -Math.PI / 2});
      dish.material.side = THREE.DoubleSide;
      /* the bridge, on the top deck, its windows lit all round, its mast: the star of the 24th on top */
      T.box(ship, 6.4, 1.2, 3.6, hullM, 16.6, ap + 0.5, 0);
      T.box(ship, 4.6, 1.4, 3.0, T.mat(0xb9c1ce, {rough: 0.45, metal: 0.35}), 16.8, ap + 1.75, 0);
      T.box(ship, 4.7, 0.42, 3.1, T.mat(0x2a2418, {emissive: 0xffd48a, ei: 0.9}), 16.8, ap + 1.85, 0);
      T.box(ship, 5.0, 0.2, 3.3, steelD, 16.8, ap + 2.5, 0);
      T.rod(ship, [16.2, ap + 2.5, 0], [16.2, ap + 6.6, 0], 0.1, steel);
      T.rod(ship, [15.4, ap + 5.0, 0], [17.0, ap + 5.0, 0], 0.05, steel);
      starAt = V(16.2, ap + 7.1, 0);
      blinks.push(T.halo(ship, 16.2, ap + 6.65, 0, 0xff6a5a, 0.8));
      /* the escort: small ships of different shapes in formation, the bridge's orders running to them */
      [[6, 12, -7, 1.0], [26, 11, 8, 0.8], [-2, 11, 7, 0.85], [32, -8, 9, 0.7], [12, -10, -8, 0.9]].forEach(function (f, n) {
        var g = T.grp(site, f[0], f[1], f[2]);
        g.userData.keep = true; g.scale.setScalar(f[3]);
        T.put(g, new THREE.ConeGeometry(0.8, 3.2, 6), [hullM, steel][n % 2], 1.0, 0, 0, {rz: -Math.PI / 2});
        T.box(g, 1.6, 0.7, 1.4, steelD, -0.9, 0, 0);
        if (n % 2) T.box(g, 1.4, 0.12, 4.0, band(wk), -0.7, 0, 0); else T.box(g, 1.2, 2.4, 0.12, band(wk), -0.8, 0.2, 0);
        T.glowAt(T.halo(g, -1.9, 0, 0, 0x9fd8ff, 1.6), 0.9);
        fleet.push({g: g, base: V(f[0], f[1], f[2]), ph: n * 1.7, pl: T.halo(g, -4.2, 0, 0, 0x7fd0ff, 4.5, {tall: 0.6})});
        var bm = new THREE.Mesh(new THREE.CylinderGeometry(0.025, 0.025, 1, 6, 1, true), new THREE.MeshBasicMaterial({color: 0xffd36a,
          transparent: true, opacity: 0.15, blending: THREE.AdditiveBlending, depthWrite: false}));
        site.add(bm);
        beams.push({m: bm, from: V(16.2, ap + 6.0, 0), to: g.position, ph: n});
      });
      var d = V(0, 0, 0);
      anim.push(function (clock, reduced) {
        fleet.forEach(function (f) {
          f.g.position.copy(f.base);
          if (!reduced) { f.g.position.y += Math.sin(clock * 0.6 + f.ph) * 0.5; f.g.position.x += Math.sin(clock * 0.25 + f.ph) * 1.2; }
          f.g.rotation.x = reduced ? 0 : Math.sin(clock * 0.5 + f.ph) * 0.12;
          T.glowAt(f.pl, reduced ? 0.7 : 0.55 + 0.25 * Math.sin(clock * 13 + f.ph));
        });
        beams.forEach(function (b) {
          d.copy(b.to).sub(b.from);
          b.m.position.copy(b.from).addScaledVector(d, 0.5);
          b.m.scale.set(1, d.length(), 1);
          b.m.quaternion.setFromUnitVectors(T.UP, d.normalize());
          b.m.material.opacity = reduced ? 0.12 : 0.04 + 0.16 * Math.max(0, Math.sin(clock * 1.4 - b.ph));
        });
      });
    })();

    /* the bulbs of the garlands, in one cloud */
    var g = new THREE.BufferGeometry();
    g.setAttribute('position', new THREE.Float32BufferAttribute(bulbPts, 3));
    g.setAttribute('color', new THREE.Float32BufferAttribute(bulbCols, 3));
    var bulbs = new THREE.Points(g, new THREE.PointsMaterial({size: 0.38, vertexColors: true, map: T.glowTex, transparent: true,
      depthWrite: false, blending: THREE.AdditiveBlending}));
    bulbs.userData.keep = true;
    ship.add(bulbs);

    T.bake(ship);
    return {anim: anim, blinks: blinks, plumes: plumes, bulbs: bulbs, starAt: starAt,
            mids: PARTS.map(function (p) { return (p.x0 + p.x1) / 2; })};
  }

  global.VaisseauCoque = {build: build, PARTS: PARTS};
})(window);
