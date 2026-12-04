/* The ship's small tools: materials, shapes, merging, glows, boards (`scene_vaisseau.js` and its modules).
 *
 * `VaisseauOutils.make(THREE, site)` returns the helpers every part of the ship is built with; they are the ones of
 * the station (`scene_station_libre.js`), plus `hull`, an octagonal tube lying along x whose faces look straight
 * at +z, +y and their diagonals, so a hatch sits flat on a face.
 */
(function (global) {
  'use strict';

  function make(THREE, site) {
    var TAU = Math.PI * 2, UP = new THREE.Vector3(0, 1, 0);
    var seed = 20261224;
    function rnd() { seed = (seed * 16807) % 2147483647; return (seed - 1) / 2147483646; }
    function clamp(x, a, b) { return Math.max(a, Math.min(b, x)); }
    function ease(x) { x = clamp(x, 0, 1); return x < 0.5 ? 4 * x * x * x : 1 - Math.pow(-2 * x + 2, 3) / 2; }
    function step(a, b, x) { var t = clamp((x - a) / (b - a), 0, 1); return t * t * (3 - 2 * t); }
    function css(hex) { return '#' + ('000000' + hex.toString(16)).slice(-6); }
    function V(x, y, z) { return new THREE.Vector3(x, y, z); }

    var mats = {};
    function mat(color, o) {
      o = o || {};
      var key = o.own || o.map ? '' : [color, o.rough, o.metal, o.emissive, o.ei].join('|');
      if (key && mats[key]) return mats[key];
      var m = new THREE.MeshStandardMaterial({color: color, flatShading: true, roughness: o.rough == null ? 0.6 : o.rough,
        metalness: o.metal || 0, emissive: o.emissive || 0x000000, emissiveIntensity: o.ei == null ? 1 : o.ei, map: o.map || null});
      if (key) mats[key] = m;
      return m;
    }
    function glow(color) { return new THREE.MeshBasicMaterial({color: color}); }
    function put(p, geo, m, x, y, z, o) {
      var me = new THREE.Mesh(geo, m);
      me.position.set(x || 0, y || 0, z || 0);
      o = o || {};
      if (o.rx) me.rotation.x = o.rx;
      if (o.ry) me.rotation.y = o.ry;
      if (o.rz) me.rotation.z = o.rz;
      me.receiveShadow = o.shadow !== false;
      me.castShadow = o.shadow !== false && o.cast !== false;
      p.add(me);
      return me;
    }
    function box(p, w, h, d, m, x, y, z, o) { return put(p, new THREE.BoxGeometry(w, h, d), m, x, y, z, o); }
    function ball(p, r, m, x, y, z, o) { return put(p, new THREE.SphereGeometry(r, 18, 12), m, x, y, z, o); }
    /* an octagonal tube along x, from x0 (radius r0) to x1 (radius r1), flat faces toward +z and +y; o.sy squashes its
     * height, o.sz its depth (turned a quarter about z, the tube's own x is the world's height) */
    function hull(p, x0, x1, r0, r1, m, y, z, o) {
      o = o || {};
      var me = put(p, new THREE.CylinderGeometry(r1, r0, x1 - x0, 8, 1, false, Math.PI / 8), m, (x0 + x1) / 2, y || 0, z || 0, {rz: -Math.PI / 2});
      me.scale.x = o.sy || 1; me.scale.z = o.sz || 1;
      return me;
    }
    /* a round tube along x (nozzles, tanks) */
    function tubeX(p, r0, r1, x0, x1, m, y, z, seg) {
      return put(p, new THREE.CylinderGeometry(r1, r0, x1 - x0, seg || 18), m, (x0 + x1) / 2, y || 0, z || 0, {rz: -Math.PI / 2});
    }
    function rod(p, a, b, r, m) {
      var va = V(a[0], a[1], a[2]), vb = V(b[0], b[1], b[2]);
      var me = new THREE.Mesh(new THREE.CylinderGeometry(r, r, va.distanceTo(vb), 6), m);
      me.position.copy(va).add(vb).multiplyScalar(0.5);
      me.quaternion.setFromUnitVectors(UP, vb.clone().sub(va).normalize());
      me.castShadow = me.receiveShadow = true;
      p.add(me);
      return me;
    }
    function grp(p, x, y, z, ry) { var g = new THREE.Group(); g.position.set(x || 0, y || 0, z || 0); g.rotation.y = ry || 0; p.add(g); return g; }

    /* merge what was built under `root` into one mesh per material (what is marked `keep` stays apart) */
    function bake(root) {
      root.updateMatrixWorld(true);
      var inv = new THREE.Matrix4().copy(root.matrixWorld).invert();
      var sets = {}, gone = [];
      (function walk(n) {
        n.children.forEach(function (c) {
          if (c.userData.keep) return;
          if (c.isMesh && !c.material.transparent) {
            var key = c.material.uuid + (c.castShadow ? 'c' : '') + (c.receiveShadow ? 'r' : '');
            (sets[key] || (sets[key] = {m: c.material, cast: c.castShadow, recv: c.receiveShadow, list: []})).list.push(c);
            gone.push(c);
          } else if (c.isGroup) walk(c);
        });
      })(root);
      var mtx = new THREE.Matrix4(), nm = new THREE.Matrix3(), v = V(0, 0, 0), uv = new THREE.Vector2();
      Object.keys(sets).forEach(function (k) {
        var s = sets[k], pos = [], nor = [], uvs = [];
        s.list.forEach(function (me) {
          var g = me.geometry.index ? me.geometry.toNonIndexed() : me.geometry;
          mtx.multiplyMatrices(inv, me.matrixWorld); nm.getNormalMatrix(mtx);
          var P = g.attributes.position, N = g.attributes.normal, U = g.attributes.uv;
          for (var i = 0; i < P.count; i++) {
            v.fromBufferAttribute(P, i).applyMatrix4(mtx); pos.push(v.x, v.y, v.z);
            v.fromBufferAttribute(N, i).applyMatrix3(nm).normalize(); nor.push(v.x, v.y, v.z);
            if (U) { uv.fromBufferAttribute(U, i); uvs.push(uv.x, uv.y); } else uvs.push(0, 0);
          }
        });
        var g2 = new THREE.BufferGeometry();
        g2.setAttribute('position', new THREE.Float32BufferAttribute(pos, 3));
        g2.setAttribute('normal', new THREE.Float32BufferAttribute(nor, 3));
        g2.setAttribute('uv', new THREE.Float32BufferAttribute(uvs, 2));
        var out = new THREE.Mesh(g2, s.m);
        out.castShadow = s.cast; out.receiveShadow = s.recv; out.userData.keep = true;
        root.add(out);
      });
      gone.forEach(function (me) { me.parent.remove(me); me.geometry.dispose(); });
    }

    function drawn(w, h, paint) {
      var c = document.createElement('canvas'); c.width = w; c.height = h;
      paint(c.getContext('2d'), w, h);
      var t = new THREE.CanvasTexture(c);
      t.encoding = THREE.sRGBEncoding; t.anisotropy = 4;
      return t;
    }
    var glowTex = drawn(128, 128, function (g) {
      var r = g.createRadialGradient(64, 64, 0, 64, 64, 64);
      r.addColorStop(0, 'rgba(255,255,255,1)'); r.addColorStop(0.35, 'rgba(255,255,255,.45)'); r.addColorStop(1, 'rgba(255,255,255,0)');
      g.fillStyle = r; g.fillRect(0, 0, 128, 128);
    });
    function halo(p, x, y, z, color, size, o) {
      o = o || {};
      var s = new THREE.Sprite(new THREE.SpriteMaterial({map: o.map || glowTex, color: color, transparent: true, depthWrite: false,
        depthTest: o.depth !== false, blending: THREE.AdditiveBlending, opacity: 0}));
      s.position.set(x, y, z); s.scale.set(size, o.tall || size, 1); s.visible = false;
      p.add(s);
      return s;
    }
    function glowAt(s, k) { s.material.opacity = k; s.visible = k > 0.004; }

    /* a board facing the reader, who looks at the ship's side from a little above */
    var FACE = new THREE.Quaternion().setFromRotationMatrix(
      new THREE.Matrix4().lookAt(V(0, 0.42, 0.9).normalize(), V(0, 0, 0), UP));
    function board(p, text, x, y, z, color, width, o) {
      o = o || {};
      var h = o.h || 0.7, px = 64;
      var tex = drawn(Math.round(px * width / h), px, function (g, w, hh) {
        g.fillStyle = css(color); g.fillRect(0, 0, w, hh);
        g.strokeStyle = 'rgba(255,255,255,.8)'; g.lineWidth = 3; g.strokeRect(4, 4, w - 8, hh - 8);
        g.fillStyle = o.ink || '#ffffff'; g.font = '800 ' + Math.round(hh * 0.5) + 'px "JetBrains Mono", Consolas, monospace';
        g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(text, w / 2, hh / 2 + 2);
      });
      var me = new THREE.Mesh(new THREE.PlaneGeometry(width, h), new THREE.MeshStandardMaterial({map: tex, roughness: 0.7,
        emissive: 0xffffff, emissiveMap: tex, emissiveIntensity: o.lit || 0.35, side: THREE.DoubleSide}));
      me.position.set(x, y, z); me.quaternion.copy(o.flat ? new THREE.Quaternion() : FACE);
      me.userData.keep = true;
      p.add(me);
      return me;
    }

    return {THREE: THREE, TAU: TAU, UP: UP, V: V, rnd: rnd, clamp: clamp, ease: ease, step: step, css: css,
            mat: mat, glow: glow, put: put, box: box, ball: ball, hull: hull, tubeX: tubeX, rod: rod, grp: grp, bake: bake,
            drawn: drawn, glowTex: glowTex, halo: halo, glowAt: glowAt, board: board, site: site};
  }

  global.VaisseauOutils = {make: make};
})(window);
