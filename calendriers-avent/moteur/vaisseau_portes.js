/* The ship's 24 hatches: a sealed door per day, its lamp, its number tag, the swing when it opens.
 *
 * Steel, the number in the part's colour, a lamp red (locked), amber (may open) or green (open); nothing of the day's
 * idea shows outside. The author, 02-12: « et les portes sur le vaisseau peut etre plus varié !!! ». So each section
 * has its own kind of door, and each day its own decoration:
 *
 *   week 1, Words          round airlocks, two portholes
 *   week 2, Proof          square lab doors, a window and a code pad
 *   week 3, Memory         tall cargo doors, hazard stripes, ribs
 *   week 4, Orchestration  octagonal bridge hatches, bolted
 *
 *   decorations, by day    a wreath, a sprig of holly, a string of lights round the frame, a ribbon and its bow
 *
 * A hatch may lean back (`tilt`) to sit flat on a slanted face of the hull.
 * `VaisseauPortes.make(T, vie)` returns `{door, pose, recs, byDay, pickables}`.
 */
(function (global) {
  'use strict';

  /* a door's outline: its half width and half height, the outline of its leaf (round or not), its portholes */
  var KINDS = [
    {name: 'airlock', hw: 0.55, hh: 0.55, round: 28, win: [[-1.0, 0.32], [1.0, 0.32]]},
    {name: 'lab', hw: 0.52, hh: 0.6, win: []},
    {name: 'cargo', hw: 0.46, hh: 0.72, win: []},
    {name: 'bridge', hw: 0.57, hh: 0.57, round: 8, win: [[-1.05, 0], [1.05, 0]]}
  ];
  var LIGHTS = [0xff3b30, 0xffc233, 0x35d66b, 0x3f9bff, 0xff5fb0, 0xfff0c8];

  function make(T, vie) {
    var THREE = T.THREE, TAU = T.TAU, V = T.V, site = T.site;
    var recs = [], byDay = {}, pickables = [];
    var HIDDEN = new THREE.MeshBasicMaterial({transparent: true, opacity: 0, depthWrite: false});
    var frameM = T.mat(0x4f5668, {rough: 0.35, metal: 0.6}), darkM = T.mat(0x2a303d, {rough: 0.5, metal: 0.5});
    var holly = T.mat(0x1f6b3a, {rough: 0.7}), berry = T.mat(0xd2382c, {rough: 0.4}), ribbonM = T.mat(0xc8242c, {rough: 0.45});

    function keep(me) { me.userData.keep = true; return me; }
    /* the leaf's shape, centred: a disc of `round` sides, or a box */
    function leafGeo(k, grow) {
      if (k.round) {
        var g = new THREE.CircleGeometry(k.hw + grow, k.round);
        if (k.round === 8) g.rotateZ(Math.PI / 8);
        return g;
      }
      return new THREE.PlaneGeometry(2 * (k.hw + grow), 2 * (k.hh + grow));
    }
    /* the frame round the leaf: a ring for a round door, four bars for a square one */
    function frame(hatch, k, tone) {
      var ringM = k.name === 'lab' || k.name === 'cargo' ? T.mat(tone, {rough: 0.45, metal: 0.25}) : frameM;
      if (k.round) {
        var ring = new THREE.TorusGeometry(k.hw + 0.05, 0.08, 6, k.round === 8 ? 8 : 32);
        if (k.round === 8) ring.rotateZ(Math.PI / 8);
        keep(T.put(hatch, ring, ringM, 0, 0, 0.03, {shadow: false}));
        var back = new THREE.CylinderGeometry(k.hw + 0.11, k.hw + 0.11, 0.16, k.round === 8 ? 8 : 28);
        keep(T.put(hatch, back, darkM, 0, 0, -0.04, {rx: Math.PI / 2, ry: k.round === 8 ? Math.PI / 8 : 0, shadow: false}));
        return;
      }
      var w = k.hw + 0.09, h = k.hh + 0.09;
      keep(T.box(hatch, 2 * w + 0.16, 0.16, 0.12, ringM, 0, h, 0.03, {shadow: false}));
      keep(T.box(hatch, 2 * w + 0.16, 0.16, 0.12, ringM, 0, -h, 0.03, {shadow: false}));
      keep(T.box(hatch, 0.16, 2 * h, 0.12, ringM, -w, 0, 0.03, {shadow: false}));
      keep(T.box(hatch, 0.16, 2 * h, 0.12, ringM, w, 0, 0.03, {shadow: false}));
      keep(T.box(hatch, 2 * w, 2 * h, 0.14, darkM, 0, 0, -0.05, {shadow: false}));
      if (k.name === 'lab') keep(T.box(hatch, 0.16, 0.26, 0.05, darkM, w + 0.22, 0.05, 0.03, {shadow: false}));      /* the code pad */
    }
    /* what a day hangs on its door */
    function dress(hatch, k, day) {
      var kind = day % 4, top = k.hh + 0.09;
      if (kind === 0) {
        if (k.round) { vie.wreath(hatch); return; }
        keep(T.put(hatch, new THREE.TorusGeometry(0.24, 0.06, 6, 20), holly, 0, top - 0.42, 0.14, {shadow: false}));
        keep(T.box(hatch, 0.1, 0.07, 0.04, berry, 0, top - 0.66, 0.18, {shadow: false}));
      } else if (kind === 1) {      /* holly on the top left corner */
        var x = -k.hw + 0.05, y = top - 0.05;
        [-0.5, 0.6].forEach(function (a) { keep(T.box(hatch, 0.26, 0.1, 0.03, holly, x + Math.cos(a) * 0.14, y + Math.sin(a) * 0.1, 0.16, {rz: a, shadow: false})); });
        [[0, 0], [0.07, -0.05], [-0.06, -0.06]].forEach(function (b) { keep(T.ball(hatch, 0.045, berry, x + b[0], y + b[1] - 0.02, 0.2, {shadow: false})); });
      } else if (kind === 2) {      /* a string of lights round the frame */
        var n = 14;
        for (var i = 0; i < n; i++) {
          var t = i / n, px, py;
          if (k.round) { px = Math.cos(t * TAU) * (k.hw + 0.2); py = Math.sin(t * TAU) * (k.hw + 0.2); }
          else {
            var per = 4 * (k.hw + k.hh) + 0.8, s = t * per, W = k.hw + 0.2, H = k.hh + 0.2;
            if (s < 2 * W) { px = -W + s; py = H; } else if ((s -= 2 * W) < 2 * H) { px = W; py = H - s; }
            else if ((s -= 2 * H) < 2 * W) { px = W - s; py = -H; } else { px = -W; py = -H + (s - 2 * W); }
          }
          keep(T.put(hatch, new THREE.SphereGeometry(0.045, 8, 6), T.glow(LIGHTS[(i + day) % LIGHTS.length]), px, py, 0.1, {shadow: false}));
        }
      } else {      /* a ribbon across the leaf (drawn on it) and its bow on top */
        var bow = keep(T.grp(hatch, 0, k.hh * 0.15, 0.12));
        [-1, 1].forEach(function (s) { keep(T.box(bow, 0.2, 0.13, 0.05, ribbonM, s * 0.12, 0, 0, {rz: s * 0.45, shadow: false})); });
        keep(T.ball(bow, 0.05, ribbonM, 0, 0, 0.02, {shadow: false}));
      }
    }

    /* a sealed door in the frame `p` at (x, y, z), its front toward local +z; o: size, yaw, tilt (leans it back so
     * it faces up as much), hit [w, h, d], drop (tag below the door; negative: above) */
    function door(wk, idx, day, p, x, y, z, o) {
      o = o || {};
      var k = KINDS[wk.i % KINDS.length], size = o.size || 1;
      var hatch = T.grp(p, x, y, z, o.yaw || 0);
      if (o.tilt) hatch.rotation.x = -o.tilt;
      hatch.scale.setScalar(size);
      hatch.userData.keep = true;
      var winM = new THREE.MeshStandardMaterial({color: 0x1c2232, emissive: 0xffc27a, emissiveIntensity: 0, roughness: 0.3, metalness: 0.2});
      (o.win || k.win).forEach(function (wp) {
        keep(T.put(hatch, new THREE.CircleGeometry(0.16, 16), winM, wp[0], wp[1], 0.04, {shadow: false}));
      });
      frame(hatch, k, wk.hex);
      dress(hatch, k, day);
      var innerM = new THREE.MeshBasicMaterial({color: 0xffe3b4, transparent: true, opacity: 0});
      keep(T.put(hatch, leafGeo(k, 0), innerM, 0, 0, 0.05, {shadow: false}));
      var c = document.createElement('canvas'); c.width = 256; c.height = Math.round(256 * k.hh / k.hw);
      var doorTex = new THREE.CanvasTexture(c); doorTex.encoding = THREE.sRGBEncoding;
      var doorM = new THREE.MeshStandardMaterial({color: 0xffffff, map: doorTex, emissive: 0xffffff, emissiveMap: doorTex,
        emissiveIntensity: 0.25, roughness: 0.5, metalness: 0.3, side: THREE.DoubleSide});
      var hinge = keep(T.grp(hatch, -k.hw, 0, 0.09));
      keep(T.put(hinge, leafGeo(k, 0), doorM, k.hw, 0, 0, {shadow: false}));
      var lampM = new THREE.MeshBasicMaterial({color: 0xe0584f});
      var lampY = k.hh + (k.round ? 0.25 : 0.3);
      keep(T.put(hatch, new THREE.SphereGeometry(0.09, 10, 8), lampM, 0, lampY, 0.06, {shadow: false}));
      hatch.updateWorldMatrix(true, true);
      var hatchAt = hatch.localToWorld(V(0, 0, 0.06));
      var face = hatch.localToWorld(V(0, 0, 1)).sub(hatch.localToWorld(V(0, 0, 0))).normalize();
      var lampAt = hatch.localToWorld(V(0, lampY, 0.06));
      var lampGlow = T.halo(site, lampAt.x, lampAt.y, lampAt.z, 0xffc27a, 1.1);
      var flash = T.halo(site, hatchAt.x, hatchAt.y, hatchAt.z, 0xffe3b4, 3);
      var hs = o.hit || [2.4, 2.4, 1.6];
      var hit = new THREE.Mesh(new THREE.BoxGeometry(hs[0], hs[1], hs[2]), HIDDEN);
      hit.position.set(0, 0, -hs[2] / 2 + 0.2); hatch.add(hit);
      hit.userData.day = day; pickables.push(hit);
      var slot = hatch.localToWorld(V(0, 0, -0.9));
      var drop = (o.drop == null ? 1.05 : o.drop) + (o.drop < 0 ? -1 : 1) * (k.hh - 0.55);
      var tc = document.createElement('canvas'); tc.width = tc.height = 128;
      var tex = new THREE.CanvasTexture(tc); tex.encoding = THREE.sRGBEncoding;
      var r = {day: day, week: wk, idx: idx, body: hatch, hinge: hinge, innerM: innerM, winM: winM, doorM: doorM, lampM: lampM,
               lampGlow: lampGlow, flash: flash, slot: slot, hatchAt: hatchAt, face: face, state: '', painted: false,
               t: 0, goal: 0, shake: 0, hover: 0,
               at: hatchAt.clone().addScaledVector(face, 1.2 * size).add(V(0, -drop * size, 0))};
      r.drawDoor = function () {
        var g = c.getContext('2d'), st = r.state, W = c.width, H = c.height, cx = W / 2, cy = H / 2;
        g.clearRect(0, 0, W, H);
        var gr = g.createRadialGradient(cx * 0.86, cy * 0.78, 10, cx, cy, Math.max(W, H) * 0.6);
        gr.addColorStop(0, '#f4f6fa'); gr.addColorStop(1, st === 'locked' ? '#8d95a6' : '#c9d0dc');
        g.fillStyle = gr; g.fillRect(0, 0, W, H);
        g.strokeStyle = '#6b7385'; g.fillStyle = '#5d6577'; g.lineWidth = 6;
        var b, a;
        if (k.name === 'airlock') {
          g.beginPath(); g.arc(cx, cy, 96, 0, TAU); g.stroke();
          for (b = 0; b < 8; b++) { a = b * TAU / 8; g.beginPath(); g.arc(cx + Math.cos(a) * 112, cy + Math.sin(a) * 112, 6, 0, TAU); g.fill(); }
        } else if (k.name === 'bridge') {
          g.beginPath();
          for (b = 0; b < 8; b++) { a = Math.PI / 8 + b * TAU / 8; g[b ? 'lineTo' : 'moveTo'](cx + Math.cos(a) * 100, cy + Math.sin(a) * 100); }
          g.closePath(); g.stroke();
          for (b = 0; b < 16; b++) { a = b * TAU / 16; g.beginPath(); g.arc(cx + Math.cos(a) * 116, cy + Math.sin(a) * 116, 5, 0, TAU); g.fill(); }
        } else if (k.name === 'lab') {
          g.strokeRect(18, 18, W - 36, H - 36);
          g.fillStyle = '#26324a'; g.fillRect(cx - 52, 34, 104, 46);                     /* the window, high up */
          g.fillStyle = 'rgba(160,220,255,.5)'; g.fillRect(cx - 46, 40, 40, 34);
          g.fillStyle = '#5d6577'; g.fillRect(W - 46, cy - 8, 26, 16);                   /* the handle */
        } else {
          g.fillStyle = '#f2b441'; g.fillRect(0, 0, W, 30); g.fillRect(0, H - 30, W, 30);
          g.fillStyle = '#26282e';
          for (b = -2; b < 12; b++) {
            g.beginPath(); g.moveTo(b * 30, 30); g.lineTo(b * 30 + 15, 30); g.lineTo(b * 30 + 45, 0); g.lineTo(b * 30 + 30, 0); g.fill();
            g.beginPath(); g.moveTo(b * 30, H); g.lineTo(b * 30 + 15, H); g.lineTo(b * 30 + 45, H - 30); g.lineTo(b * 30 + 30, H - 30); g.fill();
          }
          g.strokeStyle = '#7b8396'; g.lineWidth = 4;
          for (b = 1; b < 5; b++) { g.beginPath(); g.moveTo(b * W / 5, 40); g.lineTo(b * W / 5, H - 40); g.stroke(); }
        }
        if (day % 4 === 3) {      /* the ribbon under the bow */
          g.fillStyle = st === 'locked' ? '#8a2a2e' : '#c8242c';
          g.fillRect(cx - 14, 0, 28, H); g.fillRect(0, cy - 14 - H * 0.075, W, 28);
        }
        g.fillStyle = st === 'locked' ? '#4f5668' : wk.css;
        /* upright: in the italic, a small 3 reads as a 5 (seen in the captures of 02-12) */
        g.font = '800 ' + (day > 9 ? 112 : 132) + 'px Fraunces, Georgia, serif';
        g.textAlign = 'center'; g.textBaseline = 'middle';
        if (k.name !== 'airlock' && k.name !== 'bridge') { g.lineWidth = 10; g.strokeStyle = 'rgba(244,246,250,.92)'; g.strokeText(String(day), cx, cy + 10); }
        g.fillText(String(day), cx, cy + 10);
        doorTex.needsUpdate = true;
      };
      r.drawTag = function () {
        var g = tc.getContext('2d'), st = r.state;
        g.clearRect(0, 0, 128, 128);
        g.beginPath(); g.arc(64, 64, 52, 0, TAU);
        if (st === 'open') { g.fillStyle = wk.css; g.fill(); g.lineWidth = 7; g.strokeStyle = '#ffffff'; g.stroke(); g.fillStyle = '#ffffff'; }
        else if (st === 'ready') { g.fillStyle = '#fff6dc'; g.fill(); g.lineWidth = 8; g.strokeStyle = '#f2b441'; g.stroke(); g.fillStyle = '#2a1c14'; }
        else {
          g.fillStyle = 'rgba(20,26,52,.7)'; g.fill();
          g.setLineDash([10, 7]); g.lineWidth = 5; g.strokeStyle = 'rgba(255,255,255,.85)'; g.stroke(); g.setLineDash([]);
          g.fillStyle = 'rgba(255,255,255,.95)';
        }
        g.font = '800 ' + (day > 9 ? 58 : 68) + 'px Fraunces, Georgia, serif';
        g.textAlign = 'center'; g.textBaseline = 'middle';
        g.fillText(String(day), 64, 69);
        tex.needsUpdate = true;
        r.drawDoor();
      };
      r.ring = T.halo(site, r.at.x, r.at.y, r.at.z, 0xffcf6a, 1, {depth: false});
      r.ring.renderOrder = 8;
      r.tag = new THREE.Sprite(new THREE.SpriteMaterial({map: tex, transparent: true, depthWrite: false, depthTest: false}));
      r.tag.renderOrder = 9; r.tag.userData.day = day; r.tag.position.copy(r.at);
      site.add(r.tag); pickables.push(r.tag);
      recs.push(r); byDay[day] = r; wk.days.push(r);
      return r;
    }

    /* a hatch opens: the door swings out on its hinge, the inside lights, the portholes warm */
    function pose(r) {
      var t = r.t, k = T.ease(t);
      r.hinge.rotation.y = -1.95 * k;
      r.innerM.opacity = 0.95 * T.step(0.05, 0.5, t);
      r.winM.emissiveIntensity = 0.9 * k;
      r.lampM.color.setHex(r.state === 'open' ? 0x2fb67e : r.state === 'ready' ? 0xf2b441 : 0xe0584f);
      T.glowAt(r.flash, t > 0 && t < 1 ? Math.sin(t * Math.PI) * 0.55 : 0);
    }

    return {door: door, pose: pose, recs: recs, byDay: byDay, pickables: pickables};
  }

  global.VaisseauPortes = {make: make};
})(window);
