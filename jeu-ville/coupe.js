/* Inside a room the eye stays as far behind the hero as in the street: it may even stand behind the wall. Whatever comes between the two is cut away: the wall, its shelves, a piece of furniture.
 * const C = coupe(THREE, rendu) ; C.entre(room, hero) once the room is there ; C.pas(dt, eye, hero, view) at each picture ; C.ote() to see everything again */
export function coupe(THREE, rendu) {
  const loin = 1e4, N = (x, z) => new THREE.Plane(new THREE.Vector3(x, 0, z), loin), face = N(0, -1), cote = N(1, 0), fond = N(0, 1), L = [face, cote, fond], ray = new THREE.Raycaster(), A = new THREE.Vector3(), B = new THREE.Vector3(); let salle = null, corps = [], gens = [], k = 9, gene = false, tour = 0, vus = 0;
  rendu.localClippingEnabled = true;
  const a = (o, m) => { for (let q = o; q; q = q.parent) if (q === m) return true; return false; };
  function equiper(moi) { const sol = []; corps = []; salle.scene.traverse(o => { if (!o.isMesh && !o.isSprite || !o.material || a(o, moi)) return; (Array.isArray(o.material) ? o.material : [o.material]).forEach(m => { if (/Plane|Circle/.test(o.geometry.type) && abs(o.rotation.x + Math.PI / 2) < .01 && o.position.y < .05) { sol.push(o); return; } if (m.clippingPlanes !== L) { m.clippingPlanes = L; m.needsUpdate = true; } }); if (o.isMesh && !o.isSkinnedMesh && !sol.includes(o) && !(o.material.transparent && o.material.opacity < .6)) corps.push(o); }); gens = tous().filter(q => q !== moi && !q.userData.piece && !q.isMesh && !q.isLight && q.children.length); vus = tous().length; }
  // a shop keeps all its furniture in one group (userData.piece): that is not a person, but the customers sitting in it are
  const tous = () => salle.scene.children.flatMap(q => q.userData.piece ? [q, ...q.children] : [q]), G = new THREE.Vector3();
  const rendre = () => gens.forEach(g => { if (g.userData.coupe) { g.visible = true; g.userData.coupe = 0; } });
  const { abs, min, max, hypot } = Math;
  return {
    entre(s, moi) { salle = s; k = 9; gene = false; equiper(moi);
      const c = new THREE.Mesh(new THREE.CircleGeometry(40, 32), new THREE.MeshBasicMaterial({ color: '#3a3f5c', fog: false })); c.rotation.x = -Math.PI / 2; c.position.set(0, -.03, -s.L / 2); s.scene.add(c); vus++; },      // the ground around, should the eye see beyond the floor
    pas(dt, cam, pos, oeil) { if (!salle) return; if (tous().length !== vus) equiper(oeil.moi); const X = cam.position.x, Z = cam.position.z, W = salle.W, P = salle.L, m = .74;
      cote.normal.x = X > 0 ? -1 : 1; cote.constant = abs(X) > W - m ? min(W - m, max(abs(pos.x) + .3, 0)) : loin; if (abs(X) > W - m) cote.constant = max(cote.constant, W - m);
      if (Z > -.4) { fond.normal.z = -1; fond.constant = -.16; } else if (Z < -P + .9) { fond.normal.z = 1; fond.constant = P - .9; } else fond.constant = loin;
      const dx = pos.x - X, dz = pos.z - Z, d = hypot(dx, dz) || 1; if (oeil.yeux || d < 1) { face.constant = loin; cote.constant = loin; fond.constant = loin; k = 9; rendre(); return; }
      if (tour++ % 5 === 0) { gene = false; for (const [e, y] of [[0, oeil.h], [-.45, oeil.h * .8], [.45, oeil.h * .8], [0, oeil.h * .45]]) { A.set(pos.x - dz / d * e, pos.y + y, pos.z + dx / d * e); B.copy(cam.position); const t = A.distanceTo(B); ray.set(A, B.sub(A).normalize()); ray.near = .15; ray.far = t; if (ray.intersectObjects(corps, false).length) { gene = true; break; } } }
      const but = gene ? .34 : max(.34, d - 1.4); k = min(k, d + .2); k += (but - k) * min(1, dt * (gene ? 14 : 5)); face.normal.set(dx / d, 0, dz / d); face.constant = k - (dx * pos.x + dz * pos.z) / d;
      gens.forEach(g => { g.getWorldPosition(G); const gx = pos.x - G.x, gz = pos.z - G.z, av = (gx * dx + gz * dz) / d, c = av > .2 && av < d && abs(gx * dz - gz * dx) / d < .75 || L.some(p => p.constant < loin && p.distanceToPoint(A.set(G.x, 0, G.z)) < .32); if (c && g.visible) { g.visible = false; g.userData.coupe = 1; } else if (!c && g.userData.coupe) { g.visible = true; g.userData.coupe = 0; } }); },      // nobody is cut in two: one is there, or not
    ote() { L.forEach(p => { p.constant = loin; }); rendre(); salle = null; corps = []; gens = []; }, get coupe() { return gene; },
    masque(cam, pos, y) { A.copy(cam.position); B.set(pos.x, pos.y + y, pos.z); const t = A.distanceTo(B); ray.set(A, B.sub(A).normalize()); ray.near = .05; ray.far = t - .3; return ray.intersectObjects([...corps, ...gens.filter(g => g.visible)], true).some(q => !L.some(p => p.constant < loin && p.distanceToPoint(q.point) < 0)); },      // for the robots: does something hide the hero ?
  };
}
