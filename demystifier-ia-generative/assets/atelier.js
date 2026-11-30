// Les grilles de correction des ateliers. Une page déclare window.ATELIER, build.py y pose window.DOCUMENTS.
// Les documents et les réponses du modèle sont dans la démo de la journée (journee.html) ; ici, le participant
// contrôle ce que SON outil a rendu. Mode « grille » : chaque ligne remonte à son passage, cherché tel quel dans le
// document. Mode « clause » : deux versions alignées, le lecteur qualifie chaque écart.
(function () {
  const A = window.ATELIER, D = window.DOCUMENTS;
  const $ = (s, r) => (r || document).querySelector(s);
  const esc = s => String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");

  document.body.insertAdjacentHTML("afterbegin", `<div class="wrap" id="racine"><header class="top">
    <div class="qui"><span class="logo">${esc(A.lettre)}</span><div><b>${esc(A.titre)}</b><span>${esc(A.sous_titre)}</span></div></div>
    <a class="vers-demo" href="${esc(A.demo)}">La demande, et ce qu'un modèle a répondu</a></header></div>`);
  const racine = $("#racine");

  // ------------------------------------------------------------------
  // Mode grille
  // ------------------------------------------------------------------
  function modeGrille() {
    racine.insertAdjacentHTML("beforeend", `<div class="grille"><div class="col"><div class="carte"><h2>Les documents</h2>
        <p class="sub">Tous fictifs. Cliquez une ligne de la grille : le passage se surligne ici.</p>
        <div class="onglets" id="docs"></div><div class="doc" id="doc"></div></div></div>
      <div class="col"><div class="carte"><h2>La grille de correction</h2>
        <p class="sub">D'abord la réponse de votre outil, ensuite la grille, ligne par ligne. Cochez ce que votre outil a bien fait.</p>
        <div class="ligne-btn"><button class="btn plein" id="ligne-suivante">Ligne suivante</button><button class="btn" id="tout-afficher">Tout afficher</button><button class="btn" id="tout-cacher">Recommencer</button></div>
        <table class="tab-grille" id="grille" hidden><thead><tr><th>Champ</th><th>Valeur attendue</th><th>État</th><th>Fait</th></tr></thead><tbody></tbody></table>
        <div class="detail" id="detail" hidden></div><div class="bilan" id="bilan"></div></div></div></div>`);

    let courant = 0, passages = [];
    const zone = $("#docs");
    A.documents.forEach((d, i) => {
      const b = document.createElement("button");
      b.textContent = d.nom;
      b.addEventListener("click", () => { passages = []; montrer(i); });
      zone.appendChild(b);
    });
    function montrer(i) {
      courant = i;
      [...zone.children].forEach((b, k) => b.classList.toggle("on", k === i));
      let corps = esc(D[A.documents[i].fichier]);
      passages.forEach(p => { corps = corps.split(esc(p)).join(`<mark>${esc(p)}</mark>`); });
      $("#doc").innerHTML = corps;
      const m = $("#doc mark");
      if (m) m.scrollIntoView({block: "nearest"});
    }
    montrer(0);

    let n = 0;
    const corps = $("#grille tbody"), ETATS = {ok: "écrit tel quel", ecart: "à vérifier", absent: "absent du document"};
    function bilan() {
      const faits = corps.querySelectorAll("input:checked").length;
      $("#bilan").innerHTML = n ? `<b>${faits} sur ${A.grille.length}</b> cochés, ${n} ligne${n > 1 ? "s" : ""} affichée${n > 1 ? "s" : ""}.` + (n === A.grille.length ? " " + esc(A.morale) : "") : "";
    }
    function choisir(tr, l) {
      corps.querySelectorAll("tr").forEach(x => x.classList.remove("choisie"));
      tr.classList.add("choisie");
      passages = l.src || [];
      const ou = passages.length ? A.documents.findIndex(d => passages.some(p => D[d.fichier].includes(p))) : -1;
      montrer(ou >= 0 ? ou : courant);
      const det = $("#detail");
      det.hidden = false;
      det.textContent = l.note;
    }
    function ajouter() {
      if (n >= A.grille.length) return;
      const l = A.grille[n++];
      const tr = document.createElement("tr");
      tr.className = "ligne";
      tr.innerHTML = `<td class="champ">${esc(l.champ)}</td><td>${esc(l.valeur)}</td><td><span class="tag ${l.etat}">${ETATS[l.etat]}</span></td><td><input type="checkbox" aria-label="Mon outil l'a fait"></td>`;
      tr.addEventListener("click", e => { if (e.target.tagName !== "INPUT") choisir(tr, l); });
      tr.querySelector("input").addEventListener("change", bilan);
      corps.appendChild(tr);
      $("#grille").hidden = false;
      $("#ligne-suivante").disabled = n >= A.grille.length;
      $("#tout-afficher").disabled = n >= A.grille.length;
      choisir(tr, l);
      bilan();
    }
    $("#ligne-suivante").addEventListener("click", ajouter);
    $("#tout-afficher").addEventListener("click", () => { while (n < A.grille.length) ajouter(); });
    $("#tout-cacher").addEventListener("click", () => {
      n = 0; corps.innerHTML = ""; passages = []; $("#grille").hidden = true; $("#detail").hidden = true;
      $("#ligne-suivante").disabled = false; $("#tout-afficher").disabled = false; bilan(); montrer(0);
    });
  }

  // ------------------------------------------------------------------
  // Mode clause : l'écart mot à mot est calculé ici, par du code ordinaire. Il voit tout, il ne sait pas ce qui
  // compte. C'est le lecteur qui qualifie.
  // ------------------------------------------------------------------
  function ecartMots(a, b) {
    const x = a.split(/\s+/).filter(Boolean), y = b.split(/\s+/).filter(Boolean);
    const t = Array.from({length: x.length + 1}, () => new Array(y.length + 1).fill(0));
    for (let i = x.length - 1; i >= 0; i--) for (let j = y.length - 1; j >= 0; j--)
      t[i][j] = x[i] === y[j] ? t[i + 1][j + 1] + 1 : Math.max(t[i + 1][j], t[i][j + 1]);
    let i = 0, j = 0; const g = [], d = [];
    while (i < x.length || j < y.length) {
      if (i < x.length && j < y.length && x[i] === y[j]) { g.push(esc(x[i++])); d.push(esc(y[j++])); }
      else if (j >= y.length || (i < x.length && t[i + 1][j] >= t[i][j + 1])) g.push(`<del class="ecart">${esc(x[i++])}</del>`);
      else d.push(`<ins class="ecart">${esc(y[j++])}</ins>`);
    }
    return [g.join(" ").replace(/<\/del> <del class="ecart">/g, " "), d.join(" ").replace(/<\/ins> <ins class="ecart">/g, " ")];
  }

  // « 9.1 La cédante... » : chaque alinéa, par son numéro
  const alineas = texte => {
    const out = {};
    texte.split("\n").forEach(l => { const m = l.match(/^(\d+\.\d+)\s+(.*)$/); if (m) out[m[1]] = m[2]; });
    return out;
  };

  function modeClause() {
    const v1 = alineas(D[A.fichier_v1]), v2 = alineas(D[A.fichier_v2]);
    racine.insertAdjacentHTML("beforeend", `<div class="carte"><h2>Forme ou fond ?</h2>
      <p class="sub">Le surlignage vient d'une simple comparaison de mots : il voit tout, et il ne sait pas ce qui compte. À vous de qualifier chaque écart, le commentaire s'ouvre ensuite. Clause fictive, écrite pour l'exercice.</p>
      <div style="overflow-x:auto"><table class="table-clause"><colgroup><col class="n"><col><col><col class="q"></colgroup>
      <thead><tr><th></th><th>${esc(A.nom_v1)}</th><th>${esc(A.nom_v2)}</th><th>Les écarts, un par un</th></tr></thead><tbody id="alineas"></tbody></table></div>
      <div class="bilan" id="bilan"></div></div>`);
    const corps = $("#alineas"), total = A.ecarts.length;
    let repondus = 0, bons = 0;
    Object.keys(v1).forEach(num => {
      const [g, d] = ecartMots(v1[num], v2[num]);
      const tr = document.createElement("tr");
      tr.innerHTML = `<td class="num">${esc(num)}</td><td>${g}</td><td>${d}</td><td class="ecarts"></td>`;
      const cellule = $(".ecarts", tr);
      A.ecarts.filter(e => e.alinea === num).forEach(e => {
        const bloc = document.createElement("div");
        bloc.className = "un-ecart";
        bloc.innerHTML = `<div class="nom-ecart">${esc(e.nom)}</div><div class="choix"><button data-r="forme">Forme</button><button data-r="fond">Fond</button></div><div class="commentaire" hidden></div>`;
        bloc.querySelectorAll("button").forEach(b => b.addEventListener("click", () => {
          const juste = b.dataset.r === e.nature;
          b.classList.add(juste ? "bon" : "faux");
          if (!juste) bloc.querySelector(`button[data-r="${e.nature}"]`).classList.add("bon");
          bloc.querySelectorAll("button").forEach(x => x.disabled = true);
          const com = $(".commentaire", bloc);
          com.hidden = false; com.textContent = e.commentaire;
          repondus++; if (juste) bons++;
          $("#bilan").innerHTML = `<b>${bons} sur ${repondus}</b> lectures justes.` + (repondus === total ? " " + esc(A.morale) : "");
        }));
        cellule.appendChild(bloc);
      });
      corps.appendChild(tr);
    });
  }

  (A.mode === "clause" ? modeClause : modeGrille)();
  document.documentElement.setAttribute("data-pret", "1");
})();
