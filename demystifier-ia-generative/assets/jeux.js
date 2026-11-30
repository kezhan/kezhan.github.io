// Les petits jeux des pages. Chacun se pose sur un élément [data-jeu], sans rien appeler d'extérieur.
(function () {
  var esc = function (s) { return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;"); };

  // ---- Ce que l'assistant relit à chaque échange
  var ctx = document.querySelector('[data-jeu="contexte"]');
  if (ctx) {
    var ECHANGES = [
      ["Résume ce rapport d'expertise.", "Incendie du 14 mars 2026 à Bréville, 4,7 M€ de dommages estimés."],
      ["Quel est le montant des pertes d'exploitation ?", "820 000 €, à confirmer sur les comptes 2026."],
      ["Et la franchise ?", "50 000 €."],
      ["Rédige un mail à mon responsable.", "Voici un projet de mail..."],
      ["Raccourcis.", "Voici une version en trois lignes..."],
      ["Merci !", "Avec plaisir."]
    ];
    var FENETRE = 5, tours = 0, memo = false;
    var zone = ctx.querySelector(".ctx"), jauge = ctx.querySelector(".ctx-jauge"), note = ctx.querySelector(".jeu-note");
    var dessiner = function () {
      var h = '<div class="ctx-bloc sys"><b>Prompt système</b><span>Le rôle et les consignes, écrits par l\'éditeur de l\'outil.</span></div>';
      if (memo) h += '<div class="ctx-bloc mem"><b>Mémoire</b><span>« Travaille en réassurance, préfère les réponses courtes. » Une note gardée par l\'outil, et redonnée.</span></div>';
      var debut = Math.max(0, tours - FENETRE);
      for (var i = 0; i < tours - 1; i++) {
        h += '<div class="ctx-bloc fil' + (i < debut ? " perdu" : "") + '"><b>Tour ' + (i + 1) + '</b><span>' + esc(ECHANGES[i][0]) + " " + esc(ECHANGES[i][1]) + "</span></div>";
      }
      if (tours) h += '<div class="ctx-bloc msg"><b>Votre message</b><span>' + esc(ECHANGES[tours - 1][0]) + "</span></div>";
      else h += '<div class="ctx-bloc msg"><b>Votre message</b><span>(rien encore : une conversation neuve)</span></div>';
      zone.innerHTML = h;
      var plein = Math.min(100, (tours / FENETRE) * 82 + (memo ? 10 : 6));
      jauge.firstElementChild.style.width = plein + "%";
      jauge.classList.toggle("pleine", tours > FENETRE - 1);
      ctx.querySelector("[data-act=suivant]").disabled = tours >= ECHANGES.length;
      note.textContent = !tours
        ? (memo ? "Une conversation neuve : le fil précédent a disparu. Seule la note de mémoire revient, parce que l'outil la redonne." : "Une conversation neuve : le modèle ne sait rien de la précédente. Ses poids n'ont pas bougé.")
        : tours > FENETRE ? "La fenêtre est pleine : les premiers tours sortent de ce qu'il relit, ou sont résumés. Il ne les « oublie » pas : ils ne lui sont plus redonnés."
        : "Au tour " + tours + ", il relit tout ce qui est au-dessus, même pour un petit mot. C'est tout ce qu'il sait de vous en ce moment.";
    };
    ctx.querySelector("[data-act=suivant]").addEventListener("click", function () { tours++; dessiner(); });
    ctx.querySelector("[data-act=neuve]").addEventListener("click", function () { tours = 0; dessiner(); });
    ctx.querySelector("[data-act=memoire]").addEventListener("change", function (e) { memo = e.target.checked; dessiner(); });
    dessiner();
  }

  // ---- La demande qui se précise
  var prec = document.querySelector('[data-jeu="precision"]');
  if (prec) {
    var ETAPES = [
      {nom: "Sans rien", ajout: "", demande: "Résume ce rapport.",
       revient: "Un incendie a touché l'entrepôt et l'atelier d'une société de cartonnage. Les dommages sont importants, et un sous-traitant pourrait être en cause.",
       dit: "Une réponse, et rien qu'on puisse utiliser : ni date, ni montant."},
      {nom: "+ l'objectif", ajout: "Je dois dire à mon responsable combien provisionner.", demande: "Résume ce rapport. ",
       revient: "Les dommages sont évalués à 4 700 000 €, soit 4 650 000 € après franchise. Les pertes d'exploitation, 820 000 €, restent à confirmer.",
       dit: "Les montants arrivent : le modèle sait maintenant à quoi sert le résumé."},
      {nom: "+ le contexte", ajout: "Je suis gestionnaire sinistres chez un réassureur. Le traité a une priorité de 2 M€, le rapport date du 15 avril.", demande: "Résume ce rapport. Je dois dire à mon responsable combien provisionner. ",
       revient: "Indemnité estimée à 4 650 000 €, au-dessus de la priorité de 2 M€ : le traité est touché. Le chiffre date du 15 avril, et une partie reste à confirmer.",
       dit: "Il répond à un réassureur, plus à n'importe qui. Le contexte, c'est ce que vous êtes seul à connaître."},
      {nom: "+ la forme", ajout: "Cinq lignes au plus, puis un tableau : montant, source. Si une information manque, écris « non indiqué ». Garde les réserves de l'experte.", demande: "Résume ce rapport. Je dois dire à mon responsable combien provisionner. Je suis gestionnaire sinistres chez un réassureur. Le traité a une priorité de 2 M€, le rapport date du 15 avril. ",
       revient: "Cinq lignes, puis un tableau : bâtiments 1 850 000 €, matériel 1 420 000 €, stocks 610 000 €, pertes d'exploitation 820 000 € (à confirmer), total 4 700 000 €. Partage de responsabilité : proposé à titre provisoire.",
       dit: "La réponse se contrôle ligne à ligne, et le silence a sa place : « non indiqué »."}
    ];
    var bar = prec.querySelector(".prec-etapes"), dem = prec.querySelector(".prompt"), rev = prec.querySelector(".prec-revient"), dit = prec.querySelector(".jeu-note");
    var aller = function (i) {
      Array.prototype.forEach.call(bar.children, function (b, k) { b.classList.toggle("on", k === i); });
      var e = ETAPES[i];
      dem.innerHTML = esc(e.demande) + (e.ajout ? '<span class="prec-ajout">' + esc(e.ajout) + "</span>" : "");
      rev.textContent = e.revient;
      dit.textContent = e.dit;
    };
    ETAPES.forEach(function (e, i) {
      var b = document.createElement("button");
      b.type = "button"; b.textContent = e.nom;
      b.addEventListener("click", function () { aller(i); });
      bar.appendChild(b);
    });
    aller(0);
  }

  // ---- Où coller quoi
  var ou = document.querySelector('[data-jeu="ou-coller"]');
  if (ou) {
    var CHOIX = {pub: "Outil public", ent: "Outil d'entreprise validé", avis: "Pas sans avis du DPO"};
    var CAS = [
      {t: "Un article de presse sur une tempête", r: "pub", p: "Rien de confidentiel : c'est déjà public."},
      {t: "Une question de cours : « qu'est-ce qu'une HbA1c ? »", r: "pub", p: "Aucune donnée de dossier. Une question générale n'engage personne, et la réponse se vérifie."},
      {t: "Une clause type, tirée d'un guide public, sans nom ni montant", r: "pub", p: "Le texte est public. Ce qui ne l'est pas, c'est la version négociée avec une cédante."},
      {t: "Le texte d'un traité signé avec une cédante", r: "ent", p: "Confidentialité contractuelle : le traité engage aussi l'autre partie. Il ne va que dans un outil dont le contrat dit où vont les données."},
      {t: "Un bordereau de sinistres, avec noms de sociétés et montants", r: "ent", p: "Données d'affaires, et parfois des personnes derrière les noms. Outil validé, et seulement ce qu'il faut."},
      {t: "Un rapport d'expertise avec les noms de l'assuré et des témoins", r: "ent", p: "Des données personnelles et un dossier en cours. L'outil validé, avec une raison de le traiter, et rien de plus que le nécessaire."},
      {t: "Un compte rendu médical nominatif", r: "avis", p: "Données de santé et secret médical. Même dans un outil d'entreprise, il faut que ce traitement soit prévu, avec le DPO et le médecin-conseil."},
      {t: "Le même compte rendu sans le nom, mais avec l'âge, la commune, le métier et une maladie rare", r: "avis", p: "Retirer le nom ne suffit pas : ces éléments ensemble peuvent désigner une personne. Ce n'est pas anonyme, et les mêmes règles s'appliquent."}
    ];
    var liste = ou.querySelector(".ou-liste"), bilan = ou.querySelector(".jeu-note"), rep = 0, bons = 0;
    CAS.forEach(function (c) {
      var d = document.createElement("div");
      d.className = "ou-ligne";
      d.innerHTML = '<div class="ou-haut"><span>' + esc(c.t) + '</span><div class="ou-choix">' +
        Object.keys(CHOIX).map(function (k) { return '<button type="button" data-k="' + k + '">' + esc(CHOIX[k]) + "</button>"; }).join("") +
        '</div></div><p class="ou-pourquoi" hidden></p>';
      d.querySelectorAll("button").forEach(function (b) {
        b.addEventListener("click", function () {
          var juste = b.getAttribute("data-k") === c.r;
          b.classList.add(juste ? "bon" : "faux");
          if (!juste) d.querySelector('[data-k="' + c.r + '"]').classList.add("bon");
          d.querySelectorAll("button").forEach(function (x) { x.disabled = true; });
          var p = d.querySelector(".ou-pourquoi"); p.hidden = false; p.textContent = c.p;
          rep++; if (juste) bons++;
          bilan.textContent = bons + " sur " + rep + (rep === CAS.length ? ". Ce classement est un point de départ : la règle qui vaut est celle de votre entreprise." : "");
        });
      });
      liste.appendChild(d);
    });
  }
})();
