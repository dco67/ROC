#!/usr/bin/env python3
"""
Captures d'écran reproductibles de « Comprendre la courbe ROC » pour le manuel.

Le script lance l'application (ou se connecte à une instance déjà ouverte),
la pilote comme le ferait un étudiant — choisir un scénario, déplacer un
curseur, cocher une case, changer d'onglet — puis enregistre les captures
dans chapters/images/. Chaque capture part d'une page fraîchement chargée :
l'échantillon est donc toujours l'échantillon de départ de l'application,
celui dont le manuel cite les chiffres.

Installation (une seule fois) :
    pip install playwright
    python -m playwright install chromium

Utilisation, depuis la racine du manuel :
    python captures/captures.py --app chemin/vers/ROC          # lance l'app
    python captures/captures.py --url http://127.0.0.1:8765    # app déjà ouverte
    python captures/captures.py --app ... --chapitre 04        # un seul chapitre
"""

import argparse
import re
import socket
import subprocess
import sys
import time
from pathlib import Path

from playwright.sync_api import sync_playwright

LARGEUR, HAUTEUR = 1440, 1250   # fenêtre identique pour toutes les captures
ECHELLE = 2                     # captures nettes (équivalent « Retina »)


# ---------------------------------------------------------------------------
# Pilotage de l'application
# ---------------------------------------------------------------------------

def attendre(page, pause=0.8):
    """Attendre que Shiny ait fini ses calculs, puis laisser les graphiques
    se dessiner."""
    page.wait_for_function(
        "() => window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() "
        "&& !document.documentElement.classList.contains('shiny-busy')",
        timeout=60_000,
    )
    time.sleep(pause)
    page.wait_for_function(
        "() => !document.documentElement.classList.contains('shiny-busy')",
        timeout=60_000,
    )


def onglet(page, titre):
    """Ouvrir un onglet de la rangée du bas par son libellé exact."""
    motif = re.compile(rf"^\s*{re.escape(titre)}\s*$")
    page.locator(".nav-tabs a").filter(has_text=motif).first.click()
    attendre(page)


def etude_de_cas(page, valeur):
    """Choisir une entrée du menu « Exploration libre ou étude de cas »."""
    page.evaluate("v => $('#case_study')[0].selectize.setValue(v)", valeur)
    attendre(page, 1.5)


def curseur(page, input_id, valeur):
    """Placer un curseur (ionRangeSlider) sur une valeur."""
    page.evaluate(
        """([id, v]) => {
            const s = $('#' + id).data('ionRangeSlider');
            s.update({from: v});
            $('#' + id).trigger('change');
        }""",
        [input_id, valeur],
    )
    attendre(page, 0.6)


def radio(page, input_id, valeur):
    """Cocher un bouton radio par sa valeur."""
    page.locator(f"#{input_id} input[value='{valeur}']").check(force=True)
    attendre(page, 0.8)


def cocher(page, input_id, etat=True):
    """Cocher ou décocher une case."""
    page.locator(f"#{input_id}").set_checked(etat)
    attendre(page, 1.0)


def deplier(page, libelle):
    """Ouvrir un volet repliable (<details>) par le libellé de son résumé."""
    page.evaluate(
        """t => { const s = [...document.querySelectorAll('summary')]
                  .find(e => e.textContent.trim().startsWith(t));
                  if (s) s.parentElement.open = true; }""",
        libelle,
    )
    attendre(page, 0.5)


def sections(page, *titres):
    """Dans l'onglet actif, n'ouvrir que les sections d'interprétation dont
    le titre commence par l'un des titres donnés."""
    page.evaluate(
        """titres => {
            document.querySelectorAll('.tab-pane.active .interp details')
              .forEach(d => { const s = d.querySelector('summary').textContent.trim();
                              d.open = titres.some(t => s.startsWith(t)); });
            // Pas de barre de défilement dans la capture : tout le texte est montré
            document.querySelectorAll('.interp-scroll')
              .forEach(e => e.style.maxHeight = 'none');
        }""",
        list(titres),
    )
    attendre(page, 0.5)


def nouvel_echantillon(page, fois=1):
    """Cliquer « Tirer un nouvel échantillon »."""
    deplier(page, "Afficher les réglages avancés")
    for _ in range(fois):
        page.locator("#resample").click()
        attendre(page, 1.0)


# ---------------------------------------------------------------------------
# Zones de capture
# ---------------------------------------------------------------------------

def colonne(id_sortie):
    """La colonne de la grille qui contient une sortie (graphique, tableau)."""
    return (f"xpath=//*[@id='{id_sortie}']/ancestor::div"
            "[contains(concat(' ', normalize-space(@class), ' '), ' col-sm-')][1]")


HISTOGRAMME = colonne("hist")
RANGEE_HAUT = "xpath=//*[@id='hist']/ancestor::div[contains(concat(' ', normalize-space(@class), ' '), ' row ')][1]"
CONSEQUENCES = colonne("decision_table")
GRAPHIQUE_SESP = colonne("sesp")
GRAPHIQUE_ROC = colonne("roc")
GRAPHIQUE_PR = colonne("pr_curve")
ONGLET_ACTIF = ".tab-pane.active"
INTERPRETATION = ".tab-pane.active .interp"
BARRE_LATERALE = "form.well"
PAGE = None   # toute la fenêtre


def capturer(page, fichier, zone=PAGE, marge=8):
    """Enregistrer la capture d'une zone (ou de toute la fenêtre)."""
    fichier.parent.mkdir(parents=True, exist_ok=True)
    page.evaluate("() => document.querySelectorAll('.shiny-notification')"
                  ".forEach(n => n.remove())")
    time.sleep(0.3)
    if zone is None:
        page.screenshot(path=str(fichier))
    else:
        el = page.locator(zone).first
        el.scroll_into_view_if_needed()
        time.sleep(0.3)
        boite = el.bounding_box()
        # La page peut défiler : on capture la page entière, découpée sur la zone
        defil = page.evaluate("() => [window.scrollX, window.scrollY]")
        page.screenshot(path=str(fichier), full_page=True, clip={
            "x": max(boite["x"] + defil[0] - marge, 0),
            "y": max(boite["y"] + defil[1] - marge, 0),
            "width": boite["width"] + 2 * marge,
            "height": boite["height"] + 2 * marge,
        })
    print(f"  ✓ {fichier.name}")


# ---------------------------------------------------------------------------
# Les captures, chapitre par chapitre. Chaque entrée : nom du fichier,
# fonction de réglage, zone. La page est rechargée avant chaque capture.
# ---------------------------------------------------------------------------

def rien(page):
    pass


def manuel_seuil(t):
    def f(page):
        curseur(page, "cut_point", t)
    return f


def scenario(nom, t=None):
    def f(page):
        radio(page, "scenario", nom)
        if t is not None:
            curseur(page, "cut_point", t)
    return f


def sesp(pv=False, **reglages):
    def f(page):
        for k, v in reglages.items():
            curseur(page, k, v)
        onglet(page, "Sensibilité et spécificité")
        cocher(page, "show_pv", pv)
    return f


def zones_interface(page, fichier):
    """Capture de la fenêtre entière, avec les trois zones de l'interface
    encadrées et numérotées (barre latérale, rangée du haut, onglets)."""
    from PIL import Image, ImageDraw, ImageFont
    capturer(page, fichier, PAGE)
    boites = page.evaluate("""() => {
        const b = el => { const r = el.getBoundingClientRect();
                          return [r.left, r.top, r.right, r.bottom]; };
        const rangee = document.getElementById('hist').closest('.row');
        const onglets = document.querySelector('.tabbable') ||
                        document.querySelector('.nav-tabs').parentElement;
        return [b(document.querySelector('form.well')), b(rangee), b(onglets)];
    }""")
    img = Image.open(fichier).convert("RGB")
    dessin = ImageDraw.Draw(img)
    couleur = (213, 94, 0)
    try:
        police = ImageFont.truetype("DejaVuSans-Bold.ttf", 24 * ECHELLE)
    except OSError:
        police = ImageFont.load_default()
    hauteur_img = img.size[1]
    for i, (g, h, d, b) in enumerate(boites, start=1):
        g, h, d, b = [v * ECHELLE for v in (g, h, d, b)]
        b = min(b, hauteur_img - 4)
        dessin.rectangle([g + 3, h + 3, d - 3, b - 3], outline=couleur, width=4 * ECHELLE)
        # Pastille numérotée sur le coin supérieur droit du cadre, là où
        # l'interface laisse un espace libre
        r = 21 * ECHELLE
        cx, cy = d - r - 6, h + r + 6
        dessin.ellipse([cx - r, cy - r, cx + r, cy + r], fill=couleur)
        dessin.text((cx, cy), str(i), fill="white", font=police, anchor="mm")
    img.save(fichier)


def roc(scenario_nom=None, cout=False, boot=False, **reglages):
    """Onglet « Courbe ROC », avec ou sans droite d'iso-coût."""
    def f(page):
        if scenario_nom:
            radio(page, "scenario", scenario_nom)
        for k, v in reglages.items():
            if k == "regle":
                radio(page, "threshold_rule", v)
            else:
                curseur(page, k, v)
        onglet(page, "Courbe ROC")
        cocher(page, "show_cost", cout)
        cocher(page, "show_boot", boot)
    return f


def menu_etude_de_cas(page, fichier):
    """Le haut de la barre latérale : menu des études de cas et encadré « Repère »."""
    boite = page.evaluate("""() => {
        const h = [...document.querySelectorAll('form.well h4')]
                    .find(e => e.textContent.includes('Choisir une activité'));
        const g = document.getElementById('case_study_guide');
        const a = h.getBoundingClientRect(), b = g.getBoundingClientRect();
        const w = document.querySelector('form.well').getBoundingClientRect();
        return {x: w.left, y: a.top - 10, width: w.width, height: b.bottom - a.top + 20};
    }""")
    page.screenshot(path=str(fichier), clip=boite)
    print(f"  ✓ {fichier.name}")


def cas(nom, onglet_nom=None, cout=False):
    """Choisir une étude de cas, puis ouvrir un onglet."""
    def f(page):
        etude_de_cas(page, nom)
        if onglet_nom:
            onglet(page, onglet_nom)
        if onglet_nom == "Sensibilité et spécificité":
            cocher(page, "show_pv", False)
        if onglet_nom == "Courbe ROC":
            cocher(page, "show_cost", cout)
            cocher(page, "show_boot", False)
    return f


CAPTURES = {
    "00": [
        ("fig-interface.png", rien, zones_interface),
    ],
    "01": [
        ("fig-histogramme.png", rien, HISTOGRAMME),
        ("fig-hist-hasard.png", scenario("hasard"), HISTOGRAMME),
        ("fig-hist-moyen.png", scenario("moyen"), HISTOGRAMME),
        ("fig-tableau-decision.png", rien, CONSEQUENCES),
        ("fig-hist-seuil-03.png", manuel_seuil(0.30), HISTOGRAMME),
        ("fig-hist-seuil-07.png", manuel_seuil(0.70), HISTOGRAMME),
    ],
    "02": [
        ("fig-sesp-base.png", sesp(pv=False), GRAPHIQUE_SESP),
        ("fig-sesp-seuil-actuel.png",
         lambda page: (sesp(pv=False)(page), sections(page, "Le seuil actuel")),
         INTERPRETATION),
    ],
    "03": [
        ("fig-sesp-pv.png", sesp(pv=True), GRAPHIQUE_SESP),
        ("fig-sesp-pv-p40.png", sesp(pv=True, prevalence=40), GRAPHIQUE_SESP),
        ("fig-pr-lecon.png",
         lambda page: (onglet(page, "Courbe précision-rappel"), sections(page, "Le point au seuil")),
         INTERPRETATION),
    ],
    "04": [
        ("fig-roc-base.png", roc(), GRAPHIQUE_ROC),
        ("fig-roc-hasard.png", roc("hasard"), GRAPHIQUE_ROC),
        ("fig-roc-moyen.png", roc("moyen"), GRAPHIQUE_ROC),
    ],
    "05": [
        ("fig-roc-faible.png", roc("faible"), GRAPHIQUE_ROC),
        ("fig-auc-section.png",
         lambda page: (roc()(page), sections(page, "L'AUC")), INTERPRETATION),
    ],
    "06": [
        ("fig-roc-boot-n50.png", roc("moyen", boot=True, n_group=50), GRAPHIQUE_ROC),
        ("fig-roc-boot-n1000.png", roc("moyen", boot=True), GRAPHIQUE_ROC),
    ],
    "07": [
        ("fig-pr-base.png",
         lambda page: (onglet(page, "Courbe précision-rappel"), cocher(page, "show_ghost", False)),
         GRAPHIQUE_PR),
        ("fig-pr-fantomes.png",
         lambda page: (onglet(page, "Courbe précision-rappel"), cocher(page, "show_ghost", True)),
         GRAPHIQUE_PR),
    ],
    "08": [
        ("fig-regle-youden.png", lambda page: radio(page, "threshold_rule", "youden"), "#threshold_rule"),
        ("fig-critere-youden.png", lambda page: radio(page, "threshold_rule", "youden"), CONSEQUENCES),
        ("fig-sesp-youden.png", sesp(pv=False), GRAPHIQUE_SESP),
        ("fig-hist-seuil-055.png", manuel_seuil(0.55), HISTOGRAMME),
    ],
    "09": [
        ("fig-sesp-cout-r5.png",
         lambda page: (radio(page, "scenario", "moyen"), curseur(page, "cost_ratio", 5),
                       radio(page, "threshold_rule", "cost"), sesp(pv=False)(page)),
         GRAPHIQUE_SESP),
        ("fig-roc-isocout-r1.png", roc(cout=True), GRAPHIQUE_ROC),
        ("fig-roc-isocout-r10.png", roc(cout=True, cost_ratio=10), GRAPHIQUE_ROC),
        ("fig-roc-choix-section.png",
         lambda page: (roc(cout=True)(page), sections(page, "Choisir un seuil")), INTERPRETATION),
    ],
    "10": [
        ("fig-menu-cas.png", cas("paludisme"), menu_etude_de_cas),
        ("fig-cas1-roc.png",
         lambda page: (cas("paludisme", "Courbe ROC", cout=True)(page),
                       radio(page, "threshold_rule", "cost")), GRAPHIQUE_ROC),
        ("fig-cas2-sesp.png", cas("diabete", "Sensibilité et spécificité"), GRAPHIQUE_SESP),
        ("fig-cas3-sesp.png", cas("confirmation", "Sensibilité et spécificité"), GRAPHIQUE_SESP),
        ("fig-cas4-vocabulaire.png", cas("criminologie"), RANGEE_HAUT),
        ("fig-cas5-cons.png", cas("marketing"), CONSEQUENCES),
        ("fig-cas5-pr.png", cas("marketing", "Courbe précision-rappel"), GRAPHIQUE_PR),
    ],
}


# ---------------------------------------------------------------------------
# Lancement
# ---------------------------------------------------------------------------

def port_libre():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def lancer_app(dossier_app):
    port = port_libre()
    proc = subprocess.Popen(
        ["Rscript", "-e",
         f"shiny::runApp('{dossier_app}', port = {port}, launch.browser = FALSE)"],
        stdout=subprocess.DEVNULL, stderr=subprocess.STDOUT,
    )
    url = f"http://127.0.0.1:{port}"
    for _ in range(60):
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                return proc, url
        except OSError:
            time.sleep(1)
    proc.terminate()
    sys.exit("L'application ne répond pas après 60 secondes.")


def main():
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    groupe = parser.add_mutually_exclusive_group(required=True)
    groupe.add_argument("--app", help="dossier contenant app.R (l'app est lancée)")
    groupe.add_argument("--url", help="adresse d'une instance déjà lancée")
    parser.add_argument("--images", default="chapters/images",
                        help="dossier de sortie (défaut : chapters/images/)")
    parser.add_argument("--chapitre", choices=sorted(CAPTURES),
                        help="ne régénérer que ce chapitre (00 = préface)")
    parser.add_argument("--fichier", help="ne régénérer que cette image")
    args = parser.parse_args()

    proc = None
    url = args.url
    if args.app:
        proc, url = lancer_app(Path(args.app).resolve())

    images = Path(args.images)
    chapitres = [args.chapitre] if args.chapitre else sorted(CAPTURES)

    try:
        with sync_playwright() as p:
            navigateur = p.chromium.launch()
            page = navigateur.new_page(
                viewport={"width": LARGEUR, "height": HAUTEUR},
                device_scale_factor=ECHELLE,
                locale="fr-CA",
            )
            for ch in chapitres:
                print(f"Chapitre {ch}")
                for nom, reglage, zone in CAPTURES[ch]:
                    if args.fichier and nom != args.fichier:
                        continue
                    page.goto(url)
                    attendre(page, 1.5)
                    reglage(page)
                    if callable(zone):          # capture particulière
                        zone(page, images / nom)
                    else:
                        capturer(page, images / nom, zone)
            navigateur.close()
    finally:
        if proc:
            proc.terminate()


if __name__ == "__main__":
    main()
