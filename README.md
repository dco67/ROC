# Comprendre la courbe ROC

**Explorer les courbes ROC et précision-rappel, et le choix d'un seuil.**

Cette application Shiny, entièrement en français, fait partie de [DCStats](https://dcstats.org), un ensemble gratuit d'applications et de manuels pour apprendre les statistiques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/ROC/)
- [Consulter le manuel pédagogique](https://dcstats.org/ROC/)

## Dans l'application

- Sensibilité et spécificité
- Courbe ROC
- Courbe précision-rappel
- Glossaire

## Exécuter l'application localement

Installez R, puis les paquets nécessaires :

```r
install.packages(c("shiny", "ggplot2", "dplyr", "yardstick", "htmltools"))
```

Depuis le dossier du dépôt :

```r
shiny::runApp()
```

## Licence

Code de l'application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l'adapter et le distribuer à des fins non commerciales, en citant l'auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
