# Les cycles de la livre sterling face au dollar

La livre alterne-t-elle entre des phases durables d’appréciation et de dépréciation face au dollar ? Ce projet d’économétrie des séries temporelles étudie cette question sous R, à partir de 58 observations trimestrielles du taux GBP/USD, du quatrième trimestre 1973 au premier trimestre 1988.

![Cours de la livre en dollars et variations trimestrielles](figures/gbp-usd.png)

## Données et méthode

Le cours est exprimé en dollars américains pour une livre sterling. Une hausse correspond donc à une appréciation de la livre. Le script principal transforme les 58 cours en 57 variations trimestrielles selon la formule `100 × ln(cours actuel / cours précédent)`. Le CSV fourni contient déjà une ligne par trimestre.

L’analyse examine la stationnarité, l’autocorrélation et la distribution des variations. Elle ajuste des modèles AR, MA et ARMA sur la différence des variations, puis estime sur les variations elles-mêmes un modèle de Markov à deux régimes. Dans cette dernière spécification, chaque régime possède sa propre moyenne et les deux partagent la même variance. Les probabilités lissées servent à repérer les phases a posteriori.

## Ce que montre l’analyse

- Dans la série fournie, les variations logarithmiques extrêmes atteignent −14,56 % au deuxième trimestre 1981 et +14,91 % au quatrième trimestre 1987.
- Les estimations consignées dans le script final donnent des probabilités de maintien d’environ 0,884 et 0,918. Elles correspondent à des durées moyennes théoriques de 8,6 et 12,2 trimestres, calculées par `1 / (1 − p)`.
- Ces durées décrivent les régimes estimés sur cet échantillon historique. Une évaluation de la capacité à prévoir le prochain retournement demanderait un test hors échantillon.

## Fichiers

| Fichier | Rôle |
| --- | --- |
| [Projet_final.R](scripts/Projet_final.R) | Script principal, de la transformation des cours aux probabilités de régime. |
| [Projet.r](scripts/Projet.r) | Variante exploratoire sur BDD2.csv, avec une spécification autorisant une variance propre à chaque régime. |
| [data](data/) | Les deux CSV utilisés par les scripts et les trois classeurs de travail d’origine. |
| [Projet_MNL.docx](docs/Projet_MNL.docx) | Notes de travail sur la question économique et l’article de référence. |
| [run.R](run.R) | Lanceur du script principal depuis la racine du dépôt. |

## Lancer l’analyse principale

Dans une console R, installer les dépendances une fois.

```r
install.packages(c("dplyr", "tidyr", "tseries", "tsibble", "moments", "MSwM", "tidyverse", "zoo"))
```

Depuis la racine du dépôt, exécuter dans un terminal :

```sh
Rscript run.R
```

Le lanceur utilise le dossier de données du dépôt, lit les dates au format ISO et envoie les figures dans `graphiques.pdf`. Les deux scripts d’origine sont conservés dans le dossier `scripts`.

## Références

Charles Engel et James D. Hamilton (1990), *Long Swings in the Dollar: Are They in the Data and Do Markets Know It?*, American Economic Review, 80(4), 689–713. [Article](https://www.jstor.org/stable/2006703)

Série de change DEXUSUK, diffusée par la Federal Reserve Bank of St. Louis. [Fiche FRED](https://fred.stlouisfed.org/series/DEXUSUK)
