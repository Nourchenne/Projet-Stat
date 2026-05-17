# Analyse Multivariée du Dataset Olist E-Commerce Brésilien

**Mini-Projet – Méthodes Statistiques et Étude de Données**  
**Auteur :** Nourchene Dridi

---

## Description

Ce projet applique une démarche complète d'analyse exploratoire multivariée sur le **Brazilian E-Commerce Public Dataset by Olist** (disponible sur [Kaggle](https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce)).

Les méthodes appliquées :
- **ACP** – Analyse en Composantes Principales
- **AFC** – Analyse Factorielle des Correspondances
- **K-means** – Classification non hiérarchique
- **CAH** – Classification Ascendante Hiérarchique

---

## Structure du projet

```
Projet stat/
├── rapport.Rmd              # Rapport principal (R Markdown)
├── rapport.pdf              # Rapport compilé (PDF)
├── projet.R                 # Script R standalone
├── data/                    # Données sources (CSV)
│   ├── olist_orders_dataset.csv
│   ├── olist_order_items_dataset.csv
│   ├── olist_products_dataset.csv
│   ├── olist_order_reviews_dataset.csv
│   ├── olist_order_payments_dataset.csv
│   ├── olist_customers_dataset.csv
│   ├── olist_sellers_dataset.csv
│   ├── olist_geolocation_dataset.csv
│   ├── product_category_name_translation.csv
│   └── dataset_final_projet_olist.csv
└── output/                  # Résultats exportés
    ├── profils_clusters_kmeans.csv
    ├── profils_clusters_acp_kmeans.csv
    └── categories_dominantes_par_cluster.csv
```

---

## Prérequis R

```r
install.packages(c("dplyr", "ggplot2", "FactoMineR", "factoextra",
                   "cluster", "tidyr", "knitr", "gridExtra"))
```

## Compiler le rapport

Ouvrir `rapport.Rmd` dans RStudio et cliquer sur **Knit** (ou via la commande) :

```r
rmarkdown::render("rapport.Rmd", output_format = "pdf_document")
```

> Les fichiers CSV doivent être présents dans le dossier `data/` au même niveau que `rapport.Rmd`.
