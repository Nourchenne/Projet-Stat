# =========================================================
# 1) Chargement des packages
# =========================================================

library(dplyr)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(cluster)
library(tidyr)

# =========================================================
# 2) Répertoire de travail
# =========================================================

project_dir <- dirname(rstudioapi::getActiveDocumentContext()$path)
data_dir    <- file.path(project_dir, "data")
output_dir  <- file.path(project_dir, "output")
dir.create(output_dir, showWarnings = FALSE)

setwd(data_dir)

# =========================================================
# 3) Provenance du dataset
# =========================================================

# Dataset : Brazilian E-Commerce Public Dataset by Olist
# Source : Kaggle
# Lien : https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce
# Type de données : données e-commerce, commandes, produits, paiements,
# avis clients, vendeurs et clients.
# Objectif : identifier des profils de produits à partir de méthodes
# statistiques multivariées.

# =========================================================
# 4) Chargement des fichiers
# =========================================================

orders    <- read.csv("olist_orders_dataset.csv", stringsAsFactors = FALSE)
items     <- read.csv("olist_order_items_dataset.csv", stringsAsFactors = FALSE)
products  <- read.csv("olist_products_dataset.csv", stringsAsFactors = FALSE)
reviews   <- read.csv("olist_order_reviews_dataset.csv", stringsAsFactors = FALSE)
payments  <- read.csv("olist_order_payments_dataset.csv", stringsAsFactors = FALSE)
customers <- read.csv("olist_customers_dataset.csv", stringsAsFactors = FALSE)
sellers   <- read.csv("olist_sellers_dataset.csv", stringsAsFactors = FALSE)

# =========================================================
# 5) Compréhension du problème
# =========================================================

# Problématique :
# Comment peut-on identifier des profils de produits e-commerce
# à partir de leurs caractéristiques commerciales, logistiques,
# descriptives et de satisfaction client ?
#
# Objectifs :
# - Analyser un dataset multidimensionnel.
# - Réduire la dimension des données avec l'ACP.
# - Etudier le lien entre catégorie produit et niveau de succès avec l'AFC.
# - Segmenter les produits avec K-means et CAH.
# - Interpréter les profils obtenus pour aider la prise de décision.

# =========================================================
# 6) Préparation des données
# =========================================================

# ---------------------------------------------------------
# 6.1 Agrégation des avis clients (regroupe les avis par commande)
# ---------------------------------------------------------

reviews_agg <- reviews %>%
  group_by(order_id) %>%
  summarise(
    review_score = mean(review_score, na.rm = TRUE),
    nb_reviews = n(),
    .groups = "drop"
  )

# ---------------------------------------------------------
# 6.2 Agrégation des paiements (regrouper payements par commande)
# ---------------------------------------------------------

payments_agg <- payments %>%
  group_by(order_id) %>%
  summarise(
    payment_value = sum(payment_value, na.rm = TRUE),
    payment_installments = max(payment_installments, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------------------------------------
# 6.3 Fusion des tables
# ---------------------------------------------------------

data <- items %>%
  left_join(orders, by = "order_id") %>%
  left_join(products, by = "product_id") %>%
  left_join(reviews_agg, by = "order_id") %>%
  left_join(payments_agg, by = "order_id") %>%
  left_join(customers, by = "customer_id") %>%
  left_join(sellers, by = "seller_id")

# Vérification dimensions initiales
dim(data)
summary(data)

# =========================================================
# 7) Nettoyage des données
# =========================================================

# ---------------------------------------------------------
# 7.1 Gestion des valeurs manquantes
# ---------------------------------------------------------

# Justification :
# Les variables sélectionnées sont nécessaires pour l'ACP et la classification.
# Les lignes contenant des valeurs manquantes sur ces variables sont supprimées
# afin d'obtenir une base complète et exploitable.

data <- data %>%
  filter(
    !is.na(price),
    !is.na(freight_value),
    !is.na(review_score),
    !is.na(payment_value),
    !is.na(payment_installments),
    !is.na(product_weight_g),
    !is.na(product_name_lenght),
    !is.na(product_description_lenght),
    !is.na(product_photos_qty),
    !is.na(product_category_name)
  )

dim(data)

# ---------------------------------------------------------
# 7.2 Création des variables utiles
# ---------------------------------------------------------

data <- data %>%
  mutate(
    total_price = price + freight_value,
    success_score = as.numeric(scale(total_price)) +
      as.numeric(scale(review_score))
  )

# Création d'une variable qualitative pour l'AFC
q1 <- quantile(data$success_score, 0.33, na.rm = TRUE)
q2 <- quantile(data$success_score, 0.66, na.rm = TRUE)

data$success_level <- cut(
  data$success_score,
  breaks = c(-Inf, q1, q2, Inf),
  labels = c("Faible", "Moyen", "Eleve"),
  include.lowest = TRUE
)

table(data$success_level)

# =========================================================
# 8) Traitement des outliers
# =========================================================

# Méthode utilisée :
# méthode de l'intervalle interquartile IQR.
# Justification :
# Cette méthode permet de limiter l'influence des valeurs extrêmes
# sur l'ACP et sur la classification.

remove_outliers_iqr <- function(df, variable) {
  Q1 <- quantile(df[[variable]], 0.25, na.rm = TRUE)
  Q3 <- quantile(df[[variable]], 0.75, na.rm = TRUE)
  IQR_value <- Q3 - Q1
  
  lower_bound <- Q1 - 1.5 * IQR_value
  upper_bound <- Q3 + 1.5 * IQR_value
  
  df %>%
    filter(
      .data[[variable]] >= lower_bound,
      .data[[variable]] <= upper_bound
    )
}

# Visualisation avant traitement
boxplot(data$price, main = "Outliers - Prix avant traitement")
boxplot(data$freight_value, main = "Outliers - Livraison avant traitement")
boxplot(data$payment_value, main = "Outliers - Paiement avant traitement")
boxplot(data$product_weight_g, main = "Outliers - Poids avant traitement")

# Traitement des variables les plus sensibles aux valeurs extrêmes
data <- remove_outliers_iqr(data, "price")
data <- remove_outliers_iqr(data, "freight_value")
data <- remove_outliers_iqr(data, "payment_value")
data <- remove_outliers_iqr(data, "product_weight_g")

dim(data)

# =========================================================
# 9) Analyse descriptive
# =========================================================

summary(data)

ggplot(data, aes(x = price)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  theme_minimal() +
  labs(
    title = "Distribution des prix",
    x = "Prix",
    y = "Fréquence"
  )

ggplot(data, aes(x = factor(review_score))) +
  geom_bar(fill = "darkgreen") +
  theme_minimal() +
  labs(
    title = "Distribution des scores clients",
    x = "Score client",
    y = "Nombre de produits"
  )

ggplot(data, aes(x = success_level)) +
  geom_bar(fill = "orange") +
  theme_minimal() +
  labs(
    title = "Répartition des niveaux de succès",
    x = "Niveau de succès",
    y = "Nombre"
  )

# =========================================================
# 10) Sélection des variables numériques analysables
# =========================================================


data_num <- data[, c(
  "price",
  "freight_value",
  "review_score",
  "payment_value",
  "payment_installments",
  "product_weight_g",
  "product_name_lenght",
  "product_description_lenght",
  "product_photos_qty"
)]

summary(data_num)

# =========================================================
# 11) Analyse factorielle : ACP
# =========================================================


# L'ACP est adaptée car nous avons plusieurs variables quantitatives.
# Elle permet de réduire la dimension et d'identifier les variables
# qui structurent le plus les produits.

res_pca <- PCA(
  data_num,
  scale.unit = TRUE,
  graph = FALSE
)

# ---------------------------------------------------------
# 11.1 Variance expliquée
# ---------------------------------------------------------

#combien d’information est expliquée par chaque axe de l’ACP

eig_pca <- get_eigenvalue(res_pca)
eig_pca

fviz_eig(
  res_pca,
  addlabels = TRUE,
  barfill = "steelblue",
  barcolor = "black"
) +
  labs(title = "Variance expliquée par les axes de l'ACP")

# ---------------------------------------------------------
# 11.2 Coordonnées, contributions et qualité de représentation
# ---------------------------------------------------------

var_pca <- get_pca_var(res_pca)

var_pca$coord
var_pca$contrib
var_pca$cos2

# ---------------------------------------------------------
# 11.3 Visualisations ACP
# ---------------------------------------------------------

fviz_pca_var(
  res_pca,
  repel = TRUE,
  col.var = "contrib"
) +
  labs(title = "Cercle des corrélations - ACP")

# Biplot sur un échantillon pour alléger le rendu (repel désactivé sur les individus)
set.seed(42)
ind_sample <- sample(nrow(res_pca$ind$coord), min(500, nrow(res_pca$ind$coord)))
fviz_pca_biplot(
  res_pca,
  select.ind = list(name = rownames(res_pca$ind$coord)[ind_sample]),
  repel = FALSE,
  col.var = "red",
  col.ind = "gray"
) +
  labs(title = "Biplot ACP (échantillon 500 individus)")

# =========================================================
# 12) Analyse factorielle complémentaire : AFC
# =========================================================


# L'AFC permet d'étudier la relation entre deux variables qualitatives :
# - catégorie du produit
# - niveau de succès

top_cat <- names(
  sort(table(data$product_category_name), decreasing = TRUE)
)[1:15]

data_afc <- data %>%
  filter(product_category_name %in% top_cat)

tab_afc <- table(
  data_afc$product_category_name,
  data_afc$success_level
)

tab_afc

res_ca <- CA(
  tab_afc,
  graph = FALSE
)

# ---------------------------------------------------------
# 12.1 Variance expliquée AFC
# ---------------------------------------------------------

get_eigenvalue(res_ca)

# ---------------------------------------------------------
# 12.2 Contributions AFC
# ---------------------------------------------------------

row_ca <- get_ca_row(res_ca)
col_ca <- get_ca_col(res_ca)

row_ca$contrib
row_ca$cos2

col_ca$contrib
col_ca$cos2

# ---------------------------------------------------------
# 12.3 Visualisation AFC
# ---------------------------------------------------------

fviz_ca_biplot(
  res_ca,
  repel = TRUE
) +
  labs(title = "AFC : catégories produits et niveau de succès")

# =========================================================
# 13) Classification : K-means
# =========================================================

# Justification :
# K-means permet de regrouper les produits selon leurs similarités
# numériques afin d'obtenir une typologie interprétable.

data_scaled <- scale(data_num)

# Échantillon pour les méthodes de choix de k
set.seed(42)
sample_idx <- sample(nrow(data_scaled), min(3000, nrow(data_scaled)))
data_scaled_sample <- data_scaled[sample_idx, ]

# ---------------------------------------------------------
# 13.1 Choix du nombre de clusters
# ---------------------------------------------------------

fviz_nbclust(
  data_scaled_sample,
  kmeans,
  method = "wss"
) +
  labs(title = "Méthode du coude (échantillon 3000)")

fviz_nbclust(
  data_scaled_sample,
  kmeans,
  method = "silhouette"
) +
  labs(title = "Méthode silhouette (échantillon 3000)")

# Choix final :
# k = 3 est retenu pour obtenir une segmentation interprétable :
# - produits économiques
# - produits intermédiaires
# - produits premium / lourds / coûteux

set.seed(123)

kmeans_res <- kmeans(
  data_scaled,
  centers = 3,
  nstart = 25
)

data$cluster_kmeans <- factor(kmeans_res$cluster)

kmeans_res$size
kmeans_res$centers
table(data$cluster_kmeans)

# ---------------------------------------------------------
# 13.2 Visualisation des clusters
# ---------------------------------------------------------

# Sous-ensemble cohérent : données + clusters sur le même échantillon
kmeans_res_sample <- kmeans_res
kmeans_res_sample$cluster <- kmeans_res$cluster[sample_idx]

fviz_cluster(
  kmeans_res_sample,
  data = data_scaled[sample_idx, ],
  geom = "point",
  ellipse.type = "convex",
  main = "Segmentation des produits par K-means (échantillon 3000)"
)

# ---------------------------------------------------------
# 13.3 Profils des clusters
# ---------------------------------------------------------

cluster_profiles <- data %>%
  group_by(cluster_kmeans) %>%
  summarise(
    nb_produits = n(),
    prix_moyen = mean(price, na.rm = TRUE),
    livraison_moyenne = mean(freight_value, na.rm = TRUE),
    note_moyenne = mean(review_score, na.rm = TRUE),
    paiement_moyen = mean(payment_value, na.rm = TRUE),
    nb_echeances_moyen = mean(payment_installments, na.rm = TRUE),
    poids_moyen = mean(product_weight_g, na.rm = TRUE),
    longueur_nom_moyenne = mean(product_name_lenght, na.rm = TRUE),
    longueur_description_moyenne = mean(product_description_lenght, na.rm = TRUE),
    nb_photos_moyen = mean(product_photos_qty, na.rm = TRUE),
    succes_moyen = mean(success_score, na.rm = TRUE),
    .groups = "drop"
  )

cluster_profiles

# Catégories dominantes par cluster
top_categories_by_cluster <- data %>%
  group_by(cluster_kmeans, product_category_name) %>%
  summarise(n = n(), .groups = "drop") %>%
  arrange(cluster_kmeans, desc(n)) %>%
  group_by(cluster_kmeans) %>%
  slice_head(n = 5)

top_categories_by_cluster

# Visualisation des profils
ggplot(cluster_profiles, aes(x = cluster_kmeans, y = prix_moyen, fill = cluster_kmeans)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Prix moyen par cluster",
    x = "Cluster",
    y = "Prix moyen"
  )

ggplot(cluster_profiles, aes(x = cluster_kmeans, y = livraison_moyenne, fill = cluster_kmeans)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Coût moyen de livraison par cluster",
    x = "Cluster",
    y = "Livraison moyenne"
  )

ggplot(cluster_profiles, aes(x = cluster_kmeans, y = note_moyenne, fill = cluster_kmeans)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Score client moyen par cluster",
    x = "Cluster",
    y = "Note moyenne"
  )

ggplot(cluster_profiles, aes(x = cluster_kmeans, y = poids_moyen, fill = cluster_kmeans)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Poids moyen par cluster",
    x = "Cluster",
    y = "Poids moyen"
  )

# =========================================================
# 14) Classification Ascendante Hiérarchique - CAH
# =========================================================

# La CAH est utilisée comme méthode complémentaire afin de comparer
# la structure obtenue avec K-means.
#Elle commence avec chaque individu comme un groupe séparé, puis regroupe progressivement les individus les plus proches.

set.seed(123)

sample_index <- sample(
  1:nrow(data_scaled),
  size = min(2000, nrow(data_scaled))
)

data_scaled_sample <- data_scaled[sample_index, ]

dist_matrix <- dist(
  data_scaled_sample,
  method = "euclidean"
)

cah_res <- hclust(
  dist_matrix,
  method = "ward.D2"
)

plot(
  cah_res,
  labels = FALSE,
  hang = -1,
  main = "Dendrogramme - Classification Ascendante Hiérarchique",
  xlab = "",
  sub = ""
)

rect.hclust(
  cah_res,
  k = 3,
  border = 2:4
)

cah_clusters <- cutree(cah_res, k = 3)
table(cah_clusters)

# =========================================================
# 15) Analyse combinée : ACP + segmentation
# =========================================================

# Objectif :
# Vérifier le lien entre la réduction de dimension et la segmentation.
# On projette les individus sur les deux premiers axes de l'ACP
# puis on applique K-means sur ces coordonnées.

pca_coord <- as.data.frame(res_pca$ind$coord)

set.seed(123)

kmeans_pca <- kmeans(
  pca_coord[, 1:2],
  centers = 3,
  nstart = 25
)

pca_coord$cluster_pca <- factor(kmeans_pca$cluster)
data$cluster_pca <- factor(kmeans_pca$cluster)

ggplot(
  pca_coord,
  aes(
    x = Dim.1,
    y = Dim.2,
    color = cluster_pca
  )
) +
  geom_point(alpha = 0.5) +
  theme_minimal() +
  labs(
    title = "Analyse combinée : ACP + K-means",
    x = "Dimension 1 de l'ACP",
    y = "Dimension 2 de l'ACP",
    color = "Cluster"
  )

cluster_pca_profiles <- data %>%
  group_by(cluster_pca) %>%
  summarise(
    nb_produits = n(),
    prix_moyen = mean(price, na.rm = TRUE),
    livraison_moyenne = mean(freight_value, na.rm = TRUE),
    note_moyenne = mean(review_score, na.rm = TRUE),
    paiement_moyen = mean(payment_value, na.rm = TRUE),
    poids_moyen = mean(product_weight_g, na.rm = TRUE),
    succes_moyen = mean(success_score, na.rm = TRUE),
    .groups = "drop"
  )

cluster_pca_profiles

#Le but est de voir si les clusters sont visibles dans l’espace réduit de l’ACP.

# =========================================================
# 16) Interprétation statistique 
# =========================================================

#
# L'ACP permet d'identifier les variables qui structurent le plus
# les produits. Les contributions indiquent quelles variables expliquent
# le mieux les axes factoriels.
#
# Les clusters K-means permettent d'obtenir une typologie de produits :
#
# Cluster avec prix moyen faible :
# Produits économiques, souvent moins coûteux et plus accessibles.
#
# Cluster avec prix moyen et paiement moyen élevés :
# Produits premium ou produits à forte valeur commerciale.
#
# Cluster avec poids ou livraison moyenne élevés :
# Produits lourds ou coûteux en logistique.
#
# Impact décisionnel :
# - adapter les stratégies de prix ;
# - optimiser les frais de livraison ;
# - mieux cibler les campagnes marketing ;
# - identifier les catégories à forte valeur ;
# - améliorer la gestion des stocks ;
# - prioriser les produits avec forte satisfaction client.

# =========================================================
# 17) Conclusion
# =========================================================
#
# La typologie obtenue peut aider une entreprise e-commerce
# à mieux comprendre ses produits et à prendre des décisions
# commerciales et logistiques plus pertinentes.

# =========================================================
# 18) Sauvegarde des résultats
# =========================================================

write.csv(
  data,
  file.path(output_dir, "dataset_final_projet_olist_conforme.csv"),
  row.names = FALSE
)

write.csv(
  cluster_profiles,
  file.path(output_dir, "profils_clusters_kmeans.csv"),
  row.names = FALSE
)

write.csv(
  cluster_pca_profiles,
  file.path(output_dir, "profils_clusters_acp_kmeans.csv"),
  row.names = FALSE
)

write.csv(
  top_categories_by_cluster,
  file.path(output_dir, "categories_dominantes_par_cluster.csv"),
  row.names = FALSE
)