# ==========================================
# Libraries
# ==========================================
library(readr)       # for read_csv
library(dplyr)       # for data wrangling (transmute, if_else)
library(tm)          # for text mining (VCorpus, cleaning, DocumentTermMatrix)
library(SnowballC)   # for stemming
library(textstem)    # for lemmatization
library(tokenizers)  # for custom tokenization
library(dbscan)      # for DBSCAN + kNN distance
library(factoextra)  # for clustering visualization helpers
library(cluster)     # for silhouette

# ==========================================
# Parameters
# ==========================================
input_path              <- "E:/R/ids_final_dataset_sample_group_3.csv"
kmeans_k                <- 3        # default value for k-means and cutree (change after elbow/silhouette)
sparsity_threshold      <- 0.995    # remove terms appearing in very few docs
dbscan_minPts           <- 5        # minPts for DBSCAN
dbscan_eps_quantile     <- 0.95     # heuristic if you want an automatic eps guess
use_lemmatization       <- TRUE     # set FALSE if you want to skip lemmatization
use_stemming            <- TRUE     # set FALSE if you want to skip stemming
set.seed(123)

# ==========================================
# 1) Load Data
# ==========================================
data_frame_input <- read_csv(input_path) %>%
  transmute(abstract = if_else(is.na(abstract), "", abstract))

# ==========================================
# 2) Text Processing
# ==========================================
text_corpus <- VCorpus(VectorSource(data_frame_input$abstract))
text_corpus <- tm_map(text_corpus, content_transformer(tolower))
text_corpus <- tm_map(text_corpus, removeNumbers)
text_corpus <- tm_map(text_corpus, removePunctuation)
text_corpus <- tm_map(text_corpus, removeWords, stopwords("english"))
text_corpus <- tm_map(text_corpus, stripWhitespace)

if (use_lemmatization) text_corpus <- tm_map(text_corpus, content_transformer(lemmatize_strings))
if (use_stemming) text_corpus <- tm_map(text_corpus, stemDocument)

processed_text <- sapply(text_corpus, content)
print("Processed Text:"); print(head(processed_text, 200))

# ==========================================
# 3) TF-IDF
# ==========================================
word_tokenizer_function <- function(x) {
  x <- as.character(x)
  unlist(tokenize_words(x, lowercase = FALSE), use.names = FALSE)
}

document_term_matrix_tfidf <- DocumentTermMatrix(
  text_corpus,
  control = list(
    tokenize  = word_tokenizer_function,
    weighting = function(x) weightTfIdf(x, normalize = TRUE)
  )
)
document_term_matrix_tfidf <- removeSparseTerms(document_term_matrix_tfidf, sparsity_threshold)
tfidf_matrix <- as.matrix(document_term_matrix_tfidf)

row_sums <- rowSums(tfidf_matrix)
if (any(row_sums == 0)) tfidf_matrix <- tfidf_matrix[row_sums != 0, , drop = FALSE]

print("TF-IDF Matrix (preview):")
print(tfidf_matrix[1:min(5, nrow(tfidf_matrix)), 1:min(5, ncol(tfidf_matrix))])

# ==========================================
# 4) K-means: Elbow & Silhouette
# ==========================================
fviz_nbclust(tfidf_matrix, kmeans, method = "wss") +
  labs(title = "Elbow Method (K-means on TF-IDF)")
fviz_nbclust(tfidf_matrix, kmeans, method = "silhouette") +
  labs(title = "Silhouette Method (K-means on TF-IDF)")

# ==========================================
# 5) K-means Clustering
# ==========================================
kmeans_result <- kmeans(tfidf_matrix, centers = kmeans_k, nstart = 25)
fviz_cluster(kmeans_result, data = tfidf_matrix, geom = "point", ellipse = TRUE) +
  labs(title = sprintf("K-means Clustering (k = %d)", kmeans_k))

# ==========================================
# 6) Hierarchical Clustering
# ==========================================
distance_matrix <- dist(tfidf_matrix, method = "euclidean")
hierarchical_result <- hclust(distance_matrix, method = "ward.D2")
hierarchical_clusters <- cutree(hierarchical_result, k = kmeans_k)

fviz_cluster(list(data = tfidf_matrix, cluster = hierarchical_clusters), geom = "point") +
  labs(title = "Hierarchical Clustering (Ward.D2)")

# ==========================================
# 7) DBSCAN
# ==========================================
scaled_matrix <- scale(tfidf_matrix)
kNNdistplot(scaled_matrix, k = dbscan_minPts); abline(h = 0, lty = 2)

eps_auto <- as.numeric(quantile(kNNdist(scaled_matrix, k = dbscan_minPts), dbscan_eps_quantile))
dbscan_result <- dbscan(scaled_matrix, eps = eps_auto, minPts = dbscan_minPts)

fviz_cluster(list(data = scaled_matrix, cluster = dbscan_result$cluster), geom = "point") +
  labs(title = sprintf("DBSCAN (eps = %.3f, minPts = %d)", eps_auto, dbscan_minPts))

# ==========================================
# 8) PCA + Visualizations
# ==========================================
pca <- prcomp(tfidf_matrix, center = TRUE, scale. = FALSE)
pca_2d <- pca$x[, 1:2, drop = FALSE]

fviz_cluster(kmeans_result, data = pca_2d, geom = "point") +
  labs(title = sprintf("K-means (k = %d) — PCA Projection", kmeans_k))
fviz_cluster(list(data = pca_2d, cluster = hierarchical_clusters), geom = "point") +
  labs(title = "Hierarchical — PCA Projection")
fviz_cluster(list(data = pca_2d, cluster = dbscan_result$cluster), geom = "point") +
  labs(title = sprintf("DBSCAN — PCA Projection (eps = %.3f, minPts = %d)", eps_auto, dbscan_minPts))
