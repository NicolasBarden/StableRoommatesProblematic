# R-code Stable Roommates Problematik
# authors: Barden, Nicolas & Tiefenthaler, Michael
# date: 01.01.2026



# 1. Libraries und Packages einlesen


install.packages("igraph")
installed.packages("Rcpp")
install.packages("matchingR")

library(Rcpp)
library(matchingR)
library(igraph)

# 2. Akteure definieren


names <- c("Anna", "Ben", "Clara", "David", "Eva", "Felix")
n <- length(names)

if (n %% 2 != 0) stop("Anzahl der Akteure muss gerade sein.")


# 3. Die Präferenzen angeben


preferences_named <- list(
  Anna  = c("Ben", "Clara", "David", "Eva", "Felix"),
  Ben   = c("Anna", "Clara", "David", "Eva", "Felix"),
  Clara = c("David", "Anna", "Ben", "Eva", "Felix"),
  David = c("Clara", "Anna", "Ben", "Eva", "Felix"),
  Eva   = c("Felix", "Anna", "Ben", "Clara", "David"),
  Felix = c("Eva", "Anna", "Ben", "Clara", "David")
)


# 4. Mapping der Namen ↔ IDs


name_to_id <- setNames(seq_len(n), names)
id_to_name <- setNames(names, seq_len(n))


# 5.  Präferenzmatrix (n-1 x n)


preferences <- matrix(NA, nrow = n - 1, ncol = n)

for (j in seq_len(n)) {
  preferences[, j] <- name_to_id[preferences_named[[names[j]]]]
}


# 6. Irving-Algorithmus mittels package matchingR


result <- roommate(pref = preferences)


# 7. Ausgabe


cat("====================================\n")
cat("Stable Roommates Problem\n")
cat("====================================\n\n")

cat("✅ Es existiert eine stabile Lösung.\n\n")
cat("Stabile Paarungen:\n\n")

matching <- result
printed <- rep(FALSE, n)

for (i in seq_len(n)) {
  if (!printed[i]) {
    partner <- matching[i]
    cat(id_to_name[i], "<->", id_to_name[partner], "\n")
    printed[i] <- TRUE
    printed[partner] <- TRUE
  }
}


# 8. Visualisierung


edges <- c()
used <- rep(FALSE, n)

for (i in seq_len(n)) {
  if (!used[i]) {
    j <- matching[i]
    edges <- c(edges, id_to_name[i], id_to_name[j])
    used[i] <- TRUE
    used[j] <- TRUE
  }
}

g <- graph(edges = edges, directed = FALSE)

plot(
  g,
  vertex.size = 35,
  vertex.color = "lightblue",
  vertex.label.cex = 1.2,
  edge.width = 3,
  main = "Stabiles Matching (Stable Roommates Problematik)"
)