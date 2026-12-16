data <- read.csv("examples.csv", comment.char = "#")

tab <- table(data[, 1], data[, 2], data[, 3])
tab[tab > 0] <- 1
tab <- unclass(tab)
tab <- as.array(tab)

distr <- unique(tab, MARGIN = 3)

groups <- setNames(
  lapply(seq_len(dim(distr)[3]), function(i) {
    matches <- vapply(seq_len(dim(tab)[3]), function(j) {
      identical(as.vector(distr[, , i]), as.vector(tab[, , j]))
    }, logical(1))
    dimnames(tab)[[3]][matches]
  }),
  dimnames(distr)[[3]]
)

categories <- matrix(
  tab,
  nrow = prod(dim(tab)[1:2]),
  dimnames = list(
    as.vector(outer(dimnames(tab)[[1]], dimnames(tab)[[2]], paste, sep = "/")),
    dimnames(tab)[[3]]
  )
)
distances <- as.matrix(dist(categories, method = "manhattan"))
