EDAC <- function(fn, lower, upper, n, d, iter = 100, eeea = TRUE, modelgraph = c("chain", "tree")) {
  modelgraph <- tryCatch(
    match.arg(tolower(modelgraph), choices = c("chain", "tree")),
    error = function(e) {
      stop(
        sprintf("Invalid graphical model: '%s'. Allowed options are 'chain' or 'tree'.", modelgraph[1]),
        call. = FALSE
      )
    }
  )

  population <- matrix(0, nrow = n, ncol = d)
  if (length(lower) == 0) lower <- -Inf
  if (length(upper) == 0) upper <- Inf

  lower <- c(lower, rep(tail(lower, 1), max(0, d - length(lower))))[1:d]
  upper <- c(upper, rep(tail(upper, 1), max(0, d - length(upper))))[1:d]

  if (eeea) {
    res <- ExplicitExploration(fun = fn, lower = lower, upper = upper, n = n, maxiter = iter / 5, k = 5, tolerance = 0.01)
    population <- res$par
  } else {
    for (i in 1:d) {
      population[, i] <- runif(n = n, min = lower[i], max = upper[i])
    }
  }

  for (i in 1:iter) {
    fitness <- apply(population, 1, fn)
    sorted_indices <- order(fitness)
    selected_population <- population[sorted_indices[1:round(n / 2)], , drop = FALSE]
    U <- apply(selected_population, 2, function(x) rank(x) / (length(x) + 1))
    Z <- qnorm(U, mean = 0, sd = 1)
    rho <- suppressWarnings(cor(Z))
    rho[is.na(rho)] <- 0
    diag(rho) <- 1
    mi_mat <- MI(rho)

    if (modelgraph == "tree") {
      model <- tree_model(mi_mat)
    } else if (modelgraph == "chain") {
      model <- chain_model(mi_mat)
    }

    U_sim <- sim_U(model = model, rho = rho, n = n)
    population <- sapply(1:d, function(j) {
      unname(quantile(selected_population[, j], probs = U_sim[, j], type = 7))
    })
  }
  return(list(par = selected_population, value = fitness[sorted_indices[1:round(n / 2)]]))
}
