sim_U <- function(model, rho, n) {
  # Extraer la tabla de aristas sin importar si viene de tree() o chain_model()
  df_aristas <- if (is.list(model) && !is.data.frame(model)) {
    model$graphtable
  } else {
    model
  }

  d <- ncol(rho)
  nombres_vars <- colnames(rho)
  if (is.null(nombres_vars)) {
    nombres_vars <- as.character(1:d)
  }

  # Convertir nombres de nodos en df_aristas a índices numéricos (1:d)
  idx_origen  <- match(as.character(df_aristas$origen), nombres_vars)
  idx_destino <- match(as.character(df_aristas$destino), nombres_vars)

  Z_sim <- matrix(NA_real_, nrow = n, ncol = d)

  # Simulación condicional de Z ---
  nodo_raiz <- idx_origen[1]
  Z_sim[, nodo_raiz] <- rnorm(n, mean = 0, sd = 1)

  for (i in seq_len(nrow(df_aristas))) {
    padre <- idx_origen[i]
    hijo  <- idx_destino[i]

    r <- rho[padre, hijo]
    if (is.na(r)) r <- 0
    r <- max(-1 + 1e-15, min(1 - 1e-15, r))

    Z_sim[, hijo] <- r * Z_sim[, padre] + sqrt(1 - r^2) * rnorm(n, mean = 0, sd = 1)
  }

  # Obtener U_i = Phi(Z_i) ---
  U_sim <- pnorm(Z_sim)

  return(U_sim)
}
