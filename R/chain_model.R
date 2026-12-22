chain_model <- function(MI) {
  n <- nrow(MI)
  mejor_labels <- colnames(MI)
  if (is.null(mejor_labels)) {
    mejor_labels <- as.character(1:n)
  }

  # Transformar similitud (MI) a distancia
  x <- max(MI, na.rm = TRUE) - MI
  diag(x) <- 0 # Asegurar diagonal en 0 para TSP
  dimnames(x) <- list(1:n, 1:n)
  matriz_tsp <- TSP::as.TSP(x)

  metodos <- c("cheapest_insertion","two_opt", "sa")

  mejor_longitud <- Inf
  mejor_resultado <- NULL
  mejor_metodo <- NULL

  for (m in metodos) {
    resultado_tour <- tryCatch({
      TSP::solve_TSP(matriz_tsp, method = m)
    }, error = function(e) {
      return(NULL)
    })

    if (!is.null(resultado_tour)) {
      longitud_actual <- TSP::tour_length(resultado_tour)

      if (longitud_actual < mejor_longitud) {
        mejor_longitud <- longitud_actual
        mejor_resultado <- resultado_tour
        mejor_metodo <- m
      }
    }
  }

  kk <- tryCatch(heuristic(MI), error = function(e) NULL)

  # Elegir el ganador
  if (!is.null(kk) && kk$Information < mejor_longitud) {
    mejor_orden <- as.integer(kk$grafo)
    mejor_metodo <- "heuristic"
  } else {
    mejor_orden <- as.integer(mejor_resultado)
  }

  num_nodos <- length(mejor_orden)

  # Llenar vectores de origen, destino y pesos reales de MI
  origen_vec <- mejor_labels[mejor_orden[-num_nodos]]
  destino_vec <- mejor_labels[mejor_orden[-1]]
  peso_vec <- numeric(num_nodos - 1)

  for (i in 1:(num_nodos - 1)) {
    peso_vec[i] <- MI[mejor_orden[i], mejor_orden[i + 1]]
  }

  # Construir el data.frame que faltaba
  df_final <- data.frame(
    origen = origen_vec,
    destino = destino_vec,
    peso = peso_vec,
    stringsAsFactors = FALSE
  )

  # Construir el grafo
  aristas_nombres <- as.character(c(rbind(origen_vec, destino_vec)))
  graf <- igraph::graph(edges = aristas_nombres, directed = FALSE)
  igraph::E(graf)$weight <- peso_vec

  return(list(graphtable = df_final, grafo = graf, metodo = mejor_metodo))
}
