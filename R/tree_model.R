tree_model <- function(MI){
  matriz_adyacencia <- MI + 1e-12
  diag(matriz_adyacencia) <- 0

  grafo_variables <- graph_from_adjacency_matrix(
    matriz_adyacencia,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE
  )

  if (is.null(V(grafo_variables)$name)) {
    V(grafo_variables)$name <- as.character(1:vcount(grafo_variables))
  }

  # 2. Calcular el arbol de expansion maxima (MST)
  pesos_negativos <- -E(grafo_variables)$weight
  g <- mst(grafo_variables, weights = as.numeric(pesos_negativos))

  # Restaurar los pesos originales (opcional, para no arrastrar el 1e-12)
  E(g)$weight <- pmax(0, E(g)$weight - 1e-12)


  df_nodos <- data.frame(
    nodo = V(g)$name,
    peso_total = strength(g, weights = E(g)$weight),
    num_conexiones = degree(g)
  ) %>%
    mutate(
      # ifelse para evitar errores si todos los pesos o conexiones fueran 0
      peso_norm = ifelse(max(peso_total) == 0, 0, peso_total / max(peso_total)),
      conex_norm = ifelse(max(num_conexiones) == 0, 0, num_conexiones / max(num_conexiones)),
      score_raiz = (0.3 * peso_norm) - (0.7 * conex_norm)
    ) %>%
    arrange(desc(score_raiz))

  nodo_raiz <- df_nodos$nodo[1]
  #cat("El nodo raiz seleccionado es:", nodo_raiz, "\n")

  # 4. Direccionar el arbol usando BFS
  arbol_bfs <- bfs(g, root = nodo_raiz, mode = "all", parent = TRUE, order = TRUE)

  # 5. Construir las nuevas aristas dirigidas (Padre -> Hijo)
  nombres_nodos <- V(g)$name
  df_dirigido <- data.frame(
    origen = nombres_nodos[as.numeric(arbol_bfs$father)],
    destino = nombres_nodos,
    stringsAsFactors = FALSE
  )

  # Eliminamos el NA que corresponde al nodo raiz
  df_dirigido <- df_dirigido[!is.na(df_dirigido$origen), ]

  # 6. Recuperar los pesos originales desde el grafo
  df_aristas_mst <- igraph::as_data_frame(g, what = "edges")

  df_simetrica <- bind_rows(
    df_aristas_mst %>% select(origen = from, destino = to, peso = weight),
    df_aristas_mst %>% select(origen = to, destino = from, peso = weight)
  )

  df_final <- df_dirigido %>%
    inner_join(df_simetrica, by = c("origen", "destino"))

  # 7. Ordenar de manera consecutiva
  orden_jerarquico <- nombres_nodos[as.numeric(arbol_bfs$order)]

  df_final <- df_final %>%
    mutate(origen = factor(origen, levels = orden_jerarquico)) %>%
    arrange(origen, desc(peso)) %>%
    mutate(origen = as.character(origen))
  return(table_tree=df_final)
}
