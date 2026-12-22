heuristic<- function(x) {
  diag(x) <- Inf
  n <- nrow(x)
  grafo <- c()
  Information <- 0 # Inicializar la variable
  # Vector para llevar registro de los nodos ya agregados a la ruta
  visitados <- rep(FALSE, n)
  for(i in 1:(n-1)) {
    if(i == 1) {
      #Encontrar el mejor par global en toda la matriz
      mani <- min(x, na.rm = TRUE)
      posicion <- which(x == mani, arr.ind = TRUE)[1, ]

      grafo <- c(posicion[1], posicion[2])
      Information <- Information - mani

      visitados[posicion[1]] <- TRUE
      visitados[posicion[2]] <- TRUE

    } else {
      #Buscar a partir de los extremos del grafo actual
      extremo_izq <- grafo[1]
      extremo_der <- grafo[length(grafo)]

      # Ver las conexiones desde el extremo izquierdo y el derecho
      opciones_izq <- x[extremo_izq, ]
      opciones_der <- x[extremo_der, ]

      # "Penalizar" los nodos que ya visitamos para no volver a elegirlos
      opciones_izq[visitados] <- Inf
      opciones_der[visitados] <- Inf

      # Obtener el mejor candidato para cada extremo
      mejor_izq <- min(opciones_izq, na.rm = TRUE)
      mejor_der <- min(opciones_der, na.rm = TRUE)

      # Decidir si pegamos a la izquierda o a la derecha
      if(mejor_izq <= mejor_der) {
        nuevo_nodo <- which(opciones_izq == mejor_izq)[1]
        grafo <- c(nuevo_nodo, grafo) # Pegamos a la izquierda
        Information <- Information - mejor_izq
        visitados[nuevo_nodo] <- TRUE
      } else {
        nuevo_nodo <- which(opciones_der == mejor_der)[1]
        grafo <- c(grafo, nuevo_nodo) # Pegamos a la derecha
        Information <- Information - mejor_der
        visitados[nuevo_nodo] <- TRUE
      }
    }
  }
  return(list(
    grafo = as.integer(grafo),
    Information = Information
  ))
}
