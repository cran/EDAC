MI <- function(rho) {

  # Verificar que rho sea una matriz
  if (!is.matrix(rho) || !is.numeric(rho)) {
    stop("rho must be a numeric matrix.")
  }

  # Verificar que sea cuadrada
  if (nrow(rho) != ncol(rho)) {
    stop("rho must be a square matrix.")
  }

  # Verificar que no contenga valores faltantes
  if (anyNA(rho) || any(!is.finite(rho))) {
    stop("rho cannot contain NA, NaN, or infinite values.")
  }

  # Verificar que sea simetrica
  if (!isTRUE(all.equal(rho, t(rho), tolerance = 1e-8))) {
    stop("rho must be a symmetric matrix.")
  }

  # Verificar que los coeficientes sean validos
  if (any(abs(rho) > 1 + 1e-8)) {
    stop("Correlation coefficients must be between -1 and 1.")
  }

  rho <- (rho + t(rho)) / 2

  # Evitar log(0) cuando |rho| = 1 manteniendo la estructura de matriz
  epsilon <- 1e-15
  rho[] <- pmax(-1 + epsilon, pmin(1 - epsilon, rho))

  # Construir matriz de informacion mutua
  MI_mat <- -0.5 * log(1 - rho^2)

  # Eliminar la informacion mutua de cada variable consigo misma
  diag(MI_mat) <- 0

  return(MI_mat)
}
