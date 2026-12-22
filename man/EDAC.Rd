\name{EDAC}
\alias{EDAC}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
Estimation of Distribution Algorithms with Copulas
}

\description{
Implements Copula Estimation of Distribution Algorithms (EDAC) using bivariate Gaussian copulas with chain and tree graphical models for continuous optimization.
}

\usage{
EDAC(fn, lower, upper, n, d, iter = 100, eeea = TRUE, modelgraph = c("chain", "tree"))
}

\arguments{
  \item{fn}{
  A function representing the objective function to be minimized.
  The function must receive a numeric vector which represents an individual and return a numeric fitness value.
  }

  \item{lower}{
  Lower bounds for the variables. A single numeric value can be provided and will be replicated across all \code{d} dimensions.
  Alternatively, a numeric vector of length \code{d} can be used.
  }

  \item{upper}{
  Upper bounds for the variables. A single numeric value can be provided and will be replicated across all \code{d} dimensions.
  Alternatively, a numeric vector of length \code{d} can be used.
  }

  \item{n}{
  The population size. Must be a positive integer indicating the number of individuals generated in each iteration.
  }

  \item{d}{
  The dimensionality of the optimization problem, corresponding to the number of variables in each individual.
  }

  \item{iter}{
  The number of generations or iterations of the algorithm, it must be provided, default value is based at 100.
  }

  \item{eeea}{
  A boolean value to choose whether to use EEEA (Explicit Exploration Strategy for Evolutionary Algorithms) to generate the initial population (\code{TRUE} or \code{FALSE}) or not, if EEEA is not used, then the population is generate by using an uniform distribution.
  }

  \item{modelgraph}{
  A graphical model used to estimate the relationships between variables. Supported values. Supported are \code{"tree"} to use a minimum spanning tree and \code{"chain"} to use a chain-type model.
  }
}

\value{
  \item{par}{Best population obtained by the estimation at the end.}

  \item{value}{Values of the best population obtained by the estimation at the end.}

}

\references{
Larranaga, P. and Lozano, J. A. (2002).
Estimation of Distribution Algorithms: A New Tool for Evolutionary Computation. Kluwer Academic Publishers.

Salinas-Gutiérrez, R., Hernández-Aguirre, A., Villa-Diharce, E.R. (2009). Using Copulas in Estimation of Distribution Algorithms. In: Aguirre, A.H., Borja, R.M., Garciá, C.A.R. (eds) \emph{MICAI 2009: Advances in Artificial Intelligence. MICAI 2009}. Lecture Notes in Computer Science(), vol 5845. Springer, Berlin, Heidelberg. \doi{10.1007/978-3-642-05258-3_58}

Salinas-Gutiérrez, R. & Muñoz Zavala, A.E. (2023). An explicit exploration strategy for evolutionary algorithms. \emph{Applied Soft Computing}, 140. \doi{10.1016/j.asoc.2023.110230}

}

\author{
Rogelio Salinas Gutiérrez, Byron Axel Morales Gutiérrez, Jhon Daniel Aguilar Payares, Juan Alberto Dávila del Alto, Jonathan Michell Jauregui Carranza, Hiram Efraim Macias Ruelas, María Fernanda Nieto Guerrero, Manuel Alonso Segoviano Baltazar, Pedro Abraham Montoya Calzada.
}

\seealso{
 \url{https://CRAN.R-project.org/package=EEEA}
}

\examples{
    #  Sphere objective function

    sphere <- function(x) {
    return(sum(x^2)) }

    # Run EDAC using

    set.seed(123)
    result <- EDAC(
    fn = sphere,
    lower = -50,
    upper = 50,
    n = 20,
    d = 6,
    iter = 100,
    eeea = FALSE,
    modelgraph="tree")

    # Best individual
    result$par
    # Best objective function value
    result$value
}
