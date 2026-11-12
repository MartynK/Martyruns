# https://hwborchers.lima-city.de/Presents/ROptimSlides4.pdf

x <- seq(-10,10,.1)

l <- 0
u <- 10

fx <- l+(u-l)/2*(1+tanh(x))

plot(x,fx)


fn <- adagio::fnRosenbrock
Tf <- adagio::transfinite(0, 0.5, 10)
h <- Tf$h
hinv <- Tf$hinv
p0 <- rep(0.25, 10)
f <- function(x) fn(hinv(x)) # f: R^n --> R
g <- function(x) pracma::grad(f, x)
sol <- lbfgs::lbfgs(f, g, p0, epsilon=1e-10, invisible=1)
hinv(sol$par); sol$value