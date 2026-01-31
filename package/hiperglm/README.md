# hiperglm

Hiper Generalized Linear Models

## Installation
```r
# Install from GitHub
devtools::install_github("dhb0425/hiperglm")
```

## Usage
```r
library(hiperglm)

# Create example data
X <- matrix(rnorm(1000), ncol = 20)
y <- rnorm(50)

# Fit model (not yet implemented)
fit <- hiper_glm(X, y)
```

## Status

This package is currently a skeleton. Functions are not yet implemented.

## License

MIT License