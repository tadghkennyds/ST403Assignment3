df <- with(mtcars, data.frame(y=mpg, x1=disp, x2=hp, x3=wt))

nll_lm <- function(data, par) {
  
  beta0 <- par[1]
  beta1 <- par[2]
  beta2 <- par[3]
  beta3 <- par[4]
  sigma <- par[5]
  
  fitted <- beta0 + beta1 * data$x1 +
    beta2 * data$x2 +
    beta3 * data$x3
  
  residuals <- data$y - fitted
  
  -sum(dnorm(residuals, mean = 0, 
             sd = sigma, log = TRUE))
}

initial <- c(mean(df$y), 0, 0, 0, sd(df$y))

fit <- optim(par = initial,
             fn = nll_lm,
             data = df,
             method = "L-BFGS-B",
             lower = c(-Inf, -Inf, -Inf, -Inf, 0.001),
             upper = rep(Inf, 5),
             hessian = TRUE) ##modified

fit$par

X <- model.matrix(y ~ x1 + x2 + x3, data = df)

y <- df$y

beta_LS <- solve(crossprod(X), crossprod(X, y))

cbind(optim = fit$par[1:4],
      LS = beta_LS)

residuals <- y - X %*% beta_LS

n <- nrow(X)
p <- ncol(X)

sigma_LS <- sqrt(crossprod(residuals) / (n - p))

c(optim = fit$par[5],
  LS = as.numeric(sigma_LS))

Stand_Err <- sqrt(diag(solve(fit$hessian)))

Stand_Err[1:4]
setNames(Stand_Err[1:4],
         c("(Intercept)", "x1", "x2", "x3"))

fit_lm <- lm(y ~ x1 + x2 + x3, data = df)

beta_lm <- coef(fit_lm)
beta_lm

sigma_lm <- sigma(fit_lm)
sigma_lm