# Displaced Distribution Tools 5-9 — combined application, version 1.1
# One standalone file. In RStudio, save as app.R in a dedicated folder.
# Tools 5-9 retain the original v0.7 numerical routines and output columns.
# One or more selected distributions are fitted per Calculate click, in tool-number order.
# Each engine is a private lexical environment; no process-global model
# state is changed by any Shiny session.
# Batch use: make_engine("Lognormal")$fit_dataset(...)
# Local package preparation (run this script in RStudio before publishing).
# Hosted Shiny sessions are non-interactive: their dependencies are installed
# by the deployment service, not by the application.
app_packages <- c("shiny", "readxl", "DT", "writexl", "statmod")
package_available <- function(pkg) {
  tryCatch(requireNamespace(pkg, quietly=TRUE), error=function(e) FALSE)
}
prepare_shiny_packages <- function(install_missing=interactive()) {
  # rsconnect is a local deployment tool, not a hosted application dependency.
  required <- if (install_missing) c(app_packages, "rsconnect") else app_packages
  missing <- required[!vapply(required, package_available, logical(1))]
  if (length(missing) && install_missing) {
    message("Installing missing packages: ", paste(missing, collapse=", "))
    install.packages(missing, repos="https://cloud.r-project.org", dependencies=NA)
    missing <- required[!vapply(required, package_available, logical(1))]
  }
  if (length(missing)) stop("Missing packages: ", paste(missing, collapse=", "),
    ". Run the script in an interactive RStudio session before publishing.")
  if (install_missing) message("SUCCESS: Shiny and publishing packages are ready.")
  invisible(TRUE)
}
prepare_shiny_packages()
library(shiny)
options(shiny.maxRequestSize=100*1024^2)

MODEL_LABELS <- c(
  Loglogistic = "Displaced Loglogistic Tool 5",
  Lognormal = "Displaced Lognormal Tool 6",
  Wald = "Displaced Wald Tool 7",
  Gamma = "Displaced Gamma Tool 8",
  Weibull = "Displaced Weibull Tool 9")
MODEL_CHOICES <- c(
  "Tool 5 - Loglogistic" = "Loglogistic",
  "Tool 6 - Lognormal" = "Lognormal",
  "Tool 7 - Wald" = "Wald",
  "Tool 8 - Gamma" = "Gamma",
  "Tool 9 - Weibull" = "Weibull")

model_details <- list(
  Loglogistic = c(
    "Model" = "Displaced log-logistic. F(x)=1/[1+((x-t0)/alpha)^(-beta)] for x>t0; F(x)=0 otherwise.",
    "Parameters" = "t0: displacement/lower endpoint in output units; alpha: positive scale in output units, also median minus t0; beta: positive dimensionless shape. Total median = t0 + alpha.",
    "Alternate parameters" = "location=log(alpha), scale=1/beta (JMP log-location/log-scale convention); these are equivalent transformations, not extra free parameters. There are three free parameters if t0 is estimated, two if t0 is fixed at zero.",
    "Units" = "No unit conversion in the app. The censor value, t0, alpha, fitted and observed percentiles and their SEs use the supplied measurement units. Beta and the alternate log-scale are dimensionless; log-location is log(alpha). Compare likelihood-based goodness-of-fit values only on identical observations in identical units.",
    "SEs" = "Inverse observed information for regular free-parameter fits; the Hessian is 3 x 3 for estimated t0 and 2 x 2 for fixed t0. The fixed-zero delta method excludes t0 uncertainty. Delta method for alpha, beta, and fitted percentiles. SEs of boundary-only fits are missing.",
    "Validation status" = "The individual Tool 5 estimated-threshold solver was checked against Python on 1,500 pooled and stimulus-specific R&R fits and against JMP benchmark cells. Fixed-zero mode still requires independent R-output checking. The combined application has been checked statically, not run-tested in R here."
  ),
  Lognormal = c(
    "Model" = "Displaced lognormal. F(x)=Phi((log(x-t0)-location)/scale) for x>t0; F(x)=0 otherwise. Phi is the standard normal CDF.",
    "Parameters" = "t0: displacement/lower endpoint in output units; location=meanlog, the mean of log(x-t0); scale=sdlog, the positive SD of log(x-t0). Median = t0 + exp(location).",
    "Alternate parameters" = "Three free parameters when t0 is estimated; two when t0 is fixed at zero. The log-location and log-scale are computed on the logarithm of the undisplaced measure in output units.",
    "Units" = "No unit conversion in the app. The censor value, t0, fitted and observed percentiles and their SEs use the supplied measurement units. Location and scale are on the logarithmic scale: location depends on measurement units, while scale (SD of the logarithms) is dimensionless. Compare likelihood-based goodness-of-fit values only on identical observations in identical units.",
    "SEs" = "Inverse observed information for regular free-parameter fits: 3 x 3 Hessian if t0 is estimated, 2 x 2 if fixed. Delta-method SEs for fitted percentiles. SEs of boundary-only fits are missing.",
    "Validation status" = "The individual Tool 6 version 0.7 estimated-threshold results were independently reproduced in Python for all 1,500 R&R fits without a censor cutoff, including 862 regular interior solutions and 638 zero-threshold boundary solutions. BIC, parameters, SEs and percentiles agreed to numerical precision. Fixed-zero mode and the combined application still require R testing."
  ),
  Wald = c(
    "Model" = "Displaced Wald (inverse Gaussian). For y=x-t0>0 the density is sqrt(shape/(2*pi*y^3))*exp(-shape*(y-mean)^2/(2*mean^2*y)); density is 0 otherwise.",
    "Parameters" = "t0: displacement/lower endpoint in output units; mean: positive undisplaced inverse Gaussian mean in output units; shape: positive inverse Gaussian lambda in output units. Total mean = t0 + mean; variance = mean^3/shape.",
    "Alternate parameters" = "Three free parameters when t0 is estimated; two when t0 is fixed at zero. The inverse Gaussian shape is lambda, not dispersion (dispersion = 1/lambda). The statmod package supplies CDF and quantile functions.",
    "Units" = "No unit conversion in the app. The censor value, t0, mean, shape (inverse Gaussian lambda), fitted and observed percentiles and their corresponding SEs use the supplied measurement units. Compare likelihood-based goodness-of-fit values only on identical observations in identical units.",
    "SEs" = "Inverse observed information for regular free-parameter fits; the Hessian is 3 x 3 for estimated t0 and 2 x 2 for fixed t0. The fixed-zero delta method excludes t0 uncertainty. Delta-method SEs for fitted percentiles using central numerical derivatives in positive mean and shape. SEs of boundary-only fits are missing.",
    "Validation status" = "The individual Tool 7 numerical solvers and parameter conventions are unchanged from version 0.7. Estimated-threshold and fixed-zero R results still require independent benchmark validation. The combined application has been checked statically, not run-tested in R here."
  ),
  Gamma = c(
    "Model" = "Displaced gamma. F(x)=pgamma(x-t0, shape=shape, scale=scale) for x>t0; F(x)=0 otherwise.",
    "Parameters" = "t0: displacement/lower endpoint in output units; scale: positive gamma scale in output units; shape: positive dimensionless gamma shape. Mean = t0 + shape*scale; variance = shape*scale^2.",
    "Alternate parameters" = "Three free parameters when t0 is estimated; two when t0 is fixed at zero. Gamma rate = 1/scale; the script reports scale, not rate.",
    "Units" = "No unit conversion in the app. The censor value, t0, gamma scale, fitted and observed percentiles and their corresponding SEs use the supplied measurement units. Gamma shape is dimensionless. Compare likelihood-based goodness-of-fit values only on identical observations in identical units.",
    "SEs" = "Inverse observed information for regular free-parameter fits; the Hessian is 3 x 3 for estimated t0 and 2 x 2 for fixed t0. The fixed-zero delta method excludes t0 uncertainty. Delta-method SEs for fitted percentiles using central numerical derivatives in positive scale and shape. SEs of boundary-only fits are missing.",
    "Validation status" = "The individual Tool 8 numerical solvers and parameter conventions are unchanged from version 0.7. Estimated-threshold and fixed-zero R results still require independent benchmark validation. The combined application has been checked statically, not run-tested in R here."
  ),
  Weibull = c(
    "Model" = "Displaced Weibull. F(x)=1-exp(-((x-t0)/alpha)^beta) for x>t0; F(x)=0 otherwise.",
    "Parameters" = "t0: displacement/lower endpoint in output units; alpha: positive scale in output units; beta: positive dimensionless shape. Median = t0 + alpha*(log(2))^(1/beta).",
    "Alternate parameters" = "location=log(alpha), scale=1/beta (JMP log-location/log-scale convention); equivalent transformations, not extra free parameters. There are three free parameters if t0 is estimated, two if t0 is fixed at zero.",
    "Units" = "No unit conversion in the app. The censor value, t0, alpha, fitted and observed percentiles and their SEs use the supplied measurement units. Beta and alternate log-scale are dimensionless; log-location is log(alpha). Compare likelihood-based goodness-of-fit values only on identical observations in identical units.",
    "SEs" = "Inverse observed information for regular free-parameter fits; the Hessian is 3 x 3 for estimated t0 and 2 x 2 for fixed t0. The fixed-zero delta method excludes t0 uncertainty. Delta method for alpha, beta, and fitted percentiles. SEs of boundary-only fits are missing.",
    "Validation status" = "The individual Tool 9 numerical solvers and parameter conventions are unchanged from version 0.7. Estimated-threshold and fixed-zero R results still require independent benchmark validation. The combined application has been checked statically, not run-tested in R here."
  )
)

make_engine <- function(model) {
  MODEL <- match.arg(model, choices=names(MODEL_LABELS))
  MODEL_LABEL <- unname(MODEL_LABELS[[MODEL]])
  params <- switch(MODEL,
    Weibull = c("location", "scale"),
    Lognormal = c("location", "scale"),
    Loglogistic = c("location", "scale"),
    Gamma = c("scale", "shape"),
    Wald = c("mean", "shape"))

  PROBS <- seq(.05,.95,.05)
  Q_NAMES <- sprintf("q%02d", round(100*PROBS))
  LOG_MODELS <- c("Weibull", "Lognormal", "Loglogistic")

  # p = (location, log-scale, t0) for the three log-location-scale models;
  # p = (scale, shape, t0) for Gamma, (mean, shape lambda, t0) for Wald.
  # p[2] is always positive; p[1] can be negative for log-location models.
  # All likelihood derivatives are in the natural reporting parameterisation.
  evaluate <- function(p, x, derivatives=TRUE) {
    a <- p[1]; b <- p[2]; y <- x - p[3]; n <- length(x)
    if (!all(is.finite(p)) || b<=0 || any(y<=0) ||
        (!(MODEL %in% LOG_MODELS) && a<=0)) return(list(nll=1e100))
    ly <- log(y)
    if (MODEL %in% LOG_MODELS) {
      z <- (ly-a)/b
      if (MODEL=="Weibull") {
        if(any(z>100)) return(list(nll=1e100))
        ez <- exp(z)
        lf <- z-ez; d <- 1-ez; e <- -ez
      } else if (MODEL=="Lognormal") {
        lf <- dnorm(z, log=TRUE); d <- -z; e <- rep(-1,n)
      } else {
        u <- plogis(z); lf <- dlogis(z, log=TRUE)
        d <- 1-2*u; e <- -2*u*(1-u)
      }
      L <- -sum(lf-log(b)-ly)
      if(!derivatives) return(list(nll=L))
      g <- c(sum(d)/b, sum(d*z+1)/b, sum((d/b-1)/y))
      h11 <- -sum(e)/b^2
      h12 <- -sum(e*z+d)/b^2
      h13 <- -sum(e/y)/b^2
      h22 <- -sum(e*z*z+2*d*z+1)/b^2
      h23 <- -sum((e*z+d)/y)/b^2
      h33 <- sum((d/b-1-e/b^2)/y^2)
    } else if (MODEL=="Gamma") {
      # Gamma scale a, shape b.
      sy <- sum(y); si <- sum(1/y)
      L <- -sum(dgamma(y,shape=b,scale=a,log=TRUE))
      if(!derivatives) return(list(nll=L))
      g <- c(-sy/a^2+n*b/a, -sum(ly)+n*log(a)+n*digamma(b),
             (b-1)*si-n/a)
      h11 <- 2*sy/a^3-n*b/a^2
      h12 <- n/a
      h13 <- n/a^2
      h22 <- n*trigamma(b)
      h23 <- si
      h33 <- (b-1)*sum(1/y^2)
    } else {
      # Inverse Gaussian (Wald): mean a; lambda b, variance a^3/b.
      sy <- sum(y); si <- sum(1/y); si2 <- sum(1/y^2)
      L <- -sum(0.5*(log(b)-log(2*pi)-3*ly) -
                  b*(y-a)^2/(2*a^2*y))
      if(!derivatives) return(list(nll=L))
      g <- c(b*(-sy/a^3+n/a^2), -n/(2*b)+.5*sum((y-a)^2/(a^2*y)),
             -1.5*si + b/2*(si2-n/a^2))
      h11 <- b*(3*sy/a^4-2*n/a^3)
      h12 <- -sy/a^3+n/a^2
      h13 <- b*n/a^3
      h22 <- n/(2*b^2)
      h23 <- .5*(si2-n/a^2)
      h33 <- -1.5*si2+b*sum(1/y^3)
    }
    H <- matrix(c(h11,h12,h13,h12,h22,h23,h13,h23,h33),3,3)
    list(nll=L, grad=g, H=H)
  }

  qfun <- function(p, prob=PROBS) {
    a <- p[1]; b <- p[2]; t <- p[3]
    if (MODEL=="Weibull") return(t+exp(a+b*log(-log1p(-prob))))
    if (MODEL=="Lognormal") return(t+exp(a+b*qnorm(prob)))
    if (MODEL=="Loglogistic") return(t+exp(a+b*qlogis(prob)))
    if (MODEL=="Gamma") return(t+qgamma(prob, shape=b, scale=a))
    t+statmod::qinvgauss(prob, mean=a, shape=b)
  }
  cdf <- function(p, x) {
    a <- p[1]; b <- p[2]; y <- pmax(0,x-p[3])
    if (MODEL=="Weibull") return(pweibull(y,shape=1/b,scale=exp(a)))
    if (MODEL=="Lognormal") return(plnorm(y,meanlog=a,sdlog=b))
    if (MODEL=="Loglogistic") return(plogis((log(y)-a)/b))
    if (MODEL=="Gamma") return(pgamma(y,shape=b,scale=a))
    statmod::pinvgauss(y,mean=a,shape=b)
  }
  quantile_gradient <- function(p) {
    if(MODEL %in% LOG_MODELS) {
      z <- switch(MODEL, Weibull=log(-log1p(-PROBS)),
                   Lognormal=qnorm(PROBS), Loglogistic=qlogis(PROBS))
      v <- exp(p[1]+p[2]*z)
      return(cbind(v, v*z, rep(1,length(PROBS))))
    }
    # For Gamma and Wald, central differences on log-positive parameters.
    h <- 1e-4
    G <- matrix(1,length(PROBS),3)
    for(j in 1:2) {
      p1 <- p2 <- p
      p1[j] <- p[j]*exp(h); p2[j] <- p[j]*exp(-h)
      G[,j] <- (qfun(p1)-qfun(p2))/(2*h*p[j])
    }
    G
  }

  # Fixed-width result, including unsuccessful cells.
  empty_result <- function() {
    out <- list(t0=NA_real_, SE_t0=NA_real_)
    for(nm in params) {
      out[[nm]] <- NA_real_; out[[paste0("SE_",nm)]] <- NA_real_
    }
    if(MODEL %in% c("Weibull","Loglogistic")) {
      out$alpha <- out$SE_alpha <- out$beta <- out$SE_beta <- NA_real_
    }
    out <- c(out,list(nLL=NA_real_, AIC=NA_real_, AICc=NA_real_, BIC=NA_real_,
      KS_D=NA_real_, starts_attempted=NA_integer_, regular_starts=NA_integer_,
      boundary_starts=NA_integer_, max_abs_scaled_score=NA_real_,
      better_boundary_nLL=NA_real_, fit_status="Not fitted"))
    for(nm in Q_NAMES) {
      out[[nm]] <- NA_real_; out[[paste0("SE_",nm)]] <- NA_real_
    }
    out
  }
  fit_cell <- function(x, starts=12L, gap=1e-6) {
    out <- empty_result()
    n <- length(x)
    if(n<5L || length(unique(x))<3L) {
      out$fit_status <- "Insufficient distinct RTs"; return(out)
    }
    xmin <- min(x); mid <- median(x); xmax <- max(x)
    if(xmin<=gap) {out$fit_status <- "Minimum RT not above gap";return(out)}
    # Working coordinates q: p[2]=exp(q[2]), t0=xmin*q[3].
    # p[1]=q[1] for log-location models, exp(q[1]) otherwise.
    islog <- MODEL %in% LOG_MODELS
    decode <- function(q) c(if(islog) q[1] else exp(q[1]), exp(q[2]), xmin*q[3])
    jac <- function(p) c(if(islog) 1 else p[1],p[2],xmin)
    encode <- function(p) c(if(islog) p[1] else log(p[1]),log(p[2]),p[3]/xmin)
    if(islog) {
      lower <- c(log(mid)-30, log(.005), 0)
      upper <- c(log(xmax)+5, log(10), 1-gap/xmin)
    } else if(MODEL=="Gamma") {
      lower <- c(log(mid)-20,log(.001),0)
      upper <- c(log(xmax)+5,log(1e7),1-gap/xmin)
    } else {
      lower <- c(log(mid)-20,log(mid)-20,0)
      upper <- c(log(xmax)+5,log(mid)+20,1-gap/xmin)
    }
    fn <- function(q) {
      z <- evaluate(decode(q),x,FALSE)$nll
      if(is.finite(z)) z else 1e100
    }
    gr <- function(q) {
      p <- decode(q); z <- evaluate(p,x,TRUE)
      if(is.null(z$grad) || any(!is.finite(z$grad))) return(rep(0,3))
      z$grad*jac(p)
    }
    initial <- function(t) {
      y <- x-t; l <- log(y); sdlog <- max(sd(l),.01)
      if(MODEL=="Weibull") {
        b <- sdlog*sqrt(6)/pi
        return(c(mean(l)+0.5772156649*b,b,t))
      }
      if(MODEL=="Lognormal") return(c(mean(l),sdlog,t))
      if(MODEL=="Loglogistic") return(c(median(l),sdlog*sqrt(3)/pi,t))
      m <- mean(y); v <- max(var(y),1e-20)
      if(MODEL=="Gamma") return(c(v/m,m*m/v,t))
      c(m,m^3/v,t)
    }
    candidates <- vector("list",starts)
    # Relative starts spread over the feasible threshold range.
    for(i in seq_len(starts)) {
      t <- (xmin-gap)*((i-1)/(starts-1))*.999
      q <- encode(initial(t))
      q <- pmin(upper-1e-9,pmax(lower+1e-9,q))
      r <- tryCatch(optim(q,fn,gr,method="L-BFGS-B",lower=lower,upper=upper,
         control=list(maxit=1500, factr=10, pgtol=1e-8)),
         error=function(e) NULL)
      if(is.null(r)) next
      q <- r$par; p <- decode(q); v <- evaluate(p,x)
      if(is.null(v$grad) || is.null(v$H) || !is.finite(v$nll) ||
         v$nll>=1e90 || any(!is.finite(v$H))) next
      # Newton polish regular interior solutions in natural parameters.
      tol <- 1e-7
      inside <- function(q) all(q>lower+tol & q<upper-tol)
      if(inside(q)) {
        for(j in 1:20) {
          p <- decode(q); v <- evaluate(p,x)
          if(max(abs(v$grad*jac(p)))<1e-7) break
          D <- diag(jac(p)); Hs <- D %*% v$H %*% D
          E <- tryCatch(eigen(Hs,symmetric=TRUE,only.values=TRUE)$values,
                        error=function(e) c(-1))
          if(min(E)<=0) break
          step <- tryCatch(solve(v$H,v$grad),error=function(e) NULL)
          if(is.null(step)) break
          accepted <- FALSE
          for(f in 2^-(0:20)) {
            trial <- p-f*step
            if(trial[2]<=0 || (!islog && trial[1]<=0)) next
            qt <- encode(trial)
            if(all(is.finite(qt)) && inside(qt) &&
               fn(qt)<=v$nll+1e-11) {q <- qt; accepted <- TRUE;break}
          }
          if(!accepted) break
        }
      }
      p <- decode(q); v <- evaluate(p,x)
      if(is.null(v$grad) || any(!is.finite(v$grad)) || any(!is.finite(v$H))) next
      g <- v$grad*jac(p)
      D <- diag(jac(p)); Hs <- D %*% v$H %*% D
      E <- tryCatch(eigen(Hs,symmetric=TRUE,only.values=TRUE)$values,
                   error=function(e) c(-1))
      low <- q<=lower+tol; high <- q>=upper-tol
      pg <- g
      pg[low & g>=0] <- 0; pg[high & g<=0] <- 0
      regular <- inside(q) && max(abs(g))<.01 &&
         min(E)>0 && min(E)/max(E)>1e-10
      boundary <- any(low|high) && max(abs(pg))<.01
      if(regular || boundary)
        candidates[[i]] <- list(p=p,nll=v$nll,Hs=Hs,g=max(abs(pg)),
                       D=D,regular=regular,boundary=boundary)
    }
    valid <- Filter(Negate(is.null),candidates)
    regular <- Filter(function(z) z$regular,valid)
    boundary <- Filter(function(z) z$boundary,valid)
    out$starts_attempted <- starts
    out$regular_starts <- length(regular)
    out$boundary_starts <- length(boundary)
    best <- function(v) v[[which.min(vapply(v,function(z)z$nll,numeric(1)))]]
    if(length(regular)) {
      r <- best(regular)
      out$fit_status <- "Interior local maximum"
      if(length(boundary) && best(boundary)$nll<r$nll-1e-6) {
        out$better_boundary_nLL <- best(boundary)$nll
        out$fit_status <- "Interior; better boundary fit exists (review)"
      }
    } else if(length(boundary)) {
      r <- best(boundary)
      out$fit_status <- "Boundary fit; SEs withheld (review)"
    } else {
      out$fit_status <- "No reliable converged fit"
      return(out)
    }
    p <- r$p
    se <- rep(NA_real_,3)
    V <- NULL
    if(r$regular) {
      V <- tryCatch(r$D %*% solve(r$Hs) %*% r$D,error=function(e)NULL)
      if(!is.null(V) && all(is.finite(V)) && all(diag(V)>0)) {
        se <- sqrt(diag(V))
      } else {V <- NULL;out$fit_status <- paste(out$fit_status,"; SEs unavailable")}
    }
    out$t0 <- p[3]; out$SE_t0 <- se[3]
    for(j in 1:2) {
      out[[params[j]]] <- p[j];out[[paste0("SE_",params[j])]] <- se[j]
    }
    if(MODEL %in% c("Weibull","Loglogistic")) {
      out$alpha <- exp(p[1]);out$SE_alpha <- out$alpha*se[1]
      out$beta <- 1/p[2];out$SE_beta <- se[2]/p[2]^2
    }
    out$nLL <- r$nll
    k <- 3
    out$AIC <- 2*r$nll+2*k
    out$AICc <- if(n>k+1) out$AIC+2*k*(k+1)/(n-k-1) else NA_real_
    out$BIC <- 2*r$nll+k*log(n)
    F <- tryCatch(cdf(p,sort(x)),error=function(e) rep(NA_real_,n))
    if(all(is.finite(F)))
      out$KS_D <- max(seq_len(n)/n-F,F-(seq_len(n)-1)/n)
    out$max_abs_scaled_score <- r$g
    q <- tryCatch(qfun(p),error=function(e)rep(NA_real_,length(PROBS)))
    qs <- rep(NA_real_,length(PROBS))
    if(!is.null(V)) {
      G <- tryCatch(quantile_gradient(p),error=function(e)NULL)
      if(!is.null(G) && all(is.finite(G))) {
        vv <- rowSums((G%*%V)*G)
        qs <- sqrt(ifelse(vv>=0,vv,NA_real_))
      }
    }
    for(i in seq_along(Q_NAMES)) {
      nm <- Q_NAMES[i];out[[nm]] <- if(is.finite(q[i]))q[i] else NA_real_
      out[[paste0("SE_",nm)]] <- if(is.finite(qs[i]))qs[i] else NA_real_
    }
    out
  }


  # Two-parameter fit with the displacement fixed at exactly zero.
  # The t0 direction is NOT included in optimization or observed information.
  # We retain the three-coordinate density/CDF/quantile interfaces for reporting.
  fit_fixed_cell <- function(x, starts=12L) {
    out <- empty_result()
    out$t0 <- 0
    n <- length(x)
    if(n<5L || length(unique(x))<3L){
      out$fit_status <- "Fixed t0=0; insufficient distinct observations";return(out)
    }
    if(any(!is.finite(x)) || any(x<=0)){
      out$fit_status <- "Fixed t0=0; retained values must be strictly positive";return(out)
    }
    mid <- median(x); xmax <- max(x); islog <- MODEL %in% LOG_MODELS
    decode <- function(q)c(if(islog)q[1]else exp(q[1]),exp(q[2]),0)
    encode <- function(p)c(if(islog)p[1]else log(p[1]),log(p[2]))
    jac <- function(p)c(if(islog)1 else p[1],p[2])
    if(islog){
      lower<-c(log(mid)-30,log(.005));upper<-c(log(xmax)+5,log(10))
    } else if(MODEL=="Gamma"){
      lower<-c(log(mid)-20,log(.001));upper<-c(log(xmax)+5,log(1e7))
    } else {
      lower<-c(log(mid)-20,log(mid)-20);upper<-c(log(xmax)+5,log(mid)+20)
    }
    fn <- function(q){
      z<-evaluate(decode(q),x,FALSE)$nll
      if(is.finite(z))z else 1e100
    }
    # Work only with the free parameters and their 2 x 2 observed Hessian.
    eval2 <- function(p){
      z<-evaluate(p,x,TRUE)
      if(is.null(z$grad)||is.null(z$H))return(NULL)
      g<-z$grad[1:2];H<-z$H[1:2,1:2,drop=FALSE]
      if(!is.finite(z$nll)||z$nll>=1e90||any(!is.finite(g))||any(!is.finite(H)))return(NULL)
      list(nll=z$nll,grad=g,H=H)
    }
    gr <- function(q){
      p<-decode(q);z<-eval2(p)
      if(is.null(z))return(rep(0,2L))
      z$grad*jac(p)
    }
    l<-log(x);sdl<-max(sd(l),.01);m<-mean(x);v<-max(var(x),1e-20)
    p0<-switch(MODEL,
      Weibull=c(mean(l)+0.5772156649*sdl*sqrt(6)/pi,sdl*sqrt(6)/pi,0),
      Lognormal=c(mean(l),sqrt(mean((l-mean(l))^2)),0),
      Loglogistic=c(median(l),sdl*sqrt(3)/pi,0),
      Gamma=c(v/m,m*m/v,0),
      Wald=c(m,m^3/v,0))
    q0<-encode(p0)
    tol<-1e-7
    inside<-function(q)all(q>lower+tol & q<upper-tol)
    offsets<-c(0,seq(-2,2,length.out=starts-1L))
    candidates<-vector("list",starts)
    for(i in seq_len(starts)){
      off<-offsets[i]
      q<-q0
      q[2]<-q[2]+off
      if(MODEL=="Gamma")q[1]<-q[1]-off
      if(islog)q[1]<-q[1]+off*sdl*.15
      q<-pmin(upper-1e-9,pmax(lower+1e-9,q))
      r<-tryCatch(optim(q,fn,gr,method="L-BFGS-B",lower=lower,upper=upper,
        control=list(maxit=1500,factr=10,pgtol=1e-8)),error=function(e)NULL)
      if(is.null(r))next
      q<-r$par
      # Newton polish in the two natural parameter coordinates, not t0.
      if(inside(q)){
        for(j in 1:20){
          p<-decode(q);z<-eval2(p)
          if(is.null(z)||max(abs(z$grad*jac(p)))<1e-7)break
          D<-diag(jac(p));Hs<-D%*%z$H%*%D
          E<-tryCatch(eigen(Hs,symmetric=TRUE,only.values=TRUE)$values,error=function(e)-1)
          if(min(E)<=0)break
          step<-tryCatch(solve(z$H,z$grad),error=function(e)NULL)
          if(is.null(step))break
          accepted<-FALSE
          for(f in 2^-(0:20)){
            trial<-c(p[1:2]-f*step,0)
            if(trial[2]<=0||(!islog&&trial[1]<=0))next
            qt<-encode(trial)
            if(all(is.finite(qt)) && inside(qt) && fn(qt)<=z$nll+1e-11){
              q<-qt;accepted<-TRUE;break
            }
          }
          if(!accepted)break
        }
      }
      p<-decode(q);z<-eval2(p)
      if(is.null(z))next
      g<-z$grad*jac(p);D<-diag(jac(p));Hs<-D%*%z$H%*%D
      E<-tryCatch(eigen(Hs,symmetric=TRUE,only.values=TRUE)$values,error=function(e)-1)
      low<-q<=lower+tol;high<-q>=upper-tol
      pg<-g;pg[low & g>=0]<-0;pg[high & g<=0]<-0
      regular<-inside(q)&&max(abs(g))<.01&&min(E)>0&&min(E)/max(E)>1e-10
      boundary<-any(low|high)&&max(abs(pg))<.01
      if(regular||boundary)candidates[[i]]<-list(p=p,nll=z$nll,Hs=Hs,D=D,
          g=max(abs(pg)),regular=regular,boundary=boundary)
    }
    valid<-Filter(Negate(is.null),candidates)
    regular<-Filter(function(z)z$regular,valid)
    boundary<-Filter(function(z)z$boundary,valid)
    out$starts_attempted<-starts
    out$regular_starts<-length(regular);out$boundary_starts<-length(boundary)
    best<-function(v)v[[which.min(vapply(v,function(z)z$nll,numeric(1)))]]
    if(length(regular)){
      r<-best(regular)
      out$fit_status<-"Fixed t0=0; regular maximum"
      if(length(boundary)&&best(boundary)$nll<r$nll-1e-6){
        out$better_boundary_nLL<-best(boundary)$nll
        out$fit_status<-"Fixed t0=0; better free-parameter boundary fit exists (review)"
      }
    } else if(length(boundary)){
      r<-best(boundary)
      out$fit_status<-"Fixed t0=0; free-parameter boundary fit; SEs withheld (review)"
    } else {
      out$fit_status<-"Fixed t0=0; no reliable converged fit";return(out)
    }
    p<-r$p;se<-rep(NA_real_,2L);V<-NULL
    if(r$regular){
      V<-tryCatch(r$D%*%solve(r$Hs)%*%r$D,error=function(e)NULL)
      if(!is.null(V)&&all(is.finite(V))&&all(diag(V)>0)){
        se<-sqrt(diag(V))
      } else {
        V<-NULL;out$fit_status<-paste(out$fit_status,"; SEs unavailable")
      }
    }
    # SE_t0 stays missing: t0 is fixed by design, not an estimated parameter.
    for(j in 1:2){
      out[[params[j]]]<-p[j];out[[paste0("SE_",params[j])]]<-se[j]
    }
    if(MODEL %in% c("Weibull","Loglogistic")){
      out$alpha<-exp(p[1]);out$SE_alpha<-out$alpha*se[1]
      out$beta<-1/p[2];out$SE_beta<-se[2]/p[2]^2
    }
    out$nLL<-r$nll
    k<-2L
    out$AIC<-2*r$nll+2*k
    out$AICc<-if(n>k+1)out$AIC+2*k*(k+1)/(n-k-1)else NA_real_
    out$BIC<-2*r$nll+k*log(n)
    F<-tryCatch(cdf(p,sort(x)),error=function(e)rep(NA_real_,n))
    if(all(is.finite(F)))out$KS_D<-max(seq_len(n)/n-F,F-(seq_len(n)-1)/n)
    out$max_abs_scaled_score<-r$g
    q<-tryCatch(qfun(p),error=function(e)rep(NA_real_,length(PROBS)))
    qs<-rep(NA_real_,length(PROBS))
    if(!is.null(V)){
      G<-tryCatch(quantile_gradient(p)[,1:2,drop=FALSE],error=function(e)NULL)
      if(!is.null(G)&&all(is.finite(G))){
        vv<-rowSums((G%*%V)*G);qs<-sqrt(ifelse(vv>=0,vv,NA_real_))
      }
    }
    for(i in seq_along(Q_NAMES)){
      nm<-Q_NAMES[i];out[[nm]]<-if(is.finite(q[i]))q[i]else NA_real_
      out[[paste0("SE_",nm)]]<-if(is.finite(qs[i]))qs[i]else NA_real_
    }
    out
  }

  # The output order is measure-major, with the three subsets adjacent.
  # This gives All_t0, A_t0, B_t0, All_alpha, A_alpha, B_alpha, etc.
  SUBSETS <- c("All","A","B")
  PARAM_NAMES <- switch(MODEL,
    Loglogistic = c("t0","alpha","beta","location","scale"),
    Lognormal = c("t0","location","scale"),
    Wald = c("t0","mean","shape"),
    Gamma = c("t0","scale","shape"),
    Weibull = c("t0","alpha","beta","location","scale"))
  COUNT_NAMES <- c("N_total","N_used","N_invalid","N_below_cutoff","Pct_below_cutoff")
  GOF_NAMES <- c("nLL","AIC","AICc","BIC","KS_D","k")
  DIAG_NAMES <- c("fit_status","starts_attempted","regular_starts","boundary_starts",
                  "max_abs_scaled_score","better_boundary_nLL")
  FIT_NAMES <- c(COUNT_NAMES, PARAM_NAMES, paste0("SE_",PARAM_NAMES), GOF_NAMES,
                 Q_NAMES, paste0("SE_",Q_NAMES), DIAG_NAMES)
  OBS_NAMES <- c(COUNT_NAMES, "mean","SE_mean","minimum","maximum",Q_NAMES)

  wide_names <- function(fields) unlist(lapply(fields, function(nm)
    paste0(SUBSETS,"_",nm)),use.names=FALSE)

  wide_record <- function(records, fields) {
    stopifnot(identical(names(records),SUBSETS))
    out <- list()
    for (nm in fields) for (g in SUBSETS)
      out[[paste0(g,"_",nm)]] <- records[[g]][[nm]]
    out
  }

  analyse_subset <- function(v, cutoff, starts, gap, floor, rt_mode, fixed_zero=FALSE) {
    valid <- is.finite(v)
    if (rt_mode) valid <- valid & v > 0
    below <- rep(FALSE,length(v))
    if (!is.null(cutoff)) below <- valid & v < cutoff
    x <- v[valid & !below]
    n <- length(x)
    count <- list(N_total=length(v), N_used=n, N_invalid=sum(!valid),
                  N_below_cutoff=sum(below),
                  Pct_below_cutoff=if(length(v))100*sum(below)/length(v)else NA_real_)
    fit <- tryCatch({
      if (fixed_zero) {
        fit_fixed_cell(x,starts=starts)
      } else if (n && any(x-floor <= gap)) {
        a <- empty_result()
        a$fit_status <- "Displacement lower bound too high for shortest retained value"
        a
      } else {
        # Translation permits an explicitly negative lower bound for general measures.
        # For RT, floor=0 and the original likelihood is unchanged.
        a <- fit_cell(x-floor,starts,gap)
        a$t0 <- a$t0+floor
        for (nm in Q_NAMES) a[[nm]] <- a[[nm]]+floor
        a
      }
    },error=function(e) {
      a <- empty_result()
      if(fixed_zero)a$t0<-0
      a$fit_status <- paste("Fit error:",conditionMessage(e))
      a
    })
    fit$k <- if(fixed_zero)2L else 3L
    oq <- if(n) as.numeric(quantile(x,PROBS,type=7,names=FALSE)) else rep(NA_real_,length(PROBS))
    names(oq) <- Q_NAMES
    obs <- c(count,list(mean=if(n)mean(x)else NA_real_,
                       SE_mean=if(n>1)sd(x)/sqrt(n)else NA_real_,
                       minimum=if(n)min(x)else NA_real_,
                       maximum=if(n)max(x)else NA_real_),as.list(oq))
    list(fit=c(count,fit), observed=obs)
  }

  # A non-Shiny entry point for independent validation and batch use.
  # Column names are kept for selected predictors; selected ID is labelled id.
  # Cell keys are coded as integers so punctuation in predictor labels cannot
  # cause collisions. Absent stimulus subsets retain their cells and report N=0.
  fit_dataset <- function(d,idcol,predictors,stimcol,measurecol,A_value,B_value,
                          unit="s",cutoff=NULL,starts=12L,gap=1e-6,floor=0,
                          progress=function(i,total){},fixed_zero=FALSE) {
    groups <- c(idcol,predictors)
    selected <- c(groups,stimcol,measurecol)
    stopifnot(length(predictors)>=1L,length(predictors)<=3L,
              all(selected %in% names(d)),!anyDuplicated(selected),
              nrow(d)>0,unit %in% c("s","ms","raw","as_supplied"),
              is.finite(gap),gap>0,is.finite(floor),
              is.finite(starts),starts==as.integer(starts),starts>=3,starts<=50)
    stopifnot(is.logical(fixed_zero),length(fixed_zero)==1L,!is.na(fixed_zero))
    if(!is.null(cutoff)) stopifnot(length(cutoff)==1L,is.finite(cutoff))
    if(any(!complete.cases(d[,groups,drop=FALSE])) ||
       any(vapply(d[,groups,drop=FALSE],function(x)any(!nzchar(trimws(as.character(x)))),logical(1))))
      stop("Missing or blank ID/predictor values. Correct these rows in the input file.")
    st <- as.character(d[[stimcol]])
    if(any(is.na(st) | !nzchar(trimws(st)) | !(st %in% c(A_value,B_value))) ||
        identical(A_value,B_value))
      stop("Stimulus must have exactly two nonmissing values across the selected input.")
    key_names <- c("id",predictors)
    if(anyDuplicated(key_names) ||
       any(key_names %in% c(wide_names(FIT_NAMES),wide_names(OBS_NAMES))))
      stop("Predictor names conflict with output columns. Rename those input columns.")
    raw <- suppressWarnings(as.numeric(as.character(d[[measurecol]])))
    # as_supplied retains the measurement units and requires positive values.
    if(unit=="ms") raw <- raw/1000
    rt_mode <- unit!="raw"
    if(rt_mode) floor <- 0
    codes <- lapply(d[,groups,drop=FALSE],function(v)match(v,unique(v)))
    cell <- do.call(interaction,c(codes,list(drop=TRUE,sep=":")))
    ix <- split(seq_len(nrow(d)),cell)
    keys <- d[vapply(ix,function(z)z[1],integer(1)),groups,drop=FALSE]
    ix <- ix[do.call(order,unname(as.list(keys)))]
    results <- observed <- vector("list",length(ix))
    for(i in seq_along(ix)) {
      z <- ix[[i]]
      key <- as.list(d[z[1],groups,drop=FALSE])
      names(key) <- key_names
      a <- list(All=raw[z],A=raw[z][st[z]==A_value],B=raw[z][st[z]==B_value])
      aa <- lapply(a,analyse_subset,cutoff=cutoff,starts=starts,gap=gap,
                   floor=floor,rt_mode=rt_mode,fixed_zero=fixed_zero)
      f <- lapply(aa,function(v)v$fit)
      o <- lapply(aa,function(v)v$observed)
      results[[i]] <- as.data.frame(c(key,wide_record(f,FIT_NAMES)),
                                    check.names=FALSE,stringsAsFactors=FALSE)
      observed[[i]] <- as.data.frame(c(key,wide_record(o,OBS_NAMES)),
                                     check.names=FALSE,stringsAsFactors=FALSE)
      progress(i,length(ix))
    }
    result <- do.call(rbind,results)
    obs <- do.call(rbind,observed)
    rownames(result) <- rownames(obs) <- NULL
    stopifnot(nrow(result)==length(ix),
              identical(names(result),c(key_names,wide_names(FIT_NAMES))),
              all(result$All_N_total==result$A_N_total+result$B_N_total),
              all(result$All_N_used==result$A_N_used+result$B_N_used))
    list(results=result,observed=obs)
  }

  README_STATIC <- c(
    "Model" = unname(model_details[[MODEL]][["Model"]]),
    "Parameters" = unname(model_details[[MODEL]][["Parameters"]]),
    "Alternate parameters" = unname(model_details[[MODEL]][["Alternate parameters"]]),
    "Units" = unname(model_details[[MODEL]][["Units"]]),
    "Censor" = "Leave blank for no additional exclusion, or enter the lowest value to include, in the same units as column G. Values strictly below it are excluded; values equal to it are retained. Missing, nonnumeric, nonfinite and nonpositive measurements are invalid. This is exclusion, not a censored or truncated likelihood.",
    "Likelihood" = "Exact-observation maximum likelihood. Fits are calculated independently for All, A and B within each id/predictor cell; All pools observations, it is not an average of A and B fits.",
    "Threshold option" = "Leave the threshold field blank to estimate t0 separately in All, A and B. Enter 0 to fix t0 at zero in all subsets; only the remaining two parameters are estimated. Fixed t0 has no estimated SE, so SE_t0 is blank. Retained values must exceed zero in fixed-zero mode; no displacement floor or numerical gap is applied.",
    "Displacement constraint" = "When t0 is estimated, 0 <= t0 <= min(retained measure)-gap. The internal numerical gap is 0.000001 in the supplied units. This interface is for positive measurements and nonnegative displacement; transform signed measurements appropriately before use if needed.",
    "Optimization" = "Multiple L-BFGS-B starts with analytic gradient and Newton refinement. Regular interior local maxima preferred. The numerical gap and bounds are computational constraints; global MLE is not claimed.",
    "Fit status" = "Boundary-only fits have no SEs. If a better boundary solution exists its nLL is reported as better_boundary_nLL; review all flagged fits. With fewer than five observations or fewer than three distinct observations, fitted results are missing.",
    "SEs" = unname(model_details[[MODEL]][["SEs"]]),
    "Goodness of fit" = "nLL=-log likelihood; AIC=2*nLL+2*k; AICc=AIC+2*k*(k+1)/(N-k-1) when N>k+1; BIC=2*nLL+k*log(N); k=3 when t0 is estimated, k=2 when t0 is fixed at zero. Each subset reports k. KS_D is descriptive; no fitted-model KS p-value is supplied.",
    "Percentiles" = "Fitted q05 to q95 in 5% increments and corresponding delta-method SEs. Observed percentiles are R type 7 quantiles; observed mean SE is sample SD / sqrt(N).",
    "Counts" = "N_total before exclusion; N_invalid missing, nonfinite, nonnumeric or nonpositive; N_below_cutoff among valid values; N_used retained; Pct_below_cutoff=100*N_below_cutoff/N_total, NA when N_total=0.",
    "Output structure" = "Tool is the first column of the Results and Observed tables. All cells for each selected tool are stacked in tool-number order. Each statistic has three adjacent columns All_, A_, B_; parameter estimates precede all parameter SEs, then GOF, fitted percentiles, percentile SEs and diagnostic fields. Parameter columns not applicable to a model are blank; shared parameter names have the model-specific meanings stated in its README block.",
    "Validation status" = unname(model_details[[MODEL]][["Validation status"]])
  )
  README_TABLE <- data.frame(Item=names(README_STATIC),Value=unname(README_STATIC),
                             stringsAsFactors=FALSE)

    list(model=MODEL,label=MODEL_LABEL,fit_dataset=fit_dataset,readme=README_TABLE,
         fit_cell=fit_cell,fit_fixed_cell=fit_fixed_cell,parameter_names=PARAM_NAMES)
}

# Interface
# Standard input shared by the Binary Decision Tools (2026-12-22).
# A=id, B=f1, C=f2 (optional), D=f3 (optional), E=stimulus,
# F=response (tool-dependent), G=continuous measure (tool-dependent).
# Columns H onwards are never used in analysis.
standard_text <- function(x) trimws(as.character(x))
standard_nonblank <- function(x) !is.na(x) & nzchar(standard_text(x))
standard_read <- function(file,min_cols) {
  ext <- tolower(tools::file_ext(file$name))
  if(!ext %in% c("csv","xlsx")) stop("Upload a CSV or XLSX file.")
  sheet <- "CSV"
  if(ext=="xlsx") {
    sheets <- readxl::excel_sheets(file$datapath)
    preferred <- match(c("userinput","input","data","sheet1"),
      tolower(gsub("[^a-zA-Z0-9]","",sheets)),nomatch=0L)
    preferred <- preferred[preferred>0L]
    sheet <- if(length(preferred))sheets[preferred[1L]]else sheets[1L]
    d <- as.data.frame(readxl::read_excel(file$datapath,sheet=sheet,
      .name_repair="minimal",col_types="text"),check.names=FALSE)
  } else {
    d <- read.csv(file$datapath,check.names=FALSE,stringsAsFactors=FALSE,
                  colClasses="character",na.strings="",row.names=NULL)
  }
  if(ncol(d)<min_cols || !nrow(d))
    stop(paste("The file requires columns A through",LETTERS[min_cols],"and at least one data row."))
  # Unused columns are identified by their data contents, not their headings.
  gp <- c(1L,2L,which(vapply(d[3:4],function(z)any(standard_nonblank(z)),logical(1)))+2L)
  hdr <- names(d)[gp]
  if(any(!nzchar(trimws(hdr))) || anyDuplicated(hdr))
    stop("Active identifier and predictor columns need nonblank, unique headings.")
  if(any(!vapply(d[1:2],function(z)any(standard_nonblank(z)),logical(1))))
    stop("Columns A and B (identifier and first predictor) are required.")
  st <- standard_text(d[[5L]])
  if(any(!standard_nonblank(st))) stop("Column E contains a missing stimulus value.")
  lev <- sort(unique(st))
  if(length(lev)!=2L)stop("Column E (stimulus) must contain exactly two distinct values.")
  list(data=d[,seq_len(min(7L,ncol(d))),drop=FALSE],sheet=sheet,
       groups=gp,stimulus=st,levels=lev,
       ignored=max(0L,ncol(d)-7L))
}

# The order is always 5, 6, 7, 8, 9, regardless of click order.
ordered_models <- function(models) {
  names(MODEL_LABELS)[names(MODEL_LABELS) %in% models]
}
tool_name <- function(model) {
  names(MODEL_CHOICES)[match(model,unname(MODEL_CHOICES))]
}
tool_tag <- function(d,model) {
  if("Tool" %in% names(d)) stop("Rename the input predictor called Tool: that column name is reserved.")
  data.frame(Tool=rep(tool_name(model),nrow(d)),d,check.names=FALSE,stringsAsFactors=FALSE)
}
wide_columns <- function(fields) {
  unlist(lapply(fields,function(field) paste0(c("All","A","B"),"_",field)),use.names=FALSE)
}
stack_fitted <- function(fits,engines) {
  # Common leading identifiers and counts, all applicable parameter estimates,
  # all parameter SEs, then the unchanged common GoF/percentile/diagnostic columns.
  union_parameters <- unique(unlist(lapply(engines,function(e)e$parameter_names),use.names=FALSE))
  canonical <- c("t0","alpha","beta","location","scale","mean","shape")
  parameters <- canonical[canonical %in% union_parameters]
  stopifnot(setequal(parameters,union_parameters))
  first <- names(fits[[1L]]$results)
  start_param <- match("All_t0",first)
  start_gof <- match("All_nLL",first)
  stopifnot(!is.na(start_param),!is.na(start_gof),start_param>1L,start_gof>start_param)
  order_cols <- c("Tool",first[seq_len(start_param-1L)],
                  wide_columns(parameters),wide_columns(paste0("SE_",parameters)),
                  first[seq.int(start_gof,length(first))])
  stopifnot(!anyDuplicated(order_cols))
  blocks <- lapply(seq_along(fits),function(j) {
    tab <- tool_tag(fits[[j]]$results,engines[[j]]$model)
    # Fill only absent parameter/SE columns with missing numerical values.
    extra <- setdiff(names(tab),order_cols)
    missing <- setdiff(order_cols,names(tab))
    stopifnot(length(extra)==0L,
              all(missing %in% c(wide_columns(parameters),wide_columns(paste0("SE_",parameters)))))
    for(nm in missing) tab[[nm]] <- rep(NA_real_,nrow(tab))
    tab[,order_cols,drop=FALSE]
  })
  ans <- do.call(rbind,blocks)
  rownames(ans) <- NULL
  stopifnot(identical(names(ans),order_cols),
            nrow(ans)==sum(vapply(blocks,nrow,integer(1))))
  ans
}
stack_observed <- function(fits,engines) {
  # Observed statistics are identical between models with the same input/censor;
  # repeat per tool so the first column and row order match Results.
  blocks <- lapply(seq_along(fits),function(j)
    tool_tag(fits[[j]]$observed,engines[[j]]$model))
  ans <- do.call(rbind,blocks)
  rownames(ans) <- NULL
  ans
}
selected_readme <- function(models) {
  do.call(rbind,lapply(models,function(m)tool_tag(make_engine(m)$readme,m)))
}
download_prefix <- function(models) {
  if(length(models)==1L) return(paste0("Displaced",models))
  paste0("DisplacedTools",paste(match(models,names(MODEL_LABELS))+4L,collapse="-"))
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {font-size: 15px; color: #17212b;}
    .well {background: #f4f6f8; border: 1px solid #d8e0e6;}
    .btn-primary {background: #234c70; border-color:#234c70;}
    .shiny-output-error-validation {color:#a13b28;}
    .help-block {font-size: 13px;}
    .download-stack .btn {margin-top: 6px;}
  "))),
  titlePanel("Displaced Distribution Tools 5-9"),
  sidebarLayout(
    sidebarPanel(width=4,
      selectInput("model","Distribution(s): choose one or more",choices=MODEL_CHOICES,selected="Loglogistic",multiple=TRUE),
      fileInput("file","Input file",accept=c(".xlsx",".csv")),
      uiOutput("stimulus_control"),
      textInput("cutoff","Censor: lowest value to include",value="",placeholder="Blank = no exclusion"),
      textInput("threshold","Threshold t0 (blank = estimate; 0 = fix at zero)",value="",placeholder="Estimate"),
      actionButton("run","Calculate",class="btn-primary"),
      br(),br(),
      tags$div(class="download-stack",
        downloadButton("download_xlsx","Download Excel"),
        downloadButton("download_csv","Download results CSV"),
        downloadButton("download_obs","Download observed CSV"),
        downloadButton("download_readme","Download README"))
    ),
    mainPanel(width=8,
      textOutput("source_status"),
      tabsetPanel(id="main_tabs",
        tabPanel("Introduction",
          h3("Input file (.csv or .xlsx)"),
          tags$ul(
            tags$li("Column A: identifier (required)."),
            tags$li("Column B: predictor factor 1 (required)."),
            tags$li("Column C: predictor factor 2 (blank if unused)."),
            tags$li("Column D: predictor factor 3 (blank if unused)."),
            tags$li("Column E: stimulus (exactly two values, required)."),
            tags$li("Column F: response (not used by this tool)."),
            tags$li("Column G: continuous measure (required, e.g. RT)."),
            tags$li("Columns H onwards: ignored.")),
          p("Use your own headings in row 1. Each subsequent row is one observation. Select one or more distributions, upload a file, select stimulus A, and calculate. Every selected distribution uses the same input observations, censor and threshold settings. Stimulus B is the other value. The tool uses the supplied measurement units without conversion. Enter a censor value in those units or leave it blank for no additional exclusion. Only positive, finite measurements are valid. Leave threshold blank to fit three free parameters, or enter 0 to fit two."),
          h3("Output file (.csv or .xlsx)"),
          p("The first column identifies the tool. Each selected tool has one row per id and observed predictor combination. All rows for Tool 5 appear first if selected, then Tool 6, and so on. The id and predictor columns are followed by results separately for All stimuli, stimulus A and stimulus B."),
          p("The results include N, all parameter estimates, all corresponding standard errors, goodness of fit, percentiles and their standard errors. All, A and B are adjacent for each statistic. Parameters not used by a selected model are blank; the README defines each model’s parameters."),
          p("Excel includes README, USER_INPUT, Results and Observed worksheets. The same fitted-results table can be downloaded as CSV, with separate observed-results and README downloads."),
          p("The workbook filename and README identify all selected distributions, tool numbers, stimulus A/B values and estimation settings. Response is ignored. All identifiers and observed predictor combinations are analysed automatically. Entirely blank optional predictor columns C and D are ignored.")),
        tabPanel("Input preview",DT::DTOutput("preview")),
        tabPanel("Results",textOutput("result_status"),DT::DTOutput("results")),
        tabPanel("Observed",DT::DTOutput("observed")),
        tabPanel("README",tableOutput("readme"))
      )
    )
  )
)

server <- function(input,output,session) {
  selected_models <- reactive({
    models <- ordered_models(input$model)
    validate(need(length(models)>0L,"Select at least one distribution."))
    models
  })
  info <- reactive({req(input$file); standard_read(input$file,7L)})
  data_in <- reactive({
    a<-info()
    # Position-based selection: only active groups, E and G enter the solver.
    d<-a$data[,c(a$groups,5L,7L),drop=FALSE]
    gn<-names(a$data)[a$groups]
    nn<-make.unique(c(gn,".stimulus_internal",".measure_internal"))
    names(d)<-nn
    # Preserve numeric grouping variables in the results, without converting
    # textual identifiers with leading zeros into numbers.
    for (j in seq_along(gn)) {
      x<-d[[j]]
      ok<-!is.na(x) & nzchar(trimws(x))
      if(any(ok) && all(grepl("^[+-]?(0|[1-9][0-9]*)([.][0-9]+)?([eE][+-]?[0-9]+)?$",trimws(x[ok]))))
        d[[j]]<-suppressWarnings(as.numeric(x))
    }
    d[[nn[length(nn)-1L]]]<-a$stimulus
    list(data=d,groups=gn,stim=nn[length(nn)-1L],measure=nn[length(nn)],raw=a$data)
  })
  output$stimulus_control <- renderUI({
    vals<-info()$levels
    tagList(selectInput("stimA","Stimulus A — signal value",
        c("Select signal"="",setNames(vals,vals)),selected=""),
      textOutput("stimB"))
  })
  output$stimB <- renderText({
    vals<-info()$levels;req(input$stimA,input$stimA %in% vals)
    paste("Stimulus B — foil value:",setdiff(vals,input$stimA))
  })
  output$source_status <- renderText({
    a<-info();paste(format(nrow(a$data),big.mark=","),"input rows; worksheet:",
      a$sheet,"; ignored additional columns:",a$ignored)
  })
  output$preview <- DT::renderDT({
    DT::datatable(head(info()$data,50L),rownames=FALSE,
      options=list(scrollX=TRUE,pageLength=10))
  })
  settings_key <- reactive({
    list(models=ordered_models(input$model),file=input$file$datapath,signal=input$stimA,threshold=input$threshold,
      cutoff=input$cutoff)
  })
  raw_run <- eventReactive(input$run,{
    models <- selected_models()
    engines <- lapply(models,make_engine)
    a<-info();dat<-data_in();d<-dat$data;pp<-dat$groups[-1L]
    validate(need(!("Tool" %in% pp),"Rename the input predictor called Tool: that column name is reserved."))
    validate(need(length(input$stimA)==1L && input$stimA %in% a$levels,"Select stimulus A."))
    # Keep the existing validated optimization settings internal.
    starts <- 12L
    gap <- 1e-6
    floor <- 0
    cutoff_text <- trimws(if(is.null(input$cutoff)) "" else input$cutoff)
    cutoff <- NULL
    if(nzchar(cutoff_text)) {
      cutoff <- suppressWarnings(as.numeric(cutoff_text))
      validate(need(length(cutoff)==1L && is.finite(cutoff),
                    "Enter a numeric censor value, or leave blank."))
    }
    threshold_text<-trimws(if(is.null(input$threshold))""else input$threshold)
    fixed_zero<-nzchar(threshold_text)
    if(fixed_zero){
      t0<-suppressWarnings(as.numeric(threshold_text))
      validate(need(length(t0)==1L&&is.finite(t0)&&t0==0,"Leave threshold blank to estimate it, or enter 0."))
    }
    av<-input$stimA;bv<-setdiff(a$levels,av)
    raw_input <- dat$raw
    fits <- withProgress(message="Fitting selected distributions",value=0,{
      lapply(seq_along(engines),function(j) {
        engine <- engines[[j]]
        setProgress(value=(j-1L)/length(engines),detail=engine$label)
        fit <- tryCatch(engine$fit_dataset(d,dat$groups[1L],pp,dat$stim,dat$measure,av,bv,
          unit="as_supplied",cutoff=cutoff,starts=starts,gap=gap,floor=floor,
          progress=function(i,total) setProgress(value=(j-1+i/total)/length(engines),
            detail=paste(tool_name(engine$model),"-",i,"of",total,"cells")),
          fixed_zero=fixed_zero),error=function(e)e)
        validate(need(!inherits(fit,"error"),
          if(inherits(fit,"error"))paste(engine$label,conditionMessage(fit)) else ""))
        fit
      })
    })
    # Results and observed values are stacked by ascending tool number.
    z <- list(results=stack_fitted(fits,engines),observed=stack_observed(fits,engines))
    # A separate README block identifies each selected distribution and records
    # its parameter conventions and settings.
    notes <- lapply(seq_along(engines),function(j) {
      engine <- engines[[j]]
      fit <- fits[[j]]
    selected_notes <- c("Version"="Combined 1.1 (solver 0.7)","Source file"=input$file$name,
      "Worksheet"=a$sheet,"A (id) column"=names(a$data)[1L],
      "B (f1) column"=names(a$data)[2L],
      "C (f2) column"=if(3L %in% a$groups)names(a$data)[3L]else "(unused)",
      "D (f3) column"=if(4L %in% a$groups)names(a$data)[4L]else "(unused)",
      "E (stimulus) column"=names(a$data)[5L],"Stimulus A (signal)"=av,"Stimulus B (foil)"=bv,
      "F (response)"="Ignored","G (measure) column"=names(a$data)[7L],
      "Measurement units"="As supplied (no conversion)",
      "Censor: lowest value to include"=if(is.null(cutoff))"None"else as.character(cutoff),
      "Threshold mode"=if(fixed_zero)"Fixed at 0"else "Estimated",
      "Number of free parameters (k)"=if(fixed_zero)"2"else "3",
      "Lower bound of displacement"=if(fixed_zero)"Not used (fixed threshold)"else as.character(floor),
      "Minimum gap"=if(fixed_zero)"Not used (fixed threshold)"else as.character(gap),
      "Starts per fit"=as.character(starts),"Cells"=as.character(nrow(fit$results)),
      "Input rows"=as.character(nrow(d)),
      "Additional columns ignored"=as.character(a$ignored))
      tool_tag(rbind(data.frame(Item=names(selected_notes),Value=unname(selected_notes),
                                stringsAsFactors=FALSE),engine$readme),engine$model)
    })
    z$notes <- do.call(rbind,notes)
    rownames(z$notes) <- NULL
    z$raw <- raw_input
    z$models <- models
    z$key <- settings_key()
    z
  },ignoreInit=TRUE)
  run <- reactive({
    z<-raw_run()
    validate(need(identical(z$key,settings_key()),"Settings changed. Run fits again."))
    z
  })
  observeEvent(input$run,{req(run());updateTabsetPanel(session,"main_tabs",selected="Results")})
  output$result_status <- renderText({
    ans <- run(); z <- ans$results
    status <- unlist(z[paste0(c("All","A","B"),"_fit_status")],use.names=FALSE)
    paste(length(ans$models),"distribution(s);",nrow(z),"tool-cell rows;",length(status),"subset fits;",
          sum(status %in% c("Interior local maximum","Fixed t0=0; regular maximum")),"unflagged fits;",
          sum(!status %in% c("Interior local maximum","Fixed t0=0; regular maximum")),"require review.")
  })
  render_tab <- function(d) {
    tab <- DT::datatable(d,rownames=FALSE,options=list(scrollX=TRUE,pageLength=15))
    numeric <- setdiff(names(d)[vapply(d,is.numeric,logical(1))],
                       names(d)[!grepl("^(All|A|B)_",names(d))])
    if(length(numeric))tab <- DT::formatRound(tab,columns=numeric,digits=6)
    tab
  }
  output$results <- DT::renderDT({render_tab(run()$results)})
  output$observed <- DT::renderDT({render_tab(run()$observed)})
  output$readme <- renderTable({
    if(input$run==0)selected_readme(selected_models()) else run()$notes
  },striped=TRUE,spacing="s",width="100%")
  output$download_xlsx <- downloadHandler(
    filename=function()paste0(download_prefix(run()$models),"_results_",Sys.Date(),".xlsx"),
    content=function(file){
      z <- run()
      writexl::write_xlsx(list(README=z$notes,USER_INPUT=z$raw,
                       Results=z$results,Observed=z$observed),path=file)
    })
  xcsv <- function(d,file)write.csv(d,file,row.names=FALSE,na="")
  output$download_csv <- downloadHandler(
    filename=function()paste0(download_prefix(run()$models),"_results_",Sys.Date(),".csv"),
    content=function(file)xcsv(run()$results,file))
  output$download_obs <- downloadHandler(
    filename=function()paste0(download_prefix(run()$models),"_observed_",Sys.Date(),".csv"),
    content=function(file)xcsv(run()$observed,file))
  output$download_readme <- downloadHandler(
    filename=function()paste0(download_prefix(if(input$run==0) selected_models() else run()$models),"_README_",Sys.Date(),".txt"),
    content=function(file){
      a <- if(input$run==0)selected_readme(selected_models()) else run()$notes
      writeLines(enc2utf8(paste(a$Tool,a$Item,a$Value,sep=": ")),file)
    })
}
shinyApp(ui=ui,server=server)
