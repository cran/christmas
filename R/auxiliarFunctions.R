#' @import grDevices graphics methods stats

#######################################
#######################################
###
###  auxiliary functions for all xmas
###
#######################################
#######################################
newwindow <- function() {
  if (interactive()) {
    sc <- switch(Sys.info()[['sysname']],
                 Windows = "windows",
                 Linux  = "x11",
                 Darwin = "quartz")
    eval(parse(text = paste(sc, "(width = 10, height = 7)", sep = "")))
  } else {
    dev.new()
  }
}

#######################################
#######################################
###
###  auxiliary functions for xmas 2011 (xmashealth)
###
#######################################
#######################################

simulateBinary <- function(p0, or, christmas) {
  p1 <- 1 / (1 + (1 - p0) / (p0 * or))
  p <- data.frame(p = p0 + (p1 - p0) * christmas)
  res <- apply(p, 1, FUN = function(x) rbinom(n = 1, size = 1, prob = x))
  return(res)
}

getOR <- function(x, alpha = 0.05, data) {
  mod <- glm(data[[x]] ~ data$christmas, family = binomial)
  logOR <- summary(mod)$coefficients[2, 1]
  logSE <- summary(mod)$coefficients[2, 2]
  res <- exp(logOR + c(0, qnorm(1 - alpha / 2) * logSE * c(-1, 1)))
  return(res)
}

#######################################
#######################################
###
###  auxiliary functions for 2012 (xmassnowkoch)
###
#######################################
#######################################

# Function for create a rotation matrix:
rotationMatrix <- function(theta) {
  res <- matrix(c(cos(theta), -sin(theta), sin(theta), cos(theta)),
                nrow = 2, ncol = 2)
  return(res)
}

# Function for rotate a vector:
rotation <- function(v, theta) {
  R <- rotationMatrix(theta)
  res <- as.vector(R %*% v)
  return(res)
}

# Function for standardize a Koch's snowflake:
standardKoch <- function(pos) {
  n <- dim(pos)[1]
  m <- colMeans(pos)
  pos <- pos - rep(1, n) %*% t(m)
  d <- max(pos[, 1]) - min(pos[, 1])
  res <- pos / d
  return(res)
}

# Function for drawing a Koch's snowflake (adapted from 'alphahull' library):
koch <- function(side = 3, niter = 5, centerX = 0, centerY = 0, size = 1, rotate = 0) {
  npoints <- 3 * 4^(niter - 1)
  ver <- matrix(nrow = npoints, ncol = 2)
  index <- c(1, npoints / 3 + 1, 2 * npoints / 3 + 1)
  ver[1, ] <- c(-side / 2, 0)
  ver[index[3], ] <- c(side / 2, 0)
  ver[index[2], ] <- ver[1, ] + rotation(ver[index[3], ] - ver[1, ], -pi / 3)
  if (niter >= 2) {
    for (k in 2:niter) {
      npoints2 <- 3 * 4^(niter - k)
      index1 <- index + npoints2 / 3
      index2 <- index + npoints2
      index3 <- index1 + npoints2 / 3
      aux <- diff(rbind(ver[!is.na(ver[, 1]), ], ver[1, ])) / 3
      ver[index1, ] <- ver[index, ] + aux
      ver[index2, ] <- ver[index, ] + 2 * aux
      aux1 <- matrix(c(cos(-pi/3), sin(-pi/3)), nrow = length(index1), ncol = 2, byrow = TRUE)
      aux2 <- matrix(c(-sin(-pi/3), cos(-pi/3)), nrow = length(index1), ncol = 2, byrow = TRUE)
      v <- ver[index2, ] - ver[index1, ]
      ver[index3, ] <- ver[index1, ] + cbind(apply(aux1 * v, 1, sum), apply(aux2 * v, 1, sum))
      index <- sort(c(index, index1, index2, index3))
    }
  }
  ver <- size * standardKoch(ver)
  ver <- t(apply(ver, 1, FUN = function (x) rotation(x, rotate)))
  ver[, 1] <- ver[, 1] + centerX
  ver[, 2] <- ver[, 2] + centerY
  return(ver)
}

# Function for randomize a Koch's snowflake:
randomkoch <- function() {
  r <- runif(1, 0, 7)
  phi <- runif(1, 0, 2 * pi)
  res <- koch(side = 3, niter = 5, centerX = r * cos(phi), centerY = r * sin(phi),
              size = 0.1 + 0.3 * r, rotate = runif(1, 0, pi / 3))
  return(res)
}

#######################################
#######################################
###
###  auxiliary functions for 2015
###
#######################################
#######################################

# bar function:
bar <- function(theta = 45, l = 10, center = c(-4, -1), col = "darkorange4", lwd = 6) {
  theta <- theta * pi / 180
  pos1 <- center - (l / 2) * c(cos(theta), sin(theta))
  pos2 <- center + (l / 2) * c(cos(theta), sin(theta))
  xs <- center[1] + c(-1, 1) * (l / 2) * cos(theta)
  ys <- center[2] + c(-1, 1) * (l / 2) * sin(theta)
  lines(xs, ys, lwd = lwd, col = col)
}

# snow function:
snow <- function(np = 10, x0, x1, y0, y1) {
  u <- runif(np, x0, x1)
  v <- runif(np, y0, y1)
  points(u, v, pch = 8, lwd = 1, cex = 0.1, col = rainbow(180)[90])
}


#######################################
#######################################
###
###  auxiliary functions for 2016 (xmasflag)
###
#######################################
#######################################

# function to randomly get a word of given length:
getword <- function(data, numchars) {
  w <- data$word[data$nc == numchars]
  res <- as.character(sample(w, 1))
  return(res)
}

#######################################
#######################################
###
###  auxiliary functions for 2017 (xmasepitree)
###
#######################################
#######################################

plottrunk <- function() {
  jf <- 3
  b <- 0.2
  h <- 1
  np <- 10
  b1 <- seq(b / 1.5, -b / 1.5, length.out = np)
  b2 <- seq(-b / 1.5, -b / 2, length.out = np)
  b2 <- jitter(b2, factor = jf)
  b3 <- seq(-b / 2, b / 2, length.out = np)
  b4 <- seq(b / 2, b / 1.5, length.out = np)
  b4 <- jitter(b4, factor = jf)
  h1 <- rep(-h, np)
  h1 <- jitter(h1, factor = jf / 4)
  h2 <- seq(-h, 1, length.out = np)
  h3 <- rep(1, np)
  h4 <- h2[np:1]
  polygon(c(b1, b2, b3, b4), c(h1, h2, h3, h4), col = "brown", border = NA)
  x0 <- runif(4, -b / 2, b / 2)
  y0 <- runif(4, 0.6 - h , 0.6)
  lines(x0, y0, type = "p", pch = "|", cex = 2, col = "orangered4")
}

########################

plotBalls <- function(x, y, nballs, ballscolor) {
  if (length(x) > nballs) {
    tosel <- sample(1:length(x), size = nballs)
    x <- x[tosel]
    y <- y[tosel]
  }
  tballs <- 3 / nballs
  for (i in 1:nballs) {
    Sys.sleep(tballs)
    points(x[i], y[i], col = sample(ballscolor, size = 1), pch = 19,
           cex = runif(n = 1, 0.8, 1.5))
  }
  Sys.sleep(1)
}

########################

plotTreePiramidal <- function(nballs, ballscolor) {
  jf <- 10
  x1 <- seq(-1, 1, length.out = 100)
  y1 <- 2 * (1 - abs(x1))
  x2 <- -x1
  y2 <- rep(0, length(x2))
  x <- c(x1, x2)
  y <- c(y1, y2)
  polygon(jitter(x, factor = jf), jitter(y, factor = jf), col = "forestgreen",
          border = NA)
  ##############
  if (nballs > 0) {
    areafraction = 1 / 2
    n <- round(4 * nballs / areafraction)
    xb <- runif(n, -1, 1)
    yb <- runif(n, 0, 2)
    tosel <- yb <= 2 * (1 - abs(xb))
    plotBalls(x = xb[tosel], y = yb[tosel], nballs, ballscolor = ballscolor)
  }
}


########################

plotTreeOval <- function(nballs, ballscolor) {
  jf <- 60
  a <- 0.7
  b <- 1
  cx <- 0
  cy <- 1
  phi <- seq(0, 2 * pi, length.out = 40)
  x <- cx + a * cos(phi)
  y <- cy + b * sin(phi)
  polygon(jitter(x, factor = jf), jitter(y, factor = jf), col = "forestgreen", border = NA)
  ##############
  if (nballs > 0) {
    areafraction = pi / 4
    n <- round(4 * nballs / areafraction)
    xb <- runif(n, cx - a, cx + a)
    yb <- runif(n, cy - b, cy + b)
    tosel <- ((xb - cx) / a)^2 + ((yb - cy) / b)^2 <= 1
    plotBalls(x = xb[tosel], y = yb[tosel], nballs, ballscolor = ballscolor)
  }
}


########################

plotTreeVshaped <- function(nballs, ballscolor) {
  jf <- 10
  phi <- pi / 3
  x <- seq(-1, 1, length.out = 100)
  y <- abs(x * tan(phi))
  x <- jitter(x, factor = jf)
  y <- jitter(y, factor = jf)
  w <- seq(phi, pi - phi, length.out = 50)
  x2 <- cos(w) / cos(phi)
  y2 <- sin(w) / cos(phi)
  x2 <- jitter(x2, factor = jf)
  y2 <- jitter(y2, factor = jf)
  polygon(c(x, x2), c(y, y2), col = "forestgreen", border = NA)
  ##############
  if (nballs > 0) {
    areafraction = (pi - 2 * phi) / (8 * (cos(phi))^2)
    n <- round(4 * nballs / areafraction)
    xb <- runif(n, -1, 1)
    yb <- runif(n, 0, 2)
    tosel <- (yb <= tan(phi)) & (yb >= abs(xb * tan(phi)))
    plotBalls(x = xb[tosel], y = yb[tosel], nballs, ballscolor = ballscolor)
  }
}


########################

plotTreeRound <- function(nballs, ballscolor) {
  jf <- 40
  cx <- 0
  cy <- 1
  r <- 1
  phi <- seq(0, 2 * pi, length.out = 40)
  x <- cx + r * cos(phi)
  y <- cy + r * sin(phi)
  polygon(jitter(x, factor = jf), jitter(y, factor = jf), col = "forestgreen",
          border = NA)
  ##############
  if (nballs > 0) {
    areafraction = pi / 4
    n <- round(4 * nballs / areafraction)
    xb <- runif(n, cx - r, cx + r)
    yb <- runif(n, cy - r, cy + r)
    tosel <- (xb - cx)^2 + (yb - cy)^2 <= r^2
    plotBalls(x = xb[tosel], y = yb[tosel], nballs, ballscolor = ballscolor)
  }
}


########################

plotTreeColumnar <- function(nballs, ballscolor) {
  jf <- 10
  xmin <- -0.5
  xmax <- -xmin
  ymin <- 0
  ymax <- 2
  np <- 50
  x1 <- seq(xmax, xmin, length.out = np)
  y1 <- rep(ymin, np)
  x2 <- rep(xmin, round((ymax - ymin) / (xmax - xmin) * np))
  y2 <- seq(ymin, ymax, length.out = length(x2))
  x3 <- -x1
  y3 <- rep(ymax, length(x3))
  x4 <- rep(xmax, length(x2))
  y4 <- seq(ymax, ymin, length.out = length(x4))
  x <- c(x1, x2, x3, x4)
  y <- c(y1, y2, y3, y4)
  polygon(jitter(x, factor = jf), jitter(y, factor = jf), col = "forestgreen",
          border = NA)
  ##############
  if (nballs > 0) {
    xb <- runif(nballs, xmin, xmax)
    yb <- runif(nballs, ymin, ymax)
    plotBalls(x = xb, y = yb, nballs, ballscolor = ballscolor)
  }
}


#######################################
#######################################
###
###  auxiliary functions for 2022 (xmaspicasso)
###
#######################################
#######################################

drawbird <- function(x, y, type = c("loess", "poly", "poly2"), col = "red",
                     lwd = 4) {
  rx <- 3.5
  ry <- 3
  x <- rx * x
  y <- ry * y
  dd <- data.frame(x, y)
  l <- length(x)
  w <- rep(1, l)
  w[c(1, l)] <- 3
  dd$w <- w
  mod <- switch(type,
                loess = loess(y ~ x, data = dd, weights = w),
                poly = lm(y ~ x + I(x^2) + I(x^3), weights = w, data = dd),
                poly2 = lm(y ~ x + I(x^2), weights = w, data = dd))
  xv <- seq(min(x), max(x), length.out = 50)
  pred <- predict(mod, newdata = data.frame(x = xv))
  lines(xv, pred, col = col, lwd = lwd)
}


#######################################
#######################################
###
###  auxiliary function for 2024 (xmasfractaltree)
###
###  (generate the points of a fractal tree).
###  A adapted from
###  http://blogs.sas.com/content/iml/2012/12/14/a-fractal-christmas-tree/
###
#######################################
#######################################
fractaltree <- function(npoints = 1e5) {
  # define matrices for transformation (L) and traslation (B):
  L <- matrix(c( 0.03,     0,    0, 0.10,
                 0.85,     0,    0, 0.85,
                 0.80,     0,    0, 0.80,
                 0.20, -0.08, 0.15, 0.22,
                 -0.20,  0.08, 0.15, 0.22,
                 0.25, -0.10, 0.12, 0.25,
                 -0.20,  0.10, 0.12, 0.20),
              nrow = 4)

  B <- matrix(0, nrow = 2, ncol = 7)
  B[2, 2:3] <- 1.5
  B[2, 4:5] <- 0.85
  B[2, 6:7] <- c(0.3, 0.4)

  # probabilities to choose transformationS:
  probs <- c(0.02, 0.6, 0.08, 0.07, 0.07, 0.07, 0.07)

  # number of iterations:
  N <- npoints  # number of points to be generated

  # initialize the matrix to store the tree:
  x <- matrix(NA, nrow = 2, ncol = N)
  x[, 1] <- c(0, 2)  # origin

  # set transformations randomly:
  k <- sample(1:7, N, prob = probs, replace = TRUE)

  # generation of the points:
  for (i in 2:N)
    x[, i] <- crossprod(matrix(L[, k[i]], nrow = 2), x[, i - 1]) + B[, k[i]]

  return(x)
}


#######################################
#######################################
###
###  auxiliary functions for 2025 (xmaspeace)
###
#######################################
#######################################

# function to detect point inside/outside the tree:
point_in_polygon <- function(x, y, poly.x, poly.y) {
  n <- length(poly.x)
  inside <- FALSE
  poly.x <- c(poly.x, poly.x[1])
  poly.y <- c(poly.y, poly.y[1])

  for (i in 1:n) {
    xi <- poly.x[i]
    yi <- poly.y[i]
    xj <- poly.x[i + 1]
    yj <- poly.y[i + 1]

    intersect <- ((yi > y) != (yj > y)) &&
      (x < (xj - xi) * (y - yi) / (yj - yi) + xi)

    if (intersect) {
      inside <- !inside
    }
  }
  return(inside)
}



#######################################
#######################################
###
###  auxiliary functions for 2026 (xmascradle)
###
#######################################
#######################################

#######################################
###
### pendulum()
###
### Draw a pendulum for a given theta.
###
#######################################
pendulum <- function(x0 = 0,
                     y0 = 6,
                     l = 3.5,
                     r = 1,
                     theta = 0,
                     wire_width = 2,
                     anchor_cex = 0.8,
                     col_pendulum = "red") {

  # Calculate pendulum ball center coordinates (x1, y1)
  # theta = 0 points straight down
  x1 <- x0 + l * sin(theta)
  y1 <- y0 - l * cos(theta)

  # Calculate the wire's end point coordinates (xw, yw):
  # the wire goes from the pivot point to the ball's surface
  # (not to the ball's center), i.e., its length is l - r
  xw <- x0 + (l - r) * sin(theta)
  yw <- y0 - (l - r) * cos(theta)

  # Draw the string from pivot point to bob surface
  segments(x0 = x0,
           y0 = y0,
           x1 = xw,
           y1 = yw,
           col = col_pendulum,
           lwd = wire_width)

  # Draw the pivot point anchor
  points(x0, y0, pch = 19, col = "black", cex = anchor_cex)

  # Draw the pendulum bob as a circle of radius r in user
  # coordinates (so its size follows the scale of the plot
  # and tangent balls stay tangent):
  angles <- seq(from = 0, to = 2 * pi, length.out = 100)
  polygon(x = x1 + r * cos(angles),
          y = y1 + r * sin(angles),
          col = col_pendulum, border = col_pendulum)

  # Return end point coordinates invisibly for future reference
  #invisible(c(x = x1, y = y1))
}


#######################################
###
### pendulum_erase()
###
### Erase a pendulum previously drawn with pendulum(),
### drawing over it with the color of the background
### of the card (col_card).
###
#######################################
pendulum_erase <- function(x0 = 0,
                           y0 = 6,
                           l = 3.5,
                           r = 1,
                           theta = 0,
                           wire_width = 2,
                           anchor_cex = 0.8,
                           col_card = "white") {

  # Calculate pendulum ball center coordinates (x1, y1)
  # theta = 0 points straight down
  x1 <- x0 + l * sin(theta)
  y1 <- y0 - l * cos(theta)

  # Calculate the wire's end point coordinates (xw, yw):
  # the wire goes from the pivot point to the ball's surface
  # (not to the ball's center), i.e., its length is l - r
  xw <- x0 + (l - r) * sin(theta)
  yw <- y0 - (l - r) * cos(theta)

  # Draw the pivot point anchor
  points(x0, y0, pch = 19, col = col_card, cex = 1.01 * anchor_cex)

  # Draw the pendulum bob (circle of radius slightly larger
  # than r, in user coordinates):
  angles <- seq(from = 0, to = 2 * pi, length.out = 100)
  polygon(x = x1 + 1.01 * r * cos(angles),
          y = y1 + 1.01 * r * sin(angles),
          col = col_card, border = col_card)

  # Draw the string from pivot point to bob surface
  segments(x0 = x0,
           y0 = y0,
           x1 = xw,
           y1 = yw,
           col = col_card,
           lwd = 1.5 * wire_width)

  # Return end point coordinates invisibly for future reference
  #invisible(c(x = x1, y = y1))
}



#######################################
###
### pendulum_osci()
###
### Simulate a quarter of a pendulum oscillation
### using sequentially pendulum() and
### pendulum_erase() for a given vector
### of theta values. The pendulum is erased by
### drawing over it with col_card, the color of
### the background of the card.
###
### Two kinds of motion are available:
###  - "harmonic": thetas follow the small-angle
###    solution of the pendulum equation, so the
###    ball accelerates while descending and
###    decelerates while rising. Requires that
###    either thetaini or thetafin is 0 (i.e., a
###    quarter of oscillation between the rest
###    position and an extreme position).
###  - "linear": equally spaced thetas (constant
###    angular velocity; former behaviour).
###
#######################################
pendulum_osci <- function(x0 = 0,
                          y0 = 6,
                          l = 3.5,
                          r = 1,
                          thetaini = -pi / 2,  # initial value of theta
                          thetafin = 0,        # final value of theta
                          wire_width = 2,
                          anchor_cex = 0.8,
                          col_moving = "forestgreen", # ball's color while moving
                          col_rest = "red", # ball's color when in rest
                          col_card = "white", # background color of the card
                          pause = 0.02,      # pause between consecutive thetas (sec)
                          motion = c("harmonic", "linear")) { # type of motion
  motion <- match.arg(motion)

  ### number of sequential values of theta:
  nthetas <- 20  # 100

  if (motion == "linear") {
    ### equally spaced thetas: constant angular velocity:
    theta_vector <- seq(from = thetaini,
                        to = thetafin,
                        length.out = nthetas)
  } else {
    ### harmonic motion (small-angle approximation):
    ###   theta(t) = A * cos(omega * t)
    ### A quarter of oscillation corresponds to omega * t
    ### going from 0 to pi/2. We take equally spaced
    ### times (the pause between drawings is constant),
    ### so we use equally spaced "phases" phi in [0, pi/2]:
    phi <- seq(from = 0, to = pi / 2, length.out = nthetas)

    if (thetafin == 0) {
      ### descending from the extreme position (thetaini)
      ### to the rest position: slow start, fast end:
      theta_vector <- thetaini * cos(phi)
    } else if (thetaini == 0) {
      ### rising from the rest position to the extreme
      ### position (thetafin): fast start, slow end:
      theta_vector <- thetafin * sin(phi)
    } else {
      stop("harmonic motion requires 'thetaini' or 'thetafin' to be 0")
    }
  }

  ### draw the sequence of pendulum positions (thetas).
  ### To avoid flickering:
  ###  - erasing the previous position and drawing the
  ###    next one are done consecutively, without any
  ###    pause in between (so the screen is never left
  ###    without the ball), and
  ###  - both operations are wrapped between dev.hold()
  ###    and dev.flush(), so the device shows them at once
  ###    (intermediate states are never displayed). On
  ###    devices not supporting it, dev.hold() and
  ###    dev.flush() are silently ignored.

  # draw first theta:
  dev.hold()
  pendulum(x0 = x0, y0 = y0,
           l = l, r = r,
           theta = theta_vector[1],
           col_pendulum = col_moving)
  dev.flush()
  # pause:
  Sys.sleep(pause)

  # for each next theta: erase previous + draw current + pause:
  for (i in 2:nthetas) {
    # the last theta is drawn with col_rest:
    col_i <- if (i < nthetas) col_moving else col_rest
    dev.hold()
    # erase previous:
    pendulum_erase(x0 = x0, y0 = y0,
                   l = l, r = r,
                   theta = theta_vector[i - 1],
                   col_card = col_card)
    # draw current:
    pendulum(x0 = x0, y0 = y0,
             l = l, r = r,
             theta = theta_vector[i],
             col_pendulum = col_i)
    dev.flush()
    # pause (not needed after the last theta):
    if (i < nthetas)
      Sys.sleep(pause)
  }
}

