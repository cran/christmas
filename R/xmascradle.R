#' @title Newton's cradle.
#'
#' @description Christmas cradle (created in 2026). Approximation to a Newton's
#'  cradle with three pendulums.
#'
#' @param year Year to be printed. Default is \code{2027}.
#' @param language Language to be used in the card. One of
#'  \code{c("english", "spanish", "catalan")}. Default is \code{"english"}.
#' @param restitution_coef Numeric value in the open interval (0, 1) indicating
#'  the fraction of amplitude retained after each collision to simulate energy
#'  loss. Default is \code{0.6}.
#' @param motion Type of motion of the pendulums. One of
#'  \code{c("harmonic", "linear")}. \code{"harmonic"} (default) mimics a real
#'  pendulum (the ball accelerates while descending and decelerates while
#'  rising, without stopping at the top of each swing), whereas \code{"linear"}
#'  moves the ball with constant angular velocity and stops it briefly at the
#'  top of each swing. Both kinds of motion have the same swing duration.
#' @param col_card Background color of the card (the graphics window). It must
#'  be opaque (no transparency), because the pendulums are erased by drawing
#'  over them with this color. The colors of the balls and of their wires are
#'  drawn over it. Default is \code{"palegoldenrod"}.
#' @param col_rest Color of a ball while it is at rest during the motion of
#'  the system. Default is \code{"red"}.
#' @param col_moving Color of a ball while it is moving (and of the left ball
#'  at the beginning, when it is about to fall). Default is
#'  \code{"darkturquoise"}.
#' @param col_final Color of the three balls when the system stops. Default is
#'  \code{"forestgreen"}.
#' @param col_mess Vector of at least three colors from which the colors of the
#'  three pieces of the message are randomly chosen (without replacement). The
#'  message is written on the balls once they have turned \code{col_final}, so
#'  these colors should contrast with it. Default is
#'  \code{c("yellow", "red", "cyan", "violet", "white")}.
#' @param seed Seed for reproducibility of the card. Default is \code{NULL} (no
#'  seed).
#' @return A Christmas card plot including an approximation to a Newton's cradle
#'  animation.
#' @note The animation was improved with the assistance of Claude Sonnet 5.5
#'  (Anthropic): the flickering was removed by erasing the previous position
#'  and drawing the next one between \code{dev.hold()} and \code{dev.flush()},
#'  and the balls are drawn in plot coordinates, so they scale with the plot.
#' @author Jose Barrera-Gomez.
#' @examples
#' \donttest{
#' xmascradle()
#' xmascradle(year = 2027, language = "catalan")
#' }
#' @export

xmascradle <- function(year = 2027,
                       language = c("english", "spanish", "catalan"),
                       restitution_coef = 0.6,
                       motion = c("harmonic", "linear"),
                       col_card = "palegoldenrod",
                       col_rest = "red",
                       col_moving = "darkturquoise",
                       col_final = "forestgreen",
                       col_mess = c("yellow", "red", "cyan",
                                    "violet", "white"),
                       seed = NULL) {

  if (!inherits(year, c("numeric", "integer")) || length(year) != 1L)
    stop("'year' must be a number")

  language <- match.arg(language)

  # "restitution_coef"
  if (!inherits(restitution_coef, c("numeric", "integer")) ||
      length(restitution_coef) != 1L ||
      is.na(restitution_coef) ||
      restitution_coef <= 0 ||
      restitution_coef >= 1) {
    stop("'restitution_coef' must be a single number in the open interval (0, 1)")
  }

  # "motion":
  motion <- match.arg(motion)

  # colors:
  # TRUE for each element of x that is a valid color:
  is_color <- function(x) {
    vapply(x, function(z) {
      !is.na(z) && !inherits(try(col2rgb(z), silent = TRUE), "try-error")
    }, logical(1))
  }
  # "col_card", "col_rest", "col_moving" and "col_final":
  for (argname in c("col_card", "col_rest", "col_moving", "col_final")) {
    argvalue <- get(argname)
    if (length(argvalue) != 1L || !is_color(argvalue))
      stop(paste0("'", argname, "' must be a single valid color"))
  }
  # "col_card" must also be opaque: the pendulums are erased by
  # drawing over them with this color, which would not work with a
  # transparent or semi-transparent one:
  if (col2rgb(col_card, alpha = TRUE)[4L, 1L] < 255)
    stop("'col_card' must be an opaque color (no transparency)")
  # "col_mess":
  if (length(col_mess) < 3L || !all(is_color(col_mess)))
    stop("'col_mess' must be a vector of at least 3 valid colors")

  # "seed":
  if (!is.null(seed) &&
      (!is.numeric(seed) || length(seed) != 1L || is.na(seed)))
    stop("'seed' must be a single number or NULL")
  if (!is.null(seed))
    set.seed(seed)

  newwindow()
  ### no figure margins and no axis expansion, so the plot
  ### region uses the whole graphics window, whose background
  ### is the color of the card:
  op <- par(family = "HersheySerif",
            bg = col_card,
            mar = c(0, 0, 0, 0),
            xaxs = "i",
            yaxs = "i")
  on.exit(par(op))

  ### three pendulums: left (pendulum 1), central and right
  ### (pendulum 2). Only pendulums 1 and 2 move; the central
  ### one stays at rest and just transmits the collisions.

  ### distance between consecutive anchors:
  d <- 2

  ### x anchor central pendulum:
  x0c <- 0

  ### x anchor pendulum 1 (left):
  x01 <- x0c - d

  ### x anchor pendulum 2 (right):
  x02 <- x0c + d

  ### ball's radius: almost tangent pendulums, with a small
  ### gap between the balls at rest. Without the gap, the
  ### borders of the balls overlap slightly and erasing a
  ### ball (with the color of the card, with radius 1.01 * r
  ### plus its border)
  ### "bites" the neighbouring one:
  ball_gap <- 0.0325 # midpoint between 0.04 (visible gap) and 0.025 (tiny bites)
  r <- d / 2 - ball_gap / 2

  ### y anchor of the three pendulums:
  y0 <- 6

  ### common pendulum's length:
  l <- 3.5

  ### pause between consecutives pendulums:
  #pause <- 0.1

  ### colors (arguments of the function):
  ###  - col_card: background of the window (also the color
  ###    used to erase the pendulums),
  ###  - col_rest: ball at rest during the motion,
  ###  - col_moving: ball moving or about to start moving,
  ###  - col_final: all the balls when the system stops.

  ### initial theta for pendulum 1 in the animation:
  theta0 <- -0.85 * pi / 2

  ### canvas limits, fitted to the space actually used by
  ### the animation (plus a small padding), so the scale of
  ### the plot is as large as possible:
  pad <- 0.2
  # horizontal limits, symmetric with respect to the center
  # of the ceiling (i.e., the anchor of the central pendulum),
  # so the pendulums are horizontally centered in the window:
  x_center <- (x01 + x02) / 2
  # left end: left ball at its initial position:
  x_left <- x01 - l * sin(abs(theta0)) - r - pad
  # right end: right ball at its first (and largest) rise:
  x_right <- x02 + l * sin(abs(theta0) * restitution_coef) + r + pad
  # half width needed to fit both ends:
  x_half <- max(x_center - x_left, x_right - x_center)
  xmin <- x_center - x_half
  xmax <- x_center + x_half
  # bottom: balls at rest:
  ymin <- y0 - l - r - pad
  # top: ceiling or top of the left ball at its initial
  # position, whichever is higher:
  ymax <- max(y0, y0 - l * cos(theta0) + r) + pad
  # note: since asp = 1, R expands one of the two ranges to
  # fill the window (the vertical one here, as the scene is
  # wider than the window), keeping the scene centered.

  ### plot skeleton:
  plot(x = c(xmin, xmax), y = c(ymin, ymax),
       type = "n", asp = 1, axes = FALSE, xlab = "", ylab = "")

  ### "ceiling" segment between anchors:
  segments(x0 = x01, y0 = y0,
           x1 = x02, y1 = y0,
           lwd = 4)

  ### show and keep pendulum 2 at its original position (theta = 0)
  ### and col_rest:
  pendulum(x0 = x02, y0 = y0,
           l = l, r = r, theta = 0,
           col_pendulum = col_rest)

  ### show and keep the central pendulum at its original position
  ### (theta = 0) and col_rest (it never moves):
  pendulum(x0 = x0c, y0 = y0,
           l = l, r = r, theta = 0,
           col_pendulum = col_rest)

  ### show and keep pendulum 1 at its original position (theta = -pi/2)
  ### and col_moving (because it is about to start moving):
  pendulum(x0 = x01, y0 = y0,
           l = l, r = r, theta = theta0,
           col_pendulum = col_moving)

  ### 0.5 seconds pause before animation start:
  Sys.sleep(0.5)

  ### pauses of the animation:
  ###  - ballpause: pause between two consecutive ball
  ###    positions (in pendulum_osci()),
  ###  - pause: pause at the top of each swing (before
  ###    descending).
  ### Each quarter of oscillation has 19 pauses between
  ### its 20 positions, so a swing (rise + descend) lasts
  ### 2 * 19 * ballpause + pause (plus drawing time).
  ### "linear": the ball moves with constant angular velocity
  ### and stops at the top of each swing.
  ### "harmonic": a real pendulum never stops at the top; it
  ### just decelerates and accelerates around it, which is
  ### already simulated by the harmonic positions. So there
  ### is no pause at the top, and its time is spread over
  ### the ball positions, keeping the same swing duration
  ### (the motion is slower and the easing more visible):
  swing_time <- 2 * 19 * 0.01 + 0.2  # 0.58 s
  if (motion == "linear") {
    pause <- 0.2
    ballpause <- 0.01
  } else {
    pause <- 0
    ballpause <- swing_time / (2 * 19)  # about 0.0153 s
  }

  ### keep pendulum 2 and move pendulum 1 from -pi/2 to 0:
  pendulum_osci(x0 = x01,
                y0 = y0,
                l = l,
                r = r,
                thetaini = theta0,
                thetafin = 0,
                col_moving = col_moving,
                col_rest = col_rest,
                col_card = col_card,
                pause = ballpause,
                motion = motion)

  ### standard pause:
  #Sys.sleep(pause)

  ### amplitude (positive, in radians) of the next rise.
  ### After the first impact, pendulum 2 rises with the
  ### initial amplitude reduced by the restitution
  ### coefficient:
  theta_amp <- -theta0 * restitution_coef

  ### minimum amplitude to rise the ball:
  min_theta_amp <- 2 # degrees
  min_theta_amp <- min_theta_amp * pi / 180

  ### pendulum moving next: +1 for pendulum 2 (right,
  ### positive thetas), -1 for pendulum 1 (left, negative
  ### thetas). Pendulum 2 moves first:
  side <- 1

  ### each iteration is one swing (rise + descend) of one
  ### pendulum while the other one stays at rest. The
  ### stopping condition is checked before every swing:
  while (theta_amp > min_theta_amp) {
    ### anchor of the moving pendulum:
    x0_active <- if (side == 1) x02 else x01

    # moving pendulum rising:
    pendulum_osci(x0 = x0_active,
                  y0 = y0,
                  l = l,
                  r = r,
                  thetaini = 0,
                  thetafin = side * theta_amp,
                  col_moving = col_moving,
                  col_rest = col_moving, # because it start to descend
                  col_card = col_card,
                  pause = ballpause,
                  motion = motion)

    ### pause before descend:
    Sys.sleep(pause)

    # moving pendulum descending and impact with the other one:
    pendulum_osci(x0 = x0_active,
                  y0 = y0,
                  l = l,
                  r = r,
                  thetaini = side * theta_amp,
                  thetafin = 0,
                  col_moving = col_moving,
                  col_rest = col_rest,
                  col_card = col_card,
                  pause = ballpause,
                  motion = motion)

    ### update energy loss:
    theta_amp <- theta_amp * restitution_coef

    ### the other pendulum moves next:
    side <- -side
  }

  # the three pendulums in col_final:
  pendulum(x0 = x02, y0 = y0,
           l = l, r = r,
           theta = 0,
           col_pendulum = col_final)

  pendulum(x0 = x0c, y0 = y0,
           l = l, r = r,
           theta = 0,
           col_pendulum = col_final)

  pendulum(x0 = x01, y0 = y0,
           l = l, r = r,
           theta = 0,
           col_pendulum = col_final)

  ### message:
  # set font type:
  myvfont <- c("serif", "bold")

  mess1 <- switch(language,
                  english = "Peace",
                  spanish = "Paz",
                  catalan = "Pau")

  mess2 <- switch(language,
                  english = "for",
                  spanish = "para el",
                  catalan = "pel")

  ### the message is written inside the balls (at rest),
  ### one piece per ball, centered:
  ###  - left ball: mess1,
  ###  - central ball: mess2,
  ###  - right ball: year.
  ### text() centers the labels at (x, y) by default.

  # x positions (balls' centers at rest):
  x1 <- x01  # mess1
  x2 <- x0c  # mess2
  x3 <- x02  # year

  # y of the balls' centers at rest (same for the 3 pieces):
  y_ball <- y0 - l

  # text sizes:
  # (text size is absolute, while the balls follow the scale
  # of the plot; with three pendulums the scene is wider and
  # the plot scale is about 15% smaller than in v1_5, so the
  # former sizes 2.37 and 3.40 are reduced by the same factor)
  # right ball (year), 3% smaller than the former 1.05 * 2.9:
  textcex_year <- 0.97 * 1.05 * 2.9
  # left ball (mess1), same size as the year:
  textcex_mess1 <- textcex_year
  # central ball (mess2):
  textcex_mess2 <- 2.0

  # colors of the message (argument col_mess), which should
  # be readable on the final color of the balls (col_final):
  allcolors <- col_mess
  messcolors <- sample(x = allcolors, size = 3, replace = FALSE)

  Sys.sleep(0.8)
  text(x = x1, y = y_ball,
       labels = mess1, cex = textcex_mess1,
       font = 2, vfont = myvfont, col = messcolors[1])

  Sys.sleep(0.5)
  text(x = x2, y = y_ball,
       labels = mess2, cex = textcex_mess2,
       font = 2, vfont = myvfont, col = messcolors[2])

  Sys.sleep(0.8)
  text(x = x3, y = y_ball,
       labels = year, cex = textcex_year,
       font = 2, vfont = myvfont, col = messcolors[3])
}
