# Draws pie charts that look like pizza, as SVG (sharp at any size).
#
# pizza_pie(data) needs one row per slice, clockwise from the top, with columns:
#   label  text beside the slice        n     number of votes
#   style  a name from pizza_styles     icon  emoji shown by the percentage
#   pull   how far to pull the slice out (0 = not at all)

n1 <- function(x) formatC(x, format = "f", digits = 1)

# ---- Toppings: each is drawn around (0, 0), about 2 * s wide ----

circle <- function(x, y, r, fill, extra = "") {
  sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s" %s/>', n1(x), n1(y), n1(r), fill, extra)
}

# A closed wobbly blob
blob <- function(r, wobble, fill, points = 9, extra = "") {
  a  <- seq(0, 2 * pi, length.out = points + 1)[-1]
  rr <- r * (1 + runif(points, -wobble, wobble))
  x <- rr * cos(a); y <- rr * sin(a)
  mx <- (x + c(x[-1], x[1])) / 2; my <- (y + c(y[-1], y[1])) / 2
  k <- c(2:points, 1)
  d <- paste0("M", n1(mx[points]), " ", n1(my[points]),
              paste0("Q", n1(x), " ", n1(y), " ", n1(mx), " ", n1(my), collapse = ""), "Z")
  sprintf('<path d="%s" fill="%s" %s/>', d, fill, extra)
}

toppings <- list(
  pepperoni = function(s) {
    a <- runif(7, 0, 2 * pi); r <- s * sqrt(runif(7, 0.02, 0.5))
    paste0(circle(0, 0, s, "#8f1a1f"), circle(0, 0, s * 0.88, "#c9303a"),
           paste(circle(r * cos(a), r * sin(a), s * 0.1, "#e8686b"), collapse = ""))
  },
  mozzarella = function(s) paste0(
    blob(s, 0.16, "#f3e3bd"), blob(s * 0.86, 0.14, "#fffdf4")),
  tomato = function(s) {
    a <- (0:4) * 2 * pi / 5
    paste0(circle(0, 0, s, "#c62f22"), circle(0, 0, s * 0.86, "#ec5a43"),
           paste(sprintf('<ellipse cx="%s" cy="0" rx="%s" ry="%s" fill="#f9a27c" transform="rotate(%s)"/>',
                         n1(s * 0.5), n1(s * 0.24), n1(s * 0.17), n1(a * 180 / pi)), collapse = ""))
  },
  basil = function(s) sprintf(
    '<path d="M%1$s 0Q%2$s %3$s %4$s 0Q%2$s %5$s %1$s 0Z" fill="#3f8f3a"/><path d="M%1$s 0L%6$s 0" stroke="#8cc76a" stroke-width="%7$s" stroke-linecap="round"/>',
    n1(-s), n1(-s * 0.1), n1(-s * 1.05), n1(s), n1(s * 1.05), n1(s * 0.7), n1(s * 0.11)),
  olive = function(s) circle(0, 0, s * 0.7, "none", sprintf('stroke="#34303a" stroke-width="%s"', n1(s * 0.55))),
  pepper = function(s) {
    a <- seq(0, 2 * pi, length.out = 61)[-61]
    r <- s * (0.8 + 0.15 * cos(3 * a))
    d <- paste0("M", paste(n1(r * cos(a)), n1(r * sin(a)), collapse = "L"), "Z")
    sprintf('<path d="%s" fill="none" stroke="#4e9a35" stroke-width="%s"/><path d="%s" fill="none" stroke="#8fce5c" stroke-width="%s"/>',
            d, n1(s * 0.3), d, n1(s * 0.1))
  },
  mushroom = function(s) sprintf(paste0(
    '<path d="M%1$s %2$sC%1$s %3$s %4$s %3$s %4$s %2$sQ%5$s %6$s %7$s %2$sL%7$s %4$sQ0 %8$s %9$s %4$sL%9$s %2$sQ%10$s %6$s %1$s %2$sZ" ',
    'fill="#f4e6cf" stroke="#b08b62" stroke-width="%11$s" stroke-linejoin="round"/>'),
    n1(-s), n1(s * 0.1), n1(-s * 1.2), n1(s), n1(s * 0.7), n1(s * 0.4), n1(s * 0.28),
    n1(s * 1.2), n1(-s * 0.28), n1(-s * 0.7), n1(s * 0.13)),
  bubble = function(s) paste0(
    blob(s, 0.12, "#dca03c"), blob(s * 0.6, 0.12, "#c98630")),
  pineapple = function(s) sprintf(paste0(
    '<path d="M%1$s %2$sQ0 %3$s %4$s %2$sL%5$s %6$sQ0 %7$s %8$s %6$sZ" fill="#ffe23d" stroke="#dd9f12" stroke-width="%9$s" stroke-linejoin="round"/>',
    '<path d="M%10$s %11$sL%8$s %12$sM0 %13$sL0 %12$sM%14$s %11$sL%5$s %12$s" stroke="#e8b01c" stroke-width="%9$s" stroke-linecap="round"/>'),
    n1(-s), n1(-s * 0.45), n1(-s * 1.05), n1(s), n1(s * 0.4), n1(s * 0.7), n1(s * 0.45), n1(-s * 0.4),
    n1(s * 0.12), n1(-s * 0.55), n1(-s * 0.4), n1(s * 0.3), n1(-s * 0.5), n1(s * 0.55)),
  ham = function(s) paste0(
    blob(s, 0.2, "#e0707f", 6), blob(s * 0.78, 0.18, "#f6a3aa", 6)),
  splash = function(s) blob(s, 0.15, "#e2523a"),
  heart = function(s) {
    d <- function(k) sprintf("M0 %sC%s %s %s %s 0 %sC%s %s %s %s 0 %sZ",
      n1(k), n1(-k * 1.7), n1(-k * 0.2), n1(-k * 0.8), n1(-k * 1.4), n1(-k * 0.45),
      n1(k * 0.8), n1(-k * 1.4), n1(k * 1.7), n1(-k * 0.2), n1(k))
    sprintf('<path d="%s" fill="#8f1a1f"/><path d="%s" fill="#c9303a"/>', d(s), d(s * 0.82))
  }
)

# ---- Slice styles: cheese color, then toppings with size and how many would
#      go on a WHOLE pizza. Big toppings first; small ones fill the gaps. ----

pizza_styles <- list(
  loaded = list(cheese = "#fbd062", tops = list(
    pepperoni = c(21, 13), pepper = c(15, 11), mushroom = c(13, 13), olive = c(8, 20), basil = c(9, 16))),
  margherita = list(cheese = "#f0683f", tops = list(
    mozzarella = c(22, 12), tomato = c(16, 13), basil = c(14, 18))),
  cheese = list(cheese = "#fbd062", tops = list(bubble = c(9, 14), bubble = c(4.5, 20))),
  just_pepperoni = list(cheese = "#fbd062", tops = list(pepperoni = c(21, 24))),
  pepperoni = list(cheese = "#fbd062", tops = list(pepperoni = c(25, 26), basil = c(9, 24))),
  hawaiian = list(cheese = "#fbd062", tops = list(pineapple = c(19, 22), ham = c(15, 22))),
  # One style per score category
  crust = list(cheese = "#f4d49c", sauce = "#dba55c", tops = list(bubble = c(7, 14), bubble = c(4, 24))),
  sauce = list(cheese = "#d63c27", tops = list(splash = c(9, 14), splash = c(5, 20))),
  # Balanced: always exactly two of each, however big the slice is
  balance = list(cheese = "#f0683f", exact = 2,
                 tops = list(mozzarella = c(17, 0), tomato = c(13, 0), basil = c(12, 0))),
  experience = list(cheese = "#fbd062", tops = list(heart = c(17, 26)))
)

# ---- One slice ----

# Angles are clockwise from the top
wedge <- function(a0, a1, radius, wobble, phase) {
  a <- seq(a0, a1, length.out = max(12, ceiling((a1 - a0) * 40)))
  r <- radius * (1 + wobble * (sin(5 * a + phase) + 0.6 * sin(11 * a + 2 * phase)))
  paste0("M0 0L", paste(n1(r * sin(a)), n1(-r * cos(a)), collapse = "L"), "Z")
}

# exact: put this many of each topping on the slice, shrinking them a little at a
# time if they don't all fit. Otherwise the number depends on the slice's width.
place_toppings <- function(tops, a0, a1, radius, scale = radius / 175, exact = NULL) {
  placed <- data.frame(x = numeric(), y = numeric(), s = numeric())
  out <- character()
  for (i in seq_along(tops)) {
    s    <- tops[[i]][1] * scale
    want <- if (is.null(exact)) max(1, round(tops[[i]][2] * (a1 - a0) / (2 * pi))) else exact
    got  <- 0
    for (try in 1:1500) {
      if (got == want) break
      a <- runif(1, a0, a1)
      r <- radius * 0.8 * sqrt(runif(1, 0.03, 1))
      # stay off the cut edges and the crust
      edge <- r * sin(min(a - a0, a1 - a, pi / 2))
      if (edge < s * 1.02 || r + s > radius * 0.83) next
      x <- r * sin(a); y <- -r * cos(a)
      if (any(sqrt((placed$x - x)^2 + (placed$y - y)^2) < (placed$s + s) * 0.95)) next
      placed[nrow(placed) + 1, ] <- c(x, y, s)
      out <- c(out, sprintf('<g transform="translate(%s %s) rotate(%s)">%s</g>',
                            n1(x), n1(y), n1(runif(1, 0, 360)), toppings[[names(tops)[i]]](s)))
      got <- got + 1
    }
    if (!is.null(exact) && got < want) {
      return(place_toppings(tops, a0, a1, radius, scale * 0.97, exact))
    }
  }
  paste(out, collapse = "")
}

pizza_slice <- function(a0, a1, radius, style, pull = 0, gap = 4,
                        scale = radius / 175) {
  st  <- pizza_styles[[style]]
  mid <- (a0 + a1) / 2
  out <- gap + pull
  layer <- function(r, wobble, phase, fill) {
    sprintf('<path d="%s" fill="%s"/>', wedge(a0, a1, radius * r, wobble, phase), fill)
  }
  paste0(
    sprintf('<g transform="translate(%s %s)">', n1(out * sin(mid)), n1(-out * cos(mid))),
    layer(1, 0.010, 1, "#b8692b"), layer(0.97, 0.010, 1, "#e2a052"),
    layer(0.915, 0.010, 2, "#efbd74"), layer(0.875, 0.010, 3, if (is.null(st$sauce)) "#b5271d" else st$sauce),
    layer(0.84, 0.014, 4, st$cheese),
    place_toppings(st$tops, a0, a1, radius, scale, st$exact), "</g>"
  )
}

# ---- The whole chart ----

pizza_pie <- function(data, title, radius = 175, seed = 2026) {
  set.seed(seed)
  share <- data$n / sum(data$n)
  end   <- 2 * pi * cumsum(share); start <- c(0, head(end, -1)); mid <- (start + end) / 2
  cx <- 380; cy <- 215

  slices <- vapply(seq_len(nrow(data)), function(i) {
    pizza_slice(start[i], end[i], radius, data$style[i], data$pull[i])
  }, "")

  labels <- vapply(seq_len(nrow(data)), function(i) {
    side <- if (sin(mid[i]) >= 0) 1 else -1
    r0 <- radius + data$pull[i] + 8
    x0 <- r0 * sin(mid[i]); y0 <- -r0 * cos(mid[i])
    x1 <- side * 212;       y1 <- max(-150, min(120, y0))
    lines <- strwrap(data$label[i], 16)
    paste0(
      sprintf('<path d="M%s %sL%s %s" stroke="#b5271d" stroke-width="3" stroke-dasharray="0.1 8" stroke-linecap="round"/>',
              n1(x0), n1(y0), n1(x1 - side * 4), n1(y1)),
      sprintf('<g transform="translate(%s %s)" text-anchor="%s">', n1(x1 + side * 6), n1(y1),
              if (side > 0) "start" else "end"),
      sprintf('<text y="12" font-size="42" font-weight="800" fill="#b5271d">%s %.0f%%</text>',
              data$icon[i], 100 * share[i]),
      paste(sprintf('<text y="%s" font-size="19" font-weight="700" fill="#4a2c1a">%s</text>',
                    18 + 23 * seq_along(lines), htmltools::htmlEscape(lines)), collapse = ""),
      sprintf('<text y="%s" font-size="17" fill="#7a5a44">%d votes</text></g>',
              18 + 23 * (length(lines) + 1), as.integer(data$n[i]))
    )
  }, "")

  alt <- paste0(title, ": ", paste0(data$label, " ", round(100 * share), "%", collapse = ", "))
  htmltools::browsable(htmltools::HTML(paste0(
    '<svg viewBox="0 0 760 430" role="img" aria-label="', htmltools::htmlEscape(alt, TRUE),
    '" style="display:block;width:100%;max-width:860px;margin:0 auto 24px;',
    'font-family:Helvetica Neue,Helvetica,Arial,sans-serif">',
    sprintf('<g transform="translate(%s %s)">', cx, cy),
    paste(slices, collapse = ""), paste(labels, collapse = ""), "</g></svg>"
  )))
}

# ---- Score pizza: six equal slices, longer = higher score ----

# scores: named numbers out of 10 (crust, sauce, cheese, toppings, balance, experience)
score_pizza <- function(scores, title, radius = 150, seed = 2026) {
  set.seed(seed)
  styles <- c(crust = "crust", sauce = "sauce", cheese = "cheese",
              toppings = "loaded", balance = "balance", experience = "experience")
  k <- length(scores); step <- 2 * pi / k
  start <- (seq_len(k) - 1) * step; mid <- start + step / 2

  slices <- vapply(seq_len(k), function(i) {
    pizza_slice(start[i], start[i] + step, radius * scores[[i]] / 10,
                styles[[names(scores)[i]]], gap = 3, scale = 0.8)
  }, "")
  labels <- vapply(seq_len(k), function(i) {
    side <- if (sin(mid[i]) > 0) "start" else "end"
    sprintf(paste0('<g transform="translate(%s %s)" text-anchor="%s">',
                   '<text y="0" font-size="17" font-weight="700" fill="#4a2c1a">%s</text>',
                   '<text y="27" font-size="27" font-weight="800" fill="#b5271d">%.1f</text></g>'),
            # corner labels sit a bit further out, clear of the dotted circle
            n1((radius + 16) * sign(sin(mid[i])) * max(abs(sin(mid[i])), 0.67)),
            n1(-(radius + 16) * cos(mid[i]) - 6), side,
            tools::toTitleCase(names(scores)[i]), scores[[i]])
  }, "")

  alt <- paste0(title, " scores: ", paste(names(scores), sprintf("%.1f", scores), collapse = ", "))
  htmltools::HTML(paste0(
    '<svg viewBox="-270 -168 540 336" role="img" aria-label="', htmltools::htmlEscape(alt, TRUE),
    '" style="display:block;width:100%;font-family:Helvetica Neue,Helvetica,Arial,sans-serif">',
    sprintf('<circle r="%s" fill="#f3e9cf" stroke="#d98a3d" stroke-width="2.5" stroke-dasharray="0.1 7" stroke-linecap="round"/>', radius + 5),
    paste(slices, collapse = ""), paste(labels, collapse = ""), "</svg>"))
}

# ---- Mini pizza: same input as pizza_pie(), no labels ----

mini_pizza <- function(data, title, seed = 2026) {
  set.seed(seed)
  data <- data[data$n > 0, ]
  end <- 2 * pi * cumsum(data$n) / sum(data$n); start <- c(0, head(end, -1))
  slices <- vapply(seq_len(nrow(data)), function(i) {
    pizza_slice(start[i], end[i], 100, data$style[i], gap = if (nrow(data) > 1) 3 else 0)
  }, "")
  alt <- paste0(title, " vibes: ", paste(data$n, data$label, collapse = ", "))
  htmltools::HTML(paste0(
    '<svg viewBox="-108 -108 216 216" role="img" aria-label="', htmltools::htmlEscape(alt, TRUE),
    '" style="display:block;width:150px;flex:none">',
    paste(slices, collapse = ""), "</svg>"))
}
