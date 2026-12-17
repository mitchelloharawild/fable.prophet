# Draws the fable.prophet hex sticker. Run from the package root.
#
# A crystal ball on a turned stand: inside, a Prophet-style forecast (observed
# points, then a fitted line with a widening interval). Prophet's logo is not
# used, as Meta's trademark policy does not extend to derived logos.

out_file <- "hex/fable.prophet.svg"

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 292
border <- 20 # matches the border of fable's sticker (4% of its width)

pal <- list(
  bg = "#1b1840", glass = "#26407a", ink = "#f2ead9", line = "#7cc4f0",
  band = "#4a7fc4", gold = "#e7ae47", gold_mid = "#b9832a", gold_dark = "#8a5f14",
  hollow = "#4a320a", edge = "#7cc4f0"
)

# ---- SVG helpers -------------------------------------------------------------

fmt <- function(v) {
  s <- sprintf("%.1f", v)
  sub("\\.0$", "", s)
}
pts <- function(x, y) paste0(fmt(x), ",", fmt(y), collapse = " ")
path_d <- function(x, y, close = FALSE) {
  paste0("M", paste0(fmt(x), ",", fmt(y), collapse = " L"), if (close) " Z" else "")
}
hexagon <- function(r = R) {
  a <- seq(0, 300, by = 60) * pi / 180
  pts(CX + r * sin(a), CY - r * cos(a))
}
el <- function(tag, ...) {
  a <- list(...)
  paste0("<", tag, " ", paste0(gsub("_", "-", names(a)), '="', a, '"', collapse = " "), "/>")
}
sparkle <- function(x, y, s) {
  k <- .28 * s
  el("path", d = path_d(x + c(0, k, s, k, 0, -k, -s, -k), y + c(-s, -k, 0, k, s, k, 0, -k), TRUE),
     fill = pal$gold)
}

# ---- Forecast inside the ball ------------------------------------------------

# Piecewise-linear trend with a changepoint at x = -35, plus seasonality
fc <- function(x) -0.10 * x - 0.12 * pmax(x + 35, 0) + 11 * sin(2 * pi * x / 58) + 18

obs_x <- seq(-160, 12, by = 11)
obs_noise <- c(-6.12, 1.89, 4.97, -2.57, -6.64, -0.33, 2.39, 5.49,
               -6.08, -6.46, 3.53, 2.37, 7.67, 4.91, -0.51, -1.37)
fc_x <- seq(12, 170, length.out = 61)
fc_w <- 4 + 40 * sqrt(seq(0, 1, length.out = 61))

forecast <- c(
  el("path", d = path_d(c(fc_x, rev(fc_x)), c(fc(fc_x) - fc_w, rev(fc(fc_x) + fc_w)), TRUE),
     fill = pal$band, opacity = ".7"),
  el("path", d = path_d(fc_x, fc(fc_x)), fill = "none", stroke = pal$line, stroke_width = 6,
     stroke_linecap = "round", stroke_linejoin = "round"),
  sprintf('<circle cx="%s" cy="%s" r="5" fill="%s"/>', fmt(obs_x), fmt(fc(obs_x) + obs_noise), pal$ink)
)

bx <- 260; by <- 236; br <- 118
ball <- c(
  el("circle", cx = bx, cy = by, r = br, fill = pal$glass),
  sprintf('<clipPath id="ball"><circle cx="%s" cy="%s" r="%s"/></clipPath>', bx, by, br),
  sprintf('<g clip-path="url(#ball)"><g transform="translate(%s %s)">%s</g></g>',
          bx, by, paste(forecast, collapse = "")),
  el("circle", cx = bx, cy = by, r = br, fill = "none", stroke = pal$ink, stroke_width = 7),
  sprintf('<path d="M%s,%s A%s,%s 0 0 1 %s,%s" fill="none" stroke="#fff" stroke-width="8" stroke-linecap="round" opacity=".55"/>',
          fmt(bx - br * .73), fmt(by - br * .44), fmt(br * .85), fmt(br * .85), fmt(bx - br * .3), fmt(by - br * .8))
)

# ---- Turned stand ------------------------------------------------------------

# Lathe profile down the left side: (y, half-width)
profile_y <- c(328, 333, 340, 345, 349, 353, 358, 364, 372, 380)
profile_w <- c(84, 89, 89, 84, 80, 82, 90, 98, 101, 100)
side <- function(s, rev = FALSE, i = seq_along(profile_y)) {
  if (rev) i <- rev(i)
  paste0(fmt(bx + s * profile_w[i]), ",", fmt(profile_y[i]), collapse = " L")
}
lip <- 1:4
across <- function(y, w, ry = 9) sprintf("M%s,%s A%s,%s 0 0 0 %s,%s", bx - w, y, w, ry, bx + w, y)

stand <- c(
  el("path", fill = pal$gold_mid,
     d = sprintf("M%s A100,9 0 0 0 %s,380 L%s A84,9 0 0 0 %s,328 Z", side(-1), bx + 100, side(1, TRUE), bx - 84)),
  # the lip the ball sits in
  el("path", fill = pal$gold,
     d = sprintf("M%s A84,9 0 0 0 %s L%s A84,9 0 0 1 %s,328 Z",
                 side(-1, i = lip), paste0(bx + 84, ",345"), side(1, TRUE, i = lip[-4]), bx - 84)),
  el("path", d = across(349, 80), fill = "none", stroke = pal$gold_dark, stroke_width = 5),
  el("path", d = across(366, 99), fill = "none", stroke = pal$gold_dark, stroke_width = 3, opacity = ".7"),
  el("path", d = across(380, 100), fill = "none", stroke = pal$gold_dark, stroke_width = 5),
  el("path", d = "M190,340 A80,8 0 0 0 230,346", fill = "none", stroke = "#fff", stroke_width = 3,
     stroke_linecap = "round", opacity = ".5"),
  el("path", d = "M174,368 A96,9 0 0 0 214,375", fill = "none", stroke = pal$gold, stroke_width = 3,
     stroke_linecap = "round", opacity = ".8")
)
# The ball sits in front of the back of the stand, and behind its front rim
stand_back <- c(el("ellipse", cx = bx, cy = 328, rx = 84, ry = 9, fill = pal$hollow), stand)
stand_front <- c(
  sprintf('<clipPath id="rim"><path d="M0,328 L%s,328 A84,9 0 0 0 %s,328 L%s,328 L%s,%s L0,%s Z"/></clipPath>',
          bx - 84, bx + 84, W, W, H, H),
  sprintf('<g clip-path="url(#rim)">%s</g>', paste(stand, collapse = ""))
)

# ---- Wordmark ----------------------------------------------------------------

# 6.733 em: advance width of "fable.prophet" in Lexend SemiBold
wordmark <- function(size = 46) {
  sprintf(paste0('<text x="260" y="460" text-anchor="middle" font-family="Lexend, \'Helvetica Neue\', Arial, sans-serif" ',
                 'font-weight="600" font-size="%s" fill="%s" textLength="%s" lengthAdjust="spacingAndGlyphs">',
                 'fable<tspan fill="%s">.prophet</tspan></text>'),
          size, pal$ink, fmt(6.733 * size), pal$line)
}

# ---- Sticker -----------------------------------------------------------------

r_inner <- R - border / cos(pi / 6)
body <- c(
  sparkle(104, 196, 13), sparkle(410, 156, 11), sparkle(444, 284, 8), sparkle(196, 96, 7),
  stand_back, ball, stand_front, wordmark()
)
svg <- paste0(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="fable.prophet hex sticker">', W, H),
  sprintf('<polygon points="%s" fill="%s"/>', hexagon(), pal$bg),
  paste(body, collapse = ""),
  sprintf('<path d="M%s Z M%s Z" fill="%s" fill-rule="evenodd"/></svg>',
          gsub(" ", " L", hexagon()), gsub(" ", " L", hexagon(r_inner)), pal$edge)
)
writeLines(svg, out_file)
