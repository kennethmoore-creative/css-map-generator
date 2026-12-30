# Top-down picture of a layout, for reviewing changes without the game.
draw_preview <- function(cfg, path) {
  edge <- if (is.null(cfg$water_brush)) cfg$margin else 60 # don't show open sea
  hx <- cfg$width / 2 + edge
  hy <- cfg$depth / 2 + edge
  h <- max(hx, hy)
  tall <- if (hx > hy) round(1900 * hy / hx) + 60 else 1200 # wide maps get a wide picture
  ragg::agg_png(path, if (hx > hy) 1900 else max(700, round(1200 * hx / h)), tall, res = 130)
  on.exit(grDevices::dev.off())
  op <- graphics::par(mar = c(1, 1, 3, 1))
  graphics::plot(NA, xlim = c(-hx, hx), ylim = c(-hy, hy), asp = 1, axes = FALSE, xlab = "", ylab = "",
                 main = sprintf("%s  (%.0f x %.0f m)", cfg$name, cfg$width * 0.0254, cfg$depth * 0.0254))
  graphics::rect(-hx, -hy, hx, hy, col = if (!is.null(cfg$water_brush)) "#5f8fa6" else if (cfg$margin > 0) "#8b7d63" else "#e8e8e4", border = "#444444", lwd = 4)
  ground <- c(ground = "#8b7d63", lawn = "#7fa65a", mulch = "#a07a5a", track = "#cdbb98",
              path = "#dedbd2", play = "#3f6d8c", site = "#b9b9b9",
              road = "#8d9094", sand = "#e6d3a1", grass = "#8fae6c", field = "#a88f6d", paving = "#d9d5cb", green = "#5f9a4e")
  for (s in cfg$surfaces) for (xy in s$pieces) {
    graphics::polygon(xy, col = ground[[s$kind]], border = ground[[s$kind]], lwd = 0.5)
  }
  plan <- c(mall = "#efe8d8", store = "#f3cf73", passage = "#d5d2cc", outdoor = "#a9b0a4", carpark = "#b9bcc0", shop = "#dcae4c")
  for (f in cfg$floors) graphics::polygon(f$xy, col = plan[[f$kind]], border = plan[[f$kind]], lwd = 0.5)
  if (cfg$margin > 0) graphics::rect(-cfg$width / 2, -cfg$depth / 2, cfg$width / 2, cfg$depth / 2, border = "red", lty = 2)
  zone <- function(r, col) graphics::rect(r[1], r[2], r[3], r[4], col = col, border = NA)
  zone(cfg$buy_zones$t, "#e0a03055")
  zone(cfg$buy_zones$ct, "#4a80c055")
  for (s in cfg$bomb_sites) {
    if (is.null(s$parts)) zone(s$rect, "#d0404055")
  }
  if (!is.null(cfg$rescue)) zone(cfg$rescue$rect, "#d0404077")
  for (i in seq_len(NROW(cfg$under_plan))) { # tunnels
    r <- cfg$under_plan[i, ]
    graphics::rect(r[1], r[2], r[3], r[4], border = "#7a1fa2", col = "#7a1fa226", lty = 2, lwd = 2)
  }
  fill <- c(pane = "#9fd3e6", building = "#8a8a86", screen = "#5a4a3a", crate = "#b08850", obstacle = "#77706a", ramp = "#c4663f", bridge = "#7b4b2e", edge = "#6b5a45", play = "#b98a4e", ladder = "#ffffff", shore = "#9a958c", thicket = "#2e5a27", lining = "#6b6b68")
  for (b in cfg$blocks) {
    # On floor plans, leave out what hangs overhead and what is behind shop windows
    if (!is.null(cfg$floors) && (b$kind %in% c("ceiling", "lamp") || b$z0 >= 90 || b$name == "shop")) next
    if (!is.null(cfg$sheet) && (b$high <= 4 || b$low >= 72)) next # cut through at ground level, to show the rooms
    leafy <- !is.null(b$side) && identical(b$side, cfg$materials$leaves)
    graphics::polygon(b$xy, col = fill[[if (leafy) "thicket" else b$kind]], border = "#333333")
    if (b$kind == "building") graphics::text(mean(b$xy[, 1]), mean(b$xy[, 2]), b$name, cex = 0.7, col = "white")
  }
  for (p in cfg$props) {
    if (isTRUE(p$fitting)) next
    if (isTRUE(p$fence)) { # drawn at its real length
      a <- (p$angle + 90) * pi / 180
      graphics::segments(p$at[1] - cos(a) * p$radius, p$at[2] - sin(a) * p$radius, p$at[1] + cos(a) * p$radius,
                         p$at[2] + sin(a) * p$radius, lwd = 2)
    }
    if (isTRUE(p$scattered) || isTRUE(p$fence)) {
      graphics::points(p$at[1], p$at[2], pch = if (isTRUE(p$fence)) 3 else 19, cex = if (p$solid == 0) 0.5 else 1.3,
                       col = if (isTRUE(p$fence)) "black" else "#1f5a2fcc")
      next
    }
    if (isTRUE(p$gum)) {
      graphics::points(p$at[1], p$at[2], pch = 19, col = "#12602a", cex = 1.5)
      next
    }
    graphics::points(p$at[1], p$at[2], pch = 17, col = "#2f7d4f", cex = 1.6)
    graphics::text(p$at[1], p$at[2], sub("\\.mdl$", "", basename(p$model)), pos = 1, cex = 0.6)
  }
  for (s in cfg$bomb_sites) {
    for (xy in s$parts) graphics::polygon(xy, col = "#d0404088", border = NA)
    if (is.null(s$parts)) graphics::text(s$rect[1] + 24, s$rect[4] - 30, s$name, font = 2, cex = 1.4, col = "#a02020")
    else graphics::text(mean(s$rect[c(1, 3)]), mean(s$rect[c(2, 4)]), s$name, font = 2, cex = 1.4, col = "white")
  }
  if (!is.null(cfg$rescue)) {
    graphics::text(mean(cfg$rescue$rect[c(1, 3)]), mean(cfg$rescue$rect[c(2, 4)]), "rescue", font = 2, col = "#a02020")
  }
  for (h in cfg$hostages) {
    xy <- do.call(rbind, h$at)
    graphics::points(xy[, 1], xy[, 2], pch = 21, bg = "#ff4fa0", cex = 1.3)
    graphics::text(mean(xy[, 1]), mean(xy[, 2]) - 60, paste("hostages:", h$name), cex = 0.7, font = 2)
  }
  sp <- cfg$spawn_points
  graphics::points(sp$x, sp$y, pch = 19, cex = 0.7, col = ifelse(sp$team == "t", "#b06a00", "#205a9c"))
  for (t in c("t", "ct")) {
    z <- cfg$buy_zones[[t]]
    graphics::text(mean(z[c(1, 3)]), if (z[2] < 0) z[2] + 38 else z[4] - 38, paste(toupper(t), "spawn"), cex = 0.8)
  }
  graphics::segments(-hx + 40, -hy + 40, -hx + 40 + 393.7, -hy + 40, lwd = 3)
  graphics::text(-hx + 237, -hy + 65, "10 m", cex = 0.7)
  graphics::par(op)
  invisible(path)
}
