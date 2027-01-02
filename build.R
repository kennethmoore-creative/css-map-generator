# Generate, check, compile and install a map.
#   Rscript build.R [config/test_arena.yaml] [--final] [--no-install]
args <- commandArgs(trailingOnly = TRUE)
flags <- grep("^--", args, value = TRUE)
unknown <- setdiff(flags, c("--final", "--no-install"))
if (length(unknown)) stop("Unknown option: ", paste(unknown, collapse = " "))
config <- setdiff(args, flags)
if (!length(config)) config <- "config/test_arena.yaml"

for (f in list.files("R", full.names = TRUE)) source(f)
dir.create("output", showWarnings = FALSE)

cfg <- read_layout(config[1])
bad <- check_layout(cfg)
if (length(bad)) stop("Layout problems:\n", paste(bad, collapse = "\n"))
routes <- if (is.null(cfg$storeys)) route_report(cfg) else level_routes(cfg)
message("Seconds to run to each ", if (length(cfg$hostages)) "pair of hostages, from each spawn and the rescue zone:" else "bomb site, from each spawn:")
message(paste(utils::capture.output(print(round(routes$seconds, 1))), collapse = "\n"))
if (!is.na(routes$longest_view_m)) message(sprintf("Longest open view: %.0f m (trees ignored)", routes$longest_view_m))
if (any(!is.finite(routes$seconds))) stop("A bomb site or hostage can't be reached on foot")
defenders <- if (length(cfg$hostages)) "t" else "ct"
if (any(routes$seconds[defenders, ] >= routes$seconds[setdiff(c("t", "ct"), defenders), ])) {
  message("Note: attackers can get there first")
}
climbs <- climb_report(cfg)
if (nrow(climbs)) {
  message(sum(climbs$reachable), " of ", nrow(climbs), " playground spots can be reached")
  if (!all(climbs$reachable)) stop("Can't be reached: ", paste(climbs$place[!climbs$reachable], collapse = ", "))
}
vmf <- layout_to_vmf(cfg)
gone <- missing_assets(vmf)
if (length(gone)) stop("Not in the stock game:\n", paste(gone, collapse = "\n"))

path <- file.path("output", paste0(cfg$name, ".vmf"))
writeLines(vmf, path)
draw_preview(cfg, sub("vmf$", "png", path))
if (!is.null(cfg$storeys)) draw_decks(cfg, sub(".vmf", "_decks.png", path, fixed = TRUE))
leafy <- vapply(c(cfg$trees$models, cfg$trees$bush_models), `[[`, "", "model")
bsp <- compile_map(path, final = "--final" %in% flags, leafy = as.character(leafy),
                   fitted = !is.null(cfg$surfaces))
if (length(cfg$surfaces)) {
  pits <- missing_ground(bsp, cfg)
  if (nrow(pits)) stop(nrow(pits), " pieces of ground have no visible top, first at ", paste(round(pits[1, ]), collapse = " "))
}
message("Compiled ", bsp)
if (!"--no-install" %in% flags) message("Installed ", install_map(bsp))
