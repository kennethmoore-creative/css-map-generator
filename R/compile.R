# Stock asset lookup, compiling and installing.

css_dir <- function() {
  Sys.getenv("CSS_DIR", "C:/Program Files (x86)/Steam/steamapps/common/Counter-Strike Source")
}

# Every file inside the stock game archives, cached because listing takes a moment
stock_assets <- function(cache = "output/stock_assets.txt") {
  if (!file.exists(cache)) {
    vpks <- file.path(css_dir(), c("cstrike/cstrike_pak_dir.vpk", "hl2/hl2_textures_dir.vpk",
                                   "hl2/hl2_misc_dir.vpk"))
    dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
    files <- unlist(lapply(vpks, function(v) {
      strsplit(processx::run(file.path(css_dir(), "bin/vpk.exe"), c("l", v), timeout = 60)$stdout, "\r?\n")[[1]]
    }))
    writeLines(tolower(files), cache)
  }
  readLines(cache)
}

missing_assets <- function(vmf, stock = stock_assets()) {
  grab <- function(key) {
    hits <- regmatches(vmf, gregexpr(sprintf('"%s" "[^"]+"', key), vmf))[[1]]
    unique(tolower(sub('.*" "([^"]+)"$', "\\1", hits)))
  }
  textures <- c(grep("^[0-9]+$", grab("material"), value = TRUE, invert = TRUE), if (grepl('"texture" "', vmf, fixed = TRUE)) grab("texture"))
  need <- c(paste0("materials/", textures, ".vmt"), grab("model"),
            paste0("materials/skybox/", grab("skyname"), "up.vmt"))
  setdiff(need, stock)
}

log_problems <- function(log) {
  lines <- strsplit(log, "\r?\n")[[1]]
  grep("leaked|out of range|outside valid range|\\berror\\b|can't (load|find|open)|not found|bad surface|no visible|too many|missing|must (be|have)|without a",
       lines, ignore.case = TRUE, value = TRUE)
}

# fitted = the ground is a jigsaw whose pieces already meet exactly. vbsp's overlap
# removal and seam fixing then do nothing useful, and silently delete some pieces' tops.
compile_map <- function(vmf_path, final = FALSE, leafy = character(), fitted = FALSE) {
  base <- sub("\\.vmf$", "", normalizePath(vmf_path, "/"))
  # Models listed here cast leaf-shaped shadows instead of solid slabs
  unlink(paste0(base, ".rad"))
  if (length(leafy)) writeLines(paste("forcetextureshadow", sub("^models/", "", leafy)), paste0(base, ".rad"))
  bsp <- paste0(base, ".bsp")
  unlink(paste0(base, c(".bsp", ".lin", ".prt")))
  steps <- list(vbsp = if (fitted) c("-nocsg", "-notjunc") else character(), vvis = if (final) character() else "-fast",
                vrad = if (final) c("-final", "-StaticPropLighting", "-StaticPropPolys",
                                         if (length(leafy)) "-TextureShadows") else "-fast")
  for (tool in names(steps)) {
    r <- processx::run(file.path(css_dir(), "bin/x64", paste0(tool, ".exe")),
      c(steps[[tool]], "-game", file.path(css_dir(), "cstrike"), base),
      error_on_status = FALSE, timeout = if (final) 3600 else 300, stderr_to_stdout = TRUE)
    writeLines(r$stdout, paste0(base, "_", tool, ".log"))
    bad <- log_problems(r$stdout)
    if (r$status != 0 || length(bad) || !file.exists(bsp)) {
      stop(tool, " failed (status ", r$status, "):\n", paste(utils::head(bad, 10), collapse = "\n"),
           "\nFull log: ", base, "_", tool, ".log", call. = FALSE)
    }
  }
  bsp
}

# Reads the compiled map and returns the centres of ground pieces that have no
# visible top. The compilers don't report these; in the game they look like pits.
missing_ground <- function(bsp, cfg) {
  raw <- readBin(bsp, "raw", file.size(bsp))
  int <- function(at, n, size = 4) readBin(raw[at + seq_len(n * size)], "integer", n, size, endian = "little")
  lump <- function(i) { l <- int(8 + 16 * i, 2); raw[l[1] + seq_len(l[2])] }
  nums <- function(r, what, size, signed = TRUE) readBin(r, what, length(r) / size, size, signed = signed, endian = "little")
  field <- function(m, bytes, what, size, signed = TRUE) nums(as.vector(m[bytes, ]), what, size, signed)
  planes <- matrix(lump(1), 20)
  normal <- matrix(field(planes, 1:12, "numeric", 4), 3)
  offset <- field(planes, 13:16, "numeric", 4)
  corners <- matrix(nums(lump(3), "numeric", 4), 3)
  edges <- matrix(nums(lump(12), "integer", 2, FALSE), 2)
  turn <- nums(lump(13), "integer", 4)
  faces <- matrix(lump(7), 56)
  plane <- field(faces, 1:2, "integer", 2, FALSE) + 1
  first <- field(faces, 5:8, "integer", 4)
  count <- field(faces, 9:10, "integer", 2)

  pieces <- unlist(lapply(cfg$surfaces, `[[`, "pieces"), recursive = FALSE)
  mid <- t(vapply(pieces, function(p) c(colMeans(p), mean(cfg$ground(p))), c(0, 0, 0)))
  seen <- rep(FALSE, nrow(mid))
  for (f in which(normal[3, plane] > 0.3)) {
    s <- turn[first[f] + seq_len(count[f])]
    xy <- corners[1:2, edges[cbind(ifelse(s >= 0, 1, 2), abs(s) + 1)] + 1]
    n <- normal[, plane[f]]
    i <- which(!seen & mid[, 1] > min(xy[1, ]) - 1 & mid[, 1] < max(xy[1, ]) + 1 &
                 mid[, 2] > min(xy[2, ]) - 1 & mid[, 2] < max(xy[2, ]) + 1)
    i <- i[abs((offset[plane[f]] - n[1] * mid[i, 1] - n[2] * mid[i, 2]) / n[3] - mid[i, 3]) < 1]
    if (!length(i)) next
    k <- ncol(xy)
    side <- vapply(seq_len(k), function(a) {
      b <- a %% k + 1
      (xy[1, b] - xy[1, a]) * (mid[i, 2] - xy[2, a]) - (xy[2, b] - xy[2, a]) * (mid[i, 1] - xy[1, a])
    }, numeric(length(i)))
    side <- matrix(side, length(i))
    seen[i] <- rowSums(side < -1) == 0 | rowSums(side > 1) == 0
  }
  # Ground wholly under a building is rightly removed
  shape <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  houses <- lapply(Filter(function(b) b$kind == "building" && isTRUE(b$low <= 0), cfg$blocks), function(b) shape(b$xy))
  lost <- which(!seen)
  if (length(lost) && length(houses)) {
    cover <- sf::st_buffer(sf::st_union(sf::st_buffer(sf::st_sfc(houses), 1)), 1)
    lost <- lost[lengths(sf::st_covered_by(sf::st_sfc(lapply(pieces[lost], shape)), cover)) == 0]
  }
  mid[lost, , drop = FALSE]
}

install_map <- function(bsp) {
  name <- sub("\\.bsp$", "", basename(bsp))
  if (paste0("maps/", name, ".nav") %in% stock_assets()) {
    stop("Refusing to overwrite stock map ", name)
  }
  dest <- file.path(css_dir(), "cstrike/maps", basename(bsp))
  changed <- !file.exists(dest) || tools::md5sum(dest) != tools::md5sum(bsp)
  if (!file.copy(bsp, dest, overwrite = TRUE)) stop("Could not copy to ", dest, "; is CS:S running this map?")
  # Bot navigation describes the old layout. botmap.py makes a new one, with ladders; without it
  # the game makes its own on first load, and bots then never climb
  nav <- sub("bsp$", "nav", c(bsp, dest))
  if (file.exists(nav[1]) && file.mtime(nav[1]) > file.mtime(bsp)) {
    if (!file.copy(nav[1], nav[2], overwrite = TRUE)) stop("Could not copy the bot navigation to ", nav[2])
  } else if (changed) {
    unlink(nav[2])
    message("Bots can't climb ladders here until you run: python botmap.py ", name)
  }
  dest
}
