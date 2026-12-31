# Turn a layout config into footprints, checks and VMF text.

read_layout <- function(path) {
  cfg <- yaml::read_yaml(path)
  if (!is.null(cfg$geo)) return(read_park(cfg)) # real places: see R/park.R
  if (!is.null(cfg$areas)) return(read_mall(cfg)) # indoor floor plans: see R/mall.R
  if (!is.null(cfg$land)) return(read_coast(cfg)) # flat places, by the water or over tunnels: see R/coast.R
  cfg$width <- cfg$depth <- cfg$size
  cfg$margin <- 0
  or <- function(x, default) if (is.null(x)) default else x
  footprint <- function(b) {
    if (!is.null(b$rect)) rect_xy(b$rect, or(b$angle, 0))
    else ngon_xy(b$center, b$radius, b$sides, or(b$angle, 0))
  }
  m <- cfg$materials
  cfg$blocks <- c(
    lapply(cfg$buildings, function(b) list(
      kind = "building", name = b$name, xy = footprint(b), z0 = 0, z1 = b$height,
      side = or(b$material, m$building), top = m$roof)),
    lapply(cfg$screens, function(b) list(
      kind = "screen", name = b$name, xy = footprint(b), z0 = 0, z1 = b$height,
      side = or(b$material, m$screen), top = or(b$material, m$screen))),
    lapply(cfg$crates, function(b) {
      h <- b$size / 2
      base <- or(b$base, 0)
      list(kind = "crate", name = "crate",
           xy = rect_xy(c(b$at - h, b$at + h), or(b$angle, 0)),
           z0 = base, z1 = base + b$size, side = m$crate, top = m$crate)
    })
  )
  cfg$spawn_points <- do.call(rbind, lapply(names(cfg$spawns), function(team) {
    s <- cfg$spawns[[team]]
    g <- expand.grid(x = seq_len(s$cols), y = seq_len(s$rows))
    data.frame(team = team, x = s$at[1] + (g$x - (s$cols + 1) / 2) * s$spacing,
               y = s$at[2] + (g$y - (s$rows + 1) / 2) * s$spacing, facing = s$facing)
  }))
  cfg
}

# Returns a character vector of problems; empty means OK.
check_layout <- function(cfg) {
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  half <- c(cfg$width, cfg$depth) / 2 # playable area
  bad <- character()
  # On floor plans, lamps and signs hang over people's heads
  low <- if (is.null(cfg$floors)) cfg$blocks else Filter(function(b) b$z0 < 80, cfg$blocks)
  shapes <- lapply(low, function(b) poly(b$xy))
  reach <- vapply(low, function(b) c(apply(b$xy, 2, min), apply(b$xy, 2, max)), c(0, 0, 0, 0))
  for (b in cfg$blocks) {
    scenery <- b$kind %in% c("edge", "bridge", "shore") # may run past the playable area
    if (!scenery && any(t(abs(b$xy)) > half)) bad <- c(bad, paste(b$name, "is outside the map"))
    if (b$z1 > cfg$sky_height) bad <- c(bad, paste(b$name, "is taller than the sky"))
  }
  sp <- cfg$spawn_points
  for (i in seq_len(nrow(sp))) {
    p <- sf::st_point(c(sp$x[i], sp$y[i]))
    z <- cfg$buy_zones[[sp$team[i]]]
    label <- sprintf("%s spawn at %g, %g", sp$team[i], sp$x[i], sp$y[i])
    if (any(abs(c(sp$x[i], sp$y[i])) > half - 24)) bad <- c(bad, paste(label, "touches the boundary"))
    # Players are 32 wide, so 24 covers a corner-on overlap
    storey <- is.null(cfg$sheet) | vapply(low, function(b) b$z0 < sp$z[i] + 72 && b$z1 > sp$z[i], NA) # not upstairs or in a tunnel
    maybe <- which(storey & reach[1, ] < sp$x[i] + 24 & reach[3, ] > sp$x[i] - 24 & reach[2, ] < sp$y[i] + 24 & reach[4, ] > sp$y[i] - 24)
    near <- vapply(shapes[maybe], function(s) sf::st_distance(p, s)[1] < 24, NA)
    for (k in maybe[near]) bad <- c(bad, paste(label, "overlaps", low[[k]]$name))
    for (pr in cfg$props) {
      if (!is.null(cfg$sheet) && abs(pr$at[3] - sp$z[i]) > 100) next # on another floor
      if (sqrt(sum((pr$at[1:2] - c(sp$x[i], sp$y[i]))^2)) < pr$radius + 24) {
        bad <- c(bad, paste(label, "overlaps", basename(pr$model)))
      }
    }
    if (sp$x[i] < z[1] || sp$x[i] > z[3] || sp$y[i] < z[2] || sp$y[i] > z[4]) {
      bad <- c(bad, paste(label, "is outside its buy zone"))
    }
  }
  bad
}

# Stock vehicle bodies are hollow; without the matching opaque glass model at the
# same spot you can see straight through them.
vehicle_glass <- c(
  "models/props/cs_militia/van.mdl" = "models/props/cs_militia/van_glass.mdl",
  "models/props/cs_militia/car_militia.mdl" = "models/props/de_nuke/car_nuke_glass.mdl",
  "models/props/de_nuke/car_nuke.mdl" = "models/props/de_nuke/car_nuke_glass.mdl",
  "models/props/de_nuke/car_nuke_red.mdl" = "models/props/de_nuke/car_nuke_glass.mdl",
  "models/props/de_nuke/car_nuke_black.mdl" = "models/props/de_nuke/car_nuke_glass.mdl",
  "models/props/de_nuke/truck_nuke.mdl" = "models/props/de_nuke/truck_nuke_glass.mdl",
  "models/props/de_train/utility_truck.mdl" = "models/props/de_train/utility_truck_windows.mdl"
)

# Stock models the compiler refuses as fixed scenery; these stand as objects instead
standing_models <- c(
  "models/props/cs_office/chair_office.mdl",
  "models/props/cs_office/plant01.mdl",
  "models/props/cs_office/table_coffee.mdl",
  "models/props/cs_office/tv_plasma.mdl",
  "models/props/de_inferno/chairantique.mdl",
  "models/props/de_inferno/claypot01.mdl",
  "models/props/de_inferno/claypot02.mdl",
  "models/props/de_inferno/potted_plant1.mdl",
  "models/props/de_tides/vending_cart.mdl",
  "models/props/de_train/barrel.mdl",
  "models/props_c17/furnituredresser001a.mdl",
  "models/props_c17/furniturewashingmachine001a.mdl",
  "models/props/cs_militia/barstool01.mdl", "models/props/cs_office/cardboard_box01.mdl", "models/props/cs_office/cardboard_box02.mdl",
  "models/props/cs_office/coffee_mug.mdl", "models/props/cs_office/file_box.mdl", "models/props/cs_office/file_cabinet1.mdl",
  "models/props/cs_office/offcertificatea.mdl", "models/props/cs_office/offpaintinga.mdl", "models/props/cs_office/offpaintingb.mdl",
  "models/props/cs_office/offpaintingd.mdl", "models/props/cs_office/paper_towels.mdl", "models/props/cs_office/phone.mdl",
  "models/props/cs_office/radio.mdl", "models/props/cs_office/trash_can.mdl", "models/props/cs_office/water_bottle.mdl",
  "models/props/de_inferno/picture1.mdl", "models/props/de_inferno/picture2.mdl", "models/props/de_inferno/picture3.mdl",
  "models/props/de_inferno/potted_plant2.mdl", "models/props/de_inferno/potted_plant3.mdl", "models/props_c17/metalpot001a.mdl",
  "models/props_interiors/furniture_lamp01a.mdl", "models/props_interiors/pot01a.mdl", "models/props_junk/garbage_coffeemug001a.mdl",
  "models/props_junk/garbage_milkcarton001a.mdl", "models/props_junk/plasticcrate01a.mdl", "models/props_junk/shoe001a.mdl")

zone_grid <- function(r) {
  as.matrix(expand.grid(seq(r[1], r[3], length.out = 9), seq(r[2], r[4], length.out = 9)))
}

layout_to_vmf <- function(cfg) {
  id <- new_ids()
  m <- cfg$materials
  hx <- cfg$width / 2 + cfg$margin # scenery continues past the playable area
  hy <- cfg$depth / 2 + cfg$margin
  t <- 16 # shell thickness
  sky <- "tools/toolsskybox"
  hidden <- "tools/toolsnodraw"
  trigger <- "tools/toolstrigger"

  shell_rects <- list(c(-hx - t, -hy, -hx, hy), c(hx, -hy, hx + t, hy),
                      c(-hx - t, -hy - t, hx + t, -hy), c(-hx - t, hy, hx + t, hy + t))
  low <- if (is.null(cfg$floors)) 0 else -t # floor plans lay their own floors on top
  world <- c(
    prism(id, rect_xy(c(-hx - t, -hy - t, hx + t, hy + t)), low - t, low, hidden, top = m$ground),
    prism(id, rect_xy(c(-hx - t, -hy - t, hx + t, hy + t)), cfg$sky_height, cfg$sky_height + t, sky),
    unlist(lapply(shell_rects, function(r) c(
      prism(id, rect_xy(r), low, cfg$wall_height, m$boundary),
      prism(id, rect_xy(r), cfg$wall_height, cfg$sky_height, sky))))
  )
  for (f in cfg$floors) world <- c(world, prism(id, f$xy, -t, 0, hidden, top = f$material))
  ents <- character()
  # Zones reach from the floor to 128 above the highest ground inside them
  zone_top <- function(r) if (is.null(cfg$ground)) 128 else 128 + max(cfg$ground(zone_grid(r)))
  if (!is.null(cfg$water_brush)) { # one sheet of sea, under and around the land
    w <- cfg$water_brush
    world <- c(world, prism(id, rect_xy(w$rect), 0, w$top, hidden, top = w$material))
    ents <- c(ents, entity(id, "water_lod_control", origin = "0 0 600", cheapwaterstartdistance = 2000, cheapwaterenddistance = 4000))
  }
  for (r in cfg$sheet) world <- c(world, prism(id, rect_xy(r), cfg$land_level - 32, cfg$land_level - 16, hidden)) # rock over the tunnels
  for (s in cfg$surfaces) { # the shaped ground of a real place; only the top is seen
    ents <- c(ents, entity(id, "func_detail", brush = paste(vapply(s$pieces, function(xy) {
      ground_piece(id, xy, cfg$ground(xy), hidden, s$material, base = if (is.null(cfg$ground_base)) 0 else cfg$ground_base)
    }, ""), collapse = "")))
  }
  for (b in cfg$blocks) {
    if (b$kind == "ladder") {
      ents <- c(ents, entity(id, "func_ladder", brush = prism(id, b$xy, b$z0, b$z1, b$side)))
      next
    }
    if (b$kind == "pane") {
      ents <- c(ents, entity(id, "func_breakable", health = 5, material = 0, spawnflags = 0, brush = prism(id, b$xy, b$z0, b$z1, b$side)))
      next
    }
    s <- if (b$kind == "ramp") wedge(id, b$xy, b$z0, b$z1, b$side, b$top)
         else if (identical(b$shape, "slope")) sloped_solid(id, b$xy, b$bottoms, b$tops, b$side, b$top)
         else if (identical(b$shape, "pyramid")) pyramid(id, b$xy, b$z0, b$z1, b$side)
         else prism(id, b$xy, b$z0, b$z1, b$side, top = b$top, bottom = if (is.null(b$bottom)) b$side else b$bottom, fit = b$kind == "crate" || isTRUE(b$fit),
               lightmap = if (b$kind == "crate") 16 else 32, tile = b$tile)
    # Only buildings block visibility; small things are detail to keep vvis fast
    if (b$kind %in% c("building", "ceiling")) world <- c(world, s)
    else ents <- c(ents, entity(id, "func_detail", brush = s))
  }
  for (s in cfg$bomb_sites) {
    r <- rect_xy(s$rect)
    raised <- lapply(s$parts, function(xy) prism(id, xy, s$z0, s$z1, trigger)) # planted only from on top
    ents <- c(ents,
      # Real places have the site floor in their ground surfaces already
      if (is.null(cfg$surfaces) && is.null(cfg$floors)) entity(id, "func_detail", brush = prism(id, r, 0, 2, m$site)),
      entity(id, "func_bomb_target", targetname = paste0("site_", s$name),
             brush = if (length(raised)) paste(raised, collapse = "") else prism(id, r, 0, zone_top(s$rect), trigger)))
  }
  if (!is.null(cfg$rescue)) {
    ents <- c(ents, entity(id, "func_hostage_rescue",
      brush = prism(id, rect_xy(cfg$rescue$rect), 0, zone_top(cfg$rescue$rect), trigger)))
  }
  for (h in cfg$hostages) for (p in h$at) {
    ents <- c(ents, entity(id, "hostage_entity", origin = paste(p[1], p[2], p[3] + 6), angles = paste(0, h$facing, 0)))
  }
  team_num <- c(t = 2, ct = 3)
  for (team in names(cfg$buy_zones)) {
    ents <- c(ents, entity(id, "func_buyzone", TeamNum = team_num[[team]],
      brush = prism(id, rect_xy(cfg$buy_zones[[team]]), 0, zone_top(cfg$buy_zones[[team]]), trigger)))
  }
  spawn_class <- c(t = "info_player_terrorist", ct = "info_player_counterterrorist")
  sp <- cfg$spawn_points
  for (i in seq_len(nrow(sp))) {
    ents <- c(ents, entity(id, spawn_class[[sp$team[i]]],
      origin = paste(sp$x[i], sp$y[i], if (is.null(sp$z)) 8 else sp$z[i]), angles = paste(0, sp$facing[i], 0)))
  }
  for (p in cfg$props) {
    if (!is.null(p$door)) { # stays open once opened, so a hostage never finds it shut again
      ents <- c(ents, entity(id, "prop_door_rotating", model = p$model, origin = paste(p$at, collapse = " "), angles = paste(0, p$angle, 0),
        targetname = p$door, if (!is.null(p$slave)) c(slavename = p$slave), skin = p$skin, hardware = 1, spawnflags = 8192, spawnpos = 0,
        returndelay = -1, speed = 100, distance = 90, axis = paste(rep(paste(p$at, collapse = " "), 2), collapse = ", ")))
      next
    }
    glass <- unname(vehicle_glass[p$model])
    if (p$model %in% standing_models) {
      ents <- c(ents, entity(id, "prop_dynamic_override", model = p$model, origin = paste(p$at, collapse = " "), angles = paste(0, p$angle, 0),
        solid = if (is.null(p$solid)) 6 else p$solid))
      next
    }
    for (model in c(p$model, glass[!is.na(glass)])) {
      ents <- c(ents, entity(id, "prop_static", model = model,
        origin = paste(p$at, collapse = " "), angles = paste(0, p$angle, 0),
        solid = if (is.null(p$solid)) 6 else p$solid, skin = 0, fademindist = if (is.null(p$fade)) -1 else p$fade * 0.85,
        if (!is.null(p$fade)) c(fademaxdist = p$fade), fadescale = 1))
    }
  }
  for (d in cfg$decals) {
    ents <- c(ents, entity(id, "infodecal", texture = d$texture, origin = paste(round(d$at, 2), collapse = " ")))
  }
  for (p in cfg$lights) { # indoor lamps
    lamp <- if (is.list(p)) p else list(at = p, bright = 90)
    color <- if (is.null(lamp$color)) "255 236 205" else lamp$color
    ents <- c(ents, entity(id, "light", origin = paste(round(lamp$at, 2), collapse = " "), "_light" = paste(color, lamp$bright),
                           "_lightHDR" = "-1 -1 -1 1"))
  }
  # Sunlight values taken from de_dust2. These need open air to stand in, not a ceiling
  sun <- if (is.null(cfg$floors)) c("0 0 600", "0 0 620") else paste(sp$x[1], sp$y[1], c(100, 120))
  ents <- c(ents,
    entity(id, "light_environment", origin = sun[1], angles = "0 43 0", pitch = -60,
           "_light" = "233 225 201 700", "_ambient" = "241 228 190 300",
           "_lightHDR" = "-1 -1 -1 1", "_ambientHDR" = "-1 -1 -1 1"),
    entity(id, "shadow_control", origin = sun[2], angles = "60 43 0",
           color = "159 168 181", distance = 75))

  paste0(
    'versioninfo\n{\n"editorversion" "400"\n"mapversion" "1"\n"formatversion" "100"\n"prefab" "0"\n}\n',
    'world\n{\n"id" "1"\n"mapversion" "1"\n"classname" "worldspawn"\n',
    '"detailmaterial" "detail/detailsprites"\n"detailvbsp" "detail.vbsp"\n',
    '"maxpropscreenwidth" "-1"\n"skyname" "', cfg$skyname, '"\n',
    paste(world, collapse = ""), "}\n", paste(ents, collapse = ""))
}
