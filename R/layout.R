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
# A ladder only works if the player touches it before anything solid. Side rails that stick
# out further than the ladder itself hold people off it: it looks right but can't be climbed.
blocked_ladders <- function(cfg) {
  is_ladder <- vapply(cfg$blocks, function(b) b$kind == "ladder", NA)
  solids <- cfg$blocks[!is_ladder]
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  bad <- character()
  for (l in cfg$blocks[is_ladder]) {
    a <- l$xy[2, ] - l$xy[1, ]; b <- l$xy[3, ] - l$xy[2, ]
    thin <- if (sum(a^2) < sum(b^2)) a else b
    deep <- sqrt(sum(thin^2)) / 2; out <- thin / sqrt(sum(thin^2)); side <- c(-out[2], out[1])
    free <- vapply(c(-1, 1), function(s) { # room for a player, 32 wide, straight in front
      spot <- function(d, w) colMeans(l$xy) + s * out * (deep + d) + side * w
      room <- rbind(spot(0.25, -15.5), spot(0.25, 15.5), spot(32, 15.5), spot(32, -15.5))
      near <- Filter(function(o) o$z1 > l$z0 + 20 && o$z0 < l$z1 - 8 && all(apply(o$xy, 2, min) < apply(room, 2, max)) &&
                       all(apply(o$xy, 2, max) > apply(room, 2, min)), solids)
      !any(vapply(near, function(o) as.numeric(sf::st_area(sf::st_intersection(poly(o$xy), poly(room)))) > 0.5, NA))
    }, NA)
    if (!any(free)) bad <- c(bad, sprintf("%s: something solid keeps players off the ladder at %.0f, %.0f", l$name, mean(l$xy[, 1]), mean(l$xy[, 2])))
  }
  bad
}

# Maps people walk through on several levels: tunnels, or the decks of a ship
has_levels <- function(cfg) !is.null(cfg$sheet) || !is.null(cfg$storeys)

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
    storey <- !(has_levels(cfg)) | vapply(low, function(b) b$z0 < sp$z[i] + 72 && b$z1 > sp$z[i], NA) # not upstairs or in a tunnel
    maybe <- which(storey & reach[1, ] < sp$x[i] + 24 & reach[3, ] > sp$x[i] - 24 & reach[2, ] < sp$y[i] + 24 & reach[4, ] > sp$y[i] - 24)
    near <- vapply(shapes[maybe], function(s) sf::st_distance(p, s)[1] < 24, NA)
    for (k in maybe[near]) bad <- c(bad, paste(label, "overlaps", low[[k]]$name))
    for (pr in cfg$props) {
      if (has_levels(cfg) && abs(pr$at[3] - sp$z[i]) > 100) next # on another floor
      if (sqrt(sum((pr$at[1:2] - c(sp$x[i], sp$y[i]))^2)) < pr$radius + 24) {
        bad <- c(bad, paste(label, "overlaps", basename(pr$model)))
      }
    }
    if (sp$x[i] < z[1] || sp$x[i] > z[3] || sp$y[i] < z[2] || sp$y[i] > z[4]) {
      bad <- c(bad, paste(label, "is outside its buy zone"))
    }
  }
  c(bad, blocked_ladders(cfg), blocked_starts(cfg))
}

# The game refuses a start where a standing player's box even touches something solid, and with
# none left it says the team is full. So each needs a clear unit all round.
blocked_starts <- function(cfg) {
  sp <- cfg$spawn_points; bad <- character()
  if (is.null(sp$z)) sp$z <- 14 # flat maps
  for (i in seq_len(nrow(sp))) {
    box <- sf::st_polygon(list(rect_xy(c(sp$x[i] - 17, sp$y[i] - 17, sp$x[i] + 17, sp$y[i] + 17))[c(1:4, 1), ]))
    for (b in cfg$blocks) {
      if (b$kind == "ladder" || b$z0 > sp$z[i] + 73 || b$z1 < sp$z[i] - 1) next
      if (min(b$xy[, 1]) > sp$x[i] + 17 || max(b$xy[, 1]) < sp$x[i] - 17 || min(b$xy[, 2]) > sp$y[i] + 17 || max(b$xy[, 2]) < sp$y[i] - 17) next
      if (sf::st_intersects(box, sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))), sparse = FALSE)[1]) bad <- c(bad, sprintf("%s start at %g, %g touches %s", sp$team[i], sp$x[i], sp$y[i], b$name))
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
  "models/props_c17/furnituredresser001a.mdl", "models/props_c17/cashregister01a.mdl", "models/props_vehicles/tire001b_truck.mdl",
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
    r <- w$rect; d <- w$hole
    around <- if (is.null(d)) list(r) else list(c(r[1:2], d[1], r[4]), c(d[3], r[2:4]), c(d[1], r[2], d[3], d[2]), c(d[1], d[4], d[3], r[4]))
    for (s in around) world <- c(world, prism(id, rect_xy(s), 0, w$top, hidden, top = w$material))
    # Bots can't swim: one that falls in sinks and would hold up the round for ever
    if (!is.null(cfg$water$drown)) ents <- c(ents, entity(id, "trigger_hurt", spawnflags = 1, StartDisabled = 0, damage = 20, damagecap = 20, damagetype = 16384, damagemodel = 0,
      brush = prism(id, rect_xy(r), 0, w$top - cfg$water$drown, "tools/toolstrigger")))
    if (isTRUE(cfg$water$horizon)) { # a small copy of the sea in a room of its own, drawn 16 times larger behind everything
      z <- cfg$sky_height + 256; a <- 1600; b <- z + 320
      world <- c(world, prism(id, rect_xy(c(-a - t, -a - t, a + t, a + t)), z - t, z, hidden, top = m$ground), prism(id, rect_xy(c(-a - t, -a - t, a + t, a + t)), b, b + t, sky),
        vapply(list(c(-a - t, -a, -a, a), c(a, -a, a + t, a), c(-a - t, -a - t, a + t, -a), c(-a - t, a, a + t, a + t)), function(q) prism(id, rect_xy(q), z, b, sky), ""),
        prism(id, rect_xy(c(-a, -a, a, a)), z, z + w$top / 16, hidden, top = w$material))
      haze <- c(fogenable = 1, fogblend = 0, fogcolor = cfg$fog$color, fogcolor2 = cfg$fog$color, fogdir = "1 0 0", fogstart = cfg$fog$start, fogend = cfg$fog$end)
      ents <- c(ents, entity(id, "sky_camera", origin = paste(0, 0, z), angles = "0 0 0", scale = 16, haze),
                entity(id, "env_fog_controller", origin = paste(0, 0, w$top + 200), angles = "0 0 0", farz = -1, haze))
    }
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
    if (b$kind == "water") {
      world <- c(world, prism(id, b$xy, b$z0, b$z1, b$side, top = b$top))
      next
    }
    s <- if (b$kind == "ramp") wedge(id, b$xy, b$z0, b$z1, b$side, b$top)
         else if (identical(b$shape, "slope")) sloped_solid(id, b$xy, b$bottoms, b$tops, b$side, b$top)
         else if (identical(b$shape, "pyramid")) pyramid(id, b$xy, b$z0, b$z1, b$side)
         else if (identical(b$shape, "loft")) loft(id, b$foot, b$xy, b$z0, b$z1, b$side, b$top)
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
      brush = if (is.null(cfg$rescue$z)) prism(id, rect_xy(cfg$rescue$rect), 0, zone_top(cfg$rescue$rect), trigger)
              else prism(id, rect_xy(cfg$rescue$rect), cfg$rescue$z, cfg$rescue$z + 128, trigger)))
  }
  for (h in cfg$hostages) for (p in h$at) {
    ents <- c(ents, entity(id, "hostage_entity", origin = paste(p[1], p[2], p[3] + 6), angles = paste(0, h$facing, 0)))
  }
  team_num <- c(t = 2, ct = 3)
  for (team in names(cfg$buy_zones)) {
    ents <- c(ents, entity(id, "func_buyzone", TeamNum = team_num[[team]],
      brush = if (is.null(cfg$zone_floor[[team]])) prism(id, rect_xy(cfg$buy_zones[[team]]), 0, zone_top(cfg$buy_zones[[team]]), trigger)
              else prism(id, rect_xy(cfg$buy_zones[[team]]), cfg$zone_floor[[team]], cfg$zone_floor[[team]] + if (is.null(cfg$zone_tall[[team]])) 128 else cfg$zone_tall[[team]], trigger))) # one deck of a ship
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
