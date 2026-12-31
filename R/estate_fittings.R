# Designs for a Jakarta housing estate, drawn with the kit in R/playground.R. Local -y is
# the front; angle 0 faces it south. Used by "land" maps; see draw_coast for the rest.

# A wall 8 thick along x or y, centred on "at", with holes: each hole is position along
# the wall, width, bottom and top (heights from the ground), and TRUE for glass
estate_wall <- function(k, axis, at, a, b, z0, z1, mat, holes = list()) {
  put <- function(p, q, lo, hi, mat, t = 4) {
    if (q - p < 1 || hi - lo < 1) return()
    if (axis == "x") k$box(p, at - t, q, at + t, lo, hi, mat) else k$box(at - t, p, at + t, q, lo, hi, mat)
  }
  x <- a
  for (h in holes[order(vapply(holes, `[[`, 0, 1))]) {
    l <- h[[1]] - h[[2]] / 2; r <- h[[1]] + h[[2]] / 2
    put(x, l, z0, z1, mat)
    if (h[[3]] > z0) put(l, r, z0, h[[3]], mat)
    put(l, r, h[[4]], z1, mat)
    if (length(h) > 4) {
      if (axis == "x") k$pane(l, at - 1, r, at + 1, h[[3]], h[[4]]) else k$pane(at - 1, l, at + 1, r, h[[3]], h[[4]])
    }
    x <- r
  }
  put(x, b, z0, z1, mat)
}

# A railing people can see and shoot through but not climb. Its top is 72 up because the game's
# walking map sends hostages over anything lower than about 64, and they get stuck there.
estate_rail <- function(k, x0, y0, x1, y1, z, mat) {
  for (h in c(3, 34, 69)) k$box(x0, y0, x1, y1, z + h, z + h + 3, mat)
  along <- x1 - x0 > y1 - y0; len <- max(x1 - x0, y1 - y0)
  for (a in seq(0, len - 4, length.out = max(2, ceiling(len / 90) + 1))) {
    if (along) k$box(x0 + a, y0 - 0.5, x0 + a + 4, y1 + 0.5, z, z + 73, mat) else k$box(x0 - 0.5, y0 + a, x1 + 0.5, y0 + a + 4, z, z + 73, mat)
  }
}

# The target house: 720 x 780, two floors to walk through, roof terrace, balconies south and
# east, carports south-west and east, covered seating to the north-west. Every outside door
# is a real one. Windows are 40 high, too small to climb through or for hostages to be sent
# through. A ladder on the west wall joins the neighbour's flat roof (148 up) to the roof terrace.
estate_villa <- function(k, f) {
  m <- k$m; w <- m$house; n <- m$house_inside
  one <- 136; two <- 148; top <- 276; roof <- 288
  floor <- function(boxes, z0, z1, mat, under = mat) for (b in boxes) k$box(b[1], b[2], b[3], b[4], z0, z1, under, mat)
  # Holes: main stairs and the overlook above the study (upper floor), stairs to the terrace (roof)
  floor(list(c(-356, -386, 356, 382)), 0.1, 8, m$house_floor)
  floor(list(c(-64, -390, 360, 0), c(-360, -150, -64, 0), c(-360, -390, -64, -382), c(-360, -382, -352, -150),
             c(-360, 156, 360, 390), c(-64, 0, 360, 156), c(-360, 0, -264, 156)), one, two, m$wood, w)
  floor(list(c(-360, -390, 360, 310), c(-360, 382, 360, 390), c(-360, 310, -270, 382), c(-124, 310, 360, 382)), top, roof, m$paving, w)
  door <- function(at, width, z = 0, high = 100) list(at, width, z, z + high)
  win <- function(at, width) list(at, width, two + 44, two + 84, TRUE)
  nest <- function(at, width) list(at, width, two + 30, two + 72) # no glass; top at head height, sill low enough to shoot down over
  small <- function(at) list(at, 48, 60, 100, TRUE)
  # Ground floor: living room, study, dining hall, stair hall, kitchen, laundry
  estate_wall(k, "x", -386, -360, 360, 0, one, w, list(small(-210), door(130, 96, high = 116), small(280)))
  estate_wall(k, "x", 386, -360, 360, 0, one, w, list(small(30), door(150, 48, high = 116), small(270)))
  estate_wall(k, "y", 356, -382, 382, 0, one, w, list(small(-262), door(-60, 48, high = 116), small(257)))
  estate_wall(k, "y", -356, -382, 382, 0, one, w)
  estate_wall(k, "x", -150, -352, -64, 0, one, n, list(door(-200, 60)))
  estate_wall(k, "y", -60, -382, 382, 0, one, n, list(door(-300, 60), door(-88, 100, high = 112), door(230, 60)))
  estate_wall(k, "x", -146, -56, 352, 0, one, n, list(door(150, 180, high = 112)))
  estate_wall(k, "x", 160, -352, -64, 0, one, n, list(door(-310, 60))) # beyond the stairs, under the landing
  estate_wall(k, "x", 160, -56, 352, 0, one, n, list(door(150, 110)))
  # Main stairs: north beside the living room wall, a corner landing, then west to the upper floor
  k$steps("y", -28, 76, -144, -64, 8, 78, 4)
  k$box(-264, 76, -64, 156, 8, 78, m$beam, m$plank)
  k$steps("x", -144, -264, 76, 156, 78, two, 4)
  for (h in c(24, 48, 75)) { # banisters on the open sides, too high to be led over
    k$slope(c(-146, -28), c(-146, 76), 3, 8 + h, 78 + h, 3, m$timber)
    k$slope(c(-148, 78), c(-264, 78), 3, 80 + h, two + h, 3, m$timber)
  }
  k$box(-148, -30, -144, -26, 8, 86, m$timber); k$box(-148, 74, -144, 80, 78, 156, m$timber)
  # Upper floor: overlook, main bedroom, family room, children's room, store and the stairs to the roof
  estate_wall(k, "x", -386, -360, 360, two, top, w, list(win(-210, 120), door(120, 48, two, 108), win(270, 100)))
  estate_wall(k, "x", 386, -360, 360, two, top, w, list(nest(-94, 52), nest(170, 64)))
  estate_wall(k, "y", 356, -382, 382, two, top, w, list(win(-262, 130), door(20, 48, two, 108), win(230, 100)))
  estate_wall(k, "y", -356, -382, 382, two, top, w, list(win(-270, 110), win(-70, 80)))
  estate_rail(k, -352, -154, -64, -150, two, m$timber) # overlook: open down to the study
  estate_wall(k, "y", -60, -382, 382, two, top, n, list(door(-70, 72, two), door(230, 60, two)))
  estate_wall(k, "x", -146, -56, 352, two, top, n, list(door(80, 64, two)))
  estate_wall(k, "x", 160, -352, -64, two, top, n, list(door(-310, 60, two)))
  estate_wall(k, "x", 160, -56, 352, two, top, n, list(door(160, 64, two)))
  estate_rail(k, -268, -4, -64, 0, two, m$timber); estate_rail(k, -268, 0, -264, 76, two, m$timber)
  k$steps("x", -304, -124, 310, 382, two, roof, 9) # leaves room to step on from the west
  for (h in c(24, 48, 75)) k$slope(c(-300, 308), c(-124, 308), 3, two + 8 + h, roof + h, 3, m$timber) # banister
  k$box(-304, 306, -300, 310, two, two + 86, m$timber)
  # Balconies, the eastern one over the carport
  rail <- function(...) estate_rail(k, ..., m$frame)
  k$box(-60, -460, 360, -390, one, two, w, m$house_floor)
  rail(-60, -460, 360, -457, two); rail(-60, -456, -57, -392, two); rail(357, -456, 360, -392, two)
  k$box(360, -20, 520, 230, one, two, w, m$house_floor)
  rail(517, -20, 520, 230, two); rail(362, -20, 516, -17, two); rail(362, 227, 516, 230, two)
  for (p in list(c(-54, -454), c(354, -454), c(150, -454), c(514, -14), c(514, 224))) k$box(p[1] - 6, p[2] - 6, p[1] + 6, p[2] + 6, 0, one - 0.5, w)
  # Red-tiled skirts under the upper windows, and the hipped roof
  k$slope(c(410, -207), c(360, -207), 366, 116, 150, 6, m$shingle)
  k$slope(c(410, 276), c(360, 276), 84, 116, 150, 6, m$shingle)
  k$slope(c(107, 414), c(107, 390), 506, 134, 150, 6, m$shingle) # short, so the sniper windows see over it
  # South carport: a tiled lean-to over the drive from the front gate
  k$slope(c(-210, -590), c(-210, -390), 284, 112, 150, 6, m$shingle)
  for (x in c(-344, -76)) k$box(x - 6, -586, x + 6, -574, 0, 104, w)
  k$box(-350, -586, -70, -578, 96, 105, m$timber)
  # Covered outdoor seating along the west wall, from the back of the house to the north wall
  k$slope(c(-350, 648), c(-150, 648), 512, 130, 114, 6, m$shingle)
  for (y in c(480, 610, 740, 890)) k$box(-162, y - 5, -152, y + 5, 0, 106, m$timber)
  k$box(-161, 396, -153, 900, 100, 108.5, m$timber)
  k$box(-162, 615, -152, 735, 0, 40, m$dark_stone, m$kerb) # low wall to duck behind
  for (y in c(520, 780)) k$light(-250, y, 96, 40)
  k$pyramid(-390, -420, 390, -6, roof, 418)
  # Roof terrace: parapet, stair hut, water tank and washing
  # Low wall with a bar above: a gap to shoot through, and nothing hostages can be sent over
  guard <- function(x0, y0, x1, y1) { k$box(x0, y0, x1, y1, roof, roof + 36, w); k$box(x0, y0, x1, y1, roof + 69, roof + 73, w)
    for (q in list(c(x0, y0), c(x1 - 8, y1 - 8))) k$box(q[1], q[2], q[1] + 8, q[2] + 8, roof + 36, roof + 69, w) }
  guard(-360, 382, -278, 390); guard(-56, 382, 360, 390); guard(-360, 0, -352, 137); guard(-360, 193, -352, 382) # gap at the ladder
  guard(352, 0, 360, 324); guard(352, 366, 360, 382)
  rail(-352, 0, 352, 3, roof)
  k$box(-278, 300, -56, 308, roof, roof + 120, w); k$box(-278, 308, -270, 382, roof, roof + 120, w)
  k$box(-278, 382, -56, 390, roof, roof + 120, w); k$box(-286, 292, -48, 398, roof + 120, roof + 128, m$roof)
  estate_wall(k, "y", -60, 308, 382, roof, roof + 120, w, list(list(346, 48, roof, roof + 108)))
  for (x in c(-310, -250)) for (y in c(60, 120)) k$box(x - 4, y - 4, x + 4, y + 4, roof, roof + 66, m$frame) # too tall for hostages to climb
  k$box(-320, 50, -240, 130, roof + 66, roof + 72, m$frame)
  k$panel(ngon_xy(c(-280, 90), 36, 10), roof + 72, roof + 150, m$tank)
  k$panel(ngon_xy(c(-280, 90), 20, 10), roof + 150, roof + 160, m$tank)
  k$prop("models/props/de_inferno/laundrylineacross.mdl", 90, 180, roof + 6, 0, 10, solid = 0)
  k$prop("models/props/de_inferno/laundrylineacross.mdl", 170, 180, roof + 6, 0, 10, solid = 0)
  k$rungs(360, 330, 360, 0, roof, 1); k$rungs(-360, 149, 181, two, roof, -1)
  for (b in list(c(82, -390, 178, -386), c(126, 382, 174, 390), c(356, -84, 360, -36))) k$box(b[1], b[2], b[3], b[4], 0.1, 8, m$house_floor) # sills
  # Doors: a pair at the front, one at the back, one to the east, both balconies and the roof
  k$door(82.5, -386, 8, 0, 13, pair = 177.5); k$door(126.5, 386, 8, 0, 13); k$door(356, -83.5, 8, 90, 13)
  k$door(96.5, -386, two, 0, 2); k$door(356, -3.5, two, 90, 2); k$door(-60, 322.5, roof, 90, 5)
  # Burglar bars on the ground-floor windows, as on most houses there
  for (s in c(-6, 6)) {
    for (x in c(-210, 280)) k$box(x + s - 1, -392, x + s + 1, -390, 58, 102, m$black)
    for (x in c(30, 270)) k$box(x + s - 1, 390, x + s + 1, 392, 58, 102, m$black)
    for (y in c(-262, 257)) k$box(360, y + s - 1, 362, y + s + 1, 58, 102, m$black)
  }
  # Lamps
  lamp <- function(x, y, z, b) { k$box(x - 12, y - 12, x + 12, y + 12, z - 3, z, m$glow); k$light(x, y, z - 16, b) }
  for (z in c(one, top)) {
    for (x in c(50, 250)) { lamp(x, -268, z, 110); lamp(x, 8, z, 110); lamp(x, 272, z, 100) }
    lamp(-190, -80, z, 90); lamp(-230, 240, z, 110)
  }
  lamp(-210, -268, top, 230) # over the study, two floors high
  lamp(-160, 90, top, 80); lamp(-310, 80, one, 60) # over the stairs, and by the laundry door
  # Furniture, kept against the walls so rooms stay easy to cross
  p <- function(model, x, y, z, turn, r = 20) k$prop(paste0("models/", model, ".mdl"), x, y, z, turn, r)
  p("props/cs_office/sofa", -28, -210, 8, 0, 30); p("props/cs_office/table_coffee", 42, -210, 8, 0)
  p("props/cs_militia/tv_console", 326, -194, 8, 180, 30); p("props/cs_office/plant01", 322, -350, 8, 0)
  p("props/cs_office/bookshelf1", -344, -250, 8, 0); p("props/cs_office/bookshelf2", -246, -343, 8, 0); p("props/cs_office/computer", -302, -181, 40, 270)
  k$box(-342, -196, -270, -160, 8, 40, m$timber)
  k$box(-262, -382, -254, -312, 8, 104, m$timber) # divider: hides the hostages from the study windows
  p("props/cs_militia/table_kitchen", 230, 30, 8, 90, 34); p("props/de_inferno/chairantique", 200, 4, 8, 30); p("props/de_inferno/chairantique", 256, 58, 8, 200)
  p("props/cs_office/plant01", -30, 130, 8, 0)
  k$box(-54, 360, 100, 382, 8, 44, m$timber, m$counter); p("props/cs_militia/refrigerator01", 332, 194, 8, 180); p("props/cs_militia/stove01", 332, 320, 26, 180)
  k$box(-10, 262, 80, 294, 8, 44, m$timber, m$counter) # kitchen island
  p("props_c17/furniturewashingmachine001a", -230, 184, 30, 0); p("props_c17/furniturewashingmachine001a", -198, 184, 30, 0); p("props/cs_office/shelves_metal", -80, 340, 8, 180)
  p("props/de_inferno/bed", 300, -350, two, 0, 34); p("props_c17/furnituredresser001a", -34, -200, two + 41, 0); p("props/cs_office/tv_plasma", 346, -174, two + 50, 180)
  p("props/cs_militia/couch", 280, 138, two, 180, 34); p("props/cs_office/table_coffee", 270, 78, two, 90); p("props/cs_office/plant01", 330, -116, two, 0)
  p("props/cs_militia/bunkbed", 296, 352, two, 90, 34); p("props_c17/furnituredresser001a", -34, 330, two + 41, 0)
  p("props/cs_office/shelves_metal", -180, 178, two, 90)
  estate_clutter(k, p, two)
  k$goal("living room", 120, -260, 8); k$goal("kitchen", 60, 220, 8); k$goal("laundry", -120, 260, 8); k$goal("stair landing", -104, 116, 78)
  k$goal("big bedroom", 100, -260, two); k$goal("landing", -190, -80, two); k$goal("family room", 60, 20, two)
  k$goal("south balcony", 150, -424, two); k$goal("east balcony", 440, 100, two); k$goal("sniper window west", -94, 356, two); k$goal("sniper window east", 170, 356, two)
  k$goal("outdoor seating", -220, 580, 0); k$goal("south carport", -110, -480, 0); k$goal("roof terrace", 200, 230, roof)
}

# The lived-in layer of the target house: rugs, pictures, kitchen things and clutter, after
# the militia house. two = height of the upper floor
estate_clutter <- function(k, p, two) {
  m <- k$m
  rug <- function(x0, y0, x1, y1, z, mat = m$rug) k$box(x0, y0, x1, y1, z, z + 0.5, mat)
  hang <- function(model, x, y, z, turn) k$prop(paste0("models/props/", model, ".mdl"), x, y, z, turn, 4, solid = 0) # on a wall
  small <- function(model, x, y, z, turn = 0) k$prop(paste0("models/", model, ".mdl"), x, y, z, turn, 4, solid = 0) # on a table
  # Pictures: de_inferno's hang with 0 facing east, cs_office's with 0 facing north
  # Living room
  rug(4, -262, 190, -158, 8); p("props/cs_office/sofa_chair", 40, -350, 8, 90, 26); p("props_interiors/furniture_lamp01a", -42, -366, 42, 0, 9)
  hang("de_inferno/picture1", -56, -210, 90, 0); hang("cs_office/offpaintingd", 300, -150, 74, 180)
  small("props/cs_office/coffee_mug", 40, -196, 32); small("props/cs_office/radio", 46, -230, 32, 20)
  # Study
  rug(-262, -350, -150, -216, 8, m$mat); p("props/cs_office/chair_office", -304, -216, 8, 80, 13); p("props/cs_office/file_cabinet1", -80, -368, 8, 180, 14)
  p("props/cs_office/file_box", -80, -366, 71, 80, 8); p("props/cs_militia/newspaperstack01", -84, -172, 8, 15, 14)
  hang("cs_office/offpaintingb", -110, -154, 74, 180); hang("cs_office/offcertificatea", -306, -154, 92, 180)
  # Stair hall: a bench to take shoes off
  p("props/cs_militia/wood_bench", -343, -70, 8, 90, 12); small("props_junk/shoe001a", -330, -20, 12, 30); hang("de_inferno/picture2", -352, -70, 80, 0)
  # Dining hall
  rug(160, -14, 300, 74, 8); p("props/de_inferno/chairantique", 204, 60, 8, 330, 12); p("props/de_inferno/chairantique", 258, 0, 8, 150, 12)
  p("props/cs_militia/gun_cabinet", 336, 112, 8, 180, 16); hang("de_inferno/picture3", 352, -100, 80, 180); hang("cs_office/offpaintinga", 20, 156, 70, 180)
  small("props_interiors/pot01a", 230, 30, 48); small("props/cs_office/coffee_mug", 218, 46, 43)
  p("props/de_inferno/potted_plant3", 326, -118, 8, 0, 22)
  # Kitchen
  small("props/cs_militia/microwave01", 74, 370, 44, 270); small("props_c17/metalpot001a", 14, 278, 51); small("props_interiors/pot01a", 336, 312, 59)
  small("props_junk/garbage_milkcarton001a", 66, 284, 52, 40); small("props_junk/garbage_coffeemug001a", 46, 272, 47); small("props/cs_office/paper_towels", -40, 370, 44)
  for (x in c(14, 60)) p("props/cs_militia/barstool01", x, 246, 8, x, 10)
  p("props/cs_office/trash_can", -42, 336, 8, 0, 10); p("props/cs_militia/food_stack", 260, 194, 8, 0, 40); hang("cs_militia/oldphone01", -56, 290, 66, 0)
  # Laundry
  p("props/cs_militia/boxes_frontroom", -290, 338, 8, 0, 44); small("props_junk/plasticcrate01a", -230, 184, 60); p("props/cs_militia/newspaperstack01", -200, 364, 8, 0, 14)
  p("props_junk/plasticcrate01a", -160, 182, 16, 80, 12)
  # Main bedroom
  rug(150, -330, 250, -230, two, m$mat); p("props/de_inferno/furnituredrawer001a", 338, -294, two + 20, 180, 18); p("props_interiors/furniture_lamp01a", 340, -262, two + 34, 0, 9)
  p("props/cs_militia/footlocker01_closed", 236, -350, two + 12, 0, 18); p("props/cs_office/sofa_chair", 180, -178, two, 270, 26)
  hang("de_inferno/picture1", -56, -260, two + 80, 0); hang("cs_office/offpaintingd", 230, -150, two + 64, 180); small("props/cs_office/phone", 336, -290, two + 40, 90)
  # Upstairs hall
  p("props/cs_militia/wood_bench", -343, -70, two, 90, 12); p("props/de_inferno/potted_plant2", -322, 126, two, 0, 24)
  # Family room
  rug(200, 30, 340, 118, two); p("props/cs_militia/television_console01", 262, -110, two, 90, 32); p("props/cs_militia/gun_cabinet", -40, 64, two, 0, 16)
  p("props/cs_militia/newspaperstack01", 206, 138, two, 0, 14); p("props/cs_militia/caseofbeer01", 196, -126, two, 20, 9)
  hang("cs_office/offpaintinga", 40, 156, two + 66, 180); hang("cs_militia/mountedfish01", -56, 116, two + 66, 0)
  small("props_junk/garbage_coffeemug001a", 262, 78, two + 27); small("props/cs_office/water_bottle", 284, 74, two + 30)
  # Children's room
  rug(60, 250, 200, 330, two, m$mat); k$box(6, 342, 84, 382, two, two + 30, m$timber); small("props/cs_office/computer", 40, 358, two + 30, 270)
  p("props/cs_office/chair_office", 44, 322, two, 90, 13); p("props/cs_militia/footlocker01_closed", 336, 298, two + 12, 180, 18)
  hang("de_inferno/picture1", -56, 282, two + 74, 0); hang("cs_office/offpaintingd", 60, 164, two + 64, 0)
  # Store room by the terrace stairs
  p("props/cs_office/cardboard_box01", -254, 182, two, 0, 13); small("props/cs_office/cardboard_box02", -254, 182, two + 19, 40)
  # Outdoor seating
  p("props/cs_militia/couch", -328, 800, 0, 270, 34); p("props/cs_militia/wood_table", -262, 800, 0, 90, 24); p("props/cs_militia/couch", -250, 884, 0, 180, 34)
  p("props/cs_militia/wood_table", -270, 640, 0, 90, 24); for (y in c(616, 664)) { p("props/de_tides/patio_chair2", -308, y, 0, 0, 15); p("props/de_tides/patio_chair2", -230, y, 0, 180, 15) }
  p("props/cs_militia/wood_bench", -338, 520, 0, 90, 12); p("props/de_inferno/potted_plant2", -330, 700, 0, 0, 20)
  p("props/cs_militia/newspaperstack01", -84, 186, two, 0, 14)
  # Balcony over the front door
  p("props/de_tides/patio_chair2", 250, -428, two, 100, 17); p("props/de_tides/patio_chair2", 300, -426, two, 75, 17); p("props/de_inferno/claypot01", -36, -430, two, 0, 15)
}

# A carport standing on its own. size = width, depth, headroom at the front
estate_carport <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  for (x in c(-w + 5, 0, w - 5)) for (y in c(-d + 5, d - 5)) k$box(x - 5, y - 5, x + 5, y + 5, 0, h - 1, m$frame)
  for (y in c(-d + 5, d - 5)) k$box(-w, y - 3, w, y + 3, h - 1, h + 6, m$frame)
  k$slope(c(0, -d - 12), c(0, d + 12), 2 * w + 24, h + 20, h + 11, 4, m$canopy)
  k$goal("inside", 0, -d + 30, 0)
}

# The estate's entrance: two lanes, a guard post on the median, green beam with the name
estate_gate <- function(k, f) {
  m <- k$m
  for (x in c(-272, -62, 62, 272, 336)) { k$box(x - 9, -9, x + 9, 9, 0, 44, m$grey); k$box(x - 9, -9, x + 9, 9, 44, 168, m$yellow) }
  k$box(-340, -5, 345, 5, 168, 182, m$gate_green); k$box(-340, 20, 345, 26, 168, 176, m$gate_green)
  draw_letters(k, f$text, 152, 0, 184, 28, m$white)
  for (i in 1:6) { # curved canopy over the way in
    a <- pi * c(i - 1, i) / 6
    x <- -167 - 116 * cos(a)
    k$slope(c(x[1], 0), c(x[2], 0), 150, 186 + 44 * sin(a[1]), 186 + 44 * sin(a[2]), 5, m$canopy)
  }
  # Guard post on the median: yellow over grey, red window frames
  k$box(-52, 14, 52, 104, 0, 44, m$grey); k$box(-52, 14, 52, 104, 44, 134, m$yellow); k$box(-62, 2, 62, 114, 134, 142, m$white)
  for (x in c(-28, 22)) { k$box(x - 18, 11, x + 18, 14, 48, 104, m$red); k$box(x - 14, 10, x + 14, 12, 52, 100, m$window) }
  draw_letters(k, "POS SATPAM", 0, 11, 114, 13, m$black)
  k$box(284, -40, 336, 70, 0, 44, m$grey); k$box(284, -40, 336, 70, 44, 126, m$yellow); k$box(276, -50, 344, 80, 126, 134, m$white)
  k$box(292, -43, 328, -40, 48, 104, m$red); k$box(296, -44, 324, -42, 52, 100, m$window)
  # Iron gates: one leaf shut, the others standing open
  leaf <- function(x0, y0, x1, y1) { k$box(x0, y0, x1, y1, 6, 104, m$bars); k$box(x0, y0, x1, y1, 104, 108, m$black); k$box(x0, y0, x1, y1, 2, 6, m$black) }
  leaf(-263, -1, -180, 1); leaf(-72, 10, -70, 96); leaf(262, 10, 264, 100); leaf(70, -90, 72, -10)
  k$box(-340, -4, -281, 4, 0, 96, m$grey)
}

# High flats: one storey of plain base, then rows of windows. size = width, depth, height
estate_tower <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  k$mass(-w, -d, w, d, 0, 132, m$grey, m$roof)
  skin <- c(0.22, 0.46)
  if (identical(f$style, "nest")) estate_nest(k, w, d, h, skin) else k$mass(-w, -d, w, d, 132, h, m$tower, m$roof, tile = skin)
  for (x in seq(-w, w, length.out = 5)) for (s in c(-1, 1)) k$box(x - 12, min(s * d, s * (d + 10)), x + 12, max(s * d, s * (d + 10)), 132, h + 40, m$white)
  k$box(-w - 6, -d - 6, w + 6, d + 6, 124, 134, m$white)
  k$box(-w * 0.4, -d * 0.4, w * 0.4, d * 0.4, h, h + 90, m$grey)
}

# The sniper's room in the south-east corner of a tower: one door from the walkway along
# the south face (150 up), a flight of stairs, and one small window east in a thick wall
estate_nest <- function(k, w, d, h, skin) {
  m <- k$m; lid <- 368; up <- 262
  body <- function(x0, y0, x1, y1, z0, z1) k$mass(x0, y0, x1, y1, z0, z1, m$tower, m$roof, tile = skin)
  body(-w, -d, w, d, 132, 150); body(-w, -d, w, d, lid, h)
  body(-w, -d + 180, w, d, 150, lid); body(-w, -d, -w + 12, -d + 180, 150, lid)
  k$mass(-w + 12, -d + 88, 70, -d + 180, 150, lid, m$grey) # beside the stairs
  door <- c(-w + 26, -w + 80) # south wall
  body(-w + 12, -d, door[1], -d + 8, 150, lid); body(door[2], -d, w, -d + 8, 150, lid); body(door[1], -d, door[2], -d + 8, 250, lid)
  hole <- -d + 95 + c(-34, 34); sill <- up + 36; head <- up + 96 # east wall, 24 thick
  body(w - 24, -d + 8, w, hole[1], 150, lid); body(w - 24, hole[2], w, -d + 180, 150, lid)
  k$mass(w - 24, hole[1], w, hole[2], 150, sill, m$tower, m$roof, tile = skin, jump = TRUE); body(w - 24, hole[1], w, hole[2], head, lid)
  # Plain walls inside, over the outside pattern
  k$box(-w + 12, -d + 8, -w + 16, -d + 88, 150, lid, m$grey); k$box(door[2], -d + 8, w - 28, -d + 12, 150, lid, m$grey)
  k$box(70, -d + 176, w - 24, -d + 180, up, lid, m$grey); k$box(-w + 12, -d + 8, w - 24, -d + 180, lid - 4, lid, m$grey)
  k$box(w - 28, -d + 8, w - 24, hole[1], up, lid - 4, m$grey); k$box(w - 28, hole[2], w - 24, -d + 176, up, lid - 4, m$grey)
  k$box(w - 28, hole[1], w - 24, hole[2], up, sill, m$grey, jump = TRUE); k$box(w - 28, hole[1], w - 24, hole[2], head, lid - 4, m$grey)
  k$box(-w + 12, -d, 70, -d + 88, 150, 150.5, m$tunnel_floor)
  k$box(70, -d + 8, w - 24, -d + 180, 150, up, m$grey, m$tunnel_floor)
  k$steps("x", -110, 70, -d + 12, -d + 88, 150, up, 7)
  k$prop("models/props/cs_office/chair_office.mdl", 92, -d + 150, up, 200, 16)
  k$light(120, -d + 95, lid - 20, 45); k$light(-140, -d + 48, lid - 20, 60)
  k$goal("sniper window", w - 48, -d + 95, up)
}

# Steel fire escape on an east wall, hung below a window at y 0: a platform, stairs north
# and a lower landing whose street side is open, to jump from. size = depth, platform height, landing height
estate_fire_escape <- function(k, f) {
  m <- k$m; w <- f$size[[1]]; up <- f$size[[2]]; low <- f$size[[3]]
  n <- ceiling((up - low) / 16) - 1; end <- 45 + 16 * n; far <- end + 75
  k$box(0, -45, w, 45, up - 6, up, m$grate); k$box(0, end, w, far, low - 6, low, m$grate)
  for (i in seq_len(n)) { z <- up - (up - low) * i / (n + 1); k$box(0, 45 + 16 * (i - 1), 60, 45 + 16 * i, z - 4, z, m$grate) }
  rail <- function(x0, y0, x1, y1, z) for (h in c(16, 34)) k$box(x0, y0, x1, y1, z + h, z + h + 3, m$frame)
  post <- function(x, y, z) k$box(x, y, x + 3, y + 3, z, z + 34, m$frame)
  rail(0, -45, w, -42, up); rail(w - 3, -42, w, 42, up); rail(60, 42, w, 45, up)
  rail(0, far - 3, w, far, low); rail(60, end, w, end + 3, low)
  for (p in list(c(w - 3, -45), c(w - 3, 42), c(60, 42))) post(p[1], p[2], up)
  for (p in list(c(w - 3, far - 3), c(w - 3, end), c(60, end))) post(p[1], p[2], low)
  for (h in c(19, 37)) k$slope(c(61.5, 45), c(61.5, end), 3, up + h, low + h, 3, m$frame)
  for (y in c(-40, 40)) k$slope(c(0, y), c(w - 6, y), 4, up - 46, up - 6.5, 5, m$frame) # brackets
  for (y in c(end + 6, far - 6)) k$slope(c(0, y), c(w - 6, y), 4, low - 46, low - 6.5, 5, m$frame)
  k$goal("top", w / 2, 0, up); k$goal("landing", w / 2, (end + far) / 2, low)
}

# A closed building with windows. size = width, depth, height; style = shops adds shutters
estate_block <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  k$mass(-w, -d, w, d, 0, h, m[[if (is.null(f$color)) "white" else f$color]], m$roof)
  shops <- identical(f$style, "shops")
  for (z in seq(if (shops) 128 else 34, h - 70, by = 116)) for (s in c(-1, 1)) {
    n <- max(1, floor(2 * w / 140))
    for (i in seq_len(n)) { x <- -w + (i - 0.5) * 2 * w / n; k$box(x - 36, min(s * d, s * (d + 2)), x + 36, max(s * d, s * (d + 2)), z, z + 62, m$window, fit = TRUE) }
    n <- max(1, floor(2 * d / 160))
    for (i in seq_len(n)) { y <- -d + (i - 0.5) * 2 * d / n; k$box(min(s * w, s * (w + 2)), y - 36, max(s * w, s * (w + 2)), y + 36, z, z + 62, m$window, fit = TRUE) }
  }
  if (shops) {
    n <- max(1, round(2 * w / 170))
    for (i in seq_len(n)) { x <- -w + (i - 0.5) * 2 * w / n; k$box(x - 62, -d - 3, x + 62, -d, 0, 98, m$garage, fit = TRUE) }
    k$box(-w, -d - 40, w, -d, 104, 110, m$red)
  }
  if (identical(f$style, "tiled")) k$pyramid(-w - 20, -d - 20, w + 20, d + 20, h, h + min(w, d) * 0.55)
  if (identical(f$style, "terrace")) { # a flat roof people walk on
    k$box(-w, d - 6, w, d, h, h + 36, m$white)
    k$box(-w, -d, w, -d + 6, h, h + 36, m$white); k$box(-w, -d, w, -d + 6, h + 69, h + 73, m$white) # keeps hostages off the garden walls below
    for (x in c(-w, -3, w - 6)) k$box(x, -d, x + 6, -d + 6, h + 36, h + 69, m$white)
    k$box(-w * 0.5, d * 0.35, w * 0.1, d * 0.35 + 60, h, h + 68, m$grey) # above 64, so hostages go round things
    k$panel(ngon_xy(c(w * 0.45, d * 0.1), 30, 10), h, h + 68, m$tank)
    k$box(-w * 0.75, -d * 0.45, -w * 0.75 + 44, -d * 0.45 + 26, h, h + 68, m$white)
    k$goal("roof", 0, -d * 0.15, h)
  }
}

# A garden or boundary wall. height = wall height; bars = how much iron fence stands on top
estate_wall_line <- function(k, f) {
  m <- k$m; l <- f$length; h <- if (is.null(f$height)) 84 else f$height
  mat <- m[[if (is.null(f$color)) "panel" else f$color]]
  k$box(0, -5, l, 5, 0, h, mat); k$box(-1, -7, l + 1, 7, h, h + 5, m$kerb)
  n <- max(1, round(l / 170))
  for (i in 0:n) k$box(max(0, i * l / n - 8), -8, min(l, i * l / n + 8), 8, 0, h + 10, mat)
  if (!is.null(f$bars)) { k$box(0, -0.5, l, 0.5, h + 5, h + f$bars, m$bars); k$box(0, -1.5, l, 1.5, h + f$bars, h + f$bars + 3, m$black) }
}

# Slatted metal gate, as on the target house. style = open leaves the right-hand half open
estate_slat_gate <- function(k, f) {
  m <- k$m; l <- f$length
  leaf <- function(x0, y0, x1, y1) { k$box(x0, y0, x1, y1, 4, 96, m$slats); k$box(x0, y0, x1, y1, 96, 101, m$black) }
  for (x in c(-14, l)) k$box(x, -14, x + 14, 14, 0, 116, m$dark_stone, m$kerb)
  if (identical(f$style, "open")) { leaf(2, -2, l / 2 - 2, 2); leaf(l - 5, 4, l - 1, l / 2) } else leaf(2, -2, l - 2, 2)
}

# Black-and-white painted kerb
estate_kerb <- function(k, f) {
  n <- max(1, round(f$length / 56))
  for (i in seq_len(n)) k$box((i - 1) * f$length / n, -5, i * f$length / n, 5, 0, 6, if (i %% 2) k$m$kerb_black else k$m$white)
}

# A row of full-height palms with ferns growing on them. size = spacing, height
estate_palms <- function(k, f) {
  n <- max(1, round(f$length / f$size[[1]]))
  for (i in 0:n) {
    x <- i * f$length / n + runif(1, -20, 20); y <- runif(1, -8, 8); h <- f$size[[2]] + runif(1, -26, 26)
    k$prop("models/props/de_dust/palm_tree_trunk.mdl", x, y, h, sample(0:359, 1), 20)
    k$prop("models/props/de_dust/palm_tree_head_skybox.mdl", x, y, h + 8, sample(0:359, 1), 20, solid = 0)
    for (a in 0:2 * 120 + sample(0:119, 1)) {
      k$prop("models/props/de_dust/palm_tree_head_skybox.mdl", x + 30 * cos(a * pi / 180), y + 30 * sin(a * pi / 180), h - 4, a, 20, solid = 0)
    }
    if (i %% 2 == 0) k$prop("models/props/cs_militia/fern01.mdl", x, y, 26, sample(0:359, 1), 20, solid = 0, fade = 3200)
  }
}

# Steel walkway in the air. size = width, height of its floor; doors = c(from, to) gaps in the south rail
estate_catwalk <- function(k, f) {
  m <- k$m; l <- f$length; w <- f$size[[1]] / 2; z <- f$size[[2]]
  k$box(0, -w, l, w, z - 8, z, m$grate, m$grate)
  for (s in c(-1, 1)) {
    if (identical(f$style, "ledge") && s == 1) next # that side is against a wall
    y <- sort(c(s * w, s * (w - 4)))
    k$box(0, y[1], l, y[2], z + 32, z + 37, m$yellow); k$box(0, y[1], l, y[2], z + 14, z + 18, m$yellow)
    for (x in seq(0, l - 4, length.out = max(2, round(l / 90)))) k$box(x, y[1], x + 4, y[2], z, z + 32, m$yellow)
  }
  k$goal("middle", l / 2, 0, z)
}

# Outdoor stairs rising away from the front. size = width, length, height
estate_steps <- function(k, f) {
  w <- f$size[[1]] / 2; h <- f$size[[3]]; n <- ceiling(h / 15) - 1; m <- k$m
  for (i in seq_len(n)) k$box(-w, (i - 1) * f$size[[2]] / n, w, i * f$size[[2]] / n, 0, h * i / (n + 1), m$kerb, m$tread)
  for (x in c(-w - 6, w)) k$slope(c(x + 3, 0), c(x + 3, f$size[[2]]), 6, 40, h + 36, 12, m$grey)
}

# The pool deck between the mall and the tower. size = width, depth, height
estate_podium <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  k$mass(-w, -d, w, d, 0, h, m$grey, m$house_floor)
  k$box(-w + 60, -d + 110, w - 120, d - 60, h, h + 12, m$white); k$box(-w + 72, -d + 122, w - 132, d - 72, h + 12, h + 13, m$pool)
  k$box(-w, d - 6, w, d, h, h + 40, m$white); k$box(-w, -d, -w + 6, d - 6, h, h + 40, m$white)
  k$box(w - 100, -d + 100, w - 60, -d + 180, h, h + 44, m$dark_stone, m$soil)
  k$prop("models/props/de_inferno/largebush05.mdl", w - 80, -d + 140, h + 44, 0, 40, solid = 0)
  k$prop("models/props/de_tides/patio_table2.mdl", -w + 60, -d + 60, h, 0, 44)
  k$goal("middle", 0, -d + 60, h)
}

# The service building over the tunnel stairs: steel doors, 48 wide. size = width, depth, ceiling
estate_shed <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  side_check(f$doors, 1)
  hole <- function(side) lapply(Filter(function(o) o[[1]] == side, f$doors), function(o) list(o[[2]], 48, 0, 108))
  mat <- m[[if (is.null(f$color)) "grey" else f$color]]
  estate_wall(k, "x", -d + 4, -w, w, 0, h, mat, hole("s")); estate_wall(k, "x", d - 4, -w, w, 0, h, mat, hole("n"))
  estate_wall(k, "y", -w + 4, -d + 8, d - 8, 0, h, mat, hole("w")); estate_wall(k, "y", w - 4, -d + 8, d - 8, 0, h, mat, hole("e"))
  k$box(-w - 14, -d - 14, w + 14, d + 14, h, h + 10, m$roof)
  k$box(-20, -8, 20, 8, h - 3, h, m$glow); k$light(0, 0, h - 16, 110)
  for (o in f$doors) { # a steel door in each doorway, hinged on one side; the wall is filled in beside it
    a <- o[[2]] - 23.5
    switch(o[[1]], s = k$door(a, -d + 4, 0, 0, 5), n = k$door(a, d - 4, 0, 0, 5), w = k$door(-w + 4, a, 0, 90, 5), e = k$door(w - 4, a, 0, 90, 5))
  }
  if (!is.null(f$text)) { k$box(-w + 20, -d - 2, -w + 40 + text_units(f$text) * 18 / 7, -d, 104, 126, m$yellow); draw_letters(k, f$text, -w + 30 + text_units(f$text) * 9 / 7, -d - 2, 107, 18, m$black) }
}

# Concrete columns, painted yellow and black at the foot. size = spacing x, spacing y, columns, rows, height, depth of the floor
estate_columns <- function(k, f) {
  s <- unlist(f$size); m <- k$m
  for (i in seq_len(s[3])) for (j in seq_len(s[4])) {
    x <- (i - (s[3] + 1) / 2) * s[1]; y <- (j - (s[4] + 1) / 2) * s[2]
    k$box(x - 14, y - 14, x + 14, y + 14, -s[6] + 44, -s[6] + s[5], m$grey); k$box(x - 15, y - 15, x + 15, y + 15, -s[6], -s[6] + 44, m$yellow)
  }
}

# Boxes and pipes for the plant room. size = depth of the floor
estate_plant <- function(k, f) {
  m <- k$m; z <- -f$size[[1]]
  k$box(-60, -30, 60, 30, z, z + 56, m$gate_green); k$box(-50, -20, 50, 20, z + 56, z + 70, m$grey)
  for (x in c(-30, 30)) k$box(x - 5, -5, x + 5, 5, z + 70, z + 118, m$tank)
}
