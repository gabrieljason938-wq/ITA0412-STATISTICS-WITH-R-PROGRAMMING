# TASK 2: Farm and Field Core-Data Representation
# Base R only. All data is synthetic.

SOIL_TYPES   <- c("Alluvial", "Black", "Red", "Laterite")
IRRIGATION   <- c("Drip", "Sprinkler", "Canal", "Rainfed")
STAGES       <- c("Sowing", "Vegetative", "Flowering", "Maturity")
CROP_NAMES   <- c("Rice", "Sugarcane", "Cotton", "Groundnut")

crops <- data.frame(
  crop         = factor(CROP_NAMES, levels = CROP_NAMES),
  min_moisture = c(35, 30, 22, 18),   # percent, illustrative thresholds
  ph_low       = c(5.5, 6.0, 6.0, 6.0),
  ph_high      = c(7.0, 7.5, 8.0, 7.5)
)

farms <- data.frame(
  farm_id       = c("FM01", "FM02", "FM03"),
  farm_name     = c("Green Valley", "River Bend", "Sunrise Acres"),
  district      = c("Thanjavur", "Erode", "Salem"),
  total_area_ha = c(6.0, 5.5, 4.0),
  stringsAsFactors = FALSE
)

fields <- data.frame(
  field_id    = sprintf("FD%02d", 1:6),
  farm_id     = c("FM01", "FM01", "FM02", "FM02", "FM03", "FM03"),
  area_ha     = c(2.5, 3.0, 2.0, 3.2, 1.8, 2.0),
  soil_type   = factor(c("Alluvial", "Alluvial", "Red", "Black", "Red", "Laterite"),
                       levels = SOIL_TYPES),
  irrigation  = factor(c("Canal", "Canal", "Drip", "Drip", "Sprinkler", "Rainfed"),
                       levels = IRRIGATION),
  crop        = factor(c("Rice", "Rice", "Sugarcane", "Cotton", "Groundnut", "Groundnut"),
                       levels = CROP_NAMES),
  stage       = factor(c("Vegetative", "Flowering", "Vegetative", "Flowering",
                         "Sowing", "Maturity"), levels = STAGES, ordered = TRUE),
  sowing_date = as.Date(c("2026-10-05", "2026-09-10", "2026-08-20",
                          "2026-09-01", "2026-12-10", "2026-09-15")),
  soil_ph     = c(6.4, 6.8, 7.1, 7.8, 6.2, 5.6),
  stringsAsFactors = FALSE
)

# Weekly soil moisture (%): rows = fields, columns = weeks
moisture <- matrix(
  c(42, 40, 38, 36,
    39, 37, 34, 32,
    33, 32, 31, 31,
    27, 25, 23, 21,
    24, 22, 21, 20,
    19, 18, 16, 15),
  nrow = 6, byrow = TRUE,
  dimnames = list(field = fields$field_id, week = paste0("W", 1:4))
)

# ---- Validation -------------------------------------------------------
validate_core <- function(farms, fields, moisture, as_of = as.Date("2026-12-29")) {
  errors <- character()
  check <- function(ok, msg) if (!isTRUE(ok)) errors <<- c(errors, msg)

  check(!anyNA(farms),  "Missing value in farms")
  check(!anyNA(fields), "Missing value in fields (or unknown category)")
  check(!anyDuplicated(farms$farm_id),   "Duplicate farm_id")
  check(!anyDuplicated(fields$field_id), "Duplicate field_id")
  check(all(fields$farm_id %in% farms$farm_id), "Field refers to unknown farm_id")
  check(all(farms$total_area_ha > 0), "Farm area must be positive")
  check(all(fields$area_ha > 0),      "Field area must be positive")
  check(all(fields$soil_ph >= 3.5 & fields$soil_ph <= 9.5), "Soil pH out of range")
  check(all(fields$sowing_date <= as_of), "Sowing date is in the future")
  check(identical(rownames(moisture), fields$field_id), "Moisture rows do not match fields")
  check(all(moisture >= 0 & moisture <= 100), "Moisture must be 0-100")

  used  <- tapply(fields$area_ha, fields$farm_id, sum)
  limit <- farms$total_area_ha[match(names(used), farms$farm_id)]
  check(all(used <= limit + 1e-8), "Field areas exceed farm area")
  errors
}

# ---- Integrated object (S3 class) -------------------------------------
new_agri_core <- function(farms, fields, crops, moisture) {
  errors <- validate_core(farms, fields, moisture)
  if (length(errors)) stop(paste(errors, collapse = "; "), call. = FALSE)
  structure(list(farms = farms, fields = fields, crops = crops, moisture = moisture),
            class = "agri_core")
}

print.agri_core <- function(x, ...) {
  cat("Smart Agriculture core data\n")
  cat(" Farms:", nrow(x$farms), "| Fields:", nrow(x$fields),
      "| Weeks:", ncol(x$moisture), "\n")
  cat(" Cultivated area (ha):", sum(x$fields$area_ha), "\n")
  invisible(x)
}

# ---- Queries -----------------------------------------------------------
field_report <- function(core) {
  r <- merge(core$fields, core$farms[, c("farm_id", "farm_name", "district")], by = "farm_id")
  r <- merge(r, core$crops, by = "crop")
  r <- r[order(r$field_id), ]
  r$latest_moisture <- unname(core$moisture[r$field_id, ncol(core$moisture)])
  r$needs_water <- r$latest_moisture < r$min_moisture
  r$ph_ok <- r$soil_ph >= r$ph_low & r$soil_ph <= r$ph_high
  rownames(r) <- NULL
  r[, c("field_id", "farm_name", "district", "crop", "stage", "area_ha",
        "latest_moisture", "min_moisture", "needs_water", "soil_ph", "ph_ok")]
}

# Add a field safely: the whole object is re-validated before it is returned
add_field <- function(core, new_field, readings) {
  fields <- rbind(core$fields, new_field)
  m <- rbind(core$moisture, readings)
  rownames(m)[nrow(m)] <- new_field$field_id
  names(dimnames(m)) <- names(dimnames(core$moisture))
  new_agri_core(core$farms, fields, core$crops, m)
}

# Nested list view: farm -> fields
farm_hierarchy <- function(core) {
  parts <- split(core$fields, core$fields$farm_id)
  Map(function(id, f) list(farm = core$farms[core$farms$farm_id == id, ], fields = f),
      names(parts), parts)
}
