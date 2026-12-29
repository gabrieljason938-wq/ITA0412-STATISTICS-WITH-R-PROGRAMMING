# Test cases: run after task2_core_data.R
run_tests <- function() {
  bad <- function(fl = fields, m = moisture) length(validate_core(farms, fl, m)) > 0
  d <- fields; d$field_id[2] <- "FD01"
  o <- fields; o$farm_id[1] <- "FM99"
  p <- fields; p$soil_ph[1] <- 12
  a <- fields; a$area_ha[1] <- 10
  s <- fields; s$sowing_date[1] <- as.Date("2027-05-01")
  c_ <- fields; c_$crop <- factor(c("Wheat", as.character(c_$crop[-1])), levels = CROP_NAMES)
  m <- moisture; m[1, 1] <- 140

  results <- c(
    "T1 Valid data is accepted"       = length(validate_core(farms, fields, moisture)) == 0,
    "T2 Duplicate field_id rejected"  = bad(d),
    "T3 Unknown farm_id rejected"     = bad(o),
    "T4 Impossible soil pH rejected"  = bad(p),
    "T5 Excess field area rejected"   = bad(a),
    "T6 Future sowing date rejected"  = bad(s),
    "T7 Unknown crop rejected"        = bad(c_),
    "T8 Moisture above 100 rejected"  = bad(m = m)
  )
  data.frame(test = names(results), result = ifelse(results, "PASS", "FAIL"), row.names = NULL)
}
