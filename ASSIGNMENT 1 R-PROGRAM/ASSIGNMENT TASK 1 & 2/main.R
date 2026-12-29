# Run from the repository root:  Rscript main.R
source("R/task1_blueprint.R")
source("R/task2_core_data.R")
source("R/tests.R")

cat("== TASK 1: Enquiry ==\n");   print(enquiry[, c("id", "user", "entities")], row.names = FALSE)
cat("\n== TASK 1: Blueprint ==\n"); print(blueprint, row.names = FALSE)

core <- new_agri_core(farms, fields, crops, moisture)
cat("\n== TASK 2: Core object ==\n"); print(core)
cat("\n== Structure of fields ==\n"); str(core$fields, vec.len = 2)
cat("\n== Soil moisture matrix ==\n"); print(core$moisture)

report <- field_report(core)
cat("\n== Field report ==\n"); print(report, row.names = FALSE)

cat("\n== Area (ha) by district and crop ==\n")
area <- xtabs(area_ha ~ district + crop, data = report); print(area)

stats <- data.frame(
  field_id = rownames(core$moisture),
  mean = rowMeans(core$moisture),
  sd = round(apply(core$moisture, 1, sd), 2),
  weekly_change = apply(core$moisture, 1, function(x) round(mean(diff(x)), 2)),
  row.names = NULL
)
cat("\n== Moisture statistics ==\n"); print(stats, row.names = FALSE)

cat("\n== Tests ==\n"); print(run_tests(), row.names = FALSE)

dir.create("data", showWarnings = FALSE); dir.create("output", showWarnings = FALSE)
for (n in c("farms", "fields", "crops")) write.csv(core[[n]], file.path("data", paste0(n, ".csv")), row.names = FALSE)
write.csv(core$moisture, "data/moisture.csv")
write.csv(report, "output/field_report.csv", row.names = FALSE)

png("output/moisture_trend.png", width = 1000, height = 600, res = 120)
matplot(t(core$moisture), type = "b", pch = 1:6, lty = 1, col = 1:6, xaxt = "n",
        xlab = "Week", ylab = "Soil moisture (%)", main = "Weekly soil moisture by field")
axis(1, at = 1:ncol(core$moisture), labels = colnames(core$moisture))
legend("topright", legend = rownames(core$moisture), col = 1:6, pch = 1:6, lty = 1, cex = 0.7, ncol = 2)
invisible(dev.off())

png("output/area_by_crop.png", width = 900, height = 550, res = 120)
barplot(tapply(report$area_ha, report$crop, sum), col = "darkseagreen",
        ylab = "Area (ha)", main = "Cultivated area by crop")
invisible(dev.off())
