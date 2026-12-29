AgriSense - A Smart Farm Data Platform

Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - Statistics with R Programming
Slot    : A

============================================================
TASK 5 - Create a Multi-Dimensional Farm Observation
         Array Model
============================================================

5.1 OBJECTIVE
To keep the monthly readings of all fields in one 3D array and find totals and
averages from it. The values are sample values.

5.2 ARRAY STRUCTURE
- Field   : FD01 to FD06 (6)
- Measure : rainfall_mm, temp_c, moisture_pct (3)
- Month   : Jun, Jul, Aug, Sep (4)
Total values = 6 x 3 x 4 = 72
Access format: obs[field, measure, month]

5.3 R CODE

field_ids <- sprintf("FD%02d", 1:6)
measures  <- c("rainfall_mm", "temp_c", "moisture_pct")
months    <- c("Jun", "Jul", "Aug", "Sep")

obs <- array(NA_real_, dim = c(6, 3, 4),
             dimnames = list(Field = field_ids, Measure = measures,
                             Month = months))

# Rows are fields, columns are months
obs[, "rainfall_mm", ] <- matrix(c(
  110,150,190,170,  100,145,180,165,  120,160,195,175,
   70,100,130,110,   85,115,150,130,  115,155,195,175), 6, byrow = TRUE)
obs[, "temp_c", ] <- matrix(c(
  32,31,30,30,  32,31,30,30,  31,30,29,29,
  33,32,31,31,  32,31,30,30,  31,30,29,29), 6, byrow = TRUE)
obs[, "moisture_pct", ] <- matrix(c(
  34,38,42,40,  32,36,40,39,  36,40,44,42,
  18,22,NA,23,  27,30,34,32,  35,39,43,41), 6, byrow = TRUE)

season_rain <- apply(obs[, "rainfall_mm", ], 1, sum)
field_means <- apply(obs[, c("temp_c","moisture_pct"), ], c(1, 2), mean,
                     na.rm = TRUE)
month_means <- apply(obs, c(3, 2), mean, na.rm = TRUE)
missing_obs <- which(is.na(obs), arr.ind = TRUE)
by_month    <- aperm(obs, c(3, 2, 1))     # Month x Measure x Field

stopifnot(all(season_rain == c(620,590,650,410,480,640)))

print(season_rain); print(field_means); print(month_means); print(missing_obs)

5.4 OUTPUT
Field summary
Field | Season rain (mm) | Mean temp (C) | Mean moisture (%)
FD01  | 620              | 30.75         | 38.50
FD02  | 590              | 30.75         | 36.75
FD03  | 650              | 29.75         | 40.50
FD04  | 410              | 31.75         | 21.00
FD05  | 480              | 30.75         | 30.75
FD06  | 640              | 29.75         | 39.50

Monthly means
Month | Rainfall (mm) | Temp (C) | Moisture (%)
Jun   | 100.00        | 31.83    | 30.33
Jul   | 137.50        | 30.83    | 34.17
Aug   | 173.33        | 29.83    | 40.60
Sep   | 154.17        | 29.83    | 36.17

Missing observation: FD04, moisture_pct, Aug

5.5 INTERPRETATION
- FD03 got the highest rainfall (650 mm) and FD04 the lowest (410 mm).
- The August moisture value of FD04 is missing. It is kept as NA, not zero,
  because zero would wrongly reduce the average.

============================================================
TASK 6 - Build an Integrated Farm Record, Factor and
         Data-Frame Layer
============================================================

6.1 OBJECTIVE
To join field details and array results into one data frame, using factors for
categories and lists for farm records.

6.2 STRUCTURES USED
- Data frame     : one row per field
- Factor         : soil type, crop, data quality
- Ordered factor : moisture class (Low < Medium < High)
- List           : one record per farm

Moisture up to 25% is Low, above 25% to 35% is Medium and above 35% is High.
These limits are assumed, not a standard.

6.3 R CODE (run after the Task 5 code)

fields <- data.frame(
  field_id  = field_ids,
  farm_name = rep(c("Green Acres","River View","Sunrise"), each = 2),
  area_ha   = c(1.2, 0.8, 2.0, 1.5, 1.0, 1.8),
  soil_type = factor(c("Clay","Loam","Clay","Sandy","Loam","Clay")),
  crop      = factor(c("Rice","Rice","Rice","Groundnut","Maize","Rice")),
  yield_t   = c(5.4, 3.4, 9.2, 2.6, 4.1, 8.1))

weather <- data.frame(
  field_id     = field_ids,
  rainfall_mm  = as.vector(season_rain),
  temp_c       = round(as.vector(field_means[, "temp_c"]), 2),
  moisture_pct = round(as.vector(field_means[, "moisture_pct"]), 2),
  missing_n    = as.vector(apply(is.na(obs), 1, sum)))

farm_df <- merge(fields, weather, by = "field_id")
farm_df$yield_t_ha <- round(farm_df$yield_t / farm_df$area_ha, 2)
farm_df$moisture_class <- cut(farm_df$moisture_pct, breaks = c(0, 25, 35, 100),
  labels = c("Low","Medium","High"), ordered_result = TRUE)
farm_df$quality <- factor(ifelse(farm_df$missing_n == 0,
                                 "Complete", "Incomplete"))

farm_records <- lapply(split(farm_df, farm_df$farm_name), function(d)
  list(farm = d$farm_name[1], total_area_ha = sum(d$area_ha),
       total_yield_t = sum(d$yield_t), fields = d))

farm_summary <- do.call(rbind, lapply(farm_records, function(r)
  data.frame(farm = r$farm, fields = nrow(r$fields),
             area_ha = r$total_area_ha, yield_t = r$total_yield_t,
             yield_t_ha = round(r$total_yield_t / r$total_area_ha, 2))))

class_count <- table(farm_df$moisture_class)
stopifnot(nrow(farm_df) == 6, !anyNA(farm_df$yield_t_ha))

print(farm_df); print(farm_summary); print(class_count)

6.4 OUTPUT
Integrated data
Field | Farm        | Crop      | Yield (t/ha) | Moisture | Quality
FD01  | Green Acres | Rice      | 4.50         | High     | Complete
FD02  | Green Acres | Rice      | 4.25         | High     | Complete
FD03  | River View  | Rice      | 4.60         | High     | Complete
FD04  | River View  | Groundnut | 1.73         | Low      | Incomplete
FD05  | Sunrise     | Maize     | 4.10         | Medium   | Complete
FD06  | Sunrise     | Rice      | 4.50         | High     | Complete

Farm summary
Farm        | Fields | Area (ha) | Yield (t) | Yield (t/ha)
Green Acres | 2      | 2.0       | 8.8       | 4.40
River View  | 2      | 3.5       | 11.8      | 3.37
Sunrise     | 2      | 2.8       | 12.2      | 4.36

Moisture classes: Low 1, Medium 1, High 4

6.5 INTERPRETATION
- Green Acres has the highest yield per hectare (4.40 t/ha) and Sunrise is
  close (4.36 t/ha). The farms grow different crops, so this does not show
  which farm is better.
- FD04 has Low moisture and one missing reading, so it should be checked again.
