AgriSense - A Smart Farm Data Platform

Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - Statistics with R Programming
Slot    : A

============================================================
TASK 3 - Create a Measurement-Safe Data Preparation Module
============================================================

3.1 OBJECTIVE
Raw farm records may use different units and contain typing errors. This module
converts values to standard units and separates invalid records with a reason,
so that no record is silently changed or lost.

3.2 MEASUREMENT RULES
- Area is in hectares: 1 acre = 0.404686 ha.
- Yield is in tonnes: 1 quintal = 0.1 t and 1 kg = 0.001 t.
- Crop names are written in one consistent form.
- Missing or non-numeric values are not replaced with zero.
- Unknown fields or units, negative yields and duplicates are rejected.

3.3 R CODE

farms <- data.frame(
  farm_id   = c("F001","F002","F003"),
  farm_name = c("Green Acres","River View","Sunrise"),
  district  = factor(c("District A","District B","District A")),
  stringsAsFactors = FALSE)

fields <- data.frame(
  field_id  = c("FD01","FD02","FD03","FD04","FD05","FD06"),
  farm_id   = c("F001","F001","F002","F002","F003","F003"),
  area_ha   = c(1.2, 0.8, 2.0, 1.5, 1.0, 1.8),
  soil_type = factor(c("Clay","Loam","Clay","Sandy","Loam","Clay"),
                     levels = c("Clay","Loam","Sandy")),
  soil_ph   = c(6.8, 6.5, 7.1, 5.9, 6.6, 7.0),
  stringsAsFactors = FALSE)

# Raw input records
raw <- data.frame(
  record    = 1:11,
  field_id  = c("FD01","FD02","FD03","FD04","FD05","FD06",
                "FD01","FD02","FD03","FD09","FD01"),
  crop      = c("Rice"," rice","RICE","Groundnut","maize","Rice",
                "Maize","Rice","Groundnut","Rice","Rice"),
  area      = c("1.2","0.8","4.942","1.5","1.0","1.8",
                "abc","0.8","2.0","1.0","1.2"),
  area_unit = c("ha","ha","acre","ha","ha","ha","ha","ha","ha","ha","ha"),
  yield     = c("54","3.4","9.2","2600","4.1","81","3.0","","-2","2.0","54"),
  yield_unit= c("quintal","t","t","kg","t","quintal","t","t","t","t","quintal"),
  stringsAsFactors = FALSE)

area_factor  <- c(ha = 1, acre = 0.404686)
yield_factor <- c(t = 1, quintal = 0.1, kg = 0.001)

to_number <- function(x) suppressWarnings(as.numeric(trimws(x)))
convert   <- function(value, unit, factors)
  to_number(value) * unname(factors[tolower(trimws(unit))])

prepare_data <- function(raw, valid_fields) {
  d <- raw
  d$crop    <- tools::toTitleCase(tolower(trimws(d$crop)))
  d$area_ha <- round(convert(d$area,  d$area_unit,  area_factor),  2)
  d$yield_t <- round(convert(d$yield, d$yield_unit, yield_factor), 2)

  d$issue <- ""
  flag <- function(bad, text) d$issue[bad & d$issue == ""] <<- text
  flag(!d$field_id %in% valid_fields,   "Unknown field")
  flag(is.na(d$area_ha),                "Area not numeric or unknown unit")
  flag(is.na(d$yield_t),                "Yield missing or unknown unit")
  flag(d$area_ha <= 0,                  "Area not positive")
  flag(d$yield_t < 0,                   "Negative yield")
  flag(duplicated(raw[, -1]),           "Duplicate record")

  list(clean    = d[d$issue == "", c("field_id","crop","area_ha","yield_t")],
       rejected = d[d$issue != "", c("record","field_id","issue")])
}

result <- prepare_data(raw, fields$field_id)
stopifnot(nrow(result$clean) + nrow(result$rejected) == nrow(raw))
print(result)

3.4 OUTPUT
Accepted records
Field | Crop      | Area (ha) | Yield (t)
FD01  | Rice      | 1.2       | 5.4
FD02  | Rice      | 0.8       | 3.4
FD03  | Rice      | 2.0       | 9.2
FD04  | Groundnut | 1.5       | 2.6
FD05  | Maize     | 1.0       | 4.1
FD06  | Rice      | 1.8       | 8.1

Rejected records
Record | Field | Issue
7      | FD01  | Area not numeric or unknown unit
8      | FD02  | Yield missing or unknown unit
9      | FD03  | Negative yield
10     | FD09  | Unknown field
11     | FD01  | Duplicate record

3.5 INTERPRETATION
Out of 11 records, 6 were accepted and 5 were rejected. The accepted values are
in the same units, so they can be compared.

============================================================
TASK 4 - Construct a Farm-by-Crop Matrix Processing Engine
============================================================

4.1 OBJECTIVE
To arrange the cleaned data into matrices with farms as rows and crops as
columns, and calculate area, production, yield, totals and shares.

4.2 R CODE (run after the Task 3 code)

data4 <- merge(result$clean, fields[, c("field_id","farm_id")], by = "field_id")
data4 <- merge(data4, farms[, c("farm_id","farm_name")], by = "farm_id")

make_matrix <- function(value)
  tapply(data4[[value]], list(Farm = data4$farm_name, Crop = data4$crop), sum)

area_m  <- make_matrix("area_ha")
prod_m  <- make_matrix("yield_t")
yield_m <- prod_m / area_m          # NA means the crop was not grown

farm_total <- rowSums(prod_m, na.rm = TRUE)
crop_total <- colSums(prod_m, na.rm = TRUE)
crop_yield <- crop_total / colSums(area_m, na.rm = TRUE)
share_m    <- sweep(prod_m, 1, farm_total, "/") * 100
best_farm  <- apply(yield_m, 2, function(x) names(which.max(x)))

# Reconciliation: totals must match the cleaned data
stopifnot(isTRUE(all.equal(sum(prod_m, na.rm = TRUE), sum(data4$yield_t))),
          isTRUE(all.equal(sum(area_m, na.rm = TRUE), sum(data4$area_ha))))

print(area_m); print(prod_m); print(round(yield_m, 2))
print(round(share_m, 2)); print(farm_total)
print(data.frame(crop_total, crop_yield = round(crop_yield, 2), best_farm))

4.3 OUTPUT
Area (ha)
Farm        | Groundnut | Maize | Rice
Green Acres | NA        | NA    | 2.00
River View  | 1.50      | NA    | 2.00
Sunrise     | NA        | 1.00  | 1.80

Production (t)
Farm        | Groundnut | Maize | Rice
Green Acres | NA        | NA    | 8.80
River View  | 2.60      | NA    | 9.20
Sunrise     | NA        | 4.10  | 8.10

Yield (t/ha)
Farm        | Groundnut | Maize | Rice
Green Acres | NA        | NA    | 4.40
River View  | 1.73      | NA    | 4.60
Sunrise     | NA        | 4.10  | 4.50

Share of farm production (%)
Farm        | Groundnut | Maize | Rice
Green Acres | NA        | NA    | 100.00
River View  | 22.03     | NA    | 77.97
Sunrise     | NA        | 33.61 | 66.39

Farm totals (t): Green Acres 8.80, River View 11.80, Sunrise 12.20

Crop summary
Crop      | Total (t) | Yield (t/ha) | Best farm
Groundnut | 2.60      | 1.73         | River View
Maize     | 4.10      | 4.10         | Sunrise
Rice      | 26.10     | 4.50         | River View

4.4 INTERPRETATION
- Sunrise has the highest total production (12.20 t).
- Rice has the highest total production (26.10 t), with a yield of 4.50 t/ha.
- River View has the highest rice yield (4.60 t/ha).
- Groundnut and maize were grown by only one farm each, so they cannot be
  compared across farms.
- NA means the farm did not grow that crop. It does not mean zero yield.
