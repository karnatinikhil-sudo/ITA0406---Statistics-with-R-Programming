AgriSense - A Smart Farm Data Platform

Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - Statistics with R Programming

============================================================
TASK 1 - Formulate the Platform Enquiry and Create the
         Data Architecture Blueprint
============================================================

1.1 PROBLEM STATEMENT
Farm information such as field size, soil condition, sowing dates, rainfall
and yield is often kept in separate notebooks or files. This makes it hard to
compare fields, find reasons for low yield or plan the next season. AgriSense
brings these records into one platform and analyses them using R.

1.2 STAKEHOLDERS
- Farmer: know which fields and crops perform well.
- Agriculture officer: compare yield and soil health across districts.
- Data analyst: get clean, linked data for analysis.

1.3 PLATFORM ENQUIRY
Main enquiry: How do field, soil, crop and weather factors relate to crop
yield, and how can this support better farm decisions?

Sub-question                          | Data needed      | R method
Highest yield per hectare by field?   | Area, yield      | Ranking
How does yield differ between crops?  | Crop, yield      | aggregate(), boxplot
Is rainfall associated with yield?    | Rainfall, yield  | cor(), lm()
Does soil type affect yield?          | Soil type, yield | ANOVA
Which fields need soil correction?    | Soil pH          | Filtering

1.4 SCOPE AND ASSUMPTIONS
- The platform covers farm, field, soil, crop season and weather records.
- One farm has many fields, and one field has many crop seasons.
- Area is in hectares, yield in tonnes and rainfall in millimetres.
- All sample values are illustrative, not real survey data.

1.5 DATA SOURCES
Source           | Data collected                | Frequency
Farmer records   | Crop, sowing date, harvest    | Each season
Field survey     | Field area, location          | Once, then on change
Soil test report | pH, soil type, nutrients      | Yearly
Weather station  | Rainfall, temperature         | Daily

1.6 DATA ARCHITECTURE BLUEPRINT
1. Data Sources       : farmer records, surveys, soil reports, weather data
2. Ingestion Layer    : import CSV/Excel using read.csv() or readxl
3. Storage Layer      : raw data kept unchanged, clean tables linked by IDs
4. Processing Layer   : cleaning, type conversion, validation, merging
5. Analytics Layer    : statistics, correlation, ANOVA, regression
6. Presentation Layer : tables, ggplot2 charts, reports or Shiny dashboard

1.7 DATA QUALITY AND GOVERNANCE
- Completeness: ID, area, crop and sowing date must not be missing.
- Validity: area is positive, pH is 0 to 14, rainfall and yield not negative.
- Consistency: each field has a known farm, each season a known field.
- Privacy: farmer details are shared only with authorised users, with backups.

============================================================
TASK 2 - Design a Robust Farm and Field Core-Data
         Representation
============================================================

2.1 DESIGN PRINCIPLES
- Each entity has its own table with a unique ID.
- Each fact is stored once to avoid repetition.
- Character is used for IDs, factor for categories, Date for dates and
  numeric for measurements.

2.2 ENTITY RELATIONSHIP
FARM (1) ---< FIELD (many)
FIELD (1) ---< CROP SEASON (many)

2.3 DATA DICTIONARY
Table   | Attribute   | Type      | Description / rule
farms   | farm_id     | character | Primary key, unique
farms   | farm_name   | character | Name of farm
farms   | district    | factor    | District
fields  | field_id    | character | Primary key, unique
fields  | farm_id     | character | Foreign key to farms
fields  | area_ha     | numeric   | Greater than 0
fields  | soil_type   | factor    | Clay, Loam, Sandy
fields  | soil_ph     | numeric   | 0 to 14
seasons | season_id   | character | Primary key, unique
seasons | field_id    | character | Foreign key to fields
seasons | crop        | factor    | Crop grown
seasons | sowing_date | Date      | YYYY-MM-DD
seasons | rainfall_mm | numeric   | 0 or more
seasons | yield_t     | numeric   | Total yield, 0 or more

This prototype stores one soil reading per field and total rainfall per
season. A full system would keep soil tests and daily weather separately.

2.4 R IMPLEMENTATION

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

seasons <- data.frame(
  season_id   = sprintf("S%02d", 1:6),
  field_id    = fields$field_id,
  crop        = factor(c("Rice","Rice","Rice","Groundnut","Maize","Rice")),
  sowing_date = as.Date(c("2026-06-10","2026-06-12","2026-06-15",
                          "2026-06-18","2026-06-20","2026-06-22")),
  rainfall_mm = c(620, 590, 650, 410, 480, 640),
  yield_t     = c(5.4, 3.4, 9.2, 2.6, 4.1, 8.1),
  stringsAsFactors = FALSE)

validate_data <- function(farms, fields, seasons) {
  stopifnot(
    "Duplicate farm_id"   = !anyDuplicated(farms$farm_id),
    "Duplicate field_id"  = !anyDuplicated(fields$field_id),
    "Duplicate season_id" = !anyDuplicated(seasons$season_id),
    "Unknown farm_id"     = all(fields$farm_id %in% farms$farm_id),
    "Unknown field_id"    = all(seasons$field_id %in% fields$field_id),
    "Area must be > 0"    = all(fields$area_ha > 0),
    "pH out of range"     = all(fields$soil_ph >= 0 & fields$soil_ph <= 14),
    "Negative rainfall"   = all(seasons$rainfall_mm >= 0),
    "Negative yield"      = all(seasons$yield_t >= 0))
  cat("All validation checks passed\n")
}
validate_data(farms, fields, seasons)

core <- merge(merge(seasons, fields, by = "field_id"), farms, by = "farm_id")
core$yield_t_ha <- round(core$yield_t / core$area_ha, 2)

print(core[, c("farm_name","field_id","crop","area_ha","yield_t_ha")],
      row.names = FALSE)

cat("\nSummary of yield (t/ha):\n")
print(summary(core$yield_t_ha))

cat("\nMean yield by crop (t/ha):\n")
print(aggregate(yield_t_ha ~ crop, data = core, FUN = mean), row.names = FALSE)

cat("\nCorrelation of rainfall and yield per hectare:",
    round(cor(core$rainfall_mm, core$yield_t_ha), 3), "\n")

2.5 OUTPUT

All validation checks passed
   farm_name field_id      crop area_ha yield_t_ha
 Green Acres     FD01      Rice     1.2       4.50
 Green Acres     FD02      Rice     0.8       4.25
  River View     FD03      Rice     2.0       4.60
  River View     FD04 Groundnut     1.5       1.73
     Sunrise     FD05     Maize     1.0       4.10
     Sunrise     FD06      Rice     1.8       4.50

Summary of yield (t/ha):
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
  1.730   4.138   4.375   3.947   4.500   4.600

Mean yield by crop (t/ha):
      crop yield_t_ha
 Groundnut     1.7300
     Maize     4.1000
      Rice     4.4625

Correlation of rainfall and yield per hectare: 0.865

2.6 INTERPRETATION
- All records passed the validation checks.
- FD03 (River View) has the highest yield, 4.60 t/ha.
- Rice averages 4.46 t/ha. Groundnut and maize have only one record each, and
  crops naturally yield differently, so this is not a ranking of crops.
- The correlation of 0.865 is a strong positive association in this sample.
  With only six mixed-crop records, it does not prove that rainfall causes
  higher yield.

2.7 CONCLUSION
AgriSense links farms, fields and crop seasons through clear keys, uses proper
R data types and checks data before analysis. It can be extended with more
seasons, soil nutrients and weather records.
