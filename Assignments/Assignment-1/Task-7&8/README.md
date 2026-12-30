AgriSense - A Smart Farm Data Platform

Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - Statistics with R Programming
Slot    : A

============================================================
TASK 7 - Design an Object-Oriented Farm/Crop Model Using
         R Classes
============================================================

7.1 OBJECTIVE
To make farm, field and crop objects using the S3, S4 and Reference class
systems of R.

7.2 CLASS DESIGN
- field          : S3, field details with its own print method
- Crop           : S4, crop details with a validity check
- Cereal, Legume : S4, inherit from Crop
- Farm           : Reference class, holds fields and can be updated

7.3 R CODE

# S3 class for a field
new_field <- function(id, farm, area_ha) {
  stopifnot(is.character(id), is.numeric(area_ha), area_ha > 0)
  structure(list(id = id, farm = farm, area_ha = area_ha), class = "field")
}
print.field <- function(x, ...)
  cat("Field", x$id, "of", x$farm, "with area", x$area_ha, "ha\n")

# S4 classes for crops
setClass("Crop", representation(name = "character", field_id = "character",
                                yield_t = "numeric"),
         validity = function(object)
           if (any(object@yield_t < 0)) "yield cannot be negative" else TRUE)
setClass("Cereal", contains = "Crop")
setClass("Legume", contains = "Crop")

setGeneric("describe", function(x) standardGeneric("describe"))
setMethod("describe", "Crop", function(x)
  cat(x@name, "in", x@field_id, "produced", x@yield_t, "t\n"))
setMethod("describe", "Legume", function(x) {
  callNextMethod()
  cat("It is a legume crop\n")
})

# Reference class for a farm
Farm <- setRefClass("Farm",
  fields = list(name = "character", field_list = "list"),
  methods = list(
    add_field = function(f) {
      stopifnot(inherits(f, "field"), f$farm == name,
                !f$id %in% names(field_list))
      field_list[[f$id]] <<- f
    },
    total_area = function()
      sum(vapply(field_list, function(f) f$area_ha, numeric(1)))
  ))

f3 <- new_field("FD03", "River View", 2.0)
f4 <- new_field("FD04", "River View", 1.5)
rice <- new("Cereal", name = "Rice", field_id = "FD03", yield_t = 9.2)
nut  <- new("Legume", name = "Groundnut", field_id = "FD04", yield_t = 2.6)
farm <- Farm$new(name = "River View")
farm$add_field(f3)
farm$add_field(f4)

print(f3)
describe(rice)
describe(nut)
cat("Total area of", farm$name, "is", farm$total_area(), "ha\n")
bad <- tryCatch(new("Crop", name = "Rice", field_id = "FD01", yield_t = -1),
                error = function(e) conditionMessage(e))
cat(bad, "\n")

7.4 OUTPUT
Field FD03 of River View with area 2 ha
Rice in FD03 produced 9.2 t
Groundnut in FD04 produced 2.6 t
It is a legume crop
Total area of River View is 3.5 ha
invalid class "Crop" object: yield cannot be negative

7.5 EXPLANATION
- Encapsulation: the Farm class keeps data and methods together.
- Inheritance: Cereal and Legume get the slots of Crop.
- Polymorphism: describe() gives an extra line for a Legume.
- Validation: a negative yield is rejected.

============================================================
TASK 8 - Develop a Reusable R Function Library for the
         Agriculture Framework
============================================================

8.1 OBJECTIVE
To write common farm calculations as functions once and reuse them with other
data.

8.2 FUNCTIONS
- check_numeric()    : stops wrong or negative input
- acre_to_ha()       : converts acres to hectares
- yield_per_ha()     : finds yield per hectare
- summarise_values() : count, mean, median and standard deviation
- group_yield()      : yield by farm or crop

8.3 R CODE

check_numeric <- function(x, label) {
  if (!is.numeric(x)) stop(label, " must be numeric")
  if (any(x < 0, na.rm = TRUE)) stop(label, " cannot be negative")
  invisible(TRUE)
}

acre_to_ha <- function(acre) { check_numeric(acre, "Area"); acre * 0.404686 }

yield_per_ha <- function(yield_t, area_ha) {
  check_numeric(yield_t, "Yield"); check_numeric(area_ha, "Area")
  stopifnot(length(yield_t) == length(area_ha))
  ifelse(area_ha > 0, yield_t / area_ha, NA_real_)
}

summarise_values <- function(x, digits = 2) {
  check_numeric(x, "Values")
  if (all(is.na(x))) stop("No values to summarise")
  round(c(n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE),
          median = median(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE)), digits)
}

group_yield <- function(data, group) {
  stopifnot(all(c(group, "yield_t", "area_ha") %in% names(data)))
  totals <- aggregate(data[c("yield_t", "area_ha")], data[group], sum)
  totals$yield_t_ha <- round(yield_per_ha(totals$yield_t, totals$area_ha), 2)
  totals
}

records <- data.frame(
  farm    = rep(c("Green Acres", "River View", "Sunrise"), each = 2),
  crop    = c("Rice", "Rice", "Rice", "Groundnut", "Maize", "Rice"),
  area_ha = c(1.2, 0.8, 2.0, 1.5, 1.0, 1.8),
  yield_t = c(5.4, 3.4, 9.2, 2.6, 4.1, 8.1))

by_farm <- group_yield(records, "farm")
by_crop <- group_yield(records, "crop")
stats   <- summarise_values(yield_per_ha(records$yield_t, records$area_ha))

# Tests
stopifnot(isTRUE(all.equal(acre_to_ha(2), 0.809372)),
          yield_per_ha(9, 2) == 4.5,
          is.na(yield_per_ha(5, 0)),
          inherits(try(acre_to_ha(-1), silent = TRUE), "try-error"))
cat("All tests passed\n")
print(by_farm); print(by_crop); print(stats)

8.4 OUTPUT
All tests passed

Yield by farm
Farm        | Yield (t) | Area (ha) | Yield (t/ha)
Green Acres | 8.8       | 2.0       | 4.40
River View  | 11.8      | 3.5       | 3.37
Sunrise     | 12.2      | 2.8       | 4.36

Yield by crop
Crop      | Yield (t) | Area (ha) | Yield (t/ha)
Groundnut | 2.6       | 1.5       | 1.73
Maize     | 4.1       | 1.0       | 4.10
Rice      | 26.1      | 5.8       | 4.50

Field yield per hectare: n = 6, mean = 3.95, median = 4.38, sd = 1.10

8.5 EXPLANATION
- The same group_yield() function works for both farm and crop.
- If area is zero, the result is NA instead of infinity.
- The functions can be saved in a file and loaded with source().
