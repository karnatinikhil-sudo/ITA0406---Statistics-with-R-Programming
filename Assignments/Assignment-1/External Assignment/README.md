Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - STATISTICS WITH R PROGRAMMING
Slot    : A

AgriSense - A Smart Farm Data Platform

============================================================
Integrate, Test and Refine the Complete Smart Agriculture
R Framework
============================================================

1. OBJECTIVE
To join all the modules into one framework, test that they work together and
improve the problems found.

2. FILES
farm.R    - core farm and field data
t3full.R  - data preparation
t4.R      - farm-by-crop matrix
t5.R      - observation array
t6.R      - factor and data-frame layer
t7.R      - object-oriented classes
t8.R      - function library
main.R    - integration and testing

3. WORKFLOW
Core data -> Cleaning -> Matrix and Array -> Data frame
-> Classes and Functions -> Testing

4. HOW TO RUN
1. Install R.
2. Unzip ITA0406_R_code_192525307.zip.
3. Set the unzipped folder as the working directory.
4. Run:
   source("main.R")
   print(results)
   print(report)
   print(rain_cor)

5. TEST RESULTS
No | Test                                   | Status
1  | Field IDs are unique                   | PASS
2  | All input records are accounted for    | PASS
3  | Cleaned yield matches core data        | PASS
4  | Matrix farm totals match data frame    | PASS
5  | Function library matches matrix totals | PASS
6  | Array rainfall matches season records  | PASS
7  | Missing moisture value stays missing   | PASS
8  | Object model gives correct area        | PASS
9  | Negative area is rejected              | PASS
10 | Duplicate field is rejected            | PASS
11 | Zero area gives NA, not infinity       | PASS

6. INTEGRATED REPORT
Field | Farm        | Crop      | Rain (mm) | t/ha | Moisture | Quality
FD01  | Green Acres | Rice      | 620       | 4.50 | High     | Complete
FD02  | Green Acres | Rice      | 590       | 4.25 | High     | Complete
FD03  | River View  | Rice      | 650       | 4.60 | High     | Complete
FD04  | River View  | Groundnut | 410       | 1.73 | Low      | Incomplete
FD05  | Sunrise     | Maize     | 480       | 4.10 | Medium   | Complete
FD06  | Sunrise     | Rice      | 640       | 4.50 | High     | Complete

Correlation of rainfall and yield per hectare: 0.865

7. REFINEMENTS
- The name "fields" was used for two different tables, so each data module now
  runs in a separate environment.
- Module printouts are hidden so the test results are easy to read.
- Automatic PASS/FAIL tests compare the modules.

8. LIMITATIONS
- The data is a small sample, so the correlation does not prove cause.
- One moisture reading is deliberately missing.

9. FUTURE WORK
Real data for many seasons, a database and a Shiny dashboard can be added.

10. CONCLUSION
The modules work together and all 11 tests passed on the sample data.
