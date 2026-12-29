TASK 1 - Formulate the Platform Enquiry and Create the Data Architecture Blueprint

Name    : K.Nikhil
Reg. No : 192525307
Course  : ITA0406 - Statistics with R Programming
Project : AgriSense - A Smart Farm Data Platform

1. AIM
To define the questions the platform should answer and to plan how farm
data will be collected, stored, processed and presented.

2. PROBLEM STATEMENT
Farm details, soil condition, rainfall and yield are often kept in separate
records. This makes it difficult to compare fields and plan the next season.

3. MAIN ENQUIRY
How do field, soil, crop and weather factors relate to crop yield, and how
can this help in making better farm decisions?

4. SUB-QUESTIONS
- Which field gives the highest yield per hectare?
- How does yield differ between crops?
- Is rainfall associated with yield?
- Does soil type affect yield?
- Which fields need soil correction?

5. USERS
Farmers, agriculture officers and data analysts.

6. DATA SOURCES
Farmer records, field surveys, soil test reports and weather data.

7. ARCHITECTURE
Data Sources -> Ingestion -> Storage -> Processing -> Analytics -> Presentation

8. DATA RULES
- Important fields such as ID, area and crop must not be missing.
- Area must be positive and soil pH must be between 0 and 14.
- Rainfall and yield cannot be negative.
- Each field must belong to a farm, and each crop season to a field.

9. TOOLS
R for data processing and analysis, ggplot2 or Shiny for presentation
(planned).

10. NOTE
This task is a design blueprint. The data used in the project is sample data.
