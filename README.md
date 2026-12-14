# Databases-Final-Project---U.S.-Measles-Cases-Tracker
Final project for Spatial Databases &amp; Interoperability class

## Data Steps and Documentation
### Data Source
Data are sourced from Johns Hopkins Measles Tracking Team from the Bloomberg School of Public Health. Their GitHub repository and data can be found here: https://github.com/CSSEGISandData/measles_data. Their public-facing website visualizing the data can be found here: https://publichealth.jhu.edu/ivac/resources/us-measles-tracker.

## Workflow
A basic rundown of my workflow was:
1. Pull data directly from GitHub into RStudio.
2. Clean, process, and prepare data in RStudio.
3. Save data to Supabase project (which I configured so that I could authenticate my credentials via RStudio) for storage and staging.
4. Pull data from Supabase back into RStudio.
5. Send data from RStudio to ArcGIS Online (which I configured so that I could authenticate my credentials via RStudio).
6. Visualize data and present trends in ArcGIS Online.
7. Document workflow in GitHub.

## Layers
In terms of my layers, I used the following tools for each of the relevant capabilities:
- Data provider layer: GitHub
- Integration layer: RStudio
- Database layer: Supabase
- Analytical layer: RStudio
- Presentation layer: ArcGIS Online

# Areas for Future Improvement
- Automation through GitHub Actions
- Enhanced visual presentation and user interactivity
- Improved data size and storage options (often ran into memory issues)

