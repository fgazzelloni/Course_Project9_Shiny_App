# Course Project N.9 Shiny Application and Reproducible Pitch

This is the course project for the 9th course of the JHU Data Science specialization: Shiny Application and Reproducible Pitch.

This repository contains:

1.  A Shiny Application

The shiny application is associated with supporting documentation to get the user started using it. The application is also deployed on Rstudio's shiny server.

2.  A Reproducible Pitch Presentation

Made of 5 slides (inclusive of the title slide) to pitch the app, also available on Rpubs. It contains some embedded R code that gets run when slidifying the document.


## Run the Shiny app

Run `shiny::runApp()` from this directory. The app starts from `app.R` and uses the existing `data/pathogens.RData` file. The earlier `ui.R` and `server.R` document the original version.

Click **Search** to apply the selected location, measure and infectious syndromes. Age-standardised rates per 100,000 are the default. Use **Use all-age counts** to display counts. Each syndrome is plotted separately with 95% uncertainty intervals. The chart and filtered CSV express rates and both uncertainty bounds per 100,000 population. The CSV includes a unit column.
