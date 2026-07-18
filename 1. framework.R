# CLEAR ENVIRONMENT ------------------------------------------------------------

rm(list = ls())


# LOAD PACKAGES ----------------------------------------------------------------

library(nomnoml)
library(webshot2)
library(htmlwidgets)


# SET DIRECTORY ----------------------------------------------------------------

setwd("D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis")


# CREATE WIDGET ----------------------------------------------------------------

diagram <- nomnoml::nomnoml("
#direction: down 
#.component: title=bold visual=ellipse
#.state: title=bold fill=#D3D3D3
#gravity: 1.2

[<database>IFPRI\n2019] --> [<label>Total\nland]
[<database>IFPRI\n2019] --> [<label>Cultivated\nland]
[<database>Lloyd et\nal. 2017] --> [<label>Population\ndensity]
[<database>Funk et\nal. 2015] --> [<label>Coefficient of variation\nof early growing season rainfall]
[<database>IFPRI\n2019] --> [<input>Value of\nproduction]
[<database>Lloyd et\nal. 2017] --> [<label>Time travel to\nmajor urban centers]
[<database>OpenStreetMap] --> [<label>Time travel to\nmajor urban centers]

[<label>Total\nland]
[<label>Cultivated\nland]

[<label>Cultivated\nland]
[<label>Population\ndensity]

[<label>Population\ndensity]
[<label>Time travel to\nmajor urban centers]

[<label>Total\nland] -:> [<input>Ruthenberg\ncoefficent]
[<label>Cultivated\nland] -:> [<input>Ruthenberg\ncoefficent]
[<label>Cultivated\nland] -:> [<input>Land:labour\nratio]
[<label>Population\ndensity] -:> [<input>Land:labour\nratio]
[<label>Coefficient of variation\nof early growing season rainfall] -:> [<input>Early growing season\nrainfall variability]
[<label>Population\ndensity] -:> [<input>Access to\nmarket]
[<label>Time travel to\nmajor urban centers] -:> [<input>Access to\nmarket]

[<input>Land:labour\nratio]
[<input>Early growing season\nrainfall variability]

[<input>Ruthenberg\ncoefficent] -:> [<component>Level of\nintensification]
[<input>Land:labour\nratio] -:> [<component>Labour scarcity]
[<input>Early growing season\nrainfall variability] -:> [<component>Labour scarcity]
[<input>Value of\nproduction] -:> [<component>Complementary\ninputs]
[<input>Access to\nmarket] -:> [<component>Market demand]

[<component>Level of\nintensification] -> [<state>MECHANIZATION\nRECOMMENDATION\nDOMAIN]
[<component>Labour scarcity] -> [<state>MECHANIZATION\nRECOMMENDATION\nDOMAIN]
[<component>Complementary\ninputs] -> [<state>MECHANIZATION\nRECOMMENDATION\nDOMAIN]
[<component>Market demand] -> [<state>MECHANIZATION\nRECOMMENDATION\nDOMAIN]
")


# SAVE TEMP HTML ---------------------------------------------------------------

htmlwidgets::saveWidget(diagram, "temp_diagram.html", selfcontained = TRUE)


# CAPTURE PNG ------------------------------------------------------------------

webshot2::webshot(
  "temp_diagram.html",
  file = "Outputs/Figure 1.png",
  vwidth = 1200,
  vheight = 2000,
  zoom = 2.5,
  delay = 0.5)

