#' Case Study 1 UI Function
#'
#' @description A shiny Module for Case Study 1.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList

mod_Case1_ui <- function(id) {
  ns <- NS(id)
  case_data <- fImagesCaptions("Noctiluca")
  imagesList <- case_data$imagesList
  captionsList <- case_data$captionsList
  tagList(
    shiny::fluidPage(
      tags$div(
        style = "padding: 10px; line-height: 1.6; font-size: 16px; color: #333;",
        tags$div(
          #style = "display: flex; gap: 10px; width: 100%;",
          actionButton(
            inputId = ns("view_images"),
            "Open Image Gallery",
            class = "btn-default"
          )
        ),
        fCaseImageBox(
          images = imagesList,
          captions = captionsList
        ),
        shiny::h3("Introduction", style = "margin-top: 0;"),
        shiny::HTML(
          "<i>Noctiluca scintillans</i> is a large dinoflagellate that is conspicuous due to spectacular bioluminescence and red tide events (Figure 1). 
          It has very limited ichthyotoxicity and is not normally considered a harmful algae. <i>Noctiluca</i> is phagotrophic, meaning it 
          gets food by engulfing solid particles, i.e. diatoms, instead of absorbing nutrients or photosynthesising. 
          <i>Noctiluca</i> was first reported in Australia in 1860 in Sydney Harbour and despite extensive sampling through 1950 - 1980s 
        <i>Noctiluca</i> was only found in a few locations.Therefore, before the 1990s, <i>Noctiluca</i> appeared to be a rare and ephemeral species in 
        warmer waters of Australia."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "Here we have used data from the IMOS National Reference Stations (NRS), the IMOS Australian Continous Plankton Recorder
          Survey (AusCPR) and historical data collected from around Australia to document how <i>Noctiluca</i> has spread across Australia,
          especially over the last decades ."
        ),
        shiny::h3("Findings", style = "margin-top: 0;"),
        shiny::HTML(
          "In the 1990s, <i>Noctiluca</i> expanded its distribution into southern NSW and Moreton Bay (Figure 2). It was first observed in Tasmania in 1994, 
          apparently carried by the East Australian Current, and in 2013 the SOCPR survey recorded the most southerly record globally at 
          45<sup>o</sup>S and now is commonly seen in bloom events across southeast Australia."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "Whilst the greatest abundances of <i>Noctiluca</i> are still seen around central NSW, the biggest increases in abundance since 
          long-term monitoring began at the NRS in 2009 are seen further south in more temperate regions, most notably at Maria Island NRS (Figure 3). 
          Large blooms are now seen at Maria Island every summer instead of more sporadic occurences. These blooms are also present closer 
          to the coast, i.e. in the Derwent Estuary, where they are associated with spectacular bioluminescent events. 
          From the seasonal data we can now show that <i>Noctiluca</i> has established overwintering populations in Tasmania, although 
          abundances through the winter months remain low.
          We have also shown that the abundance of <i>Noctiluca</i> is strongly related to the abundance of its main prey, diatoms, and the 
          temperature range of the water (Figure 4). <i>Noctiluca</i> is most abundant when diatoms are abundant and when water temperatures are between 
          13 - 18 <sup>o</sup>C, such as the conditions found at Maria Island and Port Hacking NRS."
        ),
        shiny::h3("Implications", style = "margin-top: 0;"),
        shiny::HTML(
          "While <i>Noctiluca</i> blooms are largely driven by prey availability, these seasonal responses indicate that temperature plays an 
          important role in distribution. Temperature is an important driver but <i>Noctiluca's</i> preferred temperature range 
          (~10 - 23<sup>o</sup>C) encompasses Australia’s temperate regions. While <i>Noctiluca</i> in Tasmania favour summer temperatures, 
          improved food availability is likely to maintain its occurrence throughout the rest of the year. Whilst <i>Noctiluca</i> is not 
          considered harmful to humans, it does have the potential to have ecological impacts on the food web and fisheries, 
          extremely high abundances of <i>Noctiluca</i> can lead to oxygen depletion and irritate fishes' gills."
        ),
        shiny::HTML(
          "<h3>Further reading</h3>
          <ul>
          <li>McLeod, D. J., Hallegraeff, G. M., Hosie, G. W., & Richardson, A. J. (2012). Climate-driven range expansion of the red-tide dinoflagellate <i>Noctiluca scintillans</i> into the Southern Ocean. Journal of Plankton Research, 34(4), 332-337. <a href = http://dx.doi.org/10.1093/plankt/fbr112 target = _blank> Website</a>.</li>
            <li>Hallegraeff G, Davies C, Rochester W. (2020) Range expansion of the red tide dinoflagellate Noctiluca scintillans. In Richardson A.J, Eriksen R, Moltmann T, Hodgson-Johnston I, Wallis J.R. (Eds). State and Trends of Australia’s Ocean Report. <a href = http://dx.doi.org/10.26198/5e16ad2e49e85 target = _blank> Website</a>.</li>
            <li>Hallegraeff, G. M., Albinsson, L., Dowdney, J., Holmes, A. K., Mansour, P., & Seger, A. (2019). Prey selection, environmental tolerances and ichthyotoxicity by the red-tide dinoflagellate Noctiluca scintillans cultured from Tasmanian waters. Journal of Plankton Research, 41, 407-418. <a href = https://doi.org/10.1093/plankt/fbz037 target = _blank> Website</a>.</li>
            </ul>"
        )
      )
    )
  )
}

#' Case Study 1 Server Function
#'
#' @noRd
mod_Case1_server <- function(id) {
  case_data <- fImagesCaptions("Noctiluca")
  imagesList <- case_data$imagesList
  captionsList <- case_data$captionsList

  moduleServer(id, function(input, output, session) {
   
   observeEvent(input$view_images, {
      fShowImageGallery(imagesList, captions = captionsList)
    })

  })
}
