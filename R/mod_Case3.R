#' Case Study 3 UI Function
#'
#' @description A shiny Module for Case Study 3.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList

mod_Case3_ui <- function(id) {
  ns <- NS(id)
  case_data <- fImagesCaptions("OA")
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
          "Here we have used the ongoing long-term monitoring at the IMOS National Reference Stations to update the IMOS Ocean Report 
          sections on ocean acidification and potential impacts on calcifying zooplankton. Ocean acidification is of increasing concern 
          for Australia's marine ecosystems as rising atmospheric carbon dioxide (CO<sub>2</sub>) concentrations alter seawater carbonate 
          chemistry. The uptake of atmospheric CO<sub>2</sub> by the ocean reduces seawater pH and carbonate ion concentrations, leading 
          to a decline in the aragonite saturation state. These changes reduce the ability of marine organisms to produce and maintain 
          calcium carbonate structures (Figure 1), with potential consequences for marine biodiversity, food webs and ecosystem functioning."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "In the Ocean Acidification chapter of the IMOS Ocean Report a climatology from Australian waters comparing the decades from 
          1870-1890 to 2000-2009 showed declines in surface ocean pH, by up to 0.1 in temperate and subpolar regions, and aragonite 
          saturation, up to 0.6 in subtropical regions. The magnitude of these changes varied regionally, reflecting differences in 
          temperature, alkalinity, biological activity and the influence of major ocean currents. Aragonite saturation states are generally 
          higher in tropical waters, approaching 4, and decline towards southern Australia, reaching approximately 2.2 near 45<sup>o</sup>S."
        ),
        shiny::h3("Findings", style = "margin-top: 0;"),
        shiny::HTML(
          "Long term monitoring data from the IMOS National Reference Stations confirms these trends over the last 20 years (Figure 2). Both pH and 
          aragonite saturation have declined significantly over this period, with the trend consistent across all NRS. Superimposed on 
          these long-term changes are pronounced seasonal cycles, particularly in temperate waters. Our observations show that pH and 
          aragonite saturation state exhibit different seasonal patterns, with aragonite saturation generally reaching maximum values 
          during summer and early autumn, while pH is typically highest in winter. These seasonal cycles can be out of phase by up to 
          six months. Biological production during spring and summer increases both pH and aragonite saturation state through the uptake 
          of CO<sub>2</sub>, whereas seasonal warming acts to decrease pH while increasing aragonite saturation. The relative importance 
          of these processes varies between locations, with additional influences from water-mass transport, mixing and upwelling."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "Regional differences are particularly evident at Maria Island (Figure 3), where seasonal carbonate chemistry is strongly influenced by 
          temperature and ocean circulation. At Maria Island, the seasonal transport of warmer, low-CO₂ waters contributes to changes in 
          aragonite saturation, while temperature-driven changes dominate much of the seasonal variability in CO₂ at Kangaroo Island. 
          These processes highlight the importance of regional oceanographic conditions in determining exposure to ocean acidification."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "Declining aragonite saturation may have important implications for calcifying zooplankton, particularly organisms producing 
          aragonitic shells, including pteropods and some molluscan larvae. Analysis of IMOS NRS observations has found that the only 
          significant decline in calcifying zooplankton abundance over the last 20 years is occurring at North Stradbroke Island. 
          However, even though abundances remain steady across most of Australia, we are unable to comment on the size and structural 
          strength of the calcifying zooplankton."
        ),
        shiny::h3("Implications", style = "margin-top: 0;"),
        shiny::HTML(
          "Significant positive relationships between calcifier abundance and Aragonite saturation continue to be observed at Yongala (Figure 4), 
          suggesting potential sensitivity to existing carbonate chemistry conditions. These relationships may also reflect coincident 
          seasonal changes in temperature and biological abundance, rather than direct effects of acidification."
        ),
        shiny::br(),
        shiny::br(),
        shiny::HTML(
          "The continuing decline in pH and aragonite saturation is likely to increase pressure on calcifying organisms, with potential 
          consequences for marine food webs, fisheries and aquaculture. Importantly, seasonal carbonate chemistry conditions in Australian 
          waters already extend beyond those estimated for the late nineteenth century. Continued monitoring through the IMOS NRS network 
          is therefore essential for distinguishing natural variability from long-term acidification trends, identifying emerging biological 
          responses and assessing the implications for Australia's marine ecosystems."
        ),
        shiny::HTML(
          "<h3>Further reading</h3>
          <ul>
          <li>Tilbrook B, Van Oiijen E, Neill C, Berry K, Akl J, Passmore A, Black J, Lenton A, Richardson A.J. (2020) Ocean acidification. In Richardson A.J, Eriksen R, Moltmann T, Hodgson-Johnston I, Wallis J.R. (Eds). State and Trends of Australia’s Ocean Report. <a href = https://doi.org/10.26198/5e16a38849e78 target = _blank> Website</a>.</li>
            <li>Richardson A.J, Rochester W, Tilbrook B. (2020). Ocean acidification and calcifying zooplankton. The response of the copepod community to long-term warming along the east coast of Australia. In Richardson A.J, Eriksen R, Moltmann T, Hodgson-Johnston I, Wallis J.R. (Eds). State and Trends of Australia’s Ocean Report <a href = http://dx.doi.org/10.26198/5e16b0b249e89 target = _blank> Website</a>.</li>
            <li>Figuerola B, Hancock AM, Bax N, Cummings VJ, Downey R, Griffiths HJ, Smith J and Stark JS (2021) A Review and Meta-Analysis of Potential
Impacts of Ocean Acidification on Marine Calcifiers From the Southern Ocean. Front. Mar. Sci. <a href = https://doi.org/10.3389/fmars.2021.584445 target = _blank> Website</a>.</li>
            </ul>"
        )
      )
    )
  )
}

#' Case Study 1 Server Function
#'
#' @noRd
mod_Case3_server <- function(id) {
  case_data <- fImagesCaptions("OA")
  imagesList <- case_data$imagesList
  captionsList <- case_data$captionsList

  moduleServer(id, function(input, output, session) {
   
   observeEvent(input$view_images, {
      fShowImageGallery(imagesList, captions = captionsList)
    })

  })
}
