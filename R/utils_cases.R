#' Get images and captions for a case study
#' @param case_id Character or numeric identifier for the case study (e.g. "case1", "case2")
#' @return A list with imagesList and captionsList
fImagesCaptions <- function(case_id) {
  switch(
    as.character(case_id),
    "Noctiluca" = list(
      imagesList = c(
        "www/Noctiluca/Picture1.png",
        "www/Noctiluca/Picture2.png",
        "www/Noctiluca/Picture3.png",
        "www/Noctiluca/Picture4.png"
      ),
      captionsList = list(
        tagList("Figure 1: A ", tags$i("Noctiluca"), "cell"),
        tagList("Figure 2: Decadal range expansion of ", tags$i("Noctiluca"), " across Australia and the Southern Ocean"),
        tagList("Figure 3: Increasing ", tags$i("Noctiluca"), " abundance and seasonal cycle at Maria Island NRS"),
        tagList("Figure 4: Model output showing ", tags$i("Noctiluca"), " dependence on food availability and temperature")
      )
    ),
    "Tricho" = list(
      imagesList = c(
        "www/Tricho/Picture1.png",
        "www/Tricho/Picture2.png",
        "www/Tricho/Picture3.png",
        "www/Tricho/Picture4.png"
      ),
      captionsList = list(
        tagList("Figure 1: A bundle of ", tags$i("Trichodesmium"), " cells"),
        tagList("Figure 2: Increasing abundance of ", tags$i("Trichodesmium"), 
          "at Yongala and in the Coral Sea"),
        tagList("Figure 3: Temperature preference curves for each species 
          showing the temperature niche of ", tags$i("T. thiebautii"), " (orange) and ", 
          tags$i("T. erythraeum"), " (blue) and ", tags$i("T. spp."), " (green)"),
        tagList("Figure 4: Species distribution model output across seasons")
      )
    ),
    "OA" = list(
      imagesList = c(
        "www/OA/Picture1.png",
        "www/OA/Picture2.png",
        "www/OA/Picture3.png",
        "www/OA/Picture4.png"
      ),
      captionsList = list(
        tagList("Figure 1: Examples of calcifying zooplankton"),
        tagList("Figure 2: Significant decadal rates of change for pH, aragonite saturation and PC1 scores at the NRS"),
        tagList("Figure 3: Time series and seasonal cycle of PC1 calcifier scores, 
        pH and Aragnite saturation state, relationship of PC1 to pH and Aragonite 
        saturation state at Maria Island"),
        tagList("Figure 4: Time series and seasonal cycle of PC1 calcifier scores, 
        pH and Aragnite saturation state, relationship of PC1 to pH and Aragonite 
        saturation state at Yongala")
      )
    ),
    # Add more cases as needed
    stop("Unknown case_id")
  )
}

#' Create a scrollable image box for case studies
#' @param images A character vector of image paths
#' @param captions A character vector of captions (same length as images)
#' @return A tagList for the image box
fCaseImageBox <- function(images, captions) {
  stopifnot(length(images) == length(captions))
  tags$div(
    class = "case-image-box",
    tags$div(
      class = "case-image-scroll",
      lapply(seq_along(images), function(i) {
        tags$figure(
          class = "case-figure",
          tags$img(src = images[[i]], class = "case-img"),
          tags$figcaption(class = "case-caption", captions[[i]])
        )
      })
    )
  )
}

#' Standard h3 header for case studies
#' @param text The header text
fCaseHeader <- function(...) {
  tags$h3(class = "case-header", ...)
}

#' Show a scrollable modal gallery of images
#' @param images Character vector of image paths
#' @param title Modal title
fShowImageGallery <- function(
  images,
  captions = NULL,
  title = "Scroll Through Gallery"
) {
  showModal(modalDialog(
    title = NULL,
    size = "l",
    easyClose = TRUE,
    tags$style(HTML(
      "
  .modal-dialog .modal-content .modal-header {
    display: none !important;
    background: transparent !important;
    border: none !important;
    box-shadow: none !important;
    height: 0 !important;
    min-height: 0 !important;
    padding: 0 !important;
    margin: 0 !important;
  }
"
    )),
    tags$div(
      style = paste(
        "display: flex;",
        "overflow-x: auto;",
        "overflow-y: hidden;",
        "scroll-snap-type: x mandatory;",
        "gap: 0;",
        "height: 45vh;",
        "width: 100%;",
        "max-width: 80vw;",
        "align-items: center;"
      ),
      purrr::map2(
        images,
        captions %||% rep("", length(images)),
        ~ tags$div(
          style = paste(
            "flex: 0 0 100%;",
            "height: 100%;",
            "display: flex;",
            "flex-direction: column;",
            "justify-content: center;",
            "align-items: center;",
            "scroll-snap-align: start;"
          ),
          tags$img(
            src = .x,
            style = paste(
              "max-width: 100%;",
              "max-height: 85%;",
              "width: auto;",
              "height: auto;",
              "margin: auto;"
            )
          ),
          tags$div(class = "modal-caption", .y)
        )
      )
    ),
    footer = modalButton("Close")
  ))
}
