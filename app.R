#---------------------------------------------------------------------
# R Shiny App 
# Global Edge-of-Field Practices
#---------------------------------------------------------------------

library(shiny)
library(bslib)
library(bsicons)

#USER INTERFACE ----------------------------------------------------------------
ui <- navbarPage(
  "Edge-of-field Conservation Estimator",
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter", wght = 600),
    "navbar-bg" = "#4F4F54"
  ),
  
  #BIOREACTOR TAB --------------------------------------------------------------
  tabPanel(
    "Bioreactor Tool", 
    page_sidebar(
      #title = "Bioreactor N Load Reduction Calculator",
      theme = bs_theme(
        version = 5,
        bootswatch = "minty",
        base_font = font_google("Inter"),
        heading_font = font_google("Inter", wght = 600)
      ),
      
      sidebar = sidebar(
        width = 300,
        title = "Bioreactor design",
        numericInput("bio_length", "Length of Bioreactor (ft)", 80, min = 1, max = 100),
        numericInput("bio_width", "Width of Bioreactor (ft)", 20, min = 1, max = 100),
        hr(),
        h6("Drainage inputs"),
        numericInput("bio_drain_area", "Drainage Area (acres)", 30, min = 1, max = 300),
        numericInput("bio_n_yield", "Nitrate Load from Field (lb/acre)", 20, min = 1, max = 100)
      ),
      
      # Headline results
      layout_column_wrap(
        width = 1/3,
        fill = FALSE,
        value_box(
          title = "Typical-year Reduction",
          value = textOutput("bio_reduction"),
          p("lb N/yr"),
          showcase = bs_icon("droplet-fill"),
          theme = "primary"
        ),
        value_box(
          title = "Long-term Average Annual Reduction",
          value = textOutput("bio_long_reduction"),
          p("lb N/yr"),
          showcase = bs_icon("graph-down-arrow"),
          theme = "info"
        ),
        value_box(
          title = "Nitrogen Reduction Efficiency (NRE)",
          value = textOutput("bio_nre"),"%",
          showcase = bs_icon("gear"),
          theme = value_box_theme(bg = "#EDC24E", fg = "#FFFFFF")
        )
      ),
      
      # Photo + design summary
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("Bioreactor Illustration"),
          # Image lives in the app's www/ folder
          tags$img(src = "bioreactor_image.JPG", class = "img-fluid rounded",
                   alt = "Woodchip bioreactor"),
          full_screen = TRUE
        ),
        card(
          card_header("Design summary"),
          tableOutput("bio_summary_table")
        )
      ))),
  
  #WETLAND TAB -----------------------------------------------------------------
  tabPanel("Wetland Tool",
  page_sidebar(
    #title = "Wetland N Load Reduction Calculator",
    theme = bs_theme(
      version = 5,
      bootswatch = "minty",
      base_font = font_google("Inter"),
      heading_font = font_google("Inter", wght = 600)
    ),
    
    sidebar = sidebar(
      width = 300,
      title = "Wetland Site Information",
      numericInput("warea", "Wetland Surface Area (ha)", 10.5, min = 1, max = 100),
      numericInput("carea", "Catchment Area (ha)", 988, min = 1, max = 2000),
      numericInput("w_n_flow", "Nitrate Load from Drainage Area (kg/year)", 52916, min = 1, max = 100000)
    ),
    
    # Headline results
    layout_column_wrap(
      width = 1/3,
      fill = FALSE,
      value_box(
        title = "Wetland Catchment Ratio (WCR)",
        value = textOutput("wcr"), "%",
        showcase = bs_icon("droplet-fill"),
        theme = "primary"
      ),
      value_box(
        title = "Nitrogen Reduction Efficiency (NRE)",
        value = textOutput("w_nre"), "%",
        showcase = bs_icon("gear"),
        theme = value_box_theme(bg = "#EDC24E", fg = "#FFFFFF")
      ),
      value_box(
        title = "Nitrogen Load Reduction",
        value = textOutput("w_reduction"),
        p("kg N/yr"),,
        showcase = bs_icon("graph-down-arrow"),
        theme = "info"
      )
    ),
    
    # Photo + design summary
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Wetland Illustration"),
        # Image lives in the app's www/ folder
        tags$img(src = "wetland_img.png", class = "img-fluid rounded",
                 alt = "wetland image"),
        full_screen = TRUE
      ),
      card(
        card_header("Design summary"),
        tableOutput("wetland_summary_table")
      )
    )
)), 

  #DOCUMENTATION TAB ------------------------------------------------------------
  tabPanel(
    "Documentation", 
    fluidPage(
      layout_columns(
        col_widths = c(4, 7),
        card(
          card_header("Welcome to the Tool!"),
        ),
        card(
          card_header("Documentation")
        )
      )))
)



#SERVER ------------------------------------------------------------------
server <- function(input, output, session) {
  #BIOREACTOR CALCS ------------------------------------------------------------
  load_lb <- reactive({
    req(input$bio_drain_area, input$bio_n_yield)
    input$bio_drain_area * input$bio_n_yield
  })
  
  # Bioreactor surface area as % of drainage area
  B <- reactive({
    req(input$bio_length, input$bio_width, input$bio_drain_area)
    (input$bio_length * input$bio_width) / (input$bio_drain_area * 43560) * 100
  })
  
  typical <- reactive(0.664 * load_lb()^0.695 * exp(7.779 * B()))
  
  # Average-year factor: capped at 2 for very small bioreactors (B < 0.035%)
  factor <- reactive({
    if (B() < 0.035) {
      2
    } else {
      exp(0.0378 + 0.0011 * B()^(-1.904))
    }
  })
  
  long    <- reactive(typical() * factor())
  bio_nre <- reactive(100 * long() / load_lb())
  
  #BIOREACTOR OUTPUTS ---------------------------------------------------------
  output$bio_reduction <- renderText(format(round(typical()), big.mark = ","))
  output$bio_nre <- renderText(sprintf("%.0f", bio_nre()))
  output$bio_long_reduction <- renderText(format(round(long()), big.mark = ","))
  
  
  output$bio_summary_table <- renderTable({
    data.frame(
      Item = c("Bioreactor Area", "Drainage Area", "Bioreactor Surface Area to Drainage Area",
               "Annual Nitrate Input"),
      Value = c(
        paste(format(input$bio_length * input$bio_width, big.mark = ","), "ft²"),
        paste(input$bio_drain_area, "acres"),
        sprintf("%.3f%%", B()),
        paste(format(load_lb(), big.mark = ","), "lb N/yr")
      )
    )
  }, striped = TRUE, width = "100%")
  
  #WETLAND CALCS ---------------------------------------------------------------
  #wetland catchment ratio
  ratio <- reactive({
    req(input$warea, input$carea)
    (input$warea / input$carea)*100
  })
  
  #Nitrogen Reduction Efficiency NRE
  w_nre <- reactive({
    if (ratio() <= 0.066) {
      65.4*ratio()^2.15
    } else {
      29.7*ratio()^0.2515
    }
  })
  
  w_reduction <- reactive((w_nre()/100) * input$w_n_flow)
  
  #WETLAND OUTPUTS -------------------------------------------------------------
  output$wcr      <- renderText(sprintf("%.2f", ratio()))
  output$w_nre         <- renderText(sprintf("%.0f", w_nre()))
  output$w_reduction <- renderText(format(round(w_reduction()), big.mark = ","))
  
  output$wetland_summary_table <- renderTable({
    data.frame(
      Item = c("Wetland Area", "Catchment Area", "WCR",
               "Annual Nitrate Input"),
      Value = c(
        paste(format(input$warea, big.mark = ","), "ha"),
        paste(input$carea, "ha"),
        sprintf("%.3f%%", ratio()),
        paste(format(input$w_n_flow, big.mark = ","), "kg N/yr")
      )
    )
  }, striped = TRUE, width = "100%")
} 

shinyApp(ui, server)

