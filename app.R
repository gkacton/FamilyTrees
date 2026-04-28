#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/

library(shiny)
library(bslib)
library(tidyverse)
library(tidygraph)
library(ggraph)
library(graphlayouts)
library(ggpedigree)
library(ggplot2) # used internally by ggPedigree*
library(viridis) # viridis for color palettes
library(plotly) # conversion layer for interactivity
library(ggrepel) # solution for text overlap issues?
library(shinylive) # for hosting
library(quadprog)

# Define UI 
ui <- fluidPage(
  theme = bs_theme(
    bg = "#FFF",
    fg = "#0e2e26",
    primary = "#00543f",
    secondary = "#6b7280",
    success = "#f5463b",
    base_font = "Helvetica",
    heading_font = "Georgia"
  ),
  tags$head(
    tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "/PSNC_Seal.png")),
  
  titlePanel( title =  div(img(src="SimpleMansionsLogo.png", width="150px"), 'Family Tree Viewer'), windowTitle = "PSNC Family Trees" ),
  page_navbar(
    navbar_options = navbar_options(bg = "#00543f"),
    nav_spacer(),
     # Show a plot of the generated distribution
    nav_panel("View Tree", 
              card(
                layout_sidebar(
                     sidebar = sidebar(position = "left",
                                       width = "330px",
                            fileInput("csvinput", withTags(h4("Upload data"))),
                            radioButtons("plot_type", label = withTags(h4("Select output type")),
                                           choices = c("Focal fill: View full pedigree with gradient shading to indicate relatedness to a selected person." = 1,
                                                       "Simple tree: View a tree for a single family unit." = 2)),
                            selectInput("focus", withTags(h4("Select focus person or family")), choices=NULL, selected=NULL),
                            style = "background-color: #ecedd9;
                                     padding: 10px"),
                      card(plotlyOutput(outputId = "plot", width = "100%"))
                     )
                   )
              ), 
    nav_panel("View Data",
              DT::DTOutput(outputId = "datatable")
              ),
    nav_panel("Instructions",
              withTags({
                div(
                  p(""),
                  strong("The family tree viewer requires data in CSV format. This CSV table should contain the following columns:"),
                  p(""),
                  p(strong("personID"), ": A unique name for each person. To differentiate individuals with the same name, use birth dates", em("(b. 1790)"), "or suffixes. It is recommended that women are identified by their maiden names."),
                  p(strong("dadID"), ": The individual's father. Must match an entry in", strong("personID"), "or use NA."),
                  p(strong("momID"), ": The individual's mother. Must match an entry in", strong("personID"), "or use NA."),
                  p(strong("sex"), ": Sex assigned at birth. Male or female, indicated using", strong("M"), "or", strong("F.")),
                  p(strong("spouseID"), ": The individual's spouse. Must match an entry in", strong("personID"), "or use NA."),
                  p(""),
                  strong("Below is a data set modeling the Vanderbilt family of the Breakers."),
                  em("A family tree generated from this data can be viewed on the 'Example' tab.")
                )
              }),
              tableOutput(outputId = "data_example")
    ),
    nav_panel("Example",
              withTags({
                div(
                  h3("Cornelius Vanderbilt II family tree"),
                  em("Cornelius Vanderbilt II is the focal person, indicated by the darkest shade of green. Darker shades indicate higher degrees of relatedness. Mouse over icons to interact and see who is who.")
                )
              }),
              plotlyOutput(outputId = "Vanderbilts")
    ),
  footer = "Developed by Grace Acton for the Preservation Society of Newport County."
  )
)

# Define server logic
server <- function(input, output, session) {
  
  # create table of example Vanderbilt data for use on "Instructions" tab
  example_data <- read.csv("Vanderbilts.csv")
  output$data_example <- renderTable(example_data,
                                     bordered = T,
                                     spacing = "s")
  
  # define function to prepare data for ggpedigree
  prep_functions <- function(df){
    person_ids <- df %>% 
      select(personID) %>% 
      mutate(name = personID) %>% 
      mutate(personID = row_number())
    
    df_prepped <- left_join(df, person_ids, by = c("spouseID" = "name")) %>% 
      mutate(spouse_name = spouseID,
             spouseID = personID.y) %>% 
      select(-personID.y) %>% 
      mutate(name = personID.x) %>% 
      select(-personID.x) %>% 
      mutate(dad_name = dadID) %>% 
      left_join(person_ids, by = c("dad_name" = "name")) %>% 
      mutate(dadID = personID) %>% 
      select(-personID) %>% 
      mutate(mom_name = momID) %>% 
      left_join(person_ids, by = c("mom_name" = "name")) %>% 
      mutate(momID = personID) %>% 
      select(-personID) %>% 
      left_join(person_ids, by = c("name")) %>% 
      mutate(personID = personID) %>% 
      select(personID, name, dad_name, dadID, mom_name, momID, spouse_name, spouseID, sex, notes) %>% 
      arrange(name)
    
    df_prepped
  }
  
  # define function to prepare list of name options, arranged by last name
  suffixes <- c("Jr.$",
                "Sr.$",
                ", Jr.$",
                ", Sr.$",
                "I$",
                "II$",
                "III$",
                "IV$",
                "V$",
                "VI$",
                "The Elder$",
                "The Younger$")
  
  names_prep <- function(df, start_col = NULL, end_col = NULL){
    names <- df %>% 
      mutate(no_dates = str_replace(start_col, "(\\((.*)\\))", "")) %>% 
      mutate(no_end_spaces = str_replace(no_dates, "\\ $", "")) %>% 
      mutate(no_suffix = str_remove_all(no_end_spaces, paste(suffixes, collapse = "|"))) %>% 
      mutate(no_spaces = str_remove(no_suffix, "\\ $"))
    
    names[end_col] <- word(names$no_spaces, -1)
    
    names %>% 
      select(-no_dates, -no_spaces, -no_suffix) %>% 
      arrange(names[end_col])
    
  # returns arranged df of names
  }  
  
  # ----
  # create plot from input CSV -- for first tab
  
  choices_prep <- reactive({
    validate(
      need(input$csvinput, message = "Please upload a CSV file.")
    )
    input_df <- read.csv(input$csvinput$datapath)
    if(input$plot_type == 1){
      
      prep <- names_prep(input_df, input_df$personID, "person_last")
      prep$personID
      
    } else {
      
      prep <- names_prep(input_df, input_df$personID, "person_last") %>% 
        count(person_last) %>% 
        filter(n >= 3)
      
      prep$person_last
    }
  })
  
  datatable_prep <- reactive({
    validate(
      need(input$csvinput, message = "Please upload a CSV file.")
    )
    input_df <- read.csv(input$csvinput$datapath)
    if(input$plot_type == 1){
      
      prep <- names_prep(input_df, input_df$personID, "person_last")
      
    } else {
      
      prep <- names_prep(input_df, input_df$personID, "person_last") %>% 
        filter(person_last == input$focus | spouse_last == input$focus)
      
      all_names <- as.data.frame(c(prep$personID, prep$dadID, prep$momID, prep$spouseID))
      colnames(all_names) <- c("personID")
      
      filtered_df <- all_names %>% 
        distinct(personID) %>% 
        filter(is.na(personID) == F) %>% 
        left_join(input_df) %>%  
        mutate(dadID = ifelse(dadID %in% personID == F | momID %in% personID == F, NA, dadID),
               momID = ifelse(momID %in% personID == F | dadID %in% personID == F, NA, momID),
               spouseID = ifelse(spouseID %in% personID == F, NA, spouseID))
    }
  })
  
  output$datatable <- DT::renderDT({datatable_prep()})
  
  observeEvent(choices_prep(),updateSelectInput(session, "focus", choices=choices_prep()))
  
  get_plot <- reactive({
    validate(
      need(input$csvinput, message = "Please upload an CSV file."),
      need(input$focus, message = "Select a focal person.")
    )
    if(input$plot_type == 1){
      input_df <- read.csv(input$csvinput$datapath)
      
      input_prepped <- prep_functions(input_df)
      
      focal_person_id <- input_prepped$personID[input_prepped$name == input$focus]
      
      ggPedigreeInteractive(input_prepped,
                            code_male = "M", 
                            momID="momID",
                            dadID="dadID",
                            personID="personID",
                            spouseID="spouseID",
                            famID = "famID",
                            tooltip_columns= c("name", "sex", "spouse_name", "notes"),
                            config = list(
                              label_include = F,
                              label_column = "name",
                              label_text_angle = 45,
                              label_text_size = 2,
                              focal_fill_personID = focal_person_id,
                              focal_fill_include = TRUE,
                              focal_fill_force_zero = TRUE,
                              focal_fill_high_color = "#0e2e26",
                              focal_fill_mid_color = "#41ab5d",
                              focal_fill_low_color = "#e5f5e0",
                              focal_fill_na_value = "grey",
                              focal_fill_use_log = FALSE,
                              sex_color_include = FALSE,
                              sex_color_palette = c("M" = "skyblue4", "F" = "deeppink3"),
                              label_segment_color = "black",
                              segment_spouse_color = "#f5463b",
                              point_size = 20,
                              segment_parent_color = "grey70",
                              segment_sibling_color = "grey70",
                              ped_align = TRUE,
                              drop_non_classic_sibs = FALSE
                            ))
    } else if(input$plot_type == 2){
      input_df <- read.csv(input$csvinput$datapath)
      
      ### WORK ON THIS FILTER!
      get_last_names <- names_prep(input_df, input_df$personID, "person_last") 
      get_last_names <- names_prep(get_last_names, get_last_names$momID, "mom_last")
      get_last_names <- names_prep(get_last_names, get_last_names$dadID, "dad_last")
      
      input_filtered <- get_last_names %>% 
        mutate(person_last = ifelse(person_last == "Beeckman", "Beekman", person_last),
               mom_last = ifelse(mom_last == "Beeckman", "Beekman", mom_last),
               dad_last = ifelse(dad_last == "Beeckman", "Beekman", dad_last)) %>% 
        filter(person_last == input$focus | mom_last == input$focus | dad_last == input$focus) 
      
      all_names <- as.data.frame(c(input_filtered$personID, input_filtered$dadID, input_filtered$momID, input_filtered$spouseID))
      colnames(all_names) <- c("personID")
      
      filtered_df <- all_names %>% 
        distinct(personID) %>% 
        filter(is.na(personID) == F) %>% 
        left_join(input_df) %>%  
        mutate(dadID = ifelse(dadID %in% personID == F | momID %in% personID == F, NA, dadID),
               momID = ifelse(momID %in% personID == F | dadID %in% personID == F, NA, momID),
               spouseID = ifelse(spouseID %in% personID == F, NA, spouseID))
      
      input_prepped <- prep_functions(filtered_df)
      
      ggPedigreeInteractive(input_prepped,
                            code_male = "M", 
                            momID="momID",
                            dadID="dadID",
                            personID="personID",
                            spouseID="spouseID",
                            famID = "famID",
                            tooltip_columns= c("name", "sex", "spouse_name"),
                            config = list(
                              label_include = F,
                              label_column = "name",
                              label_text_angle = 45,
                              label_text_size = 2,
                              # focal_fill_personID = focal_person_id,
                              # focal_fill_include = TRUE,
                              # focal_fill_force_zero = TRUE,
                              # focal_fill_high_color = "#0e2e26",
                              # focal_fill_mid_color = "#41ab5d",
                              # focal_fill_low_color = "#e5f5e0",
                              # focal_fill_na_value = "grey",
                              # focal_fill_use_log = FALSE,
                              sex_color_include = TRUE,
                              sex_color_palette = c("M" = "skyblue4", "F" = "deeppink3"),
                              label_segment_color = "black",
                              segment_spouse_color = "#f5463b",
                              point_size = 5,
                              segment_parent_color = "grey70",
                              segment_sibling_color = "grey70",
                              use_only_classic_kin = FALSE,
                              drop_non_classic_sibs = FALSE,
                              recode_missing_ids = TRUE,
                              add_phantoms = TRUE
                            ))
    }
  })
  
  output$plot <- renderPlotly({get_plot()})
  
  # create plot of example Vanderbilt data 
  vandy_names <- names_prep(example_data, example_data$personID, "person_last")
  vandy_data <- prep_functions(example_data)
  
  vandy_plot <- ggPedigreeInteractive(vandy_data,
                                      code_male = "M", 
                                      momID="momID",
                                      dadID="dadID",
                                      personID="personID",
                                      spouseID="spouseID",
                                      famID = "famID",
                                      tooltip_columns= c("name", "sex", "spouse_name"),
                                      config = list(
                                        label_include = F,
                                        label_column = "name",
                                        label_text_angle = 45,
                                        label_text_size = 2,
                                        focal_fill_include = TRUE,
                                        focal_fill_force_zero = TRUE,
                                        focal_fill_id = 1,
                                        focal_fill_high_color = "#0e2e26",
                                        focal_fill_mid_color = "#41ab5d",
                                        focal_fill_low_color = "#e5f5e0",
                                        focal_fill_na_value = "grey",
                                        focal_fill_use_log = FALSE,
                                        sex_color_include = FALSE,
                                        sex_color_palette = c("M" = "skyblue4", "F" = "deeppink3"),
                                        label_segment_color = "black",
                                        segment_spouse_color = "#f5463b",
                                        point_size = 5,
                                        segment_parent_color = "grey70",
                                        segment_sibling_color = "grey70"
                                      ))
  
  output$Vanderbilts <- renderPlotly(vandy_plot)
  
}

# Run the application 
shinyApp(ui = ui, server = server)
