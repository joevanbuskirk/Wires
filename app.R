
library(shiny)
library(DT)
library(dplyr)
library(httr)
library(jsonlite)
library(stringr)

# ==================================================
# 1. DATA
# ==================================================

load_alerts <- function(lim = 400) {
  
  base_url <- 'https://wires.xmatters.com/api/xm/1/people/%s/user-alerts/'
  
  response <- GET(
    url = sprintf(base_url, Sys.getenv("XM_USERID")),
    authenticate(Sys.getenv("XM_USERNAME"),
                 Sys.getenv("XM_PASSWORD")),
    query = list(
      status = 'ACTIVE',
      offset = 0,
      limit = lim
    ),
    accept("application/json")
  )
  
  # Check response
  status_code(response)
  
  # Parse results
  if (status_code(response) == 200) {
    
    json_data <- fromJSON(
      content(response, "text", encoding = "UTF-8"),
      flatten = TRUE
    )
    
    alerts <- as.data.frame(json_data$data)
    
  } else {
    stop(print(content(response, "text")))
  }
  
  alerts$date_posted <- as.POSIXct(
    alerts$created,
    format = "%Y-%m-%dT%H:%M:%OSZ",
    tz = "UTC"
  )
  
  # Convert display timezone to Sydney
  attr(alerts$date_posted, "tzone") <- "Australia/Sydney"
  
  alerts$message.body <- gsub('.*?The following', 
                              'The following', 
                              alerts$message.body)
  
  alerts <- alerts |> 
    dplyr::mutate(
      id = gsub('.*Id: (.*)$', 
                '\\1', 
                message.subject),
      type = gsub('.*WIRES (.*?) - .*', 
                  '\\1', 
                  message.subject),
      species = gsub('.*WIRES (Rescue|Vet Pick Up) - (.*?),.*', 
                     '\\2', 
                     message.subject),
      suburb = gsub('.*, in (.*) - Id.*', '\\1', message.subject))
  
  alerts |> 
    dplyr::select(id, date_posted, type, species, suburb, created, message.body)
}


# ==================================================
# 2. USER INTERFACE
# ==================================================

ui <- fluidPage(
  
  titlePanel("Species Alerts Dashboard"),
  
  # -----------------------------
  # Filters
  # -----------------------------
  
  fluidRow(
    
    column(
      3,
      
      selectInput(
        "species",
        "Species",
        choices = NULL,
        multiple = TRUE
      )
      
    ),
    
    column(
      3,
      
      selectInput(
        "suburb",
        "Suburb",
        choices = NULL,
        multiple = TRUE
      )
      
    ),
    
    column(
      3,
      
      selectInput(
        "type",
        "Type",
        choices = NULL,
        multiple = TRUE
      )
      
    ),
    
    column(
      3,
      
      selectInput(
        "recency",
        "Posted within",
        choices = c(
          "Last 20 minutes" = 20,
          "Last 40 minutes" = 40,
          "Last hour" = 60,
          "Last 3 hours" = 180,
          "Last 6 hours" = 360,
          "Last 12 hours" = 720,
          "Last 24 hours" = 1440,
          "Last 48 hours" = 2880,
          "Last 7 days" = 10080,
          "All records" = 0
        ),
        selected = 0
      )
      
    )
    
  ),
  
  hr(),
  
  # -----------------------------
  # Summary and refresh
  # -----------------------------
  
  fluidRow(
    column(
      3,
      h4(textOutput("record_count"))
    ),
    
    column(
      3,
      downloadButton(
        "download_csv",
        "Export CSV",
        icon = icon("download"),
        class = "btn-default"
      )
    ),
    
    column(
      3,
      textOutput("last_updated")
    ),
    
    
    column(
      3,
      actionButton(
        "refresh",
        "Refresh API",
        icon = icon("refresh"),
        class = "btn-primary"
      )
    ),
    
    
  ),
  
  hr(),
  
  # ==================================================
  # MAIN DISPLAY
  # ==================================================
  
  fluidRow(
    
    # LEFT COLUMN: TABLE
    
    column(
      width = 6,
      
      h4("Alerts"),
      
      DTOutput("alerts_table")
      
    ),
    
    # RIGHT COLUMN: MESSAGE
    
    column(
      width = 6,
      
      h4("Alert message"),
      
      wellPanel(
        
        style = "
          height: 650px;
          overflow-y: auto;
          background-color: #ffffff;
        ",
        
        uiOutput("message_display")
        
      )
      
    )
    
  )
  
)

# ==================================================
# 3. SERVER
# ==================================================

server <- function(input, output, session) {
  
  # ------------------------------------------------
  # Reactive storage
  # ------------------------------------------------
  
  alerts <- reactiveVal(NULL)
  
  last_refresh <- reactiveVal(NULL)
  
  selected_alert <- reactiveVal(NULL)
  
  # ------------------------------------------------
  # Load API data
  # ------------------------------------------------
  
  refresh_data <- function() {
    
    df <- load_alerts()
    
    alerts(df)
    
    last_refresh(Sys.time())
    
    selected_alert(NULL)
    
    # Update species filter
    
    updateSelectInput(
      session,
      "species",
      choices = sort(unique(
        na.omit(df$species)
      )),
      selected = character(0)
    )
    
    # Update type
    
    updateSelectInput(
      session,
      "type",
      choices = sort(unique(
        na.omit(df$type)
      )),
      selected = character(0)
    )
    
    # Update suburb filter
    
    updateSelectInput(
      session,
      "suburb",
      choices = stringr::str_to_title(sort(unique(
        na.omit(df$suburb))
      )),
      selected = character(0)
    )
    
  }
  
  # Initial API call
  
  observeEvent(TRUE, {
    
    refresh_data()
    
  }, once = TRUE)
  
  # Manual refresh
  
  observeEvent(input$refresh, {
    
    refresh_data()
    
  })
  
  # ------------------------------------------------
  # Filter data
  # ------------------------------------------------
  
  filtered_alerts <- reactive({
    
    req(alerts())
    
    df <- alerts()
    
    # Species filter
    
    if (length(input$species) > 0) {
      
      df <- df %>%
        filter(
          species %in% input$species
        )
      
    }
    
    # Suburb filter
    
    if (length(input$suburb) > 0) {
      
      df <- df %>%
        filter(
          suburb %in% input$suburb
        )
    }
    
    # Type filter
    
    if (length(input$type) > 0) {
      
      df <- df %>%
        filter(
          type %in% input$type
        )
      
    }
    
    
    # Time filter
    if (input$recency != 0) {
      cutoff <- Sys.time() -
        (as.numeric(input$recency) * 60)
      
      df <- df %>%
        filter(
          date_posted >= cutoff
        )
      
    }
    
    df
    
  })
  
  # ------------------------------------------------
  # Record count
  # ------------------------------------------------
  
  output$record_count <- renderText({
    
    paste(
      "Records displayed:",
      nrow(filtered_alerts())
    )
    
  })
  
  # ------------------------------------------------
  # Last API refresh
  # ------------------------------------------------
  
  output$last_updated <- renderText({
    
    req(last_refresh())
    
    paste(
      "API refreshed:",
      format(
        last_refresh(),
        "%d/%m/%Y %H:%M:%S",
        tz = "Australia/Sydney"
      )
    )
    
  })
  
  # ------------------------------------------------
  # Alerts table
  # ------------------------------------------------
  
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0(
        "wires_alerts_",
        format(Sys.time(), "%Y-%m-%d_%H%M", tz = "Australia/Sydney"),
        ".csv"
      )
    },
    content = function(file) {
      req(alerts())
      
      export_df <- alerts() |>
        dplyr::mutate(
          date_posted = format(
            date_posted,
            "%Y-%m-%d %H:%M:%S",
            tz = "Australia/Sydney"
          )
        )
      
      write.csv(export_df, file, row.names = FALSE)
    }
  )
  
  
  output$alerts_table <- DT::renderDT({
    
    df <- filtered_alerts() %>%
      arrange(desc(date_posted)) %>%
      select(
        id,
        date_posted,
        species,
        suburb,
        message.body
      )
    
    # Numeric timestamp for sorting
    df$sort_date <- as.numeric(df$date_posted)
    
    # Format date as Australian date/time
    df$date_posted <- format(
      df$date_posted,
      format = "%d/%m/%Y %H:%M:%S",
      tz = "Australia/Sydney"
    )
    
    # Build display dataframe
    display_df <- df %>%
      select(
        id,
        date_posted,
        species,
        suburb,
        sort_date,
        message.body
      )
    
    DT::datatable(
      display_df,
      rownames = FALSE,
      selection = "single",
      options = list(
        pageLength = 25,
        lengthMenu = c(10, 25, 50, 100),
        scrollX = TRUE,
        order = list(
          list(4, "desc")
        ),
        columnDefs = list(
          list(
            targets = c(4, 5),
            visible = FALSE,
            searchable = TRUE
          )
        )
      )
    )
    
  })
  
  # ------------------------------------------------
  # Capture selected alert
  # ------------------------------------------------
  
  observeEvent(
    input$alerts_table_rows_selected,
    {
      
      selected <- input$alerts_table_rows_selected
      
      if (length(selected) == 0) {
        
        selected_alert(NULL)
        
        return()
        
      }
      
      df <- filtered_alerts() %>%
        arrange(desc(date_posted))
      
      selected_alert(
        as.character(df$id[selected])
      )
      
    }
  )
  
  # ------------------------------------------------
  # Display selected alert message
  # ------------------------------------------------
  
  output$message_display <- renderUI({
    
    req(selected_alert())
    
    df <- alerts()
    
    message <- df %>%
      filter(
        as.character(id) == selected_alert()
      ) %>%
      slice(1) %>%
      pull(message.body)
    
    req(length(message) > 0)
    
    if (is.na(message) || !nzchar(message)) {
      
      return(
        p("No message available for this alert.")
      )
      
    }
    
    # Convert newline characters into HTML breaks

    formatted_message <- gsub(
      "\r\n|\r|\n",
      "<br>",
      message
    )
    
    HTML(formatted_message)
    
  })
  
}

# ==================================================
# 4. RUN APP
# ==================================================

shinyApp(
  ui = ui,
  server = server
)






