library(shiny)
library(googlesheets4)
library(officer)
library(dplyr)
library(DT)
library(bslib)

# --- Configuration ---
DATABASE_SHEET_URL <- "https://docs.google.com/spreadsheets/d/1tEcT0rZHxCL_IWJYSFC0s7WzGkjAQ51TeLoV478OD5o/edit"

# --- Authentication ---
KEY_FILE <- "service-account.json"
if (file.exists(KEY_FILE)) {
    gs4_auth(path = KEY_FILE)
} else {
    gs4_auth()
}

# Define UI
ui <- fluidPage(
    theme = bs_theme(version = 5, bootswatch = "zephyr", primary = "#3498db"),
    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
        tags$link(href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap", rel = "stylesheet"),
        tags$script(src = "app.js")
    ),
    div(
        class = "app-container",
        # Header
        div(
            class = "app-header",
            div(
                class = "app-title",
                h1("Distribution List Manager"),
                p("Build and export your distribution lists efficiently.")
            ),
            div(
                style = "display: flex; gap: 10px;",
                actionButton("add_manual_btn", "Create New Entry", icon = icon("plus"), class = "btn-custom btn-outline-custom"),
                downloadButton("download_doc", "Export to Word", class = "btn-custom btn-primary-custom")
            )
        ),
        fluidRow(
            # Database Column
            column(
                6,
                div(
                    class = "panel-card",
                    div(
                        class = "panel-header",
                        h2(class = "panel-title", icon("database"), " Organization Database"),
                        div(
                            actionButton("add_to_list", "Add Selected", icon = icon("arrow-right"), class = "btn-custom btn-primary-custom")
                        )
                    ),
                    div(
                        style = "position: relative; min-height: 200px;",
                        div(
                            id = "db_loading",
                            class = "loading-overlay",
                            div(class = "spinner")
                        ),
                        DTOutput("db_table")
                    )
                )
            ),
            # Selection Column
            column(
                6,
                div(
                    class = "panel-card",
                    div(
                        class = "panel-header",
                        h2(class = "panel-title", icon("list-alt"), " Your Distribution List"),
                        div(
                            actionButton("remove_selected", "Clear Selected", icon = icon("trash"), class = "btn-custom btn-outline-custom", style = "color: #e74c3c; border-color: #e74c3c;")
                        )
                    ),
                    conditionalPanel(
                        condition = "output.has_selection",
                        DTOutput("selection_table")
                    ),
                    conditionalPanel(
                        condition = "!output.has_selection",
                        div(
                            class = "empty-state",
                            icon("clipboard-list"),
                            h5("Your list is empty"),
                            p("Select organizations from the database or create new ones.")
                        )
                    )
                )
            )
        )
    )
)

# Define Server
server <- function(input, output, session) {
    rv <- reactiveValues(
        selection = data.frame(
            Position = character(),
            Organization = character(),
            Location = character(),
            stringsAsFactors = FALSE
        )
    )

    # Load Database
    dataset <- reactive({
        tryCatch(
            {
                df <- read_sheet(DATABASE_SHEET_URL)
                # Add ID for selection tracking and select needed columns
                df %>%
                    mutate(ID = as.character(row_number())) %>%
                    select(ID, Position, Organization, Location)
            },
            error = function(e) {
                showNotification(paste("Database Error:", e$message), type = "error")
                return(data.frame(ID = character(), Position = "Error", Organization = "Connection Failed", Location = ""))
            }
        )
    })

    # Render Database Table

    output$db_table <- renderDT({
        req(dataset())

        # Create display DF with checkbox HTML
        df_view <- dataset() %>%
            mutate(Select = paste0('<div class="custom-checkbox-container"><input type="checkbox" class="custom-checkbox" value="', ID, '"></div>')) %>%
            select(Select, Organization)

        datatable(
            df_view,
            escape = FALSE, # Allow HTML for checkboxes
            selection = "none",
            options = list(
                pageLength = 10,
                dom = "ftip",
                language = list(search = "Search database:"),
                lengthChange = FALSE,
                columnDefs = list(
                    list(orderable = FALSE, targets = 0),
                    list(className = "dt-center", targets = 0)
                ),
                order = list(list(1, "asc"))
            ),
            rownames = FALSE,
            class = "cell-border stripe hover display"
        )
    })

    # Add to List Logic
    observeEvent(input$add_to_list, {
        req(dataset())
        selected_ids <- input$db_selected_ids

        if (is.null(selected_ids) || length(selected_ids) == 0) {
            showNotification("Please select items first.", type = "warning")
            return()
        }

        items_to_add <- dataset() %>%
            filter(ID %in% selected_ids) %>%
            select(Position, Organization, Location)

        rv$selection <- distinct(rbind(rv$selection, items_to_add))

        showNotification(paste("Added", nrow(items_to_add), "items."), type = "message")

        # Clear selection in JS
        session$sendCustomMessage("clear_selection", list())
    })

    # Manual Entry Logic
    observeEvent(input$add_manual_btn, {
        showModal(modalDialog(
            title = "Create New Entry",
            textInput("manual_pos", "Position"),
            textInput("manual_org", "Organization"),
            textInput("manual_loc", "Location"),
            footer = tagList(
                modalButton("Cancel"),
                actionButton("save_manual", "Add", class = "btn-primary-custom")
            ),
            easyClose = TRUE
        ))
    })

    observeEvent(input$save_manual, {
        req(input$manual_pos, input$manual_org, input$manual_loc)
        new_entry <- data.frame(
            Position = input$manual_pos,
            Organization = input$manual_org,
            Location = input$manual_loc,
            stringsAsFactors = FALSE
        )
        rv$selection <- distinct(rbind(rv$selection, new_entry))
        removeModal()
    })

    # Remove Logic
    observeEvent(input$remove_selected, {
        req(rv$selection)
        selected_indices <- input$selection_table_rows_selected
        if (!is.null(selected_indices)) {
            rv$selection <- rv$selection[-selected_indices, , drop = FALSE]
        }
    })

    # Selection Table Output
    output$has_selection <- reactive({
        nrow(rv$selection) > 0
    })
    outputOptions(output, "has_selection", suspendWhenHidden = FALSE)

    output$selection_table <- renderDT({
        datatable(rv$selection,
            selection = "multiple",
            options = list(dom = "t", scrollY = "400px", paging = FALSE),
            rownames = FALSE, class = "cell-border stripe"
        )
    })

    # --- EXPORT HANDLER ---
    output$download_doc <- downloadHandler(
        filename = function() {
            paste("distribution-list-", Sys.Date(), ".docx", sep = "")
        },
        content = function(file) {
            req(nrow(rv$selection) > 0)

            doc <- read_docx()
            doc <- body_add_par(doc, "Distribution List", style = "heading 1")
            doc <- body_add_par(doc, paste("Generated on:", Sys.Date()), style = "Normal")
            doc <- body_add_par(doc, "", style = "Normal")

            for (i in 1:nrow(rv$selection)) {
                doc <- body_add_par(doc, paste0(i, ". The ", rv$selection$Position[i]), style = "Normal")
                doc <- body_add_par(doc, rv$selection$Organization[i], style = "Normal")
                doc <- body_add_par(doc, rv$selection$Location[i], style = "Normal")
                doc <- body_add_par(doc, "", style = "Normal")
            }

            print(doc, target = file)
        }
    )
}

shinyApp(ui = ui, server = server)
