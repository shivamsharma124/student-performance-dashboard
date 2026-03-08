# ============================================================
#  Student Performance Dashboard — R Shiny
#  Dataset: students_dataset.csv (2000 students)
# ============================================================

# ── 1. Install / load packages ───────────────────────────────
install.packages(c(
  "shiny",
  "shinydashboard",
  "plotly",
  "dplyr",
  "tidyr",
  "DT"
))
# ── 2. Load & prepare data ───────────────────────────────────
library(shiny)
library(shinydashboard)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)
df <- read.csv("students_dataset.csv", stringsAsFactors = FALSE)
# Ensure numeric columns are numeric
num_cols <- c("CGPA", "Attendance_Percent",
              "Math_Marks", "Science_Marks", "English_Marks",
              "Programming_Marks", "Project_Marks", "Age")
df[num_cols] <- lapply(df[num_cols], as.numeric)

# Derived columns
df$Total_Marks <- rowSums(df[, c("Math_Marks","Science_Marks",
                                  "English_Marks","Programming_Marks",
                                  "Project_Marks")], na.rm = TRUE)
df$Avg_Marks   <- round(df$Total_Marks / 5, 1)

# Grade factor order
grade_levels <- c("F","D","C","B","A","A+","O")
df$Grade <- factor(df$Grade, levels = grade_levels)

# ── 3. UI ────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = tags$span(
      tags$img(src = "https://cdn-icons-png.flaticon.com/512/3135/3135755.png",
               height = "28px", style = "margin-right:8px;"),
      "Student Performance Dashboard"
    ),
    titleWidth = 320
  ),

  dashboardSidebar(
    width = 240,
    sidebarMenu(
      menuItem("Overview",        tabName = "overview",    icon = icon("tachometer-alt")),
      menuItem("Academic",        tabName = "academic",    icon = icon("graduation-cap")),
      menuItem("Marks Analysis",  tabName = "marks",       icon = icon("chart-bar")),
      menuItem("Attendance",      tabName = "attendance",  icon = icon("calendar-check")),
      menuItem("Student Table",   tabName = "table",       icon = icon("table"))
    ),
    hr(),
    # ── Global Filters ──
    tags$div(style = "padding: 0 15px;",
      tags$h5("Filters", style = "color:#aaa; font-size:13px; margin-bottom:6px;"),

      selectInput("fDept", "Department",
                  choices = c("All", sort(unique(df$Department))),
                  selected = "All"),

      selectInput("fYear", "Year of Study",
                  choices = c("All", sort(unique(df$Year_of_Study))),
s
      selectInput("fGender", "Gender",
                  choices = c("All", sort(unique(df$Gender))),
                  selected = "All"),

      sliderInput("fCGPA", "CGPA Range",
                  min = 5, max = 10, value = c(5, 10), step = 0.1),

      sliderInput("fAttend", "Attendance %",
                  min = 60, max = 100, value = c(60, 100), step = 1),

      actionButton("resetFilters", "Reset Filters",
                   class = "btn-sm btn-warning",
                   style = "margin-top:8px; width:100%;")
    )
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .small-box { border-radius: 8px !important; }
      .small-box .inner h3 { font-size: 28px; }
      .nav-tabs-custom > .nav-tabs > li.active { border-top-color: #3c8dbc; }
      .box { border-radius: 8px; }
      body { font-family: 'Segoe UI', sans-serif; }
    "))),

    tabItems(

      # ── TAB 1 : OVERVIEW ──────────────────────────────────
      tabItem(tabName = "overview",
        fluidRow(
          valueBoxOutput("vbTotal",      width = 3),
          valueBoxOutput("vbAvgCGPA",    width = 3),
          valueBoxOutput("vbScholar",    width = 3),
          valueBoxOutput("vbActive",     width = 3)
        ),
        fluidRow(
          box(title = "CGPA Distribution", status = "primary",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotCGPAhist", height = "310px")),
          box(title = "Students by Department", status = "info",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotDeptBar", height = "310px"))
        ),
        fluidRow(
          box(title = "Gender Distribution", status = "success",
              solidHeader = TRUE, width = 4, height = 350,
              plotlyOutput("plotGenderPie", height = "280px")),
          box(title = "Scholarship vs Non-Scholarship", status = "warning",
              solidHeader = TRUE, width = 4, height = 350,
              plotlyOutput("plotScholarPie", height = "280px")),
          box(title = "Status Distribution", status = "danger",
              solidHeader = TRUE, width = 4, height = 350,
              plotlyOutput("plotStatusPie", height = "280px"))
        )
      ),

      # ── TAB 2 : ACADEMIC ──────────────────────────────────
      tabItem(tabName = "academic",
        fluidRow(
          box(title = "Grade Distribution", status = "primary",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotGradeBar", height = "310px")),
          box(title = "CGPA by Department (Box)", status = "info",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotCGPAbox", height = "310px"))
        ),
        fluidRow(
          box(title = "Performance Category by Year", status = "success",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotPerfYear", height = "310px")),
          box(title = "CGPA vs Attendance", status = "warning",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotCGPAAttend", height = "310px"))
        )
      ),

      # ── TAB 3 : MARKS ANALYSIS ────────────────────────────
      tabItem(tabName = "marks",
        fluidRow(
          box(title = "Average Subject Marks by Department", status = "primary",
              solidHeader = TRUE, width = 12, height = 420,
              plotlyOutput("plotSubjectHeat", height = "350px"))
        ),
        fluidRow(
          box(title = "Subject Score Distribution", status = "info",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotSubjectViolin", height = "310px")),
          box(title = "Top 10 Students by Total Marks", status = "success",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotTop10", height = "310px"))
        )
      ),

      # ── TAB 4 : ATTENDANCE ────────────────────────────────
      tabItem(tabName = "attendance",
        fluidRow(
          box(title = "Attendance Distribution", status = "primary",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotAttendHist", height = "310px")),
          box(title = "Avg Attendance by Department", status = "info",
              solidHeader = TRUE, width = 6, height = 380,
              plotlyOutput("plotAttendDept", height = "310px"))
        ),
        fluidRow(
          box(title = "Attendance vs CGPA (Scatter)", status = "warning",
              solidHeader = TRUE, width = 12, height = 420,
              plotlyOutput("plotAttendCGPA", height = "350px"))
        )
      ),

      # ── TAB 5 : DATA TABLE ────────────────────────────────
      tabItem(tabName = "table",
        box(title = "Student Records", status = "primary",
            solidHeader = TRUE, width = 12,
            DTOutput("studentTable"))
      )
    )
  )
)

# ── 4. SERVER ────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Reactive filtered data ──
  fdf <- reactive({
    d <- df
    if (input$fDept   != "All") d <- d[d$Department   == input$fDept,   ]
    if (input$fYear   != "All") d <- d[d$Year_of_Study == as.integer(input$fYear), ]
    if (input$fGender != "All") d <- d[d$Gender        == input$fGender, ]
    d <- d[d$CGPA              >= input$fCGPA[1]    & d$CGPA              <= input$fCGPA[2],   ]
    d <- d[d$Attendance_Percent >= input$fAttend[1]  & d$Attendance_Percent <= input$fAttend[2], ]
    d
  })

  # Reset filters
  observeEvent(input$resetFilters, {
    updateSelectInput(session, "fDept",   selected = "All")
    updateSelectInput(session, "fYear",   selected = "All")
    updateSelectInput(session, "fGender", selected = "All")
    updateSliderInput(session, "fCGPA",   value = c(5, 10))
    updateSliderInput(session, "fAttend", value = c(60, 100))
  })

  # ── Value Boxes ──
  output$vbTotal   <- renderValueBox(
    valueBox(nrow(fdf()), "Total Students", icon = icon("users"), color = "blue"))
  output$vbAvgCGPA <- renderValueBox(
    valueBox(round(mean(fdf()$CGPA, na.rm=T), 2), "Avg CGPA",
             icon = icon("star"), color = "green"))
  output$vbScholar <- renderValueBox(
    valueBox(sum(fdf()$Scholarship == "Yes", na.rm=T), "Scholarship Students",
             icon = icon("award"), color = "yellow"))
  output$vbActive  <- renderValueBox(
    valueBox(sum(fdf()$Status == "Active", na.rm=T), "Active Students",
             icon = icon("check-circle"), color = "teal"))

  # ── Overview plots ──
  output$plotCGPAhist <- renderPlotly({
    plot_ly(fdf(), x = ~CGPA, type = "histogram", nbinsx = 30,
            marker = list(color = "#3c8dbc", line = list(color = "white", width = 0.5))) %>%
      layout(xaxis = list(title = "CGPA"), yaxis = list(title = "Count"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotDeptBar <- renderPlotly({
    d <- fdf() %>% count(Department) %>% arrange(desc(n))
    plot_ly(d, x = ~reorder(Department, n), y = ~n, type = "bar",
            marker = list(color = "#00a65a")) %>%
      layout(xaxis = list(title = "", tickangle = -35),
             yaxis = list(title = "Count"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  pie_plot <- function(col, title_txt) {
    renderPlotly({
      d <- fdf() %>% count(.data[[col]])
      plot_ly(d, labels = ~.data[[col]], values = ~n, type = "pie",
              textinfo = "label+percent",
              marker = list(line = list(color = "white", width = 1))) %>%
        layout(showlegend = TRUE, plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
    })
  }
  output$plotGenderPie  <- pie_plot("Gender",      "Gender")
  output$plotScholarPie <- pie_plot("Scholarship", "Scholarship")
  output$plotStatusPie  <- pie_plot("Status",      "Status")

  # ── Academic plots ──
  output$plotGradeBar <- renderPlotly({
    d <- fdf() %>% count(Grade) %>% arrange(Grade)
    plot_ly(d, x = ~Grade, y = ~n, type = "bar",
            marker = list(color = "#605ca8")) %>%
      layout(xaxis = list(title = "Grade"), yaxis = list(title = "Count"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotCGPAbox <- renderPlotly({
    plot_ly(fdf(), x = ~Department, y = ~CGPA, type = "box",
            fillcolor = "rgba(60,141,188,0.4)",
            line = list(color = "#3c8dbc")) %>%
      layout(xaxis = list(title = "", tickangle = -35),
             yaxis = list(title = "CGPA"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotPerfYear <- renderPlotly({
    d <- fdf() %>% count(Year_of_Study, Performance)
    plot_ly(d, x = ~as.factor(Year_of_Study), y = ~n, color = ~Performance,
            type = "bar", barmode = "stack") %>%
      layout(xaxis = list(title = "Year of Study"),
             yaxis = list(title = "Count"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotCGPAAttend <- renderPlotly({
    plot_ly(fdf(), x = ~Attendance_Percent, y = ~CGPA,
            color = ~Department, type = "scatter", mode = "markers",
            marker = list(size = 5, opacity = 0.6),
            text = ~paste("ID:", Student_ID, "<br>Name:", First_Name, Last_Name)) %>%
      layout(xaxis = list(title = "Attendance %"),
             yaxis = list(title = "CGPA"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  # ── Marks plots ──
  output$plotSubjectHeat <- renderPlotly({
    d <- fdf() %>%
      group_by(Department) %>%
      summarise(Math = mean(Math_Marks, na.rm=T),
                Science = mean(Science_Marks, na.rm=T),
                English = mean(English_Marks, na.rm=T),
                Programming = mean(Programming_Marks, na.rm=T),
                Project = mean(Project_Marks, na.rm=T)) %>%
      pivot_longer(-Department, names_to = "Subject", values_to = "Avg")

    plot_ly(d, x = ~Subject, y = ~Department, z = ~round(Avg, 1),
            type = "heatmap", colorscale = "Blues",
            text = ~round(Avg, 1), texttemplate = "%{text}") %>%
      layout(xaxis = list(title = "Subject"),
             yaxis = list(title = ""),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotSubjectViolin <- renderPlotly({
    subjects <- c("Math_Marks","Science_Marks","English_Marks",
                  "Programming_Marks","Project_Marks")
    d <- fdf() %>%
      select(all_of(subjects)) %>%
      pivot_longer(everything(), names_to = "Subject", values_to = "Marks") %>%
      mutate(Subject = gsub("_Marks","",Subject))

    plot_ly(d, x = ~Subject, y = ~Marks, type = "violin",
            box = list(visible = TRUE),
            meanline = list(visible = TRUE),
            fillcolor = "rgba(0,166,90,0.4)",
            line = list(color = "#00a65a")) %>%
      layout(xaxis = list(title = "Subject"),
             yaxis = list(title = "Marks"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotTop10 <- renderPlotly({
    d <- fdf() %>%
      arrange(desc(Total_Marks)) %>%
      head(10) %>%
      mutate(Name = paste(First_Name, Last_Name))
    plot_ly(d, x = ~Total_Marks, y = ~reorder(Name, Total_Marks),
            type = "bar", orientation = "h",
            marker = list(color = "#f39c12")) %>%
      layout(xaxis = list(title = "Total Marks"),
             yaxis = list(title = ""),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  # ── Attendance plots ──
  output$plotAttendHist <- renderPlotly({
    plot_ly(fdf(), x = ~Attendance_Percent, type = "histogram", nbinsx = 30,
            marker = list(color = "#dd4b39", line = list(color = "white", width = 0.5))) %>%
      layout(xaxis = list(title = "Attendance %"), yaxis = list(title = "Count"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotAttendDept <- renderPlotly({
    d <- fdf() %>%
      group_by(Department) %>%
      summarise(Avg_Attend = round(mean(Attendance_Percent, na.rm=T), 1)) %>%
      arrange(desc(Avg_Attend))
    plot_ly(d, x = ~reorder(Department, Avg_Attend), y = ~Avg_Attend,
            type = "bar", marker = list(color = "#00c0ef")) %>%
      layout(xaxis = list(title = "", tickangle = -35),
             yaxis = list(title = "Avg Attendance %", range = c(75, 100)),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  output$plotAttendCGPA <- renderPlotly({
    plot_ly(fdf(), x = ~Attendance_Percent, y = ~CGPA,
            color = ~Performance, type = "scatter", mode = "markers",
            marker = list(size = 6, opacity = 0.55),
            text = ~paste(First_Name, Last_Name, "<br>Dept:", Department)) %>%
      layout(xaxis = list(title = "Attendance %"),
             yaxis = list(title = "CGPA"),
             plot_bgcolor = "#f9f9f9", paper_bgcolor = "#f9f9f9")
  })

  # ── Data Table ──
  output$studentTable <- renderDT({
    cols <- c("Student_ID","First_Name","Last_Name","Gender","Age",
              "Course","Department","Year_of_Study","CGPA",
              "Attendance_Percent","Grade","Performance",
              "Total_Marks","Scholarship","Status")
    datatable(
      fdf()[, cols],
      filter = "top",
      options = list(pageLength = 15, scrollX = TRUE,
                     dom = "Bfrtip", buttons = c("csv","excel")),
      rownames = FALSE,
      class = "stripe hover compact"
    ) %>%
      formatStyle("CGPA",
        background = styleColorBar(c(5,10), "#3c8dbc"),
        backgroundSize = "100% 80%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center") %>%
      formatStyle("Attendance_Percent",
        background = styleColorBar(c(60,100), "#00a65a"),
        backgroundSize = "100% 80%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center") %>%
      formatStyle("Performance",
        color = styleEqual(
          c("Excellent","Good","Average","Poor"),
          c("#00a65a","#3c8dbc","#f39c12","#dd4b39")),
        fontWeight = "bold")
  })
}

# ── 5. Run ───────────────────────────────────────────────────
shinyApp(ui, server)

