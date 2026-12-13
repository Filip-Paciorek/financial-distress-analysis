library(shiny)
library(ggplot2)
library(rpart)
library(rpart.plot)

# 1. Wczytanie wyczyszczonych danych Filipa
dane <- readRDS("data/processed/clean_5th_year.rds")

# 2. Tymczasowy model drzewa na 4 zmiennych z suwaków (do podmiany przez Filipa)
model_temp <- rpart(
  class ~ net_profit_to_total_assets +
    total_liabilities_to_total_assets +
    working_capital_to_total_assets +
    sales_to_total_assets,
  data = dane,
  method = "class",
  control = rpart.control(maxdepth = 3)
)

# --- INTERFEJS UŻYTKOWNIKA (UI) ---
ui <- navbarPage(
  title = "Analiza Bankructw (Polska)",
  
  # ZAKŁADKA 1: ANALIZA DANYCH (EDA)
  tabPanel(
    "Analiza Danych",
    sidebarLayout(
      sidebarPanel(
        h4("Eksploracja wskaźników"),
        p("Wybierz wskaźnik finansowy, aby porównać rozkład dla firm zdrowych i bankrutów."),
        selectInput(
          inputId = "wybrany_wskaznik",
          label = "Wskaźnik finansowy:",
          choices = c(
            "Płynność bieżąca (Current Ratio)" = "current_ratio",
            "Zysk netto / Aktywa (ROA)" = "net_profit_to_total_assets",
            "Zobowiązania / Aktywa (Zadłużenie)" = "total_liabilities_to_total_assets",
            "Kapitał obrotowy / Aktywa" = "working_capital_to_total_assets",
            "Zyski zatrzymane / Aktywa" = "retained_earnings_to_total_assets",
            "EBIT / Aktywa" = "ebit_to_total_assets",
            "Sprzedaż / Aktywa (Rotacja)" = "sales_to_total_assets"
          )
        )
      ),
      mainPanel(
        h4("Rozkład wybranego wskaźnika (Zdrowe vs Bankruci)"),
        plotOutput("wykres_eda", height = "450px")
      )
    )
  ),
  
  # ZAKŁADKA 2: KALKULATOR RYZYKA
  tabPanel(
    "Kalkulator Ryzyka",
    sidebarLayout(
      sidebarPanel(
        h4("Parametry hipotetycznej firmy"),
        p("Dostosuj suwaki, aby oszacować ryzyko bankructwa."),
        
        sliderInput("net_profit_to_total_assets", "Zysk netto / Aktywa (ROA)",
                    min = -1, max = 1, value = 0.05, step = 0.05),
        
        sliderInput("total_liabilities_to_total_assets", "Zobowiązania / Aktywa (Zadłużenie)",
                    min = 0, max = 3, value = 0.5, step = 0.05),
        
        sliderInput("working_capital_to_total_assets", "Kapitał obrotowy / Aktywa (Płynność)",
                    min = -1.5, max = 1.5, value = 0.2, step = 0.05),
        
        sliderInput("sales_to_total_assets", "Sprzedaż / Aktywa (Rotacja)",
                    min = 0, max = 5, value = 1.2, step = 0.1)
      ),
      mainPanel(
        wellPanel(
          h4("Werdykt modelu:"),
          uiOutput("wynik_box")
        ),
        h4("Uproszczona logika modelu (Drzewo Decyzyjne)"),
        plotOutput("drzewo", height = "420px")
      )
    )
  )
)

# --- LOGIKA SERWERA (SERVER) ---
server <- function(input, output) {
  
  # Wykres gęstości w stylu EDA_2.R Filipa
  output$wykres_eda <- renderPlot({
    ggplot(dane, aes(x = .data[[input$wybrany_wskaznik]],
                     fill = as.factor(class),
                     color = as.factor(class))) +
      geom_density(alpha = 0.4, linewidth = 1) +
      scale_fill_manual(
        values = c("0" = "skyblue", "1" = "red"),
        name = "Status Firmy",
        labels = c("0" = "Zdrowa", "1" = "Bankrut")
      ) +
      scale_color_manual(
        values = c("0" = "blue", "1" = "red"),
        name = "Status Firmy",
        labels = c("0" = "Zdrowa", "1" = "Bankrut")
      ) +
      coord_cartesian(xlim = c(-1.5, 4)) +
      theme_minimal(base_size = 13) +
      labs(x = input$wybrany_wskaznik, y = "Gęstość")
  })
  
  # Predykcja na żywo z suwaków (Filip może tu podmienić model_temp na swój Random Forest)
  output$wynik_box <- renderUI({
    nowa_firma <- data.frame(
      net_profit_to_total_assets = input$net_profit_to_total_assets,
      total_liabilities_to_total_assets = input$total_liabilities_to_total_assets,
      working_capital_to_total_assets = input$working_capital_to_total_assets,
      sales_to_total_assets = input$sales_to_total_assets
    )
    
    prawd_bankructwa <- predict(model_temp, newdata = nowa_firma, type = "prob")[, "1"]
    procent <- round(prawd_bankructwa * 100, 1)
    
    if (prawd_bankructwa >= 0.15) {
      tags$h3(
        paste0("Wysokie ryzyko bankructwa (szacowane ryzyko: ", procent, "%)"),
        style = "color: #c0392b; font-weight: bold;"
      )
    } else {
      tags$h3(
        paste0("Firma w bezpiecznej strefie (szacowane ryzyko: ", procent, "%)"),
        style = "color: #27ae60; font-weight: bold;"
      )
    }
  })
  
  # Wykres drzewa w stylu modeling.R Filipa
  output$drzewo <- renderPlot({
    rpart.plot(
      model_temp,
      type = 4,
      extra = 104,
      box.palette = c("skyblue", "pink"),
      shadow.col = "gray",
      branch.lty = 3,
      main = "Jakie wskaźniki decydują o upadku?"
    )
  })
}

shinyApp(ui = ui, server = server)