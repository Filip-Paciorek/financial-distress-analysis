#load packages
packages <- c("shiny", "ggplot2", "rpart", "rpart.plot", "here", "ranger")
missing <- packages[!(packages %in% installed.packages()[, "Package"])]

if (length(missing) > 0) {
  install.packages(missing)
}
lapply(packages, library, character.only = TRUE)

#load the dataset
dane <- readRDS(here("data", "processed", "clean_5th_year.rds"))
dane$class <- as.factor(dane$class)

#random forest model for live risk prediction on 4 slider variables
set.seed(42)
model_rf <- ranger(
  class ~ net_profit_to_total_assets +
    total_liabilities_to_total_assets +
    working_capital_to_total_assets +
    sales_to_total_assets,
  data = dane,
  probability = TRUE,
  num.trees = 200,
  class.weights = c("0" = 1, "1" = 15)
)

#simplified decision tree model for visualization
model_tree <- rpart(
  class ~ net_profit_to_total_assets +
    total_liabilities_to_total_assets +
    working_capital_to_total_assets +
    sales_to_total_assets,
  data = dane,
  method = "class",
  control = rpart.control(maxdepth = 3)
)

#user interface (UI)
ui <- navbarPage(
  title = "Analiza Bankructw (Polska)",
  
  #tab 1: exploratory data analysis (EDA)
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
        plotOutput("wykres_eda", height = "450px"),
        wellPanel(
          strong("Opis wykresu:"),
          textOutput("opis_wykresu")
        )
      )
    )
  ),
  
  #tab 2: bankruptcy risk calculator
  tabPanel(
    "Kalkulator Ryzyka",
    sidebarLayout(
      sidebarPanel(
        h4("Parametry hipotetycznej firmy"),
        p("Dostosuj suwaki, aby oszacować ryzyko bankructwa (model Random Forest)."),
        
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
          h4("Werdykt modelu (Random Forest):"),
          uiOutput("wynik_box")
        ),
        h4("Uproszczona logika podziału (Drzewo Decyzyjne)"),
        plotOutput("drzewo", height = "420px"),
        p("Opis wykresu: Drzewo pokazuje uproszczoną ścieżkę decyzji – w każdym kafelku widać przewidywaną klasę (0 = zdrowa, 1 = bankrut), udział obu klas oraz procent firm z bazy trafiających do danej gałęzi.")
      )
    )
  )
)

#server logic
server <- function(input, output) {
  
  #density plot for selected financial ratio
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
      scale_x_continuous(
        limits = quantile(dane[[input$wybrany_wskaznik]], probs = c(0.02, 0.98), na.rm = TRUE)
      ) +
      theme_minimal(base_size = 13) +
      labs(x = input$wybrany_wskaznik, y = "Gęstość")
  })
  
  #dynamic description for selected financial ratio plot
  output$opis_wykresu <- renderText({
    switch(
      input$wybrany_wskaznik,
      "current_ratio" = "Szczyt rozkładu dla bankrutów jest wyraźnie przesunięty w lewo (bliżej zera) niż dla firm zdrowych. Oznacza to częstsze problemy z bieżącą płynnością, choć oba rozkłady mocno się nakładają.",
      "net_profit_to_total_assets" = "Bankruci znacznie częściej osiągają ujemną rentowność aktywów (ROA < 0), podczas gdy rozkład firm zdrowych skupia się głównie po dodatniej stronie osi.",
      "total_liabilities_to_total_assets" = "Rozkład zadłużenia dla bankrutów jest wyraźnie przesunięty w prawo – upadające firmy mają przeciętnie znacznie wyższy udział zobowiązań w aktywach niż firmy zdrowe.",
      "working_capital_to_total_assets" = "Ponad połowa bankrutów ma ujemny kapitał obrotowy (wartości poniżej 0), podczas gdy zdecydowana większość firm zdrowych utrzymuje dodatnią poduszkę płynności.",
      "retained_earnings_to_total_assets" = "Firmy zdrowe są skupione blisko zera i po stronie dodatniej, natomiast u bankrutów widać wyraźny lewy ogon (ujemne zyski zatrzymane), oznaczający kumulację strat z lat ubiegłych.",
      "ebit_to_total_assets" = "Zysk operacyjny względem aktywów (EBIT/Aktywa) u bankrutów jest wyraźnie przesunięty w stronę wartości ujemnych, co świadczy o problemach z rentownością podstawowej działalności.",
      "sales_to_total_assets" = "Firmy zdrowe tworzą wysoką, wąską iglicę (stabilna rotacja aktywów), natomiast rozkład bankrutów jest bardziej płaski i rozlany, co wskazuje na większą niestabilność sprzedaży."
    )
  })
  
  #live bankruptcy risk prediction from sliders using random forest
  output$wynik_box <- renderUI({
    nowa_firma <- data.frame(
      net_profit_to_total_assets = input$net_profit_to_total_assets,
      total_liabilities_to_total_assets = input$total_liabilities_to_total_assets,
      working_capital_to_total_assets = input$working_capital_to_total_assets,
      sales_to_total_assets = input$sales_to_total_assets
    )
    
    prawd_bankructwa <- predict(model_rf, data = nowa_firma)$predictions[, "1"]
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
  
  #decision tree visualization
  output$drzewo <- renderPlot({
    rpart.plot(
      model_tree,
      type = 4,
      extra = 104,
      box.palette = c("skyblue", "pink"),
      shadow.col = "gray",
      branch.lty = 3,
      main = "Jakie wskaźniki decydują o upadku?"
    )
  })
}

#run the application
shinyApp(ui = ui, server = server)