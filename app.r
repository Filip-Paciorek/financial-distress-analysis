library(shiny)
library(rpart) 
library(rpart.plot)


dane <- readRDS("data/processed/clean_5th_year.rds")


model <- rpart(class ~ ., data = dane, method = "class") 

# --- INTERFEJS UŻYTKOWNIKA (UI) ---
ui <- fluidPage(
  titlePanel("Analiza i Kalkulator Ryzyka Bankructwa (Polska)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Parametry hipotetycznej firmy:"),
      p("Dostosuj suwaki, aby sprawdzić, czy firma o takich parametrach zbankrutuje według naszego modelu."),
      
      # Używamy 4 kluczowych wskaźników z danych Filipa
      sliderInput("zmienna1", "Zysk netto / Aktywa ogółem (Rentowność)", 
                  min = -2, max = 2, value = 0, step = 0.1),
      
      sliderInput("zmienna2", "Zobowiązania / Aktywa (Zadłużenie)", 
                  min = 0, max = 5, value = 0.5, step = 0.1),
      
      sliderInput("zmienna3", "Kapitał obrotowy / Aktywa (Płynność)", 
                  min = -2, max = 2, value = 0.2, step = 0.1),
      
      sliderInput("zmienna4", "Sprzedaż / Aktywa (Rotacja)", 
                  min = 0, max = 10, value = 1, step = 0.1)
    ),
    
    mainPanel(
      h3("Werdykt modelu:"),
      h2(textOutput("wynik"), style="color:blue"),
      br(),
      h4("Drzewo Decyzyjne - struktura danych:"),
      plotOutput("drzewo")
    )
  )
)

# --- LOGIKA SERWERA (SERVER) ---
server <- function(input, output) {
  
  # Logika oceny ryzyka na podstawie suwaków
  output$wynik <- renderText({
    # Tutaj Filip podepnie model pod Twoje suwaki
    "Model w trakcie optymalizacji przez analityka... Zmień parametry po lewej, by testować."
  })
  
  # Rysowanie struktury modelu
  output$drzewo <- renderPlot({
    rpart.plot(model, main="Jakie wskaźniki decydują o upadku?")
  })
}

shinyApp(ui = ui, server = server)