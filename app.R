#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Convertidor de Automatas chidos 100% free"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            textAreaInput( inputId = "grammar_input", 
                           label = "Mete aqui tu problema",
                           # Por defecto
                           value = "S -> aA\nA -> a", 
                           rows = 10
                           )
          ),
        
        # Show a plot of the generated distribution
        mainPanel(
          # Aqui mostrara el texto dinamico de si es determinista o no
          h4(textOutput("status_determinismo")),
          
          hr(), # Una línea divisoria visual
          
          # Cambia el nombre del plotOutput
          plotOutput("automataPlot")
        )
    )   
)

# -------------------------------------------------------------------
# |                   SERVER                                        |
# -------------------------------------------------------------------

server <- function(input, output) {
  
  # 1. EXPRESIÓN REACTIVA: Procesa el texto cada vez que cambia
  # Fijate que le asignamos el bloque a una variable llamada 'datos_automata'
  datos_automata <- reactive({
    
    # IMPORTANTE: Aquí leemos el input en tiempo real
    texto <- input$grammar_input
    
    # Separamos por saltos de línea y limpiamos espacios vacíos
    lineas <- unlist(strsplit(texto, "\n"))
    lineas <- trimws(lineas)
    lineas <- lineas[lineas != ""]
    
    # Creamos las listas vacías para guardar lo que descubramos
    orígenes <- c()
    destinos <- c()
    etiquetas <- c()
    
    # Tu ciclo for idéntico, pero ahora vive dentro del entorno reactivo
    for (linea in lineas) {
      # Validamos rápido que la línea contenga un "->" para evitar que truene si el usuario escribe incompleto
      if (grepl("->", linea)) {
        partes <- unlist(strsplit(linea, "->"))
        izq <- trimws(partes[1]) 
        der <- trimws(partes[2]) 
        
        origen <- izq
        largo_der <- nchar(der)
        
        if (largo_der == 1) {
          etiqueta <- der
          destino  <- "Z"
        } else if (largo_der == 2) {
          etiqueta <- substr(der, 1, 1)
          destino  <- substr(der, 2, 2)
        }
        
        orígenes  <- c(orígenes, origen)
        etiquetas <- c(etiquetas, etiqueta)
        destinos  <- c(destinos, destino)
      }
    }
    
    # Creamos la tabla final
    tabla_transiciones <- data.frame(
      from  = orígenes,
      to    = destinos,
      label = etiquetas,
      stringsAsFactors = FALSE
    )
    
    # El bloque reactivo SIEMPRE debe retornar el objeto final
    return(tabla_transiciones)
  })
  
  
  # 2. OUTPUT DEL TEXTO: Muestra cuántas reglas hay en la tabla
  output$status_determinismo <- renderText({
    # Para llamar a una expresión reactiva, se usan PARÉNTESIS como si fuera una función: datos_automata()
    tabla <- datos_automata()
    
    num_reglas <- nrow(tabla)
    
    paste("Tabla procesada con éxito. Filas detectadas:", num_reglas)
  })
  
  
  # 3. OUTPUT DEL GRÁFICO (Temporalmente una prueba)
  output$automataPlot <- renderPlot({
    # También podemos jalar la tabla aquí adentro si queremos usarla
    tabla <- datos_automata()
    
    plot(1:10, main = "Siguiente clase: Usar igraph con la tabla")
  })
  
}

# Run the application 
shinyApp(ui = ui, server = server)
