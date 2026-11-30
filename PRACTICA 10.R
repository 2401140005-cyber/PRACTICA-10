# ============================================================
# TABLERO SHINY | POBLACIÓN DE HIDALGO
# ============================================================

# 1. INSTALAR Y CARGAR LOS PAQUETES ---------------------------

paquetes <- c("shiny", "leaflet", "sf", "readxl", "htmltools")
faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(faltantes) > 0) {
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}

library(shiny)
library(leaflet)
library(sf)
library(readxl)


# 2. LEER LA BASE DE DATOS Y EL MAPA --------------------------

buscar_archivo <- function(nombre) {
  rutas <- c(nombre, file.path("..", nombre))
  rutas[file.exists(rutas)][1]
}

excel <- buscar_archivo("Poblacion_Hidalgo.xlsx")

if (is.na(excel)) {
  stop(
    "Sube Poblacion_Hidalgo.xlsx a la carpeta donde guardaste app.R.",
    call. = FALSE
  )
}

datos <- read_excel(excel, sheet = "Municipios")
archivo_mapa <- buscar_archivo("hidalgo.geojson")

if (is.na(archivo_mapa)) {
  temporal <- tempfile(fileext = ".geojson")
  
  download.file(
    url = "https://gaia.inegi.org.mx/wscatgeo/v2/geo/mgem/13",
    destfile = temporal,
    mode = "wb",
    quiet = TRUE
  )
  
  mapa <- st_read(temporal, quiet = TRUE)
  mapa$Clave <- as.character(mapa$cvegeo)
  mapa <- st_transform(mapa["Clave"], 4326)
  
  st_write(mapa, "hidalgo.geojson", quiet = TRUE)
  
} else {
  mapa <- st_read(archivo_mapa, quiet = TRUE)
}

# Unir cada municipio del mapa con su fila del Excel
datos$Clave <- as.character(datos$Clave)
mapa$Clave <- as.character(mapa$Clave)

stopifnot(
  nrow(datos) == 84,
  nrow(mapa) == 84,
  !anyDuplicated(datos$Clave),
  !anyDuplicated(mapa$Clave),
  setequal(datos$Clave, mapa$Clave)
)

fila <- match(mapa$Clave, datos$Clave)

mapa$Municipio <- datos$Municipio[fila]
mapa$Mujeres <- datos$Mujeres[fila]
mapa$Hombres <- datos$Hombres[fila]
mapa$Total <- mapa$Mujeres + mapa$Hombres

numero <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

porcentaje <- function(cantidad, total) {
  sprintf("%.1f%%", 100 * cantidad / total)
}


# 3. DISEÑAR LAS TARJETAS Y EL MAPA ---------------------------

estilos <- "
  body {
    background: #f3f5fa;
    color: #252944;
    font-family: 'Segoe UI', Arial, sans-serif;
  }

  .tablero {
    max-width: 1150px;
    margin: 22px auto;
  }

  .cabecera {
    background: linear-gradient(110deg, #30244e, #624579);
    color: white;
    padding: 22px 28px;
    border-radius: 18px;
  }

  .cabecera h1 {
    margin: 0 0 6px;
    font-size: 29px;
    font-weight: 700;
  }

  .cabecera p {
    margin: 0;
    color: #f0e7f7;
  }

  .zona {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 12px;
    margin: 20px 0 12px;
  }

  .zona h2 {
    margin: 0;
    font-size: 23px;
    font-weight: 700;
  }

  .zona .btn {
    border-radius: 10px;
    color: #51366b;
  }

  .tarjetas {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 12px;
    margin-bottom: 16px;
  }

  .tarjeta {
    display: flex;
    align-items: center;
    gap: 14px;
    padding: 18px;
    border-radius: 15px;
    background: white;
    border-top: 4px solid var(--tono);
    box-shadow: 0 3px 12px rgba(42, 40, 65, 0.07);
  }

  .mujeres {
    --tono: #99446d;
    --fondo: #faeaf1;
  }

  .hombres {
    --tono: #286387;
    --fondo: #e5f2fa;
  }

  .total {
    --tono: #257465;
    --fondo: #e0f3ed;
  }

  .simbolo {
    background: var(--fondo);
    color: var(--tono);
    width: 50px;
    height: 50px;
    flex-shrink: 0;
    border-radius: 50%;
    display: grid;
    place-items: center;
    font-size: 25px;
  }

  .simbolo i {
    margin: 0;
  }

  .categoria {
    color: var(--tono);
    font-weight: 700;
  }

  .cantidad {
    font-size: 28px;
    font-weight: 750;
    line-height: 1.25;
  }

  .detalle {
    color: #596174;
    font-size: 13px;
  }

  .panel-mapa {
    background: white;
    padding: 16px;
    border-radius: 16px;
    box-shadow: 0 3px 12px rgba(42, 40, 65, 0.07);
  }

  .panel-mapa h3 {
    margin: 0 0 5px;
    font-size: 20px;
  }

  .leaflet-container {
    background: #edf3f4;
    border-radius: 12px;
  }

  @media (max-width: 700px) {
    .tarjetas {
      grid-template-columns: 1fr;
      gap: 7px;
    }

    .tarjeta {
      padding: 9px 14px;
    }

    .cantidad {
      font-size: 22px;
    }

    .cabecera h1 {
      font-size: 24px;
    }
  }
"

tarjeta <- function(clase, icono, titulo, cantidad, detalle) {
  div(
    class = paste("tarjeta", clase),
    div(class = "simbolo", icon(icono)),
    div(
      div(class = "categoria", titulo),
      div(class = "cantidad", numero(cantidad)),
      div(class = "detalle", detalle)
    )
  )
}


# 4. CREAR LA PANTALLA ----------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML(estilos))),
  
  div(
    class = "tablero",
    
    div(
      class = "cabecera",
      h1("Población de Hidalgo"),
      p("Mujeres y hombres en los 84 municipios · Datos ficticios para clase")
    ),
    
    div(
      class = "zona",
      h2(textOutput("zona", inline = TRUE)),
      actionButton("volver", "Ver todo Hidalgo", icon = icon("map"))
    ),
    
    uiOutput("tarjetas"),
    
    div(
      class = "panel-mapa",
      h3("Mapa municipal"),
      p("Haz clic en un municipio para ver cuántas mujeres y hombres hay."),
      leafletOutput("mapa_hidalgo", height = "520px")
    )
  )
)


# 5. CONECTAR EL MAPA CON LAS TARJETAS ------------------------

server <- function(input, output, session) {
  
  seleccion <- reactiveVal(NULL)
  
  resumen <- reactive({
    clave <- seleccion()
    
    if (is.null(clave)) {
      return(list(
        nombre = "Todo Hidalgo",
        mujeres = sum(mapa$Mujeres),
        hombres = sum(mapa$Hombres)
      ))
    }
    
    i <- match(clave, mapa$Clave)
    
    list(
      nombre = mapa$Municipio[i],
      mujeres = mapa$Mujeres[i],
      hombres = mapa$Hombres[i]
    )
  })
  
  output$zona <- renderText({
    resumen()$nombre
  })
  
  output$tarjetas <- renderUI({
    r <- resumen()
    total <- r$mujeres + r$hombres
    
    div(
      class = "tarjetas",
      
      tarjeta(
        "mujeres", "female", "Mujeres", r$mujeres,
        paste(porcentaje(r$mujeres, total), "de la población")
      ),
      
      tarjeta(
        "hombres", "male", "Hombres", r$hombres,
        paste(porcentaje(r$hombres, total), "de la población")
      ),
      
      tarjeta(
        "total", "users", "Población total", total,
        if (is.null(seleccion())) "En los 84 municipios" else r$nombre
      )
    )
  })
  
  paleta <- colorNumeric(
    palette = c("#ede6f4", "#c3a9d5", "#9367aa", "#57336e"),
    domain = mapa$Total
  )
  
  fichas <- sprintf(
    paste0(
      "<div style='font-size:14px;line-height:1.7'>",
      "<strong>%s</strong><br>",
      "<span style='color:#99446d'>♀ Mujeres</span>: <b>%s</b><br>",
      "<span style='color:#286387'>♂ Hombres</span>: <b>%s</b><br>",
      "Total: <b>%s</b></div>"
    ),
    htmltools::htmlEscape(mapa$Municipio),
    numero(mapa$Mujeres),
    numero(mapa$Hombres),
    numero(mapa$Total)
  )
  
  limites <- st_bbox(mapa)
  
  output$mapa_hidalgo <- renderLeaflet({
    leaflet(mapa) |>
      addPolygons(
        layerId = ~Clave,
        fillColor = ~paleta(Total),
        fillOpacity = 0.9,
        color = "white",
        weight = 1,
        label = ~Municipio,
        popup = fichas,
        highlightOptions = highlightOptions(
          weight = 3,
          color = "#342142",
          bringToFront = TRUE
        )
      ) |>
      addLegend(
        position = "bottomright",
        pal = paleta,
        values = ~Total,
        title = "Población total",
        opacity = 0.9
      ) |>
      fitBounds(
        limites[["xmin"]], limites[["ymin"]],
        limites[["xmax"]], limites[["ymax"]]
      )
  })
  
  # Al elegir un municipio, actualizar las tres tarjetas
  observeEvent(input$mapa_hidalgo_shape_click, {
    clave <- input$mapa_hidalgo_shape_click$id
    req(clave)
    seleccion(as.character(clave))
  })
  
  # Al presionar el botón, regresar a todo Hidalgo
  observeEvent(input$volver, {
    seleccion(NULL)
    
    leafletProxy("mapa_hidalgo") |>
      clearPopups() |>
      fitBounds(
        limites[["xmin"]], limites[["ymin"]],
        limites[["xmax"]], limites[["ymax"]]
      )
  })
}


# 6. EJECUTAR EL TABLERO --------------------------------------

shinyApp(ui = ui, server = server)