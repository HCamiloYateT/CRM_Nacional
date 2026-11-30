# Helpers ----
.filtros_choices <- function(x, incluir_sin_dato = TRUE) {
  etiquetas <- names(x)
  valores <- trimws(as.character(x))
  validos <- !is.na(valores) & nzchar(valores)
  valores <- valores[validos]
  if (!is.null(etiquetas)) etiquetas <- etiquetas[validos]
  if (!incluir_sin_dato) {
    validos <- valores != "SIN DATO"
    valores <- valores[validos]
    if (!is.null(etiquetas)) etiquetas <- etiquetas[validos]
  }
  unicos <- !duplicated(valores)
  valores <- valores[unicos]
  if (!is.null(etiquetas)) names(valores) <- etiquetas[unicos]
  valores
}

.filtros_seleccion <- function(actual, disponibles) {
  intersect(as.character(actual), disponibles)
}

# Modulo ----
FiltrosUI <- function(id) {
  ns <- NS(id)
  racafeForms::racafePanel(title = NULL, padding = "compact", bordered = FALSE,
                           racafeForms::racafeForm(size = "compact", variant = "plain",
                                                   racafeForms::racafeFormGroup(
                                                     racafeForms::racafeFormRow(columns = 2, responsive = "fixed",
                                                                                .crm_select("FT_Periodo", "Valores a Usar", c("DINÁMICO", "ESTÁTICO"), selected = "DINÁMICO",
                                                                                                               multiple = FALSE, empty = FALSE, search = FALSE, ns = ns),
                                                                                racafeForms::racafeInputDateRange("FT_Fecha", "Fecha de Factura", start = as.Date(format(Sys.Date(), "%Y-01-01")),
                                                                                                                  end = Sys.Date(), required = TRUE, ns = ns)),
                                                     racafeForms::racafeInputSwitch("FT_Fechas", "Incluir lotes sin facturar", value = TRUE, variant = "primary", ns = ns)),
                                                   racafeForms::racafeFormGroup(.crm_select("FT_Asesor", "Asesor", choices = character(0), multiple = TRUE, size = 10, ns = ns)),
                                                   racafeForms::racafeFormGroup(divider = FALSE,
                                                                                racafeForms::racafeFormRow(columns = 2, responsive = "fixed",
                                                                                                           .crm_select("FT_LinNeg", "Línea de Negocio", choices = character(0), multiple = TRUE, size = 10, ns = ns),
                                                                                                           .crm_select("FT_Segmento", "Segmento", choices = character(0), multiple = TRUE, size = 10, ns = ns)),
                                                                                racafeForms::racafeFormRow(columns = 2, responsive = "fixed",
                                                                                                           .crm_select("FT_Categoria", "Categoría", choices = character(0), multiple = TRUE, size = 10, ns = ns),
                                                                                                           .crm_select("FT_Producto", "Producto", choices = character(0), multiple = TRUE, size = 10, ns = ns))),
                                                   racafeForms::racafeFormFooter(align = "right",
                                                                                 racafeForms::racafeButton("FT_Aplicar", "Aplicar Filtros", icon = "check", variant = "primary", size = "xs", ns = ns)))
  )
}

Filtros <- function(id, usuario, es_admin, dat, catalogo_asesores) {
  moduleServer(id, function(input, output, session) {
    # Constantes ----
    filtros_aplicados_rv <- reactiveVal(NULL)
    inicializado <- reactiveVal(FALSE)
    asesores_permitidos <- reactiveVal(NULL)
    categorias_disponibles <- reactiveVal(character())
    productos_disponibles <- reactiveVal(character())
    catalogos_r <- ChoicesReactivos()
    catalogos_rv <- reactive({
      catalogos <- catalogos_r()
      if (is.null(attr(catalogos, "relaciones"))) {
        .admon_choices_migrar_relaciones()
        catalogos <- Choices()
      }
      catalogos
    })
    
    # Funciones ----
    actualizar <- function(id, choices, selected = choices) {
      choices <- .filtros_choices(choices)
      selected <- intersect(as.character(selected), choices)
      etiquetas <- names(choices)
      .crm_update_select(session, id,
                                      choices = stats::setNames(choices, if (is.null(etiquetas)) toupper(choices) else etiquetas),
                                      selected = selected)
    }
    capturar <- function() {
      categorias <- input$FT_Categoria %||% character(0)
      if ("FUERA DE NORMA" %in% categorias) categorias <- unique(c(categorias, "BLEND"))
      list(periodo = input$FT_Periodo, fecha = as.Date(input$FT_Fecha), sin_factura = isTRUE(input$FT_Fechas),
           asesor = intersect(as.character(input$FT_Asesor), asesores_permitidos()), linneg = input$FT_LinNeg,
           segmento = input$FT_Segmento, categoria = categorias, producto = input$FT_Producto,
           producto_restringido = !length(input$FT_Categoria) || !length(input$FT_Producto) ||
             !all(categorias_disponibles() %in% categorias) ||
             !all(productos_disponibles() %in% input$FT_Producto))
    }
    
    # Reactivos ----
    disponibles <- reactive({
      x <- dat()
      req(is.data.frame(x))
      validate(need(all(c("Asesor", "Segmento", "CLLinNegNo", "Categoria", "Producto", "FecFact") %in% names(x)),
                    "Faltan columnas requeridas para los filtros"))
      x %>% distinct(Segmento, CLLinNegNo, Categoria, Producto)
    })
    rango_facturado <- reactive({
      fechas <- as.Date(dat()$FecFact)
      if (any(!is.na(fechas))) range(fechas, na.rm = TRUE) else NULL
    })
    
    observeEvent(list(disponibles(), catalogos_rv(), rango_facturado(), usuario(), es_admin()), {
      x <- disponibles()
      catalogos <- catalogos_rv()
      personas <- .filtros_choices(catalogos$personas, FALSE)
      autorizado <- isTRUE(es_admin())
      cuenta <- .admon_asesor_codigo(usuario(), catalogo_asesores())
      permitidos <- if (autorizado) {
        catalogo <- catalogo_asesores()
        historicos <- catalogo[catalogo$usuario %in% "JAAGUILAR", , drop = FALSE]
        .filtros_choices(c(personas, stats::setNames(historicos$usuario, historicos$nombre)), FALSE)
      } else {
        personas[personas %in% cuenta]
      }
      anteriores <- asesores_permitidos()
      aplicados <- filtros_aplicados_rv()
      if (!is.null(aplicados) && !is.null(anteriores) && setequal(aplicados$asesor, anteriores)) {
        aplicados$asesor <- unname(permitidos)
        filtros_aplicados_rv(aplicados)
      }
      asesores_permitidos(permitidos)
      seleccion <- if (autorizado) {
        .crm_seleccion_opciones(input, session, "FT_Asesor", permitidos)
      } else unname(permitidos)
      actualizar("FT_Asesor", permitidos, seleccion)
      racafeForms::racafeUpdateEnabled(session, "FT_Asesor", enabled = autorizado)
      segmentos <- .filtros_choices(c(catalogos$segmento, x$Segmento))
      lineas <- .filtros_choices(catalogos$linneg, incluir_sin_dato = FALSE)
      actualizar("FT_Segmento", segmentos, .crm_seleccion_opciones(input, session, "FT_Segmento", segmentos))
      actualizar("FT_LinNeg", lineas, .crm_seleccion_opciones(input, session, "FT_LinNeg", lineas))
      fechas <- rango_facturado()
      if (length(fechas)) {
        minimo <- min(fechas)
        maximo <- max(Sys.Date(), max(fechas))
        actual <- isolate(input$FT_Fecha)
        inicio <- if (length(actual) == 2L && !anyNA(actual)) as.Date(actual[[1]]) else as.Date(format(Sys.Date(), "%Y-01-01"))
        fin <- if (length(actual) == 2L && !anyNA(actual)) as.Date(actual[[2]]) else maximo
        racafeForms::racafeUpdateDateRange(session, "FT_Fecha", min = minimo, max = maximo,
                                           start = max(minimo, min(inicio, maximo)), end = max(minimo, min(fin, maximo)))
      }
    }, ignoreNULL = FALSE)
    
    observeEvent(list(input$FT_LinNeg, catalogos_rv()), {
      catalogos <- catalogos_rv()
      lineas <- intersect(catalogos$linneg, input$FT_LinNeg %||% character(0))
      categorias <- unique(unlist(lapply(lineas, function(linea) {
        .admon_choices_valores(catalogos, "categoria", linea)
      }), use.names = FALSE))
      # Conservar categorías presentes en los hechos, incluido PyG sin marca o empaque.
      observadas <- disponibles() %>% filter(CLLinNegNo %in% lineas) %>% pull(Categoria)
      categorias <- .filtros_choices(c(categorias, observadas))
      categorias_disponibles(unname(categorias))
      actualizar("FT_Categoria", categorias, .crm_seleccion_opciones(input, session, "FT_Categoria", categorias))
    }, ignoreNULL = FALSE)
    
    observeEvent(list(input$FT_LinNeg, input$FT_Categoria, catalogos_rv()), {
      catalogos <- catalogos_rv()
      lineas <- intersect(catalogos$linneg, input$FT_LinNeg %||% character(0))
      categorias <- input$FT_Categoria %||% character(0)
      productos <- unique(unlist(lapply(lineas, function(linea) {
        validas <- intersect(.admon_choices_valores(catalogos, "categoria", linea), categorias)
        unlist(lapply(validas, function(categoria) {
          .admon_choices_valores(catalogos, "producto", linea, categoria)
        }), use.names = FALSE)
      }), use.names = FALSE))
      observados <- disponibles() %>%
        filter(CLLinNegNo %in% lineas, Categoria %in% categorias) %>% pull(Producto)
      productos <- .filtros_choices(c(productos, observados))
      productos_disponibles(unname(productos))
      actualizar("FT_Producto", productos, .crm_seleccion_opciones(input, session, "FT_Producto", productos))
    }, ignoreNULL = FALSE)
    
    observeEvent(list(input$FT_Producto, input$FT_Asesor, input$FT_Fecha, input$FT_LinNeg,
      input$FT_Segmento, input$FT_Categoria, asesores_permitidos()), {
      req(!is.null(asesores_permitidos()))
      if (!inicializado() && length(input$FT_Producto) && length(input$FT_Fecha) == 2L &&
          length(input$FT_LinNeg) && length(input$FT_Segmento) && length(input$FT_Categoria) &&
          setequal(input$FT_Categoria, categorias_disponibles()) &&
          setequal(input$FT_Producto, productos_disponibles()) &&
          setequal(input$FT_Asesor, asesores_permitidos())) {
        filtros_aplicados_rv(capturar())
        inicializado(TRUE)
      }
    }, ignoreNULL = FALSE)
    
    observeEvent(input$FT_Aplicar, {
      req(!is.null(asesores_permitidos()))
      if (length(input$FT_Fecha) != 2L || anyNA(input$FT_Fecha)) {
        racafeForms::racafeShowValidation(session, racafeForms::racafeValidateForm(
          input, list(FT_Fecha = list(label = "Fecha de Factura", required = TRUE, kind = "range")),
          ns = session$ns), mode = "inline")
        return(invisible(NULL))
      }
      filtros_aplicados_rv(capturar())
      inicializado(TRUE)
    })
    
    # Retorno ----
    reactive({
      f <- filtros_aplicados_rv()
      if (is.null(f)) return(NULL)
      f$asesor <- intersect(f$asesor, asesores_permitidos())
      f
    })
  })
}
