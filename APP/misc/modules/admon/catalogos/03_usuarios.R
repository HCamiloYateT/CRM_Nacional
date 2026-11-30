# Catálogo de usuarios CRM ----
AdministrarUsuariosUI <- function(id) {
  ns <- shiny::NS(id)
  racafeForms::racafeForm(
    size = "compact", variant = "plain",
    racafeForms::racafeFormMessage(
      paste("Los usuarios se detectan desde la creación de pedidos.",
            "Complete el nombre y el correo antes de marcarlos como vigentes."),
      type = "info", size = "compact"
    ),
    racafeModulos::TablaVancouverUI(ns("usuarios"), descargable = FALSE)
  )
}

AdministrarUsuarios <- function(id, pedidos, usuario, es_admin) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    origen_rv <- shiny::reactiveVal(NULL)
    actualizacion_rv <- shiny::reactiveVal(0L)

    filas_r <- shiny::reactive({
      actualizacion_rv()
      shiny::req(isTRUE(es_admin()))
      datos <- .admon_usuarios_filas(pedidos(), incluir_inactivos = TRUE)
      datos$numero <- seq_len(nrow(datos))
      datos$acciones <- datos$usuario
      datos
    })

    boton_accion <- function(clave, accion, titulo, icono) {
      evento <- jsonlite::toJSON(ns("accion"), auto_unbox = TRUE)
      valor <- jsonlite::toJSON(list(usuario = clave, tipo = accion), auto_unbox = TRUE)
      shiny::tags$button(
        type = "button", class = "btn btn-light btn-xs", title = titulo,
        `aria-label` = paste(titulo, clave),
        onclick = sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});", evento, valor),
        shiny::icon(icono)
      )
    }

    racafeModulos::TablaVancouverServer(
      "usuarios", data = filas_r, id_col = "usuario", modo_seleccion = "ninguno", descargable = FALSE,
      columnas = c("numero", "usuario", "nombre", "correo", "color", "vigente", "ultimo_pedido", "acciones"),
      sortable = FALSE, compact = TRUE,
      col_specs = list(
        numero = list(name = "#", align = "center", minWidth = 24,
                      format = list(digits = 0, separators = FALSE)),
        usuario = list(name = "Usuario"),
        nombre = list(name = "Nombre de la persona"),
        correo = list(name = "Correo"),
        color = list(name = "Color", align = "center", cell = function(valor) {
          shiny::tags$span(style = paste0("display:inline-block;width:14px;height:14px;border-radius:50%;",
                                         "background:", valor, ";border:1px solid #adb5bd;"),
                           title = valor, `aria-label` = paste("Color", valor))
        }),
        vigente = list(name = "Vigente", cell = function(valor) {
          racafeForms::racafeStatusBadge(if (valor) "Sí" else "No",
                                        variant = if (valor) "success" else "neutral")
        }),
        ultimo_pedido = list(name = "Último pedido creado", cell = function(fecha) {
          if (is.na(fecha)) "—" else format(as.Date(fecha), "%d/%m/%Y")
        }),
        acciones = list(name = "Acciones", cell = function(clave, indice) {
          shiny::tags$span(
            class = "d-inline-flex align-items-center", style = "gap:2px;white-space:nowrap;",
            boton_accion(clave, "editar", "Editar", "pen"),
            if (indice > 1L) boton_accion(clave, "subir", "Subir", "arrow-up"),
            if (indice < nrow(filas_r())) boton_accion(clave, "bajar", "Bajar", "arrow-down")
          )
        })
      )
    )

    editar <- function(clave) {
      datos <- filas_r()
      shiny::req(isTRUE(es_admin()), length(clave) == 1L, clave %in% datos$usuario)
      fila <- datos[datos$usuario == clave, , drop = FALSE]
      guardados <- .admon_usuarios_leer_guardados()
      origen_rv(list(usuario = clave, fila = guardados[guardados$usuario == clave, , drop = FALSE]))
      shiny::showModal(racafeForms::racafeModalDetail(
        title = paste("Editar usuario", clave), size = "subventana3",
        racafeForms::racafeInfoGrid(
          racafeForms::racafeInfoItem("USUARIO", clave),
          racafeForms::racafeInfoItem(
            "ÚLTIMO PEDIDO", if (is.na(fila$ultimo_pedido[[1]])) "Sin pedidos fechados" else
              format(as.Date(fila$ultimo_pedido[[1]]), "%d/%m/%Y")
          ), columns = 2
        ),
        racafeForms::racafeForm(
          racafeForms::racafeInputText("nombre", "Nombre de la persona", value = fila$nombre[[1]],
                                       required = TRUE, ns = ns),
          racafeForms::racafeInputText("correo", "Correo", value = fila$correo[[1]],
                                       required = TRUE, ns = ns),
          shiny::tags$div(
            class = "form-group",
            shiny::tags$label(`for` = ns("color"), "Color"),
            shiny::tags$input(type = "color", id = ns("color"), value = fila$color[[1]],
                              class = "form-control", style = "height:32px;padding:2px;")
          ),
          racafeForms::racafeInputNumeric("posicion", "Posición en el listado", value = fila$numero[[1]],
                                          format = "integer", min = 1, max = nrow(datos), ns = ns),
          racafeForms::racafeInputSwitch("vigente", "Vigente", value = fila$vigente[[1]], ns = ns),
          variant = "plain"
        ),
        footer = racafeForms::racafeModalFooter(
          racafeForms::racafeButtonCancel("cancelar", "Cancelar", ns = ns),
          racafeForms::racafeButtonSave("guardar", "Guardar", ns = ns)
        )
      ))
    }

    shiny::observeEvent(input$accion, {
      clave <- .admon_usuario_codigo(input$accion$usuario)
      tipo <- input$accion$tipo
      shiny::req(isTRUE(es_admin()), length(clave) == 1L, clave %in% filas_r()$usuario)
      if (identical(tipo, "editar")) return(editar(clave))
      paso <- if (identical(tipo, "subir")) -1L else if (identical(tipo, "bajar")) 1L else NULL
      if (is.null(paso)) return(invisible(NULL))
      tryCatch({
        .admon_usuario_mover(clave, paso, pedidos())
        actualizacion_rv(shiny::isolate(actualizacion_rv()) + 1L)
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo reordenar", conditionMessage(e), type = "error")
      })
    })

    shiny::observeEvent(input$cancelar, {
      origen_rv(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$guardar, {
      registro <- shiny::isolate(origen_rv())
      shiny::req(isTRUE(es_admin()), !is.null(registro))
      tryCatch({
        .admon_usuario_guardar(registro$usuario, input$nombre, input$correo, input$vigente,
                              input$color, input$posicion, registro$fila, pedidos())
        origen_rv(NULL)
        actualizacion_rv(shiny::isolate(actualizacion_rv()) + 1L)
        shiny::removeModal()
        racafeForms::racafeNotify(session, "Usuario actualizado", type = "success")
        session$reload()
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })
  })
}
