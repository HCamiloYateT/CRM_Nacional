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
      datos$acciones <- datos$usuario
      datos
    })

    boton_editar <- function(clave) {
      evento <- jsonlite::toJSON(ns("editar"), auto_unbox = TRUE)
      valor <- jsonlite::toJSON(clave, auto_unbox = TRUE)
      shiny::tags$button(
        type = "button", class = "btn btn-light btn-xs", title = "Editar",
        `aria-label` = paste("Editar", clave),
        onclick = sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});", evento, valor),
        shiny::icon("pen")
      )
    }

    racafeModulos::TablaVancouverServer(
      "usuarios", data = filas_r, id_col = "usuario", modo_seleccion = "ninguno", descargable = FALSE,
      col_specs = list(
        usuario = list(name = "Usuario"),
        nombre = list(name = "Nombre de la persona"),
        correo = list(name = "Correo"),
        vigente = list(name = "Vigente", cell = function(valor) {
          racafeForms::racafeStatusBadge(if (valor) "Sí" else "No",
                                        variant = if (valor) "success" else "neutral")
        }),
        ultimo_pedido = list(name = "Último pedido creado", cell = function(fecha) {
          if (is.na(fecha)) "—" else format(as.Date(fecha), "%d/%m/%Y")
        }),
        acciones = list(name = "Acciones", cell = function(clave) boton_editar(clave))
      )
    )

    shiny::observeEvent(input$editar, {
      clave <- .admon_usuario_codigo(input$editar)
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
          racafeForms::racafeInputSwitch("vigente", "Vigente", value = fila$vigente[[1]], ns = ns),
          variant = "plain"
        ),
        footer = racafeForms::racafeModalFooter(
          racafeForms::racafeButtonCancel("cancelar", "Cancelar", ns = ns),
          racafeForms::racafeButtonSave("guardar", "Guardar", ns = ns)
        )
      ))
    })

    shiny::observeEvent(input$cancelar, {
      origen_rv(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$guardar, {
      registro <- shiny::isolate(origen_rv())
      shiny::req(isTRUE(es_admin()), !is.null(registro))
      tryCatch({
        .admon_usuario_guardar(registro$usuario, input$nombre, input$correo, input$vigente, registro$fila)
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
