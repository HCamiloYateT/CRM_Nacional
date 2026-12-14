# Funciones ----
.admon_choices_validar <- function(catalogos) {
  if (!is.list(catalogos) || is.null(names(catalogos)) ||
      anyNA(names(catalogos)) || any(!nzchar(names(catalogos))) ||
      anyDuplicated(names(catalogos)) ||
      !all(vapply(catalogos, is.character, logical(1)))) {
    stop("El archivo de catálogos debe ser una lista nombrada de vectores de texto.", call. = FALSE)
  }
  if (!is.null(attr(catalogos, "colores"))) .admon_choices_colores(catalogos)
  tipos <- catalogos$tipo_nota
  if (length(tipos) && (any(!tipos %in% c("text", "list")) || anyDuplicated(tipos) ||
      is.null(names(tipos)) || anyNA(names(tipos)) || any(!nzchar(trimws(names(tipos)))) ||
      anyDuplicated(toupper(trimws(names(tipos)))))) {
    stop("Los tipos de nota o tarea deben tener un nombre único y un comportamiento Nota o Tarea.", call. = FALSE)
  }
  invisible(TRUE)
}

.admon_choices_normalizar <- function(valor) {
  if (length(valor) != 1L || is.na(valor)) {
    stop("Ingrese una única opción válida.", call. = FALSE)
  }
  valor <- toupper(trimws(gsub("[[:space:]]+", " ", as.character(valor))))
  if (!nzchar(valor) || nchar(valor) > 150L) {
    stop("La opción debe tener entre 1 y 150 caracteres.", call. = FALSE)
  }
  valor
}

.admon_choices_bloqueo <- function(accion, espera = 8) {
  inicio <- Sys.time()
  repeat {
    if (dir.create(.ADMON_CHOICES_LOCK, showWarnings = FALSE)) break
    if (as.numeric(difftime(Sys.time(), inicio, units = "secs")) > espera) {
      stop("Otro administrador está actualizando los catálogos.", call. = FALSE)
    }
    Sys.sleep(0.1)
  }
  on.exit(unlink(.ADMON_CHOICES_LOCK, recursive = TRUE), add = TRUE)
  accion()
}

.admon_choices_guardar <- function(catalogos) {
  .crm_exigir_escritura()
  .admon_choices_validar(catalogos)
  carpeta <- dirname(.ADMON_CHOICES_RDS)
  archivo <- tempfile("choices_", tmpdir = carpeta, fileext = ".rds")
  on.exit(unlink(archivo), add = TRUE)
  saveRDS(catalogos, archivo, version = 3)
  if (!file.rename(archivo, .ADMON_CHOICES_RDS)) {
    stop("No fue posible guardar el RDS. Verifique permisos.", call. = FALSE)
  }
  invisible(TRUE)
}

# Catálogo de usuarios CRM ----
.admon_usuario_codigo <- function(x) toupper(trimws(as.character(x)))

.admon_usuario_correo_defecto <- function(usuario) {
  paste0(tolower(.admon_usuario_codigo(usuario)), "@racafe.com")
}

.admon_usuarios_vacio <- function() {
  data.frame(usuario = character(), nombre = character(), correo = character(), vigente = logical(),
             orden = integer(), color = character(), stringsAsFactors = FALSE)
}

.admon_usuarios_validar <- function(datos) {
  basicas <- c("usuario", "nombre", "correo", "vigente")
  if (!is.data.frame(datos) || !all(basicas %in% names(datos))) {
    stop("El catálogo de usuarios CRM tiene un formato incompatible.", call. = FALSE)
  }
  if (!"orden" %in% names(datos)) datos$orden <- rep(NA_integer_, nrow(datos))
  if (!"color" %in% names(datos)) datos$color <- rep("#6C757D", nrow(datos))
  requeridas <- c(basicas, "orden", "color")
  datos <- datos[, requeridas, drop = FALSE]
  datos$usuario <- .admon_usuario_codigo(datos$usuario)
  datos$nombre <- trimws(as.character(datos$nombre))
  datos$correo <- tolower(trimws(as.character(datos$correo)))
  datos$vigente <- as.logical(datos$vigente)
  datos$orden <- suppressWarnings(as.integer(datos$orden))
  datos$color <- toupper(trimws(as.character(datos$color)))
  if (anyNA(datos$usuario) || any(!grepl("^[A-Z0-9._-]+$", datos$usuario)) || anyDuplicated(datos$usuario)) {
    stop("El catálogo contiene códigos de usuario inválidos o duplicados.", call. = FALSE)
  }
  if (anyNA(datos$nombre) || any(!nzchar(datos$nombre))) {
    stop("Todos los usuarios deben tener un nombre.", call. = FALSE)
  }
  if (anyNA(datos$correo) || any(!grepl("^[a-z0-9._%+-]+@racafe[.]com$", datos$correo))) {
    stop("Todos los usuarios deben tener un correo válido del dominio @racafe.com.", call. = FALSE)
  }
  if (anyNA(datos$vigente)) stop("Todos los usuarios deben indicar si están vigentes.", call. = FALSE)
  if (any(!is.na(datos$orden) & datos$orden < 1L)) {
    stop("El orden de los usuarios debe ser un entero positivo.", call. = FALSE)
  }
  if (anyNA(datos$color) || any(!grepl("^#[0-9A-F]{6}$", datos$color))) {
    stop("Todos los usuarios deben tener un color hexadecimal válido.", call. = FALSE)
  }
  datos
}

.admon_usuarios_leer_guardados <- function() {
  if (!file.exists(.ADMON_USUARIOS_RDS)) return(.admon_usuarios_vacio())
  .admon_usuarios_validar(readRDS(.ADMON_USUARIOS_RDS))
}

.admon_usuarios_base <- function(guardados = NULL) {
  iniciales <- .ADMON_USUARIOS_INICIALES
  legado <- .admon_choices_leer()$personas %||% character()
  legado <- unique(.admon_usuario_codigo(unname(legado)))
  legado <- legado[!is.na(legado) & grepl("^[A-Z0-9._-]+$", legado)]
  faltantes <- setdiff(legado, iniciales$usuario)
  if (length(faltantes)) {
    iniciales <- rbind(iniciales, data.frame(
      usuario = faltantes, nombre = faltantes, correo = .admon_usuario_correo_defecto(faltantes),
      vigente = TRUE, orden = NA_integer_, color = "#6C757D", stringsAsFactors = FALSE
    ))
  }
  if (is.null(guardados)) guardados <- .admon_usuarios_leer_guardados()
  if (nrow(guardados)) {
    iniciales <- iniciales[!iniciales$usuario %in% guardados$usuario, , drop = FALSE]
    iniciales <- rbind(iniciales, guardados)
  }
  sin_nombre <- iniciales$usuario == "JAAGUILAR" & iniciales$nombre == iniciales$usuario
  iniciales$nombre[sin_nombre] <- "Alejandro Aguilar"
  .admon_usuarios_validar(iniciales)
}

.admon_usuarios_filas <- function(pedidos = NULL, incluir_inactivos = TRUE, guardados = NULL) {
  catalogo <- .admon_usuarios_base(guardados)
  observados <- character()
  fechas <- as.Date(character())
  if (is.data.frame(pedidos)) {
    columna_usuario <- intersect(c("Usuario", "PdcUsu", "Usr"), names(pedidos))
    columna_fecha <- intersect(c("PdcFecCre", "fecha_creacion", "FecCreacion"), names(pedidos))
    if (length(columna_usuario)) {
      usuarios <- .admon_usuario_codigo(pedidos[[columna_usuario[[1]]]])
      validos <- !is.na(usuarios) & grepl("^[A-Z0-9._-]+$", usuarios)
      usuarios <- usuarios[validos]
      fechas_pedido <- if (length(columna_fecha)) as.Date(pedidos[[columna_fecha[[1]]]][validos]) else {
        rep(as.Date(NA), length(usuarios))
      }
      observados <- unique(usuarios)
      con_fecha <- !is.na(fechas_pedido)
      por_usuario <- split(as.numeric(fechas_pedido[con_fecha]), usuarios[con_fecha])
      maximas <- vapply(por_usuario, max, numeric(1))
      fechas <- as.Date(unname(maximas[match(observados, names(maximas))]), origin = "1970-01-01")
    }
  }
  faltantes <- setdiff(observados, catalogo$usuario)
  if (length(faltantes)) {
    catalogo <- rbind(catalogo, data.frame(
      usuario = faltantes, nombre = faltantes, correo = .admon_usuario_correo_defecto(faltantes),
      vigente = FALSE, orden = NA_integer_, color = "#6C757D", stringsAsFactors = FALSE
    ))
  }
  catalogo$ultimo_pedido <- fechas[match(catalogo$usuario, observados)]
  if (!incluir_inactivos) catalogo <- catalogo[catalogo$vigente, , drop = FALSE]
  orden_manual <- ifelse(is.na(catalogo$orden), Inf, catalogo$orden)
  fecha_orden <- ifelse(is.na(catalogo$ultimo_pedido), Inf, -as.numeric(catalogo$ultimo_pedido))
  catalogo[order(orden_manual, fecha_orden, catalogo$nombre, catalogo$usuario), , drop = FALSE]
}

.admon_usuarios_choices <- function() {
  catalogo <- .admon_usuarios_filas(incluir_inactivos = FALSE)
  stats::setNames(catalogo$usuario, catalogo$nombre)
}

.admon_usuarios_choices_codigos <- function(codigos, incluir_inactivos = TRUE) {
  codigos <- unique(.admon_usuario_codigo(codigos))
  codigos <- codigos[!is.na(codigos) & grepl("^[A-Z0-9._-]+$", codigos)]
  catalogo <- .admon_usuarios_filas(incluir_inactivos = incluir_inactivos)
  nombres <- catalogo$nombre[match(codigos, catalogo$usuario)]
  nombres[is.na(nombres) | !nzchar(nombres)] <- codigos[is.na(nombres) | !nzchar(nombres)]
  stats::setNames(codigos, nombres)
}

# Resolver asignaciones históricas guardadas con el nombre de la persona.
.admon_asesor_codigo <- function(x, catalogo) {
  codigo <- .admon_usuario_codigo(x)
  normalizar <- function(valor) {
    valor <- stringi::stri_trans_general(.admon_usuario_codigo(valor), "Latin-ASCII")
    gsub("[[:space:]]+", " ", valor)
  }
  nombres_crm <- .ADMON_ASESORES_CRM[names(.ADMON_ASESORES_CRM) %in% catalogo$usuario]
  alias <- c(catalogo$nombre, unname(nombres_crm), "JONATHAN")
  usuarios <- c(catalogo$usuario, names(nombres_crm), "JGCANON")
  alias <- normalizar(alias)
  pares <- unique(data.frame(alias, usuario = usuarios))
  unicos <- !duplicated(pares$alias) & !duplicated(pares$alias, fromLast = TRUE) &
    pares$usuario %in% catalogo$usuario
  indice <- match(normalizar(codigo), pares$alias[unicos])
  resolver <- !is.na(indice) & !codigo %in% catalogo$usuario
  codigo[resolver] <- pares$usuario[unicos][indice[resolver]]
  codigo
}

.admon_usuario_datos <- function(usuario, incluir_inactivos = TRUE) {
  catalogo <- .admon_usuarios_filas(incluir_inactivos = incluir_inactivos)
  catalogo[catalogo$usuario == .admon_usuario_codigo(usuario), , drop = FALSE]
}

.admon_usuario_exigir_activo <- function(usuario) {
  codigo <- .admon_usuario_codigo(usuario)
  activos <- unname(.admon_usuarios_choices())
  if (length(codigo) != 1L || is.na(codigo) || !codigo %in% activos) {
    stop("Seleccione un asesor activo en el catálogo de usuarios CRM.", call. = FALSE)
  }
  invisible(codigo)
}

# Guardar el nombre comercial en CRMNALCLIENTE y usar el código en filtros y permisos.
.admon_asesor_nombre_crm <- function(valor) {
  catalogo <- .admon_usuarios_filas()
  codigo <- .admon_asesor_codigo(valor, catalogo)
  .admon_usuario_exigir_activo(codigo)
  nombre <- unname(.ADMON_ASESORES_CRM[codigo])
  if (is.na(nombre)) nombre <- .admon_usuario_codigo(catalogo$nombre[match(codigo, catalogo$usuario)])
  if (!identical(.admon_asesor_codigo(nombre, catalogo), codigo)) {
    stop("El nombre del asesor no identifica un usuario único en el catálogo.", call. = FALSE)
  }
  nombre
}

.admon_usuarios_bloqueo <- function(accion, espera = 8) {
  carpeta <- dirname(.ADMON_USUARIOS_LOCK)
  if (!dir.exists(carpeta) && !dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)) {
    stop("No fue posible crear la carpeta del catálogo de usuarios.", call. = FALSE)
  }
  inicio <- Sys.time()
  repeat {
    if (dir.create(.ADMON_USUARIOS_LOCK, showWarnings = FALSE)) break
    if (as.numeric(difftime(Sys.time(), inicio, units = "secs")) > espera) {
      stop("Otro administrador está actualizando el catálogo de usuarios.", call. = FALSE)
    }
    Sys.sleep(0.1)
  }
  on.exit(unlink(.ADMON_USUARIOS_LOCK, recursive = TRUE), add = TRUE)
  accion()
}

.admon_usuarios_persistir <- function(datos) {
  .crm_exigir_escritura()
  datos <- .admon_usuarios_validar(datos)
  carpeta <- dirname(.ADMON_USUARIOS_RDS)
  archivo <- tempfile("usuarios_", tmpdir = carpeta, fileext = ".rds")
  on.exit(unlink(archivo), add = TRUE)
  saveRDS(datos, archivo, version = 3)
  if (!file.rename(archivo, .ADMON_USUARIOS_RDS)) {
    stop("No fue posible guardar el catálogo de usuarios.", call. = FALSE)
  }
  .admon_usuarios_actualizacion(shiny::isolate(.admon_usuarios_actualizacion()) + 1L)
  invisible(TRUE)
}

.admon_usuarios_ordenar <- function(datos, usuario, posicion) {
  claves <- datos$usuario
  if (length(posicion) != 1L || is.na(posicion) || posicion != trunc(posicion) ||
      !posicion %in% seq_along(claves) || !usuario %in% claves) {
    stop("Indique una posición válida dentro del catálogo.", call. = FALSE)
  }
  claves <- append(claves[claves != usuario], usuario, after = posicion - 1L)
  datos <- datos[match(claves, datos$usuario), , drop = FALSE]
  datos$orden <- seq_len(nrow(datos))
  datos
}

.admon_usuarios_guardar_cambios <- function(datos, origen) {
  columnas <- names(.admon_usuarios_vacio())
  .admon_usuarios_bloqueo(function() {
    if (!identical(.admon_usuarios_leer_guardados(), origen)) {
      stop("El catálogo cambió en otra sesión. Recargue antes de aplicar sus cambios.", call. = FALSE)
    }
    .admon_usuarios_persistir(datos[columnas])
  })
}

.admon_relaciones_vacias <- function() {
  data.frame(catalogo = character(), padre = character(), padre2 = character(),
             opcion = character(), stringsAsFactors = FALSE)
}

.admon_relaciones_fuente <- function() {
  normalizar <- function(x) {
    x <- toupper(trimws(as.character(x)))
    x[is.na(x)] <- ""
    x
  }
  salida <- .admon_relaciones_vacias()
  origen <- tryCatch(racafeBD::CargarDatos("CRMNALORILEAD"), error = function(e) {
    warning(paste("No se pudo obtener la relación origen/detalle:", conditionMessage(e)))
    NULL
  })
  if (is.data.frame(origen) && all(c("Origen", "Detalle") %in% names(origen))) {
    if ("Estado" %in% names(origen)) origen <- origen[origen$Estado == "A", , drop = FALSE]
    salida <- rbind(salida, data.frame(
      catalogo = "detalle_origen", padre = normalizar(origen$Origen), padre2 = "",
      opcion = normalizar(origen$Detalle), stringsAsFactors = FALSE
    ))
  }
  productos <- tryCatch(racafeBD::CargarDatos("CRMNALPRODS"), error = function(e) {
    warning(paste("No se pudo obtener la jerarquía de productos:", conditionMessage(e)))
    NULL
  })
  if (is.data.frame(productos) && all(c("LinNeg", "Categoria", "Producto") %in% names(productos))) {
    lineas <- normalizar(productos$LinNeg)
    categorias <- normalizar(productos$Categoria)
    categorias[categorias == "BLEND"] <- "FUERA DE NORMA"
    valores <- normalizar(productos$Producto)
    salida <- rbind(salida,
                    data.frame(catalogo = "categoria", padre = lineas, padre2 = "", opcion = categorias),
                    data.frame(catalogo = "producto", padre = lineas, padre2 = categorias, opcion = valores)
    )
  }
  salida <- salida[nzchar(salida$opcion) & nzchar(salida$padre), , drop = FALSE]
  unique(salida)
}

.admon_choices_inicializar <- function() {
  if (!file.exists(.ADMON_CHOICES_RDS)) {
    stop(paste0("No existe el archivo de catálogos: ", .ADMON_CHOICES_RDS,
                ". Ejecute la migración inicial antes de iniciar la aplicación."), call. = FALSE)
  }
  invisible(TRUE)
}

.admon_choices_leer <- function() {
  .admon_choices_inicializar()
  catalogos <- readRDS(.ADMON_CHOICES_RDS)
  .admon_choices_validar(catalogos)
  for (clave in setdiff(names(.ADMON_CHOICES_INICIALES), names(catalogos))) {
    catalogos[[clave]] <- .ADMON_CHOICES_INICIALES[[clave]]
  }
  if (!"detalle_raz_descarte" %in% names(catalogos)) {
    catalogos$detalle_raz_descarte <- character()
    relaciones <- .admon_choices_relaciones(catalogos)
    if (exists(".DETALLE_RAZON_DESCARTE", inherits = TRUE)) {
      for (razon in intersect(catalogos$raz_descarte, names(.DETALLE_RAZON_DESCARTE))) {
        cfg <- .DETALLE_RAZON_DESCARTE[[razon]]
        if (!identical(cfg$tipo, "lista") || !is.character(cfg$choices)) next
        relaciones <- rbind(relaciones, data.frame(catalogo = "detalle_raz_descarte", padre = razon,
          padre2 = "", opcion = toupper(cfg$choices), stringsAsFactors = FALSE))
      }
    }
    catalogos$detalle_raz_descarte <- unique(relaciones$padre[relaciones$catalogo == "detalle_raz_descarte"])
    attr(catalogos, "relaciones") <- relaciones
  }
  catalogos
}

.admon_choices_relaciones <- function(catalogos) {
  relaciones <- attr(catalogos, "relaciones")
  if (is.null(relaciones)) return(.admon_relaciones_vacias())
  requeridas <- c("catalogo", "padre", "padre2", "opcion")
  if (!is.data.frame(relaciones) || !all(requeridas %in% names(relaciones))) {
    stop("Las relaciones del RDS tienen un formato incompatible.", call. = FALSE)
  }
  relaciones[, requeridas, drop = FALSE]
}

.admon_choices_migrar_relaciones <- function() {
  .admon_choices_inicializar()
  .admon_choices_bloqueo(function() {
    catalogos <- .admon_choices_leer()
    if (!is.null(attr(catalogos, "relaciones"))) return(invisible(FALSE))
    attr(catalogos, "relaciones") <- .admon_relaciones_fuente()
    .admon_choices_guardar(catalogos)
    invisible(TRUE)
  })
}

.admon_choices_valores <- function(catalogos, catalogo, padre = "", padre2 = "") {
  if (catalogo %in% c("detalle_origen", "detalle_raz_descarte") ||
      catalogo %in% c("categoria", "producto")) {
    relaciones <- .admon_choices_relaciones(catalogos)
    if (!nzchar(padre)) return(character())
    filas <- relaciones$catalogo == catalogo & relaciones$padre == padre
    if (identical(catalogo, "producto")) {
      if (!nzchar(padre2)) return(character())
      filas <- filas & relaciones$padre2 == padre2
    }
    return(relaciones$opcion[filas])
  }
  catalogos[[catalogo]]
}

# Edicion diferida ----
.admon_choices_agregar_local <- function(datos, catalogo, valor, padre = "", padre2 = "", codigo = NULL) {
  valor <- .admon_choices_normalizar(valor)
  if (!catalogo %in% c(names(datos), "detalle_origen", "detalle_raz_descarte")) {
    stop("El catálogo no existe.", call. = FALSE)
  }
  if (identical(catalogo, "tipo_nota")) {
    existentes <- datos[[catalogo]]
    if (length(codigo) != 1L || is.na(codigo) || !codigo %in% c("text", "list")) {
      stop("Seleccione si la opción corresponde a una nota o una tarea.", call. = FALSE)
    }
    if (codigo %in% existentes) stop("Ese comportamiento ya está registrado. Edite su nombre.", call. = FALSE)
    if (valor %in% toupper(trimws(names(existentes)))) stop("Ese nombre ya existe.", call. = FALSE)
    datos[[catalogo]] <- c(existentes, stats::setNames(codigo, valor))
    return(datos)
  }
  anidado <- catalogo %in% c("detalle_origen", "detalle_raz_descarte", "categoria", "producto")
  if (anidado) {
    padre <- .admon_choices_normalizar(padre)
    if (identical(catalogo, "producto")) padre2 <- .admon_choices_normalizar(padre2)
    origen <- switch(catalogo, detalle_origen = "origen", detalle_raz_descarte = "raz_descarte", "linneg")
    if (!padre %in% datos[[origen]]) stop("Seleccione un nivel superior válido.", call. = FALSE)
    if (identical(catalogo, "producto") &&
        !padre2 %in% .admon_choices_valores(datos, "categoria", padre)) {
      stop("La categoría no pertenece a esa línea.", call. = FALSE)
    }
  }
  existentes <- .admon_choices_valores(datos, catalogo, padre, padre2)
  if (valor %in% toupper(trimws(existentes))) {
    stop("La opción ya existe en este nivel.", call. = FALSE)
  }
  if (anidado) {
    relaciones <- .admon_choices_relaciones(datos)
    relaciones <- rbind(relaciones, data.frame(catalogo = catalogo,
                                               padre = padre, padre2 = padre2, opcion = valor, stringsAsFactors = FALSE))
    attr(datos, "relaciones") <- relaciones
    if (identical(catalogo, "detalle_raz_descarte")) {
      datos$detalle_raz_descarte <- union(datos$detalle_raz_descarte, padre)
    }
    if (!catalogo %in% c("detalle_origen", "detalle_raz_descarte") && !valor %in% datos[[catalogo]]) {
      datos[[catalogo]] <- c(datos[[catalogo]], valor)
    }
  } else {
    datos[[catalogo]] <- c(datos[[catalogo]], valor)
  }
  datos
}

.admon_choices_mover_local <- function(datos, catalogo, indice, direccion,
                                       padre = "", padre2 = "") {
  valores <- .admon_choices_valores(datos, catalogo, padre, padre2)
  destino <- indice + if (identical(direccion, "subir")) -1L else 1L
  if (length(indice) != 1L || is.na(indice) || indice < 1L || destino < 1L ||
      destino > length(valores)) return(datos)
  if (catalogo %in% c("detalle_origen", "detalle_raz_descarte", "categoria", "producto")) {
    relaciones <- .admon_choices_relaciones(datos)
    filas <- which(relaciones$catalogo == catalogo & relaciones$padre == padre &
                     (catalogo != "producto" | relaciones$padre2 == padre2))
    relaciones[c(filas[indice], filas[destino]), ] <-
      relaciones[c(filas[destino], filas[indice]), , drop = FALSE]
    attr(datos, "relaciones") <- relaciones
  } else {
    orden <- seq_along(valores)
    orden[c(indice, destino)] <- c(destino, indice)
    datos[[catalogo]] <- valores[orden]
  }
  datos
}

.admon_choices_eliminar_local <- function(datos, catalogo, indice,
                                          padre = "", padre2 = "") {
  valores <- .admon_choices_valores(datos, catalogo, padre, padre2)
  if (length(indice) != 1L || is.na(indice) || indice < 1L || indice > length(valores)) {
    stop("La opción seleccionada ya no existe.", call. = FALSE)
  }
  valor <- valores[[indice]]
  relaciones <- .admon_choices_relaciones(datos)
  if (identical(catalogo, "raz_descarte") &&
      any(relaciones$catalogo == "detalle_raz_descarte" & relaciones$padre == valor)) {
    stop("Elimine primero los detalles asociados a la razón de descarte.", call. = FALSE)
  }
  if (identical(catalogo, "origen") &&
      any(relaciones$catalogo == "detalle_origen" & relaciones$padre == valor)) {
    stop("Elimine primero los detalles asociados al origen.", call. = FALSE)
  }
  if (identical(catalogo, "linneg") &&
      any(relaciones$catalogo == "categoria" & relaciones$padre == valor)) {
    stop("Elimine primero las categorías asociadas a la línea.", call. = FALSE)
  }
  if (identical(catalogo, "categoria") &&
      any(relaciones$catalogo == "producto" & relaciones$padre == padre &
          relaciones$padre2 == valor)) {
    stop("Elimine primero los productos asociados a esta categoría.", call. = FALSE)
  }
  if (catalogo %in% c("detalle_origen", "detalle_raz_descarte", "categoria", "producto")) {
    filas <- which(relaciones$catalogo == catalogo & relaciones$padre == padre &
                     (catalogo != "producto" | relaciones$padre2 == padre2))
    relaciones <- relaciones[-filas[indice], , drop = FALSE]
    attr(datos, "relaciones") <- relaciones
    if (catalogo %in% c("categoria", "producto") &&
        !any(relaciones$catalogo == catalogo & relaciones$opcion == valor)) {
      datos[[catalogo]] <- datos[[catalogo]][datos[[catalogo]] != valor]
    }
  } else {
    datos[[catalogo]] <- valores[-indice]
  }
  datos
}

.admon_choices_guardar_cambios <- function(nuevos, base) {
  .admon_choices_validar(nuevos)
  .admon_choices_bloqueo(function() {
    actual <- .admon_choices_leer()
    if (!identical(actual, base)) {
      stop("El RDS cambió en otra sesión. Recargue antes de guardar.", call. = FALSE)
    }
    .admon_choices_guardar(nuevos)
    .admon_choices_actualizacion(shiny::isolate(.admon_choices_actualizacion()) + 1L)
    invisible(TRUE)
  })
}

# Los códigos persistidos no cambian al administrar los nombres de los tipos.
.admon_choices_renombrar_tipo <- function(datos, indice, valor) {
  tipos <- datos$tipo_nota
  if (length(indice) != 1L || is.na(indice) || indice < 1L || indice > length(tipos)) {
    stop("El tipo seleccionado ya no existe.", call. = FALSE)
  }
  valor <- .admon_choices_normalizar(valor)
  if (valor %in% toupper(trimws(names(tipos)[-indice]))) stop("Ese nombre ya existe.", call. = FALSE)
  names(tipos)[indice] <- valor
  datos$tipo_nota <- tipos
  datos
}
.admon_choices_rotulos <- function(valores) {
  rotulos <- names(valores)
  if (is.null(rotulos)) return(toupper(as.character(valores)))
  toupper(ifelse(!is.na(rotulos) & nzchar(rotulos), rotulos, as.character(valores)))
}

# Colores de dimensiones dentro del mismo RDS y guardado confirmado ----
.admon_choices_colores <- function(datos) {
  colores <- attr(datos, "colores")
  if (is.null(colores)) return(data.frame(catalogo = character(), padre = character(), padre2 = character(),
    opcion = character(), color = character()))
  campos <- c("catalogo", "padre", "padre2", "opcion", "color")
  if (!is.data.frame(colores) || !all(campos %in% names(colores)) ||
      anyNA(colores[campos]) || any(!grepl("^#[[:xdigit:]]{6}$", colores$color))) {
    stop("La configuración de colores del catálogo no es válida.", call. = FALSE)
  }
  colores[campos]
}
.admon_choices_color_local <- function(datos, catalogo, opcion, color, padre = "", padre2 = "") {
  if (identical(catalogo, "producto")) stop("El color del producto se deriva de su categoría.", call. = FALSE)
  if (length(color) != 1L || is.na(color) || !grepl("^#[[:xdigit:]]{6}$", color)) {
    stop("El color debe tener formato hexadecimal #RRGGBB.", call. = FALSE)
  }
  if (!opcion %in% .admon_choices_valores(datos, catalogo, padre, padre2)) {
    stop("La opción ya no pertenece al catálogo seleccionado.", call. = FALSE)
  }
  colores <- .admon_choices_colores(datos)
  misma <- colores$catalogo == catalogo & colores$padre == padre & colores$padre2 == padre2 &
    colores$opcion == opcion
  colores <- colores[!misma, , drop = FALSE]
  colores <- rbind(colores, data.frame(catalogo = catalogo, padre = padre, padre2 = padre2,
    opcion = opcion, color = toupper(color), stringsAsFactors = FALSE))
  attr(datos, "colores") <- colores
  datos
}
