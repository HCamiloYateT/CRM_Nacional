# Choices Listas Desplegables ----
Choices <- function() {
  catalogos <- .admon_choices_leer()
  catalogos$personas <- .admon_usuarios_choices()
  catalogos
}

VendedoresData <- function(incluir_inactivos = FALSE) {
  catalogo <- .admon_usuarios_filas(incluir_inactivos = incluir_inactivos)
  cargos <- c(CMEDINA = "Coordinador Negocios Industria Nacional",
              JGCANON = "Jefe Negocios Industria Nacional")
  catalogo$Cargo <- unname(cargos[catalogo$usuario])
  catalogo$Cargo[is.na(catalogo$Cargo)] <- "Asesor Comercial"
  data.frame(Asesor = catalogo$usuario, Nombre = catalogo$nombre, Cargo = catalogo$Cargo,
             Email = catalogo$correo, Vigente = catalogo$vigente, stringsAsFactors = FALSE)
}

# Choices anidadas ----
ChoicesAnidadas <- function(catalogo, padre, padre2 = "") {
  .admon_choices_valores(.admon_choices_leer(), catalogo, padre, padre2)
}

# Los formularios abiertos se invalidan únicamente después de un guardado confirmado.
ChoicesReactivos <- function() {
  shiny::reactive({
    .admon_choices_actualizacion()
    .admon_usuarios_actualizacion()
    Choices()
  })
}
