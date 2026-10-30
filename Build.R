# Build.R  (en la carpeta del proyecto)
# =====================================================================
# Compila el libro y lo deja listo para publicar en GitHub Pages.
#
#   source("Build.R")
#
# La web se genera exactamente igual que antes (render.R -> docs/). El
# PDF se genera después, en un proceso de R aparte, y se copia a
# docs/Estadistica-Empresarial.pdf, enlazado desde la portada de la web.
# =====================================================================

# ---------------------------------------------------------------------
# QUÉ GENERAR
#   generar_web: el libro HTML en docs/ (lo de siempre).
#   generar_pdf: además, la versión PDF (A4). Tarda más o menos lo mismo
#                que la web, porque vuelve a ejecutar el código.
# Para corregir erratas deprisa: generar_pdf <- FALSE (y recompilar el
# PDF antes de publicar la versión definitiva).
# ---------------------------------------------------------------------
generar_web   <- FALSE
generar_pdf   <- FALSE
generar_bubok <- TRUE    # edición impresa (Bubok, 17 x 23,5): interior + cubierta

# Papel de la edición impresa (para calcular el grosor del lomo):
# "blanco80", "blanco90", "blanco120" o "ahuesado80".
papel_bubok <- "blanco90"

pdf_destino <- "docs/Estadistica-Empresarial.pdf"


# =====================================================================
# Web
# =====================================================================
build_book <- function() {
  if (!file.exists("render.R")) {
    stop("No se encuentra render.R en la carpeta del proyecto.")
  }
  source("render.R", local = new.env(), encoding = "UTF-8")

  if (!dir.exists("docs")) dir.create("docs", recursive = TRUE)
  if (!file.exists("docs/.nojekyll")) file.create("docs/.nojekyll")
  invisible(TRUE)
}


# =====================================================================
# Versión PDF
# =====================================================================
build_pdf <- function(destino = pdf_destino) {

  if (!requireNamespace("tinytex", quietly = TRUE) ||
      !nzchar(Sys.which("xelatex")) && !tinytex::is_tinytex()) {
    warning("No hay LaTeX instalado: no se genera el PDF (la web sí). ",
            "Instálalo con tinytex::install_tinytex().", call. = FALSE)
    return(invisible(FALSE))
  }

  t0 <- Sys.time()
  message("\n=== Generando la versión PDF... ===")

  # El PDF se compila en una sesión de R NUEVA (proceso aparte). Si se
  # compilara en esta misma sesión, heredaría los paquetes y objetos que
  # ha cargado la web y algún capítulo podría fallar. Un fallo aquí no
  # afecta a la web, ya generada.
  rscript <- file.path(R.home("bin"), "Rscript")
  estado  <- system2(rscript,
                     c("--no-save", "--no-restore", "render.R",
                       "bookdown::pdf_book"),
                     stdout = "", stderr = "")
  ok <- identical(as.integer(estado), 0L)
  if (!ok) message("ERROR al generar el PDF (código ", estado, ").")

  pdf_generado <- "_pdf/EstadisticaEmpresarial.pdf"
  if (ok && file.exists(pdf_generado)) {
    if (!dir.exists(dirname(destino))) dir.create(dirname(destino))
    file.copy(pdf_generado, destino, overwrite = TRUE)
    mb  <- round(file.size(destino) / 1024^2, 1)
    min <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
    message(sprintf("PDF listo: %s (%s MB, %s min).", destino, mb, min))
    invisible(TRUE)
  } else {
    warning("No se ha podido generar el PDF. La web SÍ está actualizada. ",
            "Para diagnosticar, revisa _build/EstadisticaEmpresarial.log.",
            call. = FALSE)
    invisible(FALSE)
  }
}


# =====================================================================
# Edición impresa (Bubok, 17 x 23,5 cm)
# =====================================================================
# Deja en imprenta/:
#   - Estadistica-Empresarial-interior.pdf  (el interior, para subir a Bubok)
#   - Estadistica-Empresarial-interior-ByN.pdf (el mismo en escala de grises,
#     para ver cómo quedaría impreso en blanco y negro; requiere Ghostscript)
#   - Estadistica-Empresarial-cubierta.pdf  (cubierta completa: solapas,
#     contraportada, lomo y portada, con 5 mm de sangrado)
#   - Estadistica-Empresarial-cubierta-guias.pdf (la misma, con las líneas
#     de corte y plegado, solo para revisarla)
# El lomo se calcula con el número de páginas del interior y el papel
# elegido. Antes de subir la cubierta, conviene comprobar las medidas con
# la calculadora de portada del panel de autor de Bubok (y, si difieren,
# corregir pdf/bubok/cubierta/medidas.tex y compilar solo la cubierta con
# build_cubierta()).
build_bubok <- function(papel = papel_bubok) {
  t0 <- Sys.time()
  message("\n=== Generando la edición impresa (Bubok)... ===")
  rscript <- file.path(R.home("bin"), "Rscript")
  estado  <- system2(rscript,
                     c("--no-save", "--no-restore", "render.R",
                       "bookdown::pdf_book", "bubok"),
                     stdout = "", stderr = "")
  interior <- "_pdf_bubok/EstadisticaEmpresarial.pdf"
  if (!identical(as.integer(estado), 0L) || !file.exists(interior)) {
    warning("No se ha podido generar el interior de la edición impresa. ",
            "Revisa _build/EstadisticaEmpresarial.log.", call. = FALSE)
    return(invisible(FALSE))
  }
  if (!dir.exists("imprenta")) dir.create("imprenta")
  file.copy(interior, "imprenta/Estadistica-Empresarial-interior.pdf",
            overwrite = TRUE)

  # Copia en escala de grises (para ver cómo quedaría en blanco y negro)
  build_byn()

  # Número de páginas, del .log de LaTeX
  log <- readLines("_build/EstadisticaEmpresarial.log", warn = FALSE)
  m   <- regmatches(log, regexpr("\\(([0-9]+) pages?", log))
  paginas <- as.integer(gsub("[^0-9]", "", tail(m, 1)))
  build_cubierta(paginas, papel)
  min <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  message(sprintf("Edición impresa lista en imprenta/ (%d páginas, %s min).",
                  paginas, min))
  invisible(TRUE)
}

# Copia en blanco y negro (escala de grises) del interior ya generado.
# Se puede llamar sola, sin recompilar: build_byn()
build_byn <- function(origen  = "imprenta/Estadistica-Empresarial-interior.pdf",
                      destino = "imprenta/Estadistica-Empresarial-interior-ByN.pdf") {
  gs <- buscar_ghostscript()
  if (!nzchar(gs)) {
    message("(No se encuentra Ghostscript: no se genera la copia en blanco y negro.)")
    return(invisible(FALSE))
  }
  estado <- system2(gs, c("-q", "-dNOPAUSE", "-dBATCH", "-dSAFER",
                          "-sDEVICE=pdfwrite",
                          "-sColorConversionStrategy=Gray",
                          "-dProcessColorModel=/DeviceGray",
                          "-dCompatibilityLevel=1.5",
                          paste0("-sOutputFile=", destino), origen))
  if (identical(as.integer(estado), 0L) && file.exists(destino)) {
    message("Copia en blanco y negro: ", normalizePath(destino))
    invisible(TRUE)
  } else {
    warning("Ghostscript no ha podido generar la copia en blanco y negro.",
            call. = FALSE)
    invisible(FALSE)
  }
}

# Ghostscript: R solo lo encuentra si está en el PATH, y el instalador de
# Windows no lo añade. Se busca también en su carpeta habitual
# (C:/Program Files/gs/gsX.YY.Z/bin) y se usa la versión más reciente.
buscar_ghostscript <- function() {
  gs <- tools::find_gs_cmd()
  if (nzchar(gs)) return(gs)
  candidatos <- Sys.glob(c("C:/Program Files/gs/gs*/bin/gswin64c.exe",
                           "C:/Program Files (x86)/gs/gs*/bin/gswin32c.exe"))
  if (length(candidatos) == 0) return("")
  tail(sort(candidatos), 1)
}

build_cubierta <- function(paginas = NULL, papel = papel_bubok,
                           solapa_cm = 9, sangrado_cm = 0.5) {
  dir_cub <- "pdf/bubok/cubierta"
  if (!is.null(paginas)) {
    # Grosor aproximado de cada hoja (2 páginas), en mm
    grosor <- c(blanco80 = 0.100, blanco90 = 0.110,
                blanco120 = 0.150, ahuesado80 = 0.115)[[papel]]
    lomo_cm <- round(paginas / 2 * grosor / 10 + 0.05, 2)
    writeLines(c(
      "% Medidas de la cubierta (las escribe Build.R; se pueden corregir a mano",
      "% con las que da la calculadora de portada de Bubok).",
      sprintf("%% Interior: %d páginas, papel %s.", paginas, papel),
      "\\newlength{\\anchotapa}\\setlength{\\anchotapa}{17cm}",
      "\\newlength{\\altotapa}\\setlength{\\altotapa}{23.5cm}",
      sprintf("\\newlength{\\solapa}\\setlength{\\solapa}{%scm}", solapa_cm),
      sprintf("\\newlength{\\lomo}\\setlength{\\lomo}{%scm}", lomo_cm),
      sprintf("\\newlength{\\sangrado}\\setlength{\\sangrado}{%scm}", sangrado_cm)),
      file.path(dir_cub, "medidas.tex"), useBytes = TRUE)
    message(sprintf("Lomo: %s cm (%d páginas en papel %s).", lomo_cm, paginas, papel))
  }
  # Se compila en una carpeta temporal (dos veces: con y sin guías)
  tmp <- file.path(tempdir(), "cubierta")
  unlink(tmp, recursive = TRUE); dir.create(tmp)
  file.copy(list.files(dir_cub, full.names = TRUE), tmp, overwrite = TRUE)
  if (!dir.exists("imprenta")) dir.create("imprenta")
  for (guias in c(FALSE, TRUE)) {
    if (guias) file.create(file.path(tmp, "guias.flag"))
    viejo <- setwd(tmp)
    ok <- try(tinytex::xelatex("cubierta.tex"), silent = TRUE)
    setwd(viejo)
    if (inherits(ok, "try-error")) {
      warning("No se ha podido compilar la cubierta: ", ok, call. = FALSE)
      return(invisible(FALSE))
    }
    destino <- if (guias) "imprenta/Estadistica-Empresarial-cubierta-guias.pdf"
               else "imprenta/Estadistica-Empresarial-cubierta.pdf"
    file.copy(file.path(tmp, "cubierta.pdf"), destino, overwrite = TRUE)
  }
  invisible(TRUE)
}


# =====================================================================
# Ejecución
# =====================================================================
if (generar_web) build_book()
if (generar_pdf) build_pdf()
if (generar_bubok) build_bubok()
message("\nListo. Revisa el resultado y haz Commit + Push en GitHub Desktop.")
