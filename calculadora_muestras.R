# ============================================================
# Calculadora de tamaño de muestra - Diseño de encuestas
# Tipos de muestreo: aleatorio simple, sistemático, estratificado,
# por conglomerados y polietápico. Población finita e infinita.
# Ejecutar con: shiny::runApp("app.R")
# ============================================================

library(shiny)

ui <- fluidPage(
  titlePanel("Cálculo del tamaño de muestra"),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Diseño"),
      selectInput("pob", "Tipo de población",
                  choices = c("Infinita" = "infinita", "Finita" = "finita")),
      conditionalPanel(
        "input.pob == 'finita' && input.tipo != 'estratificado'",
        numericInput("N", "Tamaño de la población (N)", value = 10000, min = 2, step = 100)
      ),
      selectInput("tipo", "Tipo de muestreo",
                  choices = c("Aleatorio simple" = "mas",
                              "Sistemático" = "sistematico",
                              "Estratificado" = "estratificado",
                              "Por conglomerados" = "conglomerados",
                              "Polietápico" = "polietapico")),

      hr(), h4("Parámetro a estimar"),
      radioButtons("param", NULL,
                   choices = c("Proporción" = "prop", "Media" = "media"), inline = TRUE),
      numericInput("conf", "Nivel de confianza (%)", value = 95, min = 50, max = 99.99, step = 1),
      conditionalPanel(
        "input.param == 'prop'",
        numericInput("e_prop", "Error máximo (puntos porcentuales)", value = 3, min = 0.01, step = 0.5),
        conditionalPanel("input.tipo != 'estratificado'",
          numericInput("p", "Proporción esperada p (0.5 = caso más conservador)",
                       value = 0.5, min = 0.001, max = 0.999, step = 0.05))
      ),
      conditionalPanel(
        "input.param == 'media'",
        numericInput("e_med", "Error máximo (unidades de la variable)", value = 1, min = 0.0001, step = 0.1),
        conditionalPanel("input.tipo != 'estratificado'",
          numericInput("sigma", "Desviación típica esperada (σ)", value = 10, min = 0.0001, step = 1))
      ),
      numericInput("resp", "Tasa de respuesta esperada (%)", value = 100, min = 1, max = 100, step = 5),

      # ---- Estratificado ----
      conditionalPanel(
        "input.tipo == 'estratificado'",
        hr(), h4("Estratos"),
        selectInput("alloc", "Afijación",
                    choices = c("Proporcional" = "prop", "Igual" = "igual", "Óptima (Neyman)" = "neyman")),
        numericInput("H", "Número de estratos", value = 3, min = 2, max = 15, step = 1),
        uiOutput("strata_ui")
      ),

      # ---- Conglomerados / polietápico ----
      conditionalPanel(
        "input.tipo == 'conglomerados' || input.tipo == 'polietapico'",
        hr(), h4("Conglomerados"),
        numericInput("m", "Número de conglomerados a seleccionar (opcional)", value = NA, min = 1),
        numericInput("b", "Tamaño medio de conglomerado, unidades por conglomerado (opcional)",
                     value = NA, min = 1),
        numericInput("rho", "Correlación intraclase ρ", value = 0.05, min = 0, max = 1, step = 0.01),
        numericInput("deff", "Efecto de diseño manual (solo si no indicas ni nº ni tamaño de conglomerados)",
                     value = 2, min = 1, step = 0.1)
      ),
      conditionalPanel(
        "input.tipo == 'polietapico'",
        numericInput("etapas", "Número de etapas (opcional; por defecto 2)", value = NA, min = 2, max = 6)
      )
    ),

    mainPanel(
      width = 8,
      uiOutput("resultado"),
      h4("Detalle del cálculo"),
      tableOutput("pasos"),
      uiOutput("detalle_titulo"),
      tableOutput("detalle"),
      h4("Fórmulas utilizadas"),
      uiOutput("formulas"),
      uiOutput("notas")
    )
  )
)

server <- function(input, output, session) {

  # ---------- UI dinámica de estratos ----------
  output$strata_ui <- renderUI({
    H <- input$H
    req(H, H >= 2)
    finita <- input$pob == "finita"
    es_prop <- input$param == "prop"
    lapply(seq_len(H), function(i) {
      fluidRow(
        column(6, numericInput(paste0("Nh", i),
                               if (finita) paste0("N", i, " (tamaño)") else paste0("Peso ", i, " (%)"),
                               value = if (finita) 1000 else round(100 / H, 1), min = 0.0001)),
        column(6, numericInput(paste0("Sh", i),
                               if (es_prop) paste0("p", i) else paste0("σ", i),
                               value = if (es_prop) 0.5 else 10, min = 0.0001))
      )
    })
  })

  # ---------- Cálculo principal ----------
  res <- reactive({
    finita <- input$pob == "finita"
    es_prop <- input$param == "prop"
    tipo <- input$tipo

    validate(need(!is.null(input$conf) && !is.na(input$conf), "Indica el nivel de confianza."))
    z <- qnorm(1 - (1 - input$conf / 100) / 2)
    e <- if (es_prop) input$e_prop / 100 else input$e_med
    validate(need(!is.na(e) && e > 0, "Indica un error máximo positivo."))
    r <- input$resp / 100
    validate(need(!is.na(r) && r > 0, "Indica una tasa de respuesta válida."))

    pasos <- data.frame(Paso = character(), Valor = character(), stringsAsFactors = FALSE)
    add <- function(k, v) pasos[nrow(pasos) + 1, ] <<- c(k, v)
    fmt <- function(x, d = 2) format(round(x, d), nsmall = d, big.mark = ".", decimal.mark = ",")
    notas <- character()
    detalle <- NULL
    detalle_titulo <- NULL

    add("Valor crítico z", fmt(z, 4))
    add("Error máximo e", if (es_prop) paste0(fmt(e * 100), " p.p.") else fmt(e, 4))

    # ---- Estratificado ----
    if (tipo == "estratificado") {
      H <- input$H
      validate(need(!is.null(H) && !is.na(H) && H >= 2, "Indica al menos 2 estratos."))
      Nh <- sapply(seq_len(H), function(i) input[[paste0("Nh", i)]])
      Sh <- sapply(seq_len(H), function(i) input[[paste0("Sh", i)]])
      validate(need(is.numeric(Nh) && is.numeric(Sh) && !anyNA(Nh) && !anyNA(Sh) &&
                      length(Nh) == H && length(Sh) == H, "Completa los datos de todos los estratos."))
      if (es_prop) validate(need(all(Sh > 0 & Sh < 1), "Cada p_h debe estar entre 0 y 1."))
      S2 <- if (es_prop) Sh * (1 - Sh) else Sh^2
      W <- Nh / sum(Nh)
      w <- switch(input$alloc,
                  prop = W,
                  igual = rep(1 / H, H),
                  neyman = W * sqrt(S2) / sum(W * sqrt(S2)))
      N <- if (finita) sum(Nh) else Inf
      num <- sum(W^2 * S2 / w)
      den <- e^2 / z^2 + if (finita) sum(W * S2) / N else 0
      n <- num / den
      add("Población total N", if (finita) fmt(N, 0) else "infinita")
      add("Afijación", c(prop = "Proporcional", igual = "Igual", neyman = "Óptima (Neyman)")[[input$alloc]])
      add("Tamaño de muestra total n", fmt(n))
      n_final <- ceiling(n)
      nh <- ceiling(n_final * w)
      detalle_titulo <- "Reparto por estratos"
      detalle <- data.frame(Estrato = seq_len(H),
                            Peso = paste0(fmt(W * 100, 1), " %"),
                            `Varianza` = fmt(S2, 4),
                            `Muestra n_h` = nh,
                            check.names = FALSE)
      detalle[["Muestra n_h"]] <- as.integer(nh)
      notas <- c(notas, paste0("La suma de las n_h redondeadas es ", sum(nh),
                               " (puede diferir ligeramente de n por el redondeo)."))
      if (!finita) notas <- c(notas, "En población infinita los pesos se normalizan automáticamente a suma 100 %.")
      n_final <- max(n_final, sum(nh))

    } else {
      # ---- Resto de diseños: base MAS ----
      if (es_prop) {
        p <- input$p
        validate(need(!is.na(p) && p > 0 && p < 1, "p debe estar entre 0 y 1."))
        n0 <- z^2 * p * (1 - p) / e^2
      } else {
        sg <- input$sigma
        validate(need(!is.na(sg) && sg > 0, "Indica una desviación típica positiva."))
        n0 <- z^2 * sg^2 / e^2
      }
      add("Tamaño base n₀ (población infinita)", fmt(n0))

      if (finita) {
        N <- input$N
        validate(need(!is.na(N) && N >= 2, "Indica el tamaño de la población N."))
        n_mas <- n0 / (1 + (n0 - 1) / N)
        add("Población N", fmt(N, 0))
        add("n con corrección por población finita", fmt(n_mas))
      } else {
        N <- Inf
        n_mas <- n0
      }
      n <- n_mas

      if (tipo == "sistematico") {
        if (finita) {
          k <- floor(N / ceiling(n))
          add("Intervalo de selección k = N/n", paste0("1 de cada ", k))
          notas <- c(notas, "Elige un arranque aleatorio entre 1 y k y revisa que el marco no tenga periodicidades.")
        } else {
          notas <- c(notas, "En población infinita no hay intervalo k definido: se selecciona sistemáticamente sobre el flujo de unidades (p. ej. 1 de cada k que llegan).")
        }
      }

      if (tipo %in% c("conglomerados", "polietapico")) {
        rho <- input$rho
        validate(need(!is.na(rho) && rho >= 0 && rho <= 1, "ρ debe estar entre 0 y 1."))
        m <- input$m; b <- input$b
        m <- if (is.null(m) || is.na(m)) NA else m
        b <- if (is.null(b) || is.na(b)) NA else b
        add("Correlación intraclase ρ", fmt(rho, 3))

        if (!is.na(m)) {
          den <- 1 - n_mas * rho / m
          validate(need(den > 0, paste0("Con ρ = ", rho, " necesitas más de ",
                                        ceiling(n_mas * rho), " conglomerados para alcanzar la precisión pedida.")))
          n <- n_mas * (1 - rho) / den
          b <- n / m
          add("Conglomerados m (dato)", fmt(m, 0))
          add("Unidades por conglomerado resultantes", fmt(ceiling(b), 0))
          n <- m * ceiling(b)
          deff <- n / n_mas
        } else if (!is.na(b)) {
          deff <- 1 + (b - 1) * rho
          n <- n_mas * deff
          m <- ceiling(n / b)
          add("Unidades por conglomerado b (dato)", fmt(b, 0))
          add("Conglomerados necesarios m = n/b", fmt(m, 0))
          n <- max(n, m * b)
        } else {
          deff <- input$deff
          validate(need(!is.na(deff) && deff >= 1, "El efecto de diseño debe ser ≥ 1."))
          n <- n_mas * deff
          notas <- c(notas, "No has indicado nº ni tamaño de conglomerados: se usa el efecto de diseño manual y no se calcula el número de conglomerados.")
        }
        add("Efecto de diseño (deff)", fmt(deff, 3))
        add("Tamaño con efecto de diseño", fmt(n))

        if (tipo == "polietapico") {
          k <- input$etapas
          k <- if (is.null(k) || is.na(k)) 2 else round(k)
          validate(need(k >= 2, "Un diseño polietápico tiene al menos 2 etapas."))
          add("Número de etapas", as.character(k))
          if (!is.na(m) && !is.na(b)) {
            per_stage <- b^(1 / (k - 1))
            detalle_titulo <- "Reparto orientativo por etapas"
            detalle <- data.frame(
              Etapa = seq_len(k),
              Unidad = c("Unidades primarias (conglomerados)",
                         if (k > 2) paste("Unidades de etapa", 2:(k - 1)),
                         "Unidades finales (elementos)"),
              `Seleccionar` = c(ceiling(m), rep(NA, k - 1)),
              check.names = FALSE)
            sel <- ceiling(m)
            for (j in 2:k) { sel <- sel * ceiling(per_stage); detalle$Seleccionar[j] <- sel }
            detalle$Unidad <- as.character(detalle$Unidad)
            detalle$`Por unidad de la etapa anterior` <- c(ceiling(m), rep(ceiling(per_stage), k - 1))
            detalle$Seleccionar <- as.integer(detalle$Seleccionar)
            detalle$`Por unidad de la etapa anterior` <- as.integer(detalle$`Por unidad de la etapa anterior`)
            notas <- c(notas, "El reparto entre etapas intermedias es orientativo (se reparte el tamaño del conglomerado de forma geométrica); ajústalo según costes y estructura del marco.")
          } else {
            notas <- c(notas, "Indica el número de conglomerados o su tamaño medio para obtener el reparto por etapas.")
          }
        }
      }
      n_final <- ceiling(n)
    }

    n_aj <- ceiling(n_final / r)
    add("Muestra efectiva necesaria", fmt(n_final, 0))
    add("Tasa de respuesta esperada", paste0(fmt(r * 100, 0), " %"))
    add("Muestra a contactar (ajustada por no respuesta)", fmt(n_aj, 0))

    if (finita && is.finite(N) && n_aj > N)
      notas <- c(notas, "⚠ La muestra ajustada supera el tamaño de la población: el diseño no es viable con esa precisión; considera un censo o menor precisión.")

    list(n = n_final, n_aj = n_aj, pasos = pasos, detalle = detalle,
         detalle_titulo = detalle_titulo, notas = notas, tipo = tipo,
         finita = finita, es_prop = es_prop)
  })

  # ---------- Salidas ----------
  output$resultado <- renderUI({
    x <- res()
    div(style = "background:#f0f4f8;border-radius:8px;padding:16px;margin-bottom:16px;",
        h3(style = "margin-top:0;", paste("Muestra efectiva: n =", format(x$n, big.mark = ".", decimal.mark = ","))),
        h4(paste("Muestra a contactar (con no respuesta):", format(x$n_aj, big.mark = ".", decimal.mark = ","))))
  })

  output$pasos <- renderTable(res()$pasos, striped = TRUE, spacing = "s")

  output$detalle_titulo <- renderUI({
    t <- res()$detalle_titulo
    if (is.null(t)) NULL else h4(t)
  })
  output$detalle <- renderTable({
    d <- res()$detalle
    if (is.null(d)) NULL else d
  }, striped = TRUE, spacing = "s", na = "")

  output$formulas <- renderUI({
    x <- res()
    base <- if (x$es_prop)
      "$$n_0=\\frac{z^2\\,p(1-p)}{e^2}$$" else
      "$$n_0=\\frac{z^2\\,\\sigma^2}{e^2}$$"
    fpc <- "$$n=\\frac{n_0}{1+\\frac{n_0-1}{N}}\\quad\\text{(población finita)}$$"
    extra <- switch(x$tipo,
      mas = NULL,
      sistematico = if (x$finita) "$$k=\\left\\lfloor N/n \\right\\rfloor$$" else NULL,
      estratificado = if (x$finita)
        "$$n=\\frac{\\sum_h W_h^2 S_h^2/w_h}{e^2/z^2+\\frac{1}{N}\\sum_h W_h S_h^2}$$" else
        "$$n=\\frac{\\sum_h W_h^2 S_h^2/w_h}{e^2/z^2}$$",
      conglomerados = "$$n = n_{MAS}\\cdot deff,\\qquad deff=1+(b-1)\\rho$$",
      polietapico = "$$n = n_{MAS}\\cdot deff,\\qquad deff=1+(b-1)\\rho$$")
    ajuste <- "$$n_{ajustada}=\\frac{n}{\\text{tasa de respuesta}}$$"
    withMathJax(HTML(paste0(
      if (x$tipo != "estratificado") paste0(base, if (x$finita) fpc else "") else "",
      if (!is.null(extra)) extra else "", ajuste)))
  })

  output$notas <- renderUI({
    n <- res()$notas
    if (length(n) == 0) NULL else tagList(h4("Notas"), tags$ul(lapply(n, tags$li)))
  })
}

shinyApp(ui, server)
