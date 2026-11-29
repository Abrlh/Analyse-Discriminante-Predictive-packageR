library(shiny)
library(bslib)

# Loads the package (unless it is already loaded by devtools::load_all())
if (!"ldapred" %in% loadedNamespaces()) library(ldapred)

# Theme of the application: the colours of the mock-up
app_theme <- bs_theme(
  version = 5,
  primary = "#4f46e5",    # indigo: main colour
  success = "#0f766e",    # teal
  warning = "#b45309",    # amber
  info    = "#6d28d9",    # violet
  base_font = font_collection("Inter", "Segoe UI", "system-ui", "sans-serif"),
  code_font = font_collection("JetBrains Mono", "Consolas", "monospace"),
  "border-radius" = "0.75rem",
  "card-border-radius" = "1rem"
)

# Palettes offered in the « Thème » menu (main colour)
palettes <- c(
  "Indigo"       = "#4f46e5",
  "Sarcelle"     = "#0f766e",
  "Violet"       = "#7c3aed",
  "Framboise"    = "#be123c",
  "Orange brûlé" = "#c2410c"
)

# Custom style, to match the mock-up
app_theme <- bs_add_rules(app_theme, "
  /* Cadres dont le contenu (menus déroulants) peut dépasser sans être coupé */
  .card.overflow-visible, .card.overflow-visible > .card-body {
    overflow: visible !important;
  }

  /* Barre de chargement du fichier : plus haute, texte lisible */
  .shiny-file-input-progress {
    height: 1.75rem !important; margin-top: .5rem; border-radius: .6rem;
  }
  .shiny-file-input-progress .progress-bar {
    font-size: .9rem; font-weight: 600; line-height: 1.75rem;
  }

  /* Fond de page gris-bleu clair (mode clair), cartes blanches qui ressortent */
  [data-bs-theme='light'] body { background-color: #f4f5fb; }

  /* Cartes : bordure légère, ombre douce, titres en gras */
  .card {
    border: 1px solid var(--bs-border-color-translucent);
    box-shadow: 0 1px 2px rgba(15,23,42,.04), 0 8px 24px rgba(15,23,42,.06);
  }
  .card-header {
    background: transparent; border-bottom: 0;
    font-weight: 700; padding-top: 1.1rem;
  }

  /* Barre d'onglets colorée (couleur principale du thème) */
  .navbar {
    background-color: var(--bs-primary) !important;
    border-bottom: 0;
    box-shadow: 0 6px 20px rgba(var(--bs-primary-rgb), .30);
    padding-top: 1rem; padding-bottom: 1rem;
  }
  .navbar .navbar-brand { color: #ffffff !important; }
  .navbar .nav-link {
    color: rgba(255,255,255,.85) !important;
    border-radius: .75rem; padding: .75rem 2.1rem !important;  /* cadre plus large */
    font-weight: 600; margin: 0 .3rem;
    display: inline-flex; align-items: center; gap: .55rem;
    transition: background-color .18s ease, color .18s ease,
                transform .18s ease, box-shadow .18s ease;
  }
  .navbar .nav-link svg { transition: transform .18s ease; }
  /* Plus d'espace : entre le logo et les onglets, et entre les onglets */
  .navbar .navbar-brand { margin-right: 2.5rem; }
  .navbar .navbar-nav { gap: .35rem; }
  /* Icônes des indicateurs (cartes blanches) : couleur du thème, sans dégradé.
     bslib leur met sinon un dégradé de couleurs fixes, qui ignore le thème. */
  .bslib-value-box:not(.bg-primary) .value-box-showcase,
  .bslib-value-box:not(.bg-primary) .value-box-showcase svg {
    background: none !important;
    -webkit-text-fill-color: currentColor !important;
    color: var(--bs-primary) !important;
  }
  .bslib-value-box:not(.bg-primary) .value-box-showcase svg,
  .bslib-value-box:not(.bg-primary) .value-box-showcase svg * {
    fill: var(--bs-primary) !important;
  }
  /* Survol : l'onglet s'éclaircit, se soulève et son icône grossit un peu */
  .navbar .nav-link:hover {
    background: rgba(255,255,255,.18); color: #ffffff !important;
    transform: translateY(-2px);
    box-shadow: 0 6px 14px rgba(0,0,0,.18);
  }
  .navbar .nav-link:hover svg { transform: scale(1.15); }
  /* Onglet actif : carré arrondi blanc */
  .navbar .nav-link.active {
    background: #ffffff !important; color: var(--bs-primary) !important;
    box-shadow: 0 4px 12px rgba(0,0,0,.15);
  }
  .navbar .navbar-toggler { border-color: rgba(255,255,255,.6); }
  .navbar .navbar-toggler-icon { filter: invert(1) brightness(2); }
  .navbar bslib-input-dark-mode { color: #ffffff; }

  /* Logo de la barre */
  .brand-logo {
    width: 2.6rem; height: 2.6rem; border-radius: .8rem;
    background: #ffffff; color: var(--bs-primary);
    display: inline-flex; align-items: center; justify-content: center;
  }

  /* Menu des palettes */
  .palette-dot {
    display: inline-block; width: 14px; height: 14px; border-radius: 50%;
    margin-right: .6rem; vertical-align: -2px;
  }

  /* Onglet Aide : cartes d'étapes et questions en gras */
  .step-card { transition: transform .15s ease, box-shadow .15s ease; }
  .step-card:hover { transform: translateY(-4px);
    box-shadow: 0 12px 28px rgba(15,23,42,.12); }
  .step-icon {
    width: 3.2rem; height: 3.2rem; border-radius: 1rem;
    display: inline-flex; align-items: center; justify-content: center;
  }
  .accordion-button { font-weight: 700; }

  /* Indicateurs clés : contour visible (aussi en mode sombre) et animation */
  .bslib-value-box {
    border: 1px solid var(--bs-border-color) !important;
    transition: transform .15s ease, box-shadow .15s ease;
  }
  .bslib-value-box:hover {
    transform: translateY(-4px);
    box-shadow: 0 12px 28px rgba(0,0,0,.18);
  }

  /* Mode sombre : contours des cartes plus visibles */
  [data-bs-theme='dark'] .card,
  [data-bs-theme='dark'] .bslib-value-box {
    border-color: rgba(255,255,255,.16) !important;
    box-shadow: 0 1px 2px rgba(0,0,0,.3), 0 8px 24px rgba(0,0,0,.35);
  }

  /* Boutons et champs plus arrondis */
  .btn { font-weight: 600; border-radius: .65rem; }
  .selectize-input, .form-control, .form-select { border-radius: .65rem; }

  /* Variables choisies affichées comme des puces colorées */
  .selectize-control.multi .selectize-input > div {
    background: rgba(var(--bs-primary-rgb), .12); color: var(--bs-primary);
    border-radius: 999px; padding: 2px 10px; font-weight: 600;
  }

  /* Bloc de description du modèle */
  pre {
    background: var(--bs-tertiary-bg); border: 0;
    border-radius: .75rem; padding: 1rem;
  }
")

# ---------------------------------------------------------------------------
# Helper functions
# ---------------------------------------------------------------------------

# French translation of the DT tables
dt_french <- list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/fr-FR.json")

# Downloads a remote file (URL) into a temporary file.
# Returns the local path, or NULL (with a notification) on failure.
download_data <- function(url) {
  clean <- sub("[?#].*$", "", url)          # without parameters (?...) or anchor (#...)
  ext <- tools::file_ext(clean)
  path <- tempfile(fileext = if (nzchar(ext)) paste0(".", ext) else ".txt")
  ok <- tryCatch({
    utils::download.file(url, path, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) {
    showNotification(paste("Impossible de télécharger le fichier :",
                           conditionMessage(e)), type = "error")
    FALSE
  })
  if (ok) path else NULL
}

# Reads a data file (text or xlsx).
# Returns a data.frame, or NULL (with a notification) on failure.
read_data <- function(path, name, sep, dec) {
  ext <- tolower(tools::file_ext(name))
  df <- tryCatch({
    if (ext == "xlsx") {
      as.data.frame(readxl::read_excel(path))
    } else {
      read.table(path, header = TRUE, sep = sep, dec = dec,
                 na.strings = c("NA", ""))
    }
  }, error = function(e) {
    showNotification(paste("Erreur lors de la lecture du fichier :",
                           conditionMessage(e)), type = "error")
    NULL
  })
  if (is.null(df)) return(NULL)

  # Detects the text columns that look like numbers with a decimal
  # comma (decimal separator probably badly chosen).
  # A column is concerned if almost all its values are numbers
  # (with or without a comma: "5,1", "3", "-2,75") AND at least one value
  # contains a comma
  looks_numeric <- vapply(df, function(col) {
    if (!is.character(col)) return(FALSE)
    values <- trimws(col[!is.na(col)])
    if (length(values) == 0) return(FALSE)
    mean(grepl("^-?[0-9]+(,[0-9]+)?$", values)) > 0.9 &&
      any(grepl(",", values, fixed = TRUE))
  }, logical(1))
  if (any(looks_numeric)) {
    # Automatic conversion: comma replaced by a point, then to a number
    df[looks_numeric] <- lapply(df[looks_numeric], function(col) {
      as.numeric(sub(",", ".", col, fixed = TRUE))
    })
    showNotification(
      paste0("Les colonnes ", paste(names(df)[looks_numeric], collapse = ", "),
             " contenaient des nombres avec une virgule décimale : elles ont ",
             "été converties en numériques. Vérifiez le séparateur décimal."),
      type = "warning", duration = NULL)
  }

  # Text columns become factors (needed for the target)
  df[] <- lapply(df, function(col) if (is.character(col)) factor(col) else col)
  df
}

# Runs a computation of the package without ever crashing the app.
# Warnings become orange notifications, errors become red
# notifications; on error, the function returns NULL.
safe_run <- function(expr, error_prefix) {
  tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      showNotification(conditionMessage(w), type = "warning")
      invokeRestart("muffleWarning")
    }),
    error = function(e) {
      showNotification(paste(error_prefix, conditionMessage(e)),
                       type = "error", duration = NULL)
      NULL
    }
  )
}

# One colour per class, in the order of the classes of the model
# (teal, amber, violet, raspberry, blue, green... recycled if needed)
class_colors <- function(classes) {
  pal <- c("#0f766e", "#b45309", "#6d28d9", "#be123c", "#0369a1", "#4d7c0f")
  stats::setNames(rep(pal, length.out = length(classes)), classes)
}

# One colour per level of a categorical illustrative variable
level_colors <- function(levels) {
  pal <- c("#4f46e5", "#0ea5e9", "#f59e0b", "#10b981", "#ec4899", "#64748b")
  stats::setNames(rep(pal, length.out = length(levels)), levels)
}

# One row of a horizontal bar chart:
# label on the left, bar in the middle (share between 0 and 1), text on the right
bar_row <- function(label, share, color, text) {
  div(class = "d-flex align-items-center gap-3 mb-2",
    span(class = "fw-semibold text-truncate", style = "width: 110px;", label),
    div(class = "flex-grow-1 rounded-pill",
        style = "height: 14px; background: var(--bs-tertiary-bg); overflow: hidden;",
        div(class = "rounded-pill",
            style = sprintf("height: 14px; width: %.1f%%; background: %s;",
                            100 * share, color))),
    span(class = "fw-bold text-end",
         style = "width: 64px; font-variant-numeric: tabular-nums;", text)
  )
}

# Label followed by an (i) icon that shows an explanation on hover
label_info <- function(label, info) {
  tagList(label, " ",
          tooltip(bsicons::bs_icon("info-circle", class = "text-body-secondary"),
                  info))
}

# French labels of the parameters (recap)
method_labels <- c(classic = "Classique", highdim = "Grande dimension")
selection_labels <- c(none = "Aucune", forward = "Ascendante (forward)",
                      backward = "Descendante (backward)",
                      anova = "Filtre ANOVA (grande dimension)",
                      stepwise = "Pas à pas (stepwise)")

# Help card shown instead of an empty content
empty_state <- function(icon, title, text, button = NULL) {
  card(card_body(
    class = "text-center py-5",
    div(class = "mb-3 text-primary", bsicons::bs_icon(icon, size = "3rem")),
    h4(class = "fw-bold", title),
    p(class = "text-body-secondary mx-auto", style = "max-width: 560px;", text),
    button
  ))
}

# Card of a step of the Aide tab, with a button to the related tab
step_card <- function(n, icon, color, title, text, button_id, button_label) {
  card(
    class = "step-card h-100", fill = FALSE,
    card_body(
      fillable = FALSE,
      div(class = "d-flex align-items-center justify-content-between mb-3",
          span(class = sprintf("step-icon bg-%s-subtle text-%s", color, color),
               bsicons::bs_icon(icon, size = "1.6rem")),
          span(class = sprintf("fs-1 fw-bold text-%s opacity-25", color), n)),
      h5(class = "fw-bold", title),
      p(class = "text-body-secondary", text)
    ),
    card_footer(
      actionButton(button_id, button_label, icon = icon("arrow-right"),
                   class = sprintf("btn-outline-%s w-100", color))
    )
  )
}

# List of values shown as pills (beyond max_n: « +N »)
pills <- function(x, cls = "bg-primary-subtle text-primary-emphasis",
                  max_n = 8, center = FALSE) {
  shown <- utils::head(x, max_n)
  div(class = paste("d-flex flex-wrap gap-1 mt-1",
                    if (center) "justify-content-center"),
      lapply(shown, function(v) {
        span(class = paste("badge rounded-pill fw-semibold", cls), v)
      }),
      if (length(x) > max_n) {
        span(class = "badge rounded-pill text-bg-secondary",
             paste0("+", length(x) - max_n))
      })
}

# One row of the recap: icon, label, value
recap_row <- function(icon, label, value) {
  div(class = "d-flex gap-3 py-2 border-bottom",
      div(class = "text-primary flex-shrink-0 pt-1",
          bsicons::bs_icon(icon, size = "1.2rem")),
      div(class = "flex-grow-1",
          div(class = "small text-body-secondary", label),
          div(class = "fw-semibold", value)))
}

# Banner: the settings have changed since the last fit
stale_alert <- function(button_id) {
  div(class = "alert alert-warning d-flex flex-wrap align-items-center gap-3",
      bsicons::bs_icon("exclamation-triangle", size = "1.3rem"),
      div(class = "flex-grow-1",
          tags$strong("Les résultats correspondent au modèle entraîné précédemment."),
          " Les données ou les réglages ont changé depuis : réentraînez le modèle",
          " pour mettre les résultats à jour."),
      actionButton(button_id, "Aller à l'onglet Variables",
                   class = "btn-warning btn-sm"))
}

# Confusion matrix shown as a heat map (HTML table)
heatmap_table <- function(cm) {
  cls <- colnames(cm)
  row_tot <- rowSums(cm)

  # Header: the predicted classes
  header <- tags$tr(
    tags$th(""),
    lapply(cls, function(k) tags$th(class = "text-center small text-body-secondary", k))
  )

  # One row per observed class, one coloured cell per predicted class
  body <- lapply(rownames(cm), function(r) {
    tags$tr(
      tags$th(class = "small text-body-secondary", r),
      lapply(cls, function(k) {
        v <- cm[r, k]
        share <- if (row_tot[r] > 0) v / row_tot[r] else 0
        # Main colour of the theme (indigo #4f46e5), more or less opaque
        bg <- if (v == 0) "var(--bs-tertiary-bg)"
              else sprintf("rgba(var(--bs-primary-rgb), %.2f)", 0.15 + 0.85 * share)
        fg <- if (share > 0.5) "#ffffff" else "var(--bs-body-color)"
        tags$td(v, class = "text-center fw-bold fs-5",
                style = sprintf("background:%s; color:%s; border-radius:.6rem; height:64px; vertical-align:middle;",
                                bg, fg))
      })
    )
  })

  tags$table(class = "w-100", style = "border-collapse: separate; border-spacing: 6px;",
             tags$thead(header), tags$tbody(body))
}

# ---------------------------------------------------------------------------
# User interface
# ---------------------------------------------------------------------------

ui <- page_navbar(
  id = "tabs",
  title = tags$span(class = "d-flex align-items-center gap-3",
                    span(class = "brand-logo",
                         bsicons::bs_icon("graph-up-arrow", size = "1.4rem")),
                    span(class = "fw-bold fs-3", style = "letter-spacing: -0.02em;",
                         "ldapred")),
  window_title = "ldapred - Analyse discriminante prédictive",
  theme = app_theme,
  fillable = FALSE,
  # Translates the end-of-upload text of fileInput (« Upload complete »)
  header = tags$head(tags$script(HTML("
    document.addEventListener('DOMContentLoaded', function () {
      new MutationObserver(function () {
        document.querySelectorAll('.shiny-file-input-progress .progress-bar')
          .forEach(function (bar) {
            if (bar.textContent === 'Upload complete') {
              bar.textContent = 'Chargement terminé';
            }
          });
      }).observe(document.body, { childList: true, subtree: true, characterData: true });
    });
  "))),

  # Left spacer: with the right one, it centres the tabs
  nav_spacer(),

  # ---- Tab 1: Données (data) ----------------------------------------------
  nav_panel(
    title = "Données", value = "Données", icon = bsicons::bs_icon("database"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        title = "Charger les données", width = 340,
        fileInput("file", "Fichier (CSV, TXT ou XLSX)",
                  accept = c(".csv", ".txt", ".tsv", ".xlsx"),
                  buttonLabel = "Parcourir...",
                  placeholder = "Aucun fichier sélectionné"),
        textInput("url", "Ou l'adresse (URL) d'un fichier",
                  placeholder = "https://exemple.org/donnees.txt", width = "100%"),
        actionButton("load_url", "Charger depuis l'URL", icon = icon("link"),
                     class = "btn-outline-primary btn-sm w-100 mb-2"),
        tags$p(class = "fw-semibold mt-2 mb-2", "Ou un jeu d'exemple"),
        actionButton("example_penguins", "Manchots de Palmer (mixte)",
                     icon = icon("snowflake"),
                     class = "btn-outline-primary btn-sm w-100 mb-3"),
        radioButtons("sep", "Séparateur (fichiers texte uniquement)",
                     choices = c("Tabulation" = "\t", "Point-virgule" = ";",
                                 "Virgule" = ","),
                     selected = "\t"),
        radioButtons("dec", "Séparateur décimal",
                     choices = c("Point" = ".", "Virgule" = ","),
                     selected = ".", inline = TRUE)
      ),
      card(
        # At least the height of the left panel, and it grows with the
        # table: no inner scroll bar
        fill = FALSE, style = "min-height: 100%;",
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("table"), "Aperçu des données"),
        card_body(
          fillable = FALSE, class = "overflow-visible",
          # Before loading: centred message, instead of an empty table
          conditionalPanel(
            "!output.has_data",
            div(class = "d-flex flex-column justify-content-center align-items-center text-center text-body-secondary",
                style = "min-height: 340px;",   # smaller than before: no scrolling
                div(class = "mb-3 text-primary", bsicons::bs_icon("cloud-upload", size = "5rem")),
                h3(class = "fw-bold text-body", "Aucune donnée chargée"),
                p(class = "fs-5 mx-auto mb-0", style = "max-width: 560px;",
                  "Choisissez un fichier dans le panneau de gauche, ou cliquez",
                  "sur « Manchots de Palmer » pour essayer avec un jeu d'exemple."))
          ),
          # After loading: pills and preview of the table
          conditionalPanel(
            "output.has_data",
            uiOutput("data_badges"),
            DT::DTOutput("data_preview")
          )
        ),
        # Button to the next step, in the card footer (under the table)
        # Card footer shown only with data (otherwise empty height)
        conditionalPanel(
          "output.has_data",
          card_footer(
            div(class = "d-flex flex-wrap justify-content-end align-items-center gap-3",
                span(class = "text-body-secondary",
                     "Données prêtes. Étape suivante :"),
                actionButton("next_vars", "Choisir les variables",
                             class = "btn-primary"))
          )
        )
      )
    )
  ),

  # ---- Tab 2: Variables ---------------------------------------------------
  nav_panel(
    title = "Variables", value = "Variables", icon = bsicons::bs_icon("sliders"),

    # Without data: only the message, no cards and no recap
    conditionalPanel(
      "!output.has_data",
      empty_state("database", "Aucune donnée chargée",
        "Commencez par charger un fichier, ou un jeu d'exemple, dans l'onglet Données.",
        actionButton("go_data", "Aller à l'onglet Données",
                     icon = icon("arrow-left"), class = "btn-primary"))
    ),

    # With data: the two cards and the recap
    conditionalPanel(
      "output.has_data",
      layout_columns(
        col_widths = breakpoints(md = c(12, 12, 12), lg = c(4, 4, 4)),

        # ---- Card 1: the variables -------------------------------------------
        card(
          fill = FALSE, class = "overflow-visible h-100",
          card_header(class = "d-flex align-items-center gap-2",
                      bsicons::bs_icon("list-check"), "Variables"),
          card_body(
            fillable = FALSE, class = "overflow-visible",
            style = "min-height: 520px;",

            tags$h6(class = "fw-bold d-flex align-items-center gap-2",
                    bsicons::bs_icon("bullseye", class = "text-primary"),
                    "1. Variable cible (catégorielle)"),
            uiOutput("target_ui"),
            hr(),

            tags$h6(class = "fw-bold d-flex align-items-center gap-2",
                    bsicons::bs_icon("check2-square", class = "text-success"),
                    "2. Variables explicatives"),
            uiOutput("explanatory_ui"),
            hr(),

            tags$h6(class = "fw-bold d-flex align-items-center gap-2",
                    bsicons::bs_icon("lightbulb", class = "text-warning"),
                    "3. Variables illustratives (facultatif)"),
            helpText("Elles ne servent pas au modèle : elles aident à interpréter les classes prédites."),
            uiOutput("illustrative_ui")
          )
        ),

        # ---- Card 2: the parameters of the model ------------------------------
        card(
          fill = FALSE, class = "overflow-visible h-100",
          card_header(class = "d-flex align-items-center gap-2",
                      bsicons::bs_icon("gear"), "Paramètres du modèle"),
          card_body(
            fillable = FALSE, class = "overflow-visible",
            style = "min-height: 520px;",

            selectInput("method", label_info("Méthode de LDA",
                          "Classique : covariance intra-classes commune, pour le cas usuel (beaucoup plus d'individus que de variables). Grande dimension : covariance régularisée, pour de nombreuses variables ou des variables corrélées."),
                        choices = c("Classique" = "classic",
                                    "Grande dimension" = "highdim"),
                        width = "100%"),

            # Shrinkage: only for the high-dimensional LDA
            conditionalPanel(
              "input.method == 'highdim'",
              checkboxInput("shrink_auto",
                label_info("Estimer automatiquement le shrinkage",
                  "La matrice de covariance est rapprochée de sa diagonale pour la stabiliser. Par défaut, l'intensité λ est estimée à partir des données (Schäfer et Strimmer, 2005)."),
                value = TRUE),
              conditionalPanel(
                "!input.shrink_auto",
                sliderInput("shrinkage", "Intensité du shrinkage (λ)",
                            min =0.01, max = 1, value = 0.1, step = 0.01, width = "100%")
              )
            ),
            selectInput("selection", label_info("Sélection de variables",
                          "Ascendante : ajoute une à une les variables les plus significatives. Descendante : part de toutes les variables et retire les moins significatives. Pas à pas : ascendante, avec possibilité de retirer une variable devenue non significative. Filtre ANOVA : garde les variables qui séparent le mieux les classes, chacune prise seule (rapide, pour la grande dimension)."),
                        choices = c("Aucune" = "none",
                                    "Ascendante (forward)" = "forward",
                                    "Descendante (backward)" = "backward",
                                    "Pas à pas (stepwise)" = "stepwise",
                                    "Filtre ANOVA (grande dimension)" = "anova"),
                        width = "100%"),

            # Significance level to enter: forward, stepwise and ANOVA filter
            conditionalPanel(
              "input.selection == 'forward' || input.selection == 'stepwise' || input.selection == 'anova'",
              sliderInput("alpha_in", label_info("Seuil d'entrée",
                            "Une variable entre dans le modèle si la p-value de son test F partiel est inférieure à ce seuil."),
                          min = 0.01, max = 1, value = 0.15, step = 0.01,
                          width = "100%")
            ),
            # Significance level to stay: backward and stepwise
            conditionalPanel(
              "input.selection == 'backward' || input.selection == 'stepwise'",
              sliderInput("alpha_out", label_info("Seuil de maintien",
                            "Une variable est retirée du modèle si la p-value de son test F partiel dépasse ce seuil."),
                          min = 0.01, max = 1, value = 0.15, step = 0.01,
                          width = "100%")
            ),
            # Maximum number of iterations: forward, backward and stepwise
            conditionalPanel(
              "input.selection == 'forward' || input.selection == 'backward' || input.selection == 'stepwise'",
              numericInput("max_iter", label_info("Nombre maximal d'itérations",
                             "Sécurité : la sélection s'arrête si elle atteint ce nombre d'étapes."),
                           value = 100, min = 1, step = 1, width = "100%"),
              checkboxInput("anova_prefilter",
                label_info("Pré-filtre ANOVA (grande dimension)",
                  "Avant la sélection, un filtre ANOVA garde les variables qui séparent le mieux les classes, chacune prise seule. Utile quand il y a beaucoup de variables."),
                value = FALSE)
            ),
            # Maximum number of variables: ANOVA filter (alone or as a pre-filter)
            conditionalPanel(
              "input.selection == 'anova' || ((input.selection == 'forward' || input.selection == 'backward' || input.selection == 'stepwise') && input.anova_prefilter)",
              numericInput("max_var", label_info("Nombre maximal de variables (ANOVA)",
                             "Le filtre ANOVA garde au plus ce nombre de variables. Laisser vide : pas de limite."),
                           value = NA, min = 1, step = 1, width = "100%")
            ),
            uiOutput("threshold_warning"),
            hr(),

            checkboxInput("use_test",
              label_info("Réserver un échantillon test",
                "Une partie des individus n'est pas utilisée pour l'apprentissage : elle sert à mesurer le taux de bonne classification sur des individus que le modèle n'a jamais vus. C'est une évaluation plus honnête que sur les données d'apprentissage."),
              value = FALSE),
            conditionalPanel(
              "input.use_test",
              sliderInput("test_prop", "Part de l'échantillon test",
                          min = 10, max = 50, value = 30, step = 5, post = " %",
                          width = "100%"),
              numericInput("seed",
                label_info("Graine aléatoire",
                  "Fixe le tirage de l'échantillon test : avec la même graine, on obtient le même découpage, donc les mêmes résultats."),
                value = 123, width = "100%")
            )
          )
        ),

        # ---- Card 3: the recap -----------------------------------------------
        card(
          fill = FALSE, class = "h-100 border-primary",
          card_header(class = "d-flex align-items-center gap-2 text-primary",
                      bsicons::bs_icon("clipboard-check"), "Récapitulatif"),
          card_body(fillable = FALSE, style = "min-height: 520px;",
                    uiOutput("recap_ui")),
          card_footer(
            actionButton("run", "Entraîner le modèle", icon = icon("play"),
                         class = "btn-primary btn-lg w-100")
          )
        )
      )
    )
  ),

  # ---- Tab 3: Résultats (results) -----------------------------------------
  nav_panel(
    title = "Résultats", value = "Résultats", icon = bsicons::bs_icon("bar-chart"),

    uiOutput("stale_res"),
    conditionalPanel(
      "!output.has_analysis",
      empty_state("bar-chart", "Aucun modèle entraîné",
        "Choisissez la variable cible et les variables explicatives, puis cliquez sur « Entraîner le modèle » : les résultats s'afficheront ici.",
        actionButton("go_vars_res", "Aller à l'onglet Variables",
                     icon = icon("arrow-left"), class = "btn-primary"))
    ),
    conditionalPanel(
      "output.has_analysis",

    # The 4 key indicators
    layout_columns(
      fill = FALSE,
      col_widths = breakpoints(md = c(6, 6, 6, 6), lg = c(3, 3, 3, 3)),
      value_box(
        title = "Taux de bonne classification",
        value = textOutput("vb_accuracy"),
        showcase = bsicons::bs_icon("check-circle"),
        theme = "primary",
        p(textOutput("vb_accuracy_sub", inline = TRUE))
      ),
      value_box(
        title = "Individus utilisés",
        value = textOutput("vb_n"),
        showcase = bsicons::bs_icon("people", class = "text-primary"),
        p(textOutput("vb_n_sub", inline = TRUE))
      ),
      value_box(
        title = "Variables du modèle",
        value = textOutput("vb_vars"),
        showcase = bsicons::bs_icon("layers", class = "text-primary"),
        p(textOutput("vb_vars_sub", inline = TRUE))
      ),
      value_box(
        title = "Classes",
        value = textOutput("vb_classes"),
        showcase = bsicons::bs_icon("tags", class = "text-primary"),
        p(textOutput("vb_classes_sub", inline = TRUE))
      )
    ),

    # Confusion matrix (heat map) and description of the model
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("grid-3x3"), "Matrice de confusion"),
        card_body(
          helpText("Lignes : classes observées. Colonnes : classes prédites. ",
                   "Plus la case est foncée, plus elle contient d'individus."),
          uiOutput("confusion_ui"),
          textOutput("confusion_note")
        )
      ),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("info-circle"), "Description du modèle"),
        card_body(fillable = FALSE, uiOutput("model_desc_ui"))
      )
    ),

    # Evaluation on the test sample
    card(
      card_header(class = "d-flex align-items-center gap-2",
                  bsicons::bs_icon("clipboard-check"),
                  "Évaluation sur l'échantillon test"),
      card_body(uiOutput("test_ui"))
    ),

    # Global evaluation and relevance of the variables
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("clipboard-data"), "Évaluation globale du modèle"),
        card_body(uiOutput("wilks_ui"))
      ),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("bar-chart-steps"), "Pertinence des variables"),
        card_body(uiOutput("var_tests_ui"))
      )
    ),

    # Steps of the variable selection
    card(
      card_header(class = "d-flex align-items-center gap-2",
                  bsicons::bs_icon("list-ol"), "Étapes de la sélection"),
      card_body(uiOutput("selection_steps"))
    ),

    # Coefficients and illustrative variables
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("calculator"),
                    "Coefficients des fonctions de classement"),
        card_body(tableOutput("coefficients"))
      ),
      card(
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("lightbulb"), "Variables illustratives"),
        card_body(uiOutput("illus_ui"), uiOutput("illus_plot"))
      )
    )
    )
  ),

  # ---- Tab 4: Prédiction (prediction) -------------------------------------
  nav_panel(
    title = "Prédiction", value = "Prédiction", icon = bsicons::bs_icon("crosshair"),

    uiOutput("stale_pred"),
    conditionalPanel(
      "!output.has_analysis",
      empty_state("crosshair", "Aucun modèle à utiliser",
        "Pour prédire de nouveaux individus, entraînez d'abord un modèle dans l'onglet Variables.",
        actionButton("go_vars_pred", "Aller à l'onglet Variables",
                     icon = icon("arrow-left"), class = "btn-primary"))
    ),
    conditionalPanel(
      "output.has_analysis",
    # Two cards side by side: the form and the prediction of the observation
    layout_columns(
      col_widths = breakpoints(md = c(12, 12), lg = c(7, 5)),
      card(
        fill = FALSE, class = "h-100",
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("person"), "Un individu"),
        card_body(fillable = FALSE, uiOutput("new_form")),
        card_footer(
          actionButton("predict_one", "Prédire cet individu",
                       icon = icon("bullseye"), class = "btn-primary btn-lg w-100"))
      ),
      card(
        fill = FALSE, class = "h-100",
        card_header(class = "d-flex align-items-center gap-2",
                    bsicons::bs_icon("stars"), "Prédiction de l'individu"),
        card_body(fillable = FALSE, uiOutput("pred_one_ui"))
      )
    ),
    card(
      card_header(class = "d-flex align-items-center gap-2",
                  bsicons::bs_icon("file-earmark-spreadsheet"),
                  "Un fichier d'individus"),
      card_body(
        fillable = FALSE,
        fileInput("new_file",
                  "Fichier de nouveaux individus (mêmes options de lecture que l'onglet Données)",
                  accept = c(".csv", ".txt", ".tsv", ".xlsx"),
                  buttonLabel = "Parcourir...",
                  placeholder = "Aucun fichier sélectionné",
                  width = "100%"),
        actionButton("example_new", "Ou l'exemple : 12 nouveaux manchots",
                     icon = icon("snowflake"),
                     class = "btn-outline-primary btn-sm mb-3"),
        # Before loading: explanation and expected columns
        conditionalPanel("!output.has_pred_file", uiOutput("pred_file_hint")),
        # After: download button and table of the predictions
        conditionalPanel(
          "output.has_pred_file",
          div(class = "d-flex justify-content-end mb-3",
              downloadButton("download_pred", "Télécharger les prédictions",
                             class = "btn-primary")),
          DT::DTOutput("pred_file")
        )
      )
    )
    )
  ),

  # ---- Tab 5: Aide (help) -------------------------------------------------
  nav_panel(
    title = "Aide", value = "Aide", icon = bsicons::bs_icon("question-circle"),

    div(class = "mb-2",
        h3(class = "fw-bold mb-1", "Comment utiliser l'application"),
        p(class = "text-body-secondary",
          "Quatre étapes, de vos données à la prédiction de nouveaux individus.")),

    layout_columns(
      col_widths = breakpoints(md = c(6, 6, 6, 6), lg = c(3, 3, 3, 3)),
      step_card(1, "database", "primary", "Charger les données",
                "Un fichier texte (tabulation par défaut), CSV ou Excel, ou le jeu d'exemple des manchots de Palmer.",
                "help_go_data", "Aller aux données"),
      step_card(2, "sliders", "success", "Choisir les variables",
                "La variable cible, les variables explicatives et, si besoin, des variables illustratives.",
                "help_go_vars", "Choisir les variables"),
      step_card(3, "bar-chart", "warning", "Entraîner le modèle",
                "Puis lire les résultats : taux de bonne classification, matrice de confusion, échantillon test.",
                "help_go_res", "Voir les résultats"),
      step_card(4, "crosshair", "info", "Prédire",
                "Un nouvel individu au formulaire, ou tout un fichier d'individus à télécharger.",
                "help_go_pred", "Prédire")
    ),

    card(
      card_header(class = "d-flex align-items-center gap-2",
                  bsicons::bs_icon("chat-left-text"), "Questions fréquentes"),
      accordion(
        accordion_panel(
          "Qu'est-ce que l'analyse discriminante linéaire prédictive ?",
          "Une méthode d'apprentissage supervisé : à partir d'individus dont on connaît la classe, elle construit une fonction de classement par classe, puis affecte chaque nouvel individu à la classe la plus probable."
        ),
        accordion_panel(
          "À quoi servent les variables illustratives ?",
          "Elles ne participent pas au calcul du modèle. Elles aident à interpréter les résultats, en montrant comment elles se répartissent selon les classes prédites."
        ),
        accordion_panel(
          "Comment les variables qualitatives sont-elles traitées ?",
          "Chaque variable qualitative est codée en indicatrices 0/1, une par modalité, sauf la plus fréquente, qui sert de référence. Les modalités rares (moins de 1 % des individus) sont regroupées dans une modalité « other ». Le même codage est réappliqué aux nouveaux individus : une modalité jamais vue à l'apprentissage est traitée comme « other » (ou comme la référence), avec un avertissement. Avec une sélection de variables, une variable qualitative est gardée en entier dès qu'une de ses indicatrices est retenue."
        ),
        accordion_panel(
          "Quelle méthode de sélection choisir ?",
          "Stepwise est la méthode de référence : elle ajoute et retire des variables à chaque étape. Forward ne fait qu'ajouter et convient aussi aux données avec beaucoup de variables. Backward part de toutes les variables et demande plus d'individus que de variables. Le filtre ANOVA teste chaque variable séparément : il est très rapide et sert en grande dimension, seul ou comme pré-filtre avant une autre méthode."
        ),
        accordion_panel(
          "Quand utiliser la LDA grande dimension ?",
          "Quand il y a beaucoup de variables par rapport au nombre d'individus, ou des variables très corrélées : la LDA classique devient alors instable ou impossible. La version grande dimension rapproche la matrice de covariance de sa diagonale (shrinkage), avec une intensité estimée automatiquement ou fixée par vous."
        ),
        accordion_panel(
          "Comment lire le test global et la pertinence des variables ?",
          "Le lambda de Wilks varie entre 0 et 1 : plus il est proche de 0, mieux les classes sont séparées. Le F de Rao et sa p-value testent l'égalité des moyennes des classes. Pour chaque variable, le lambda partiel mesure ce qu'elle apporte en plus des autres : une petite p-value signifie qu'elle est utile au modèle."
        ),
        accordion_panel(
          "Que deviennent les valeurs manquantes ?",
          "Les lignes incomplètes sont retirées pour l'apprentissage, avec un avertissement. Lors de la prédiction, elles reçoivent une prédiction vide, et le fichier garde le même nombre de lignes."
        ),
        accordion_panel(
          "Pourquoi le taux de bonne classification est-il optimiste ?",
          "Il est calculé sur les données qui ont servi à construire le modèle. Pour une évaluation honnête, il faut un échantillon test que le modèle n'a pas vu."
        )
      )
    )
  ),

  # ---- Right of the navbar: colour palette, light / dark mode -------------
  nav_spacer(),
  do.call(nav_menu, c(
    list(title = "Thème", icon = bsicons::bs_icon("palette"), align = "right"),
    # One entry per palette: colour dot + name
    lapply(seq_along(palettes), function(i) {
      nav_item(actionLink(
        paste0("palette_", i),
        tagList(span(class = "palette-dot",
                     style = sprintf("background: %s;", palettes[[i]])),
                names(palettes)[i]),
        class = "dropdown-item"))
    })
  )),
  nav_item(input_dark_mode(id = "dark_mode", mode = "light"))
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------
server <- function(input, output, session) {

  # Data source: "none" at start, then "file", "url" or "penguins"
  source_type <- reactiveVal("none")
  observeEvent(input$file, source_type("file"))
  observeEvent(input$example_penguins, source_type("penguins"))

  # Loading from a URL: the address is checked, then stored
  url_value <- reactiveVal(NULL)
  observeEvent(input$load_url, {
    u <- trimws(input$url)
    if (!grepl("^https?://", u)) {
      showNotification("Indiquez une adresse qui commence par http:// ou https://.",
                       type = "error")
      return()
    }
    url_value(u)
    source_type("url")
  })

  # File downloaded only once per address (not at each change
  # of separator)
  url_path <- reactive({
    req(url_value())
    withProgress(message = "Téléchargement du fichier...", value = 0.5,
                 download_data(url_value()))
  })

  # Training data: according to the last chosen source
  data <- reactive({
    switch(source_type(),
      file = {
        req(input$file)
        df <- read_data(input$file$datapath, input$file$name, input$sep, input$dec)
        req(df)
        df
      },
      url = {
        req(url_path())
        df <- read_data(url_path(), sub("[?#].*$", "", url_value()),
                        input$sep, input$dec)
        req(df)
        df
      },
      penguins = ldapred::palmer_penguins,
      req(FALSE)   # "none": nothing is loaded yet
    )
  })
  # Pills: rows, columns, numeric, categorical
  output$data_badges <- renderUI({
    df <- data()
    n_num <- sum(vapply(df, is.numeric, logical(1)))
    n_cat <- ncol(df) - n_num
    badge <- function(text, cls) {
      span(class = paste("badge rounded-pill fs-6 fw-semibold px-3 py-2", cls), text)
    }

    src <- switch(source_type(),
      penguins = "Exemple : manchots de Palmer",
      url = basename(sub("[?#].*$", "", url_value())),
      input$file$name)
    div(class = "d-flex flex-wrap gap-2 mb-3",
      badge(src, "text-bg-dark"),
      badge(paste(nrow(df), "lignes"), "bg-body-tertiary text-body border"),
      badge(paste(ncol(df), "colonnes"), "bg-body-tertiary text-body border"),
      badge(paste(n_num, "numérique(s)"), "text-bg-primary"),
      badge(paste(n_cat, "catégorielle(s)"), "text-bg-info")
    )
    
  })

  # Interactive preview of the table
  output$data_preview <- DT::renderDT({
    DT::datatable(data(), options = list(pageLength = 10, scrollX = TRUE,
                                         language = dt_french))
  })

  # Menu of the target: only the categorical columns (factors)
  output$target_ui <- renderUI({
    df <- data()
    cat_cols <- names(df)[vapply(df, is.factor, logical(1))]
    selectInput("target", NULL, choices = cat_cols, width = "100%")
  })

  # Menu of the explanatory variables: all the columns except the target
  output$explanatory_ui <- renderUI({
    req(input$target)
    others <- setdiff(names(data()), input$target)
    selectInput("explanatory", NULL, width = "100%",
                choices = others, selected = others, multiple = TRUE)
  })

  # Menu of the illustrative variables: all the columns except the target (optional)
  output$illustrative_ui <- renderUI({
    req(input$target)
    others <- setdiff(names(data()), input$target)
    selectInput("illustrative", NULL, width = "100%",
                choices = others, multiple = TRUE)
  })

  # Recap of the choices, with a consistency check
  output$recap_ui <- renderUI({
    req(input$target)
    expl <- input$explanatory
    illus <- input$illustrative

    # Problems that prevent the fit
    problems <- c(
      if (length(expl) == 0) "Choisissez au moins une variable explicative.",
      if (length(intersect(expl, illus)) > 0)
        "Une variable ne peut pas être à la fois explicative et illustrative.",
      if (!thresholds_ok())
        "Le seuil d'entrée doit être inférieur ou égal au seuil de maintien."
    )

    thresholds <- switch(input$selection,
      forward  = paste0("Seuil d'entrée : ", input$alpha_in),
      backward = paste0("Seuil de maintien : ", input$alpha_out),
      stepwise = paste0("Entrée : ", input$alpha_in, " · maintien : ", input$alpha_out),
      anova    = paste0("Seuil : ", input$alpha_in,
                        if (isTRUE(input$max_var > 0)) paste0(" · au plus ", input$max_var,
                                                  if (input$max_var > 1) " variables" else " variable")),
      NULL)
    if (!is.null(thresholds) && input$selection %in% c("forward", "backward", "stepwise") &&
        isTRUE(input$anova_prefilter)) {
      thresholds <- paste0(thresholds, " · pré-filtre ANOVA")
    }

    tagList(
      recap_row("bullseye", "Variable cible",
        tagList(input$target,
                span(class = "badge rounded-pill text-bg-primary ms-2",
                     paste(nlevels(data()[[input$target]]), "classes")))),
      recap_row("check2-square",
        sprintf("Variables explicatives (%d)", length(expl)),
        if (length(expl) > 0) pills(expl)
        else span(class = "text-danger", "aucune")),
      recap_row("lightbulb",
        sprintf("Variables illustratives (%d)", length(illus)),
        if (length(illus) > 0) pills(illus, "bg-warning-subtle text-warning-emphasis")
        else span(class = "fw-normal text-body-secondary", "aucune")),
      recap_row("cpu", "Méthode", method_labels[[input$method]]),
      recap_row("funnel", "Sélection de variables",
        tagList(selection_labels[[input$selection]],
                if (!is.null(thresholds))
                  div(class = "small fw-normal text-body-secondary", thresholds))),
      recap_row("clipboard-data", "Échantillon test",
        if (isTRUE(input$use_test))
          sprintf("%s %% · graine %s", input$test_prop, input$seed) else "non"),

      # Final state: ready, or list of the problems
      if (length(problems) > 0) {
        div(class = "alert alert-danger small mt-3 mb-0",
            lapply(problems, function(p) div(bsicons::bs_icon("x-circle"), " ", p)))
      } else {
        div(class = "alert alert-success small mt-3 mb-0",
            bsicons::bs_icon("check-circle"),
            " Tout est prêt : vous pouvez entraîner le modèle.")
      }
    )
  })

  # Fit on click; returns the model and everything needed by the
  # Résultats and Prédiction tabs (frozen at the time of the click)
  analysis <- eventReactive(input$run, {
    req(input$target, input$explanatory)
    if (length(intersect(input$explanatory, input$illustrative)) > 0) {
      showNotification("Une variable ne peut pas être à la fois explicative et illustrative.",
                       type = "error")
      req(FALSE)
    }

    if (!thresholds_ok()) {
      showNotification("Le seuil d'entrée doit être inférieur ou égal au seuil de maintien.",
                       type = "error")
      req(FALSE)
    }

    df <- data()
    X <- df[input$explanatory]
    y <- df[[input$target]]

    # Stratified test sample, drawn by the package (train_test_split)
    test_idx <- integer(0)
    if (isTRUE(input$use_test)) {
      sp <- safe_run(train_test_split(X, y, test_size = input$test_prop / 100,
                                      seed = input$seed),
                     "Erreur lors du découpage apprentissage / test :")
      req(sp)
      test_idx <- sp$test_index
    }
    train_rows <- setdiff(seq_len(nrow(X)), test_idx)
    X_train <- X[train_rows, , drop = FALSE]
    y_train <- y[train_rows]

    m <- LDAClassifier$new(method = input$method, selection = input$selection,
                           slentry = input$alpha_in, slstay = input$alpha_out,
                           max_iter = input$max_iter,
                           max_var = if (isTRUE(input$max_var > 0)) input$max_var else NULL,
                           anova_prefilter = isTRUE(input$anova_prefilter) &&
                             input$selection %in% c("forward", "backward", "stepwise"),
                           shrinkage = if (isTRUE(input$shrink_auto)) NULL else input$shrinkage)
    res <- withProgress(message = "Entraînement du modèle en cours...", value = 0.5, {
      safe_run(m$fit(X_train, y_train), "Erreur lors de l'entraînement du modèle :")
    })
    req(res)

    # Evaluation on the test sample, if requested (computed by the package)
    test_eval <- NULL
    if (length(test_idx) > 0) {
      test_eval <- safe_run(m$evaluate(X[test_idx, , drop = FALSE], y[test_idx]),
                            "Erreur lors de l'évaluation sur l'échantillon test :")
    }

    # Predictions on the training data (for the illustrative variables;
    # the warnings about NA have already been shown during the fit)
    pred_train <- suppressWarnings(m$predict(X_train))

    showNotification("Modèle entraîné.", type = "message")
    list(model = m, train = X_train, vars = input$explanatory, y = y_train,
         pred_train = pred_train,
         illus = df[train_rows, input$illustrative, drop = FALSE],
         test = test_eval, settings = current_settings())
  })

  # After a successful fit, switch to the Résultats tab
  has_run <- reactiveVal(FALSE)
  observeEvent(analysis(), {
    has_run(TRUE)
    nav_select("tabs", selected = "Résultats", session = session)
  })

  # ---- States of the app, used by the conditionalPanel of the UI ---------
  # Is some data loaded?
  output$has_data <- reactive({
    isTRUE(tryCatch(nrow(data()) > 0, error = function(e) FALSE))
  })
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)

  # Has a fit already succeeded?
  output$has_analysis <- reactive(has_run())
  outputOptions(output, "has_analysis", suspendWhenHidden = FALSE)

  # Buttons that lead to the relevant tab
  observeEvent(input$go_data, nav_select("tabs", "Données", session = session))
  observeEvent(input$next_vars, nav_select("tabs", "Variables", session = session))

  # Buttons of the step cards of the Aide tab
  observeEvent(input$help_go_data, nav_select("tabs", "Données", session = session))
  observeEvent(input$help_go_vars, nav_select("tabs", "Variables", session = session))
  observeEvent(input$help_go_res, nav_select("tabs", "Résultats", session = session))
  observeEvent(input$help_go_pred, nav_select("tabs", "Prédiction", session = session))

  # « Thème » menu: change of the main colour of the whole app
  lapply(seq_along(palettes), function(i) {
    observeEvent(input[[paste0("palette_", i)]], {
      session$setCurrentTheme(bs_theme_update(app_theme, primary = palettes[[i]]))
    })
  })
  observeEvent(input$go_vars_res, nav_select("tabs", "Variables", session = session))
  observeEvent(input$go_vars_pred, nav_select("tabs", "Variables", session = session))
  observeEvent(input$go_vars_stale_res, nav_select("tabs", "Variables", session = session))
  observeEvent(input$go_vars_stale_pred, nav_select("tabs", "Variables", session = session))

  # ---- Outdated results -----------------------------------------------------
  # Current settings (data + variables + parameters)
  current_settings <- reactive({
    list(
      source = source_type(),
      file = switch(source_type(),
        file = list(input$file$datapath, input$sep, input$dec),
        url = list(url_value(), input$sep, input$dec),
        NULL),
      target = input$target, explanatory = input$explanatory,
      illustrative = input$illustrative, method = input$method,
      selection = input$selection, alpha_in = input$alpha_in,
      alpha_out = input$alpha_out, max_iter = input$max_iter,
      max_var = input$max_var, anova_prefilter = input$anova_prefilter,
      shrink_auto = input$shrink_auto, shrinkage = input$shrinkage,
      use_test = input$use_test,
      test_prop = input$test_prop, seed = input$seed
    )
  })

  # Have the settings changed since the last successful fit?
  stale <- reactive({
    if (!has_run()) return(FALSE)
    a <- tryCatch(analysis(), error = function(e) NULL)
    !is.null(a) && !identical(current_settings(), a$settings)
  })

  output$stale_res <- renderUI(if (stale()) stale_alert("go_vars_stale_res"))
  output$stale_pred <- renderUI(if (stale()) stale_alert("go_vars_stale_pred"))

  # Description of the model, formatted (all the information comes from
  # the fitted model and from the settings stored at the time of the fit)
  output$model_desc_ui <- renderUI({
    a <- analysis()
    m <- a$model
    st <- a$settings
    counts <- rowSums(m$confusion)          # training class sizes
    cols <- class_colors(m$classes)
    n_used <- sum(counts)
    n_removed <- nrow(a$train) - n_used

    thresholds <- switch(st$selection,
      forward  = paste0("Seuil d'entrée : ", st$alpha_in),
      backward = paste0("Seuil de maintien : ", st$alpha_out),
      stepwise = paste0("Entrée : ", st$alpha_in, " · maintien : ", st$alpha_out),
      anova    = paste0("Seuil : ", st$alpha_in,
                        if (isTRUE(st$max_var > 0)) paste0(" · au plus ", st$max_var,
                                                  if (st$max_var > 1) " variables" else " variable")),
      NULL)
    if (!is.null(thresholds) && st$selection %in% c("forward", "backward", "stepwise") &&
        isTRUE(st$anova_prefilter)) {
      thresholds <- paste0(thresholds, " · pré-filtre ANOVA")
    }

    tagList(
      recap_row("check-circle", "Statut",
        span(class = "badge rounded-pill text-bg-success", "Modèle entraîné")),
      recap_row("people", "Individus utilisés pour l'apprentissage",
        tagList(n_used,
                if (n_removed > 0)
                  div(class = "small fw-normal text-body-secondary",
                      paste(n_removed, "ligne(s) retirée(s) (valeurs manquantes)")))),
      recap_row("tags", sprintf("Classes (%d)", length(m$classes)),
        div(class = "d-flex flex-wrap gap-1 mt-1",
            lapply(m$classes, function(k) {
              span(class = "badge rounded-pill fw-semibold",
                   style = sprintf("background: %s; color: #ffffff;", cols[[k]]),
                   sprintf("%s (%d)", k, counts[[k]]))
            }))),
      recap_row("layers",
        sprintf(if (m$selection == "none")
                  "Variables : %d d'origine, %d colonne(s) après codage" else
                  "Variables : %d d'origine, %d colonne(s) retenue(s) par la sélection",
                length(a$vars), length(m$selected_vars)),
        pills(m$selected_vars, max_n = 12)),
      recap_row("cpu", "Méthode",
        tagList(method_labels[[st$method]],
                if (!is.null(m$shrinkage))
                  div(class = "small fw-normal text-body-secondary",
                      sprintf("Intensité du shrinkage λ = %.3f%s", m$shrinkage,
                              if (isTRUE(st$shrink_auto)) " (estimée)" else " (choisie)")))),
      recap_row("funnel", "Sélection de variables",
        tagList(selection_labels[[st$selection]],
                if (!is.null(thresholds))
                  div(class = "small fw-normal text-body-secondary", thresholds))),
      recap_row("clipboard-data", "Échantillon test",
        if (isTRUE(st$use_test))
          sprintf("%s %% · graine %s", st$test_prop, st$seed) else "non"),

      # Raw output of print(), collapsible
      tags$details(class = "mt-3",
        tags$summary(class = "small text-body-secondary",
                     "Afficher la sortie R de print(model)"),
        verbatimTextOutput("model_print"))
    )
  })

  # Raw output of the model (in the collapsible section)
  output$model_print <- renderPrint({
    print(analysis()$model)
  })
  # Computed even when the collapsible section is closed
  outputOptions(output, "model_print", suspendWhenHidden = FALSE)

  # ---- Key indicators (all read from the package) --------------------------
  output$vb_accuracy <- renderText({
    sprintf("%.1f %%", 100 * analysis()$model$accuracy)
  })
  output$vb_accuracy_sub <- renderText({
    sprintf("Taux d'erreur %.1f %% · données d'apprentissage",
            100 * (1 - analysis()$model$accuracy))
  })

  output$vb_n <- renderText({
    sum(analysis()$model$confusion)
  })
  output$vb_n_sub <- renderText({
    a <- analysis()
    removed <- nrow(a$train) - sum(a$model$confusion)
    if (removed == 0) "Aucune ligne retirée (NA)"
    else paste(removed, "ligne(s) retirée(s) (NA)")
  })

  output$vb_vars <- renderText({
    length(analysis()$model$selected_vars)   # columns used by the model
  })
  output$vb_vars_sub <- renderText({
    a <- analysis()
    if (a$model$selection == "none") {
      paste("colonne(s) après codage, pour", length(a$vars), "variable(s) d'origine")
    } else {
      paste("retenue(s) par la sélection, sur", length(a$vars), "variable(s) d'origine")
    }
  })

  output$vb_classes <- renderText({
    length(analysis()$model$classes)
  })
  output$vb_classes_sub <- renderText({
    paste(analysis()$model$classes, collapse = " · ")
  })

  # ---- Confusion matrix as a heat map ---------------------------------------
  output$confusion_ui <- renderUI({
    heatmap_table(analysis()$model$confusion)
  })

  # Evaluation on the test sample: comparison with the training data
  output$test_ui <- renderUI({
    a <- analysis()
    if (is.null(a$test)) {
      return(div(class = "text-body-secondary",
        bsicons::bs_icon("info-circle"),
        " Aucun échantillon test. Cochez « Réserver un échantillon test » dans",
        " l'onglet Variables pour évaluer le modèle sur des individus qu'il n'a",
        " jamais vus."))
    }
    tagList(
      layout_columns(
        col_widths = c(6, 6),
        value_box(
          title = "Taux sur l'échantillon test",
          value = sprintf("%.1f %%", 100 * a$test$accuracy),
          showcase = bsicons::bs_icon("clipboard-check"),
          theme = "primary",   # follows the chosen palette
          p(sprintf("%d individus que le modèle n'a pas vus", sum(a$test$confusion)))
        ),
        value_box(
          title = "Taux sur l'apprentissage",
          value = sprintf("%.1f %%", 100 * a$model$accuracy),
          showcase = bsicons::bs_icon("mortarboard", class = "text-primary"),
          p("Taux de resubstitution (optimiste)")
        )
      ),
      helpText("Matrice de confusion sur l'échantillon test."),
      heatmap_table(a$test$confusion)
    )
  })

  output$confusion_note <- renderText({
    cm <- analysis()$model$confusion
    sprintf("%d individus sur %d bien classés.", sum(diag(cm)), sum(cm))
  })

  # Readable p-values: "< 0,0001" for very small ones, otherwise 4 decimals
  fmt_p <- function(p) ifelse(p < 1e-4, "< 0,0001", formatC(p, format = "f", digits = 4))

  # Global evaluation: Wilks' lambda + Rao's F
  output$wilks_ui <- renderUI({
    w <- analysis()$model$wilks
    if (is.null(w)) {
      return(p(class = "text-body-secondary mb-0",
               "Non disponible : le modèle a plus de variables que n - K (grande dimension), le lambda de Wilks n'est pas défini."))
    }
    separe <- w$p_value < 0.05
    lignes <- list(
      c("Lambda de Wilks", formatC(w$lambda, format = "f", digits = 4)),
      c("F de Rao", sprintf("%.2f (ddl = %g ; %g)", w$F, w$df1, w$df2)),
      c("p-value", fmt_p(w$p_value))
    )
    tagList(
      tags$table(class = "table table-sm mb-3",
        tags$tbody(lapply(lignes, function(l)
          tags$tr(tags$th(class = "fw-semibold", l[1]),
                  tags$td(class = "text-end", l[2]))))),
      div(class = paste("alert mb-0", if (separe) "alert-success" else "alert-warning"),
          if (separe) {
            "Les classes sont significativement séparées : les centres des classes sont différents (p < 0,05). Plus le lambda est proche de 0, meilleure est la séparation."
          } else {
            "Les classes ne sont pas significativement séparées (p ≥ 0,05) : le modèle discrimine mal."
          })
    )
  })

  # Relevance of each variable, given all the others
  output$var_tests_ui <- renderUI({
    vt <- analysis()$model$variable_tests
    if (is.null(vt)) {
      return(p(class = "text-body-secondary mb-0",
               "Non disponible : le modèle a plus de variables que n - K (grande dimension), le lambda de Wilks n'est pas défini."))
    }
    vt <- vt[order(vt$F, decreasing = TRUE), ]   # from the most useful to the least useful
    tab <- data.frame(
      "Variable"       = vt$variable,
      "Lambda partiel" = formatC(vt$lambda_partial, format = "f", digits = 4),
      "R² partiel"     = formatC(vt$R2_partial, format = "f", digits = 3),
      "F"              = formatC(vt$F, format = "f", digits = 2),
      "p-value"        = fmt_p(vt$p_value),
      check.names = FALSE
    )
    tagList(
      renderTable(tab),
      helpText("Apport de chaque variable en plus de toutes les autres, de la plus utile à la moins utile. Une p-value élevée (> 0,05) signale une variable redondante.")
    )
  })

  # History of the selection: one row per step
  output$selection_steps <- renderUI({
    a <- analysis()
    # Case 1: no selection requested
    if (a$model$selection == "none") {
      return(p(class = "text-body-secondary mb-0", "Aucune sélection de variables demandée : toutes les variables explicatives sont utilisées."))
    }
    # Case 2: selection done, but no step (nothing removed by backward)
    h <- a$model$selection_history
    if (is.null(h) || nrow(h) == 0) {
      return(p(class = "text-body-secondary mb-0",
      sprintf("La sélection n'a retiré aucune variable : toutes restent significatives au seuil de maintien (%s).", a$settings$alpha_out)))
    }

    tab <- data.frame(
      "Étape"           = as.integer(h$step),
      "Action"          = c(add = "Entrée", remove = "Sortie",
                            keep = "Conservée (ANOVA)")[h$action],
      "Variable"        = h$variable,
      "Lambda de Wilks" = ifelse(is.na(h$lambda), "—",
                                 formatC(h$lambda, format = "f", digits = 4)),
      "R² partiel"      = formatC(h$R2_partial, format = "f", digits = 3),
      "F"               = formatC(h$F, format = "f", digits = 2),
      "p-value"         = fmt_p(h$p_value),
      check.names = FALSE
    )
    # ANOVA pre-filter followed by a backward that removed nothing: say so,
    # otherwise one could think the selection was not applied
    note_backward <- if (a$model$selection == "backward" && !any(h$action == "remove")) {
      p(class = "small mb-2",
        sprintf("Puis la sélection descendante n'a retiré aucune variable : toutes restent significatives au seuil de maintien (%s).",
                a$settings$alpha_out))
    }
    tagList(
      renderTable(tab),
      note_backward,
      helpText("Lambda de Wilks du modèle après chaque étape : plus il est proche de 0, mieux les classes sont séparées.")
    )
  })

  # Coefficients: shown automatically as soon as the LDA provides them
  output$coefficients <- renderTable({
    coef <- analysis()$model$coefficients
    validate(need(!is.null(coef),
      "Coefficients non disponibles pour ce modèle."))
    coef
  }, rownames = TRUE, digits = 4)

  # Choice of the illustrative variable to study
  output$illus_ui <- renderUI({
    a <- analysis()
    validate(need(ncol(a$illus) > 0,
      "Aucune variable illustrative choisie dans l'onglet Variables."))
    selectInput("illus_var", "Variable illustrative", choices = names(a$illus))
  })

  # Illustrative variables: bars according to the type of the variable
  output$illus_plot <- renderUI({
    a <- analysis()
    req(input$illus_var, input$illus_var %in% names(a$illus))
    col <- a$illus[[input$illus_var]]
    classes <- a$model$classes
    cols <- class_colors(classes)

    if (is.numeric(col)) {
      # Numeric: mean per predicted class, bar proportional to the largest one
      means <- tapply(col, a$pred_train, mean, na.rm = TRUE)
      mx <- max(abs(means), na.rm = TRUE)
      tagList(
        helpText("Moyenne de la variable dans chaque classe prédite."),
        lapply(classes, function(k) {
          bar_row(k, abs(means[[k]]) / mx, cols[[k]], sprintf("%.2f", means[[k]]))
        })
      )
    } else {
      # Categorical: distribution of the levels in each predicted class
      tab <- table(a$pred_train, col)
      props <- prop.table(tab, margin = 1)
      lev_cols <- level_colors(colnames(tab))

      rows <- lapply(classes, function(k) {
        segments <- lapply(colnames(tab), function(m) {
          p <- props[k, m]
          if (is.na(p) || p == 0) return(NULL)
          div(class = "d-flex align-items-center justify-content-center text-white small fw-semibold",
              style = sprintf("width: %.1f%%; background: %s;", 100 * p, lev_cols[[m]]),
              if (p >= 0.12) sprintf("%.0f %%", 100 * p))
        })
        div(class = "d-flex align-items-center gap-3 mb-2",
          span(class = "fw-semibold", style = "width: 110px;", k),
          div(class = "flex-grow-1 d-flex rounded-3",
              style = "height: 28px; overflow: hidden; background: var(--bs-tertiary-bg);",
              segments)
        )
      })

      legend <- div(class = "d-flex flex-wrap gap-3 mt-3 small",
        lapply(colnames(tab), function(m) {
          span(class = "d-flex align-items-center gap-2",
               span(style = sprintf("width: 12px; height: 12px; border-radius: 3px; background: %s;",
                                    lev_cols[[m]])),
               m)
        })
      )

      tagList(helpText("Répartition des modalités dans chaque classe prédite."),
              rows, legend)
    }
  })

  # Form built from the explanatory variables
  output$new_form <- renderUI({
    a <- analysis()
    fields <- lapply(seq_along(a$vars), function(i) {
      v <- a$vars[i]
      col <- a$train[[v]]
      id <- paste0("new_", i)
      if (is.numeric(col)) {
        numericInput(id, v, value = round(stats::median(col, na.rm = TRUE), 2),
                     width = "100%")
      } else {
        selectInput(id, v, choices = levels(as.factor(col)), width = "100%")
      }
    })

    tagList(
      helpText("Les valeurs sont pré-remplies avec la médiane (variables numériques)",
               "ou la première modalité (variables qualitatives)."),
      # With many variables, importing a file is more convenient
      if (length(fields) > 12) {
        div(class = "alert alert-info small",
            bsicons::bs_icon("info-circle"),
            sprintf(" Le modèle utilise %d variables. Pour prédire plusieurs individus,", length(fields)),
            " ou si la saisie est trop longue, utilisez plutôt l'import d'un fichier ci-dessous.")
      },
      # Responsive grid: as many columns as the width allows (220 px min.)
      do.call(layout_column_wrap,
              c(list(width = "220px", fill = FALSE, heights_equal = "row"), fields))
    )
  })


  # Prediction of the entered observation, on click on the button
  pred_one <- eventReactive(input$predict_one, {
    a <- analysis()

    # Builds a one-row data.frame with the entered values
    values <- lapply(seq_along(a$vars), function(i) {
      col <- a$train[[a$vars[i]]]
      val <- input[[paste0("new_", i)]]
      if (is.numeric(col)) as.numeric(val)
      else factor(val, levels = levels(as.factor(col)))
    })
    new <- as.data.frame(stats::setNames(values, a$vars), check.names = FALSE)

    res <- safe_run({
      pred <- a$model$predict(new)
      P <- a$model$predict_proba(new)
      data.frame("Classe prédite" = as.character(pred), round(P, 3),
                 check.names = FALSE)
    }, "Erreur lors de la prédiction :")
    req(res)
    res
  })

  # Prediction of the observation: card of the predicted class + probability bars
  output$pred_one_ui <- renderUI({
    # Before the first click: invitation to predict (no empty card)
    res <- tryCatch(pred_one(), error = function(e) NULL)
    if (is.null(res)) {
      return(div(class = "d-flex flex-column align-items-center justify-content-center text-center text-body-secondary h-100 py-4",
                 div(class = "mb-3 text-primary",
                     bsicons::bs_icon("stars", size = "3.5rem")),
                 h5(class = "fw-bold text-body", "Pas encore de prédiction"),
                 p(class = "mb-0",
                   "Réglez les caractéristiques de l'individu, puis cliquez sur",
                   "« Prédire cet individu ».")))
    }
    classes <- analysis()$model$classes
    cols <- class_colors(classes)
    cl <- res[["Classe prédite"]][1]

    # A missing value in the form: no prediction possible
    if (is.na(cl)) {
      return(div(class = "alert alert-warning mb-0",
                 bsicons::bs_icon("exclamation-triangle"),
                 " Une valeur est manquante : impossible de prédire cet individu."))
    }

    probs <- unlist(res[1, classes])
    # The predicted class on top, the membership probabilities below
    tagList(
      div(class = "rounded-4 p-4 mb-4 text-white",
          style = sprintf("background: %s;", cols[[cl]]),
          div(class = "small fw-semibold", "Classe prédite"),
          div(class = "display-6 fw-bold", cl),
          div(class = "small", sprintf("Probabilité : %.1f %%", 100 * probs[[cl]]))),
      h6(class = "fw-bold mb-3", "Probabilités d'appartenance"),
      lapply(classes, function(k) {
        bar_row(k, probs[[k]], cols[[k]], sprintf("%.1f %%", 100 * probs[[k]]))
      })
    )
  })

  # File of new observations (a file or the penguins example).
  # Cleared at each new fit, so that a model is never applied
  # to data prepared for another one
  pred_df <- reactiveVal(NULL)
  observeEvent(analysis(), pred_df(NULL))

  # Keeps the new observations only if they contain all the
  # explanatory variables of the model; otherwise, clear message
  load_new <- function(df, message_erreur) {
    req(df)
    manquantes <- setdiff(analysis()$vars, names(df))
    if (length(manquantes) > 0) {
      showNotification(paste0(message_erreur, " Colonnes manquantes : ",
                              paste(manquantes, collapse = ", "), "."),
                       type = "error", duration = NULL)
      pred_df(NULL)
    } else {
      pred_df(df)
    }
  }

  observeEvent(input$new_file, {
    load_new(read_data(input$new_file$datapath, input$new_file$name,
                       input$sep, input$dec),
             "Le fichier ne contient pas toutes les variables du modèle.")
  })
  observeEvent(input$example_new, {
    load_new(read_data(system.file("extdata", "palmer_penguins_new.txt",
                                   package = "ldapred"),
                       "palmer_penguins_new.txt", "\t", "."),
             paste("L'exemple des 12 nouveaux manchots ne convient qu'à un",
                   "modèle entraîné sur les manchots de Palmer."))
  })

  # Predictions of the file (data + predicted class + probabilities)
  pred_file <- reactive({
    a <- analysis()
    nd <- pred_df()
    req(nd)
    res <- safe_run({
      pred <- a$model$predict(nd)
      # suppressWarnings: the warnings have already been shown by predict()
      P <- suppressWarnings(a$model$predict_proba(nd))
      colnames(P) <- paste0("P(", colnames(P), ")")
      data.frame(nd, "Classe prédite" = pred, round(P, 3), check.names = FALSE)
    }, "Erreur lors de la prédiction :")
    req(res)
    res
  })

  # Has a prediction file been processed successfully?
  output$has_pred_file <- reactive({
    isTRUE(tryCatch(nrow(pred_file()) > 0, error = function(e) FALSE))
  })
  outputOptions(output, "has_pred_file", suspendWhenHidden = FALSE)

  # Before loading: explanation and expected columns
  output$pred_file_hint <- renderUI({
    a <- analysis()
    div(class = "d-flex flex-column align-items-center text-center text-body-secondary py-4",
        div(class = "mb-3 text-primary",
            bsicons::bs_icon("file-earmark-arrow-up", size = "4rem")),
        h5(class = "fw-bold text-body", "Prédire tout un fichier d'individus"),
        p(class = "mx-auto", style = "max-width: 620px;",
          "Choisissez ci-dessus un fichier (texte, CSV ou Excel) contenant les",
          "nouveaux individus. Il doit contenir au moins les colonnes suivantes ;",
          "les colonnes en plus sont conservées dans le résultat."),
        pills(a$vars, max_n = 40, center = TRUE))
  })

  output$pred_file <- DT::renderDT({
    classes <- analysis()$model$classes
    cols <- class_colors(classes)
    DT::datatable(pred_file(), options = list(pageLength = 10, scrollX = TRUE,
                                              language = dt_french)) |>
      DT::formatStyle("Classe prédite",
                      backgroundColor = DT::styleEqual(classes, unname(cols)),
                      color = "white", fontWeight = "bold")
  })

  # Download of the predictions (CSV compatible with French Excel)
  output$download_pred <- downloadHandler(
    filename = function() "predictions.csv",
    content = function(file) {
      utils::write.csv2(pred_file(), file, row.names = FALSE)
    }
  )

    # Stepwise alert: the significance level to enter must be <= the level to stay
  thresholds_ok <- reactive({
    input$selection != "stepwise" || input$alpha_in <= input$alpha_out
  })

  output$threshold_warning <- renderUI({
    if (!thresholds_ok()) {
      div(class = "alert alert-warning small mb-0",
          bsicons::bs_icon("exclamation-triangle"),
          " Le seuil d'entrée doit être inférieur ou égal au seuil de maintien,",
          " sinon une variable peut entrer puis sortir en boucle.")
    }
  })
}

shinyApp(ui, server)