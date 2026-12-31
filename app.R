source("global.R", encoding = "UTF-8")

a_plotly <- requireNamespace("plotly", quietly = TRUE)

missions <- list(
  m1 = list(titre = "1. Le départ change-t-il la solution ?", modele = "lineaire", mois = 36,
    consigne = "Essayez les trois départs prédéfinis, puis cliquez sur deux endroits éloignés de la carte. Avant chaque premier pas, prédisez si vous obtiendrez la même droite et la même SCR. Comparez ensuite Gauss-Newton et Levenberg-Marquardt."),
  m2 = list(titre = "2. Que sait-on du plafond avant de l'observer ?", modele = "gompertz", mois = 10,
    consigne = "Ajustez la croissance sur les 10 premiers mois. Lisez le plafond A estimé, puis ouvrez l'onglet Incertitude : comparez l'ellipse et la région fondée sur la SCR, et le profil de A. Révélez les mois non utilisés, puis passez à 36 mois et refaites les mêmes lectures."),
  m3 = list(titre = "3. Deux convergences donnent-elles le même ajustement ?", modele = "sinus", mois = 36,
    consigne = "Partez de « Fréquence basse », puis de « Fréquence haute ». Mémorisez les deux trajets et comparez les SCR d'arrivée et les courbes. Essayez enfin « Amplitude nulle » avec chacun des deux algorithmes."),
  m4 = list(titre = "4. Que se passe-t-il si l'on place la transition hors des données ?", modele = "logistique", mois = 36,
    consigne = "Comparez le départ « Dans les données » au départ « Transition tardive et raide ». Examinez la courbe de départ et l'état du calcul avec chaque algorithme, puis les tentatives et la coupe de la SCR au départ dans l'onglet Le pas. Rapprochez ensuite le milieu de la transition des données."),
  m5 = list(titre = "5. Trouver un bon départ", modele = "sinus", mois = 36,
    consigne = "Partez de « Fréquence haute » et constatez l'arrivée dans un minimum local. Cliquez ensuite sur « Départ suggéré » et lisez la méthode utilisée. Faites de même pour la logistique, puis pour la Gompertz sur 10 et sur 36 mois.")
)
choix_missions <- setNames(names(missions), vapply(missions, `[[`, "", "titre"))

css <- "
  body { font-size: 18px; }
  .control-label, .radio label, .checkbox label { font-size: 17px; }
  .nav-tabs > li > a { font-size: 18px; font-weight: 600; }
  .form-control, .selectize-input, .selectize-dropdown { font-size: 17px; }
  .btn { font-size: 17px; }
  .irs-single, .irs-from, .irs-to, .irs-min, .irs-max, .irs-grid-text { font-size: 14px !important; }
  .hero-banner { margin: 0 0 18px 0; padding: 20px 30px; border-radius: 10px;
    background: linear-gradient(115deg, #123B5D 0%, #1F6B8E 60%, #7B3F61 100%); color: white; }
  .hero-kicker { font-size: 14px; font-weight: 700; letter-spacing: .08em; text-transform: uppercase; opacity: .9; }
  .hero-title { margin: 0; font-size: 34px; font-weight: 700; color: white; }
  .hero-subtitle { margin-top: 6px; font-size: 18px; opacity: .95; }
  .lecture { padding: 12px 16px; background: #eef5f8; border-left: 5px solid #1F6B8E; margin: 12px 0; font-size: 18px; line-height: 1.5; }
  .question { font-weight: 700; font-size: 19px; margin-bottom: 6px; }
  .metric-grid { display: flex; flex-wrap: wrap; gap: 10px; margin: 8px 0 14px 0; }
  .metric-grid .metric-box { flex: 1 1 190px; }
  .metric-box { border: 1px solid #d9d9d9; border-radius: 6px; padding: 10px 12px; background: #fff; }
  .metric-label { font-size: 16px; }
  .metric-value { font-size: 23px; font-weight: 700; }
  .metric-note { font-size: 15px; color: #444; margin-top: 4px; }
  .metric-target { border: 2px solid #1F6B8E; background: #f3f9fb; }
  .metric-ok { border: 2px solid #117A65; background: #f2faf7; }
  .metric-alerte { border: 2px solid #B03A2E; background: #fdf3f2; }
  .barre-nav { display: flex; gap: 6px; align-items: center; flex-wrap: wrap; margin: 6px 0; }
  .barre-nav .btn { font-size: 20px; padding: 4px 14px; }
  .interpret-box { font-size: 18px; line-height: 1.55; }
  .formule { overflow-x: auto; }
  table.table { font-size: 17px; }
  details summary { font-weight: 600; cursor: pointer; margin: 8px 0; }
  .sidebar-note { font-size: 15px; color: #555; }
"
js_virgule <- "
$(document).on('shiny:sessioninitialized', function() {
  setTimeout(function() {
    $('.js-range-slider').each(function() {
      var s = $(this).data('ionRangeSlider');
      if (s) s.update({ prettify: function(n) { return String(n).replace('.', ','); } });
    });
  }, 400);
});"
mathjax_cfg <- "MathJax.Hub.Config({ tex2jax: { inlineMath: [['$','$'], ['\\\\(','\\\\)']] } });"

carte <- function(titre, valeur, classe = "", note = NULL)
  div(class = paste("metric-box", classe), div(class = "metric-label", titre), div(class = "metric-value", valeur),
      if (!is.null(note)) div(class = "metric-note", note))

ui <- fluidPage(
  tags$head(tags$style(HTML(css)), tags$script(HTML(js_virgule)),
            tags$script(type = "text/x-mathjax-config", HTML(mathjax_cfg))),
  withMathJax(),
  div(class = "hero-banner avec-manuel",
      div(class = "hero-kicker", "Régression — modèles non linéaires"),
      h1(class = "hero-title", "Régression non linéaire"),
      div(class = "hero-subtitle", "La géométrie de la somme des carrés des résidus : chercher, trouver, et mesurer l'incertitude"),
      # Lien vers le manuel
      tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .avec-manuel { position: relative; }
  .avec-manuel a.lien-manuel { position: absolute; right: 24px; top: 50%; transform: translateY(-50%); border-color: #fff !important; text-shadow: none; }
  @media (max-width: 900px) { .avec-manuel a.lien-manuel { position: static; transform: none; margin-top: 12px; } }
"))),
      tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
        title = "Ouvrir le manuel : La fonction d’erreur en régression non linéaire",
        href = "https://dcstats.org/nlinvis/")),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      conditionalPanel("input.onglet != 'intro'",
        selectInput("mission", "Mission", choix_missions),
        radioButtons("modele", "Modèle", c("Linéaire" = "lineaire", "Gompertz" = "gompertz",
                                           "Périodique" = "sinus", "Logistique" = "logistique"), inline = TRUE),
        uiOutput("formule_modele"),
        conditionalPanel("input.modele == 'gompertz'",
          sliderInput("mois", "Mois utilisés pour l'ajustement", min = 10, max = 36, value = 36, step = 1),
          checkboxInput("reveler", "Afficher les mois non utilisés", FALSE)),
        selectInput("preset", "Départ", choices = NULL),
        fluidRow(column(6, numericInput("p1", "Paramètre 1", 5)), column(6, numericInput("p2", "Paramètre 2", 0))),
        actionButton("suggere", "Départ suggéré"),
        div(class = "sidebar-note", "Vous pouvez aussi cliquer sur la carte pour choisir un départ."),
        radioButtons("algo", "Algorithme", c("Gauss-Newton" = "gn", "Levenberg-Marquardt" = "lm"), inline = TRUE),
        radioButtons("echelle", "Couleurs de la carte", c("log10(SCR)" = "log", "SCR" = "scr"), inline = TRUE),
        hr(),
        actionButton("memoriser", "Mémoriser ce trajet"), actionButton("vider_essais", "Effacer"),
        uiOutput("essais_memo"),
        hr(),
        downloadButton("dl_donnees", "Données (CSV)"), downloadButton("dl_iter", "Itérations (CSV)")),
      conditionalPanel("input.onglet == 'intro'",
        div(class = "sidebar-note", "Les réglages apparaissent dans les autres onglets."))
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "onglet",
        tabPanel("Introduction", value = "intro", uiOutput("intro")),
        tabPanel("Laboratoire", value = "labo",
          uiOutput("mission_box"),
          fluidRow(
            column(6, plotOutput("courbe", height = "430px", click = "clic_obs")),
            column(6,
              if (a_plotly) radioButtons("vue_carte", NULL, c("Carte des contours" = "carte", "Relief 3D" = "3d"), inline = TRUE),
              conditionalPanel("typeof input.vue_carte === 'undefined' || input.vue_carte == 'carte'",
                plotOutput("carte", height = "400px", click = "clic_carte", dblclick = "dbl_carte",
                           brush = brushOpts("brosse", resetOnNew = TRUE, delay = 400))),
              if (a_plotly) conditionalPanel("input.vue_carte == '3d'",
                plotly::plotlyOutput("relief_3d", height = "400px"),
                div(class = "sidebar-note", "Faites pivoter le relief avec la souris. Pour choisir un départ ou agrandir une zone, revenez à la carte des contours.")))),
          fluidRow(
            column(6, uiOutput("info_obs")),
            column(6,
              div(class = "barre-nav",
                  actionButton("premier", "⏮", title = "Départ"), actionButton("prec", "◀", title = "Pas précédent"),
                  actionButton("suiv", "▶", title = "Pas suivant"), actionButton("dernier", "⏭", title = "Dernier point")),
              sliderInput("etape", "Itération affichée", min = 0, max = 1, value = 0, step = 1, width = "100%",
                          animate = animationOptions(interval = 900)),
              div(class = "sidebar-note", "Glissez sur la carte pour agrandir une zone ; double-cliquez pour revenir à la vue d'ensemble."))),
          uiOutput("cartes_etat"),
          tags$details(tags$summary("Vérifier mon interprétation"), uiOutput("corrige"))),
        tabPanel("Le pas", value = "pas",
          uiOutput("pas_formule"),
          fluidRow(column(6, plotOutput("pas_carte", height = "430px")),
                   column(6, plotOutput("comparer_algos", height = "430px"))),
          uiOutput("pas_texte"),
          tableOutput("pas_essais"),
          tags$details(tags$summary("Coupe de la SCR au point affiché"),
            radioButtons("coupe_axe", "Paramètre à faire varier", c("Horizontal" = "p1", "Vertical" = "p2"), inline = TRUE),
            plotOutput("coupe_point", height = "340px"))),
        tabPanel("Incertitude", value = "incert",
          uiOutput("inc_cartes"),
          conditionalPanel("output.reprise_utile", actionButton("reprendre_reference", "Utiliser le meilleur point exploré")),
          fluidRow(column(6, plotOutput("inc_region", height = "430px")),
                   column(6, plotOutput("inc_profils", height = "430px"))),
          tableOutput("inc_table"),
          uiOutput("inc_texte")),
        tabPanel("Diagnostic", value = "diag",
          fluidRow(column(6, plotOutput("diag_t", height = "380px")), column(6, plotOutput("diag_pred", height = "380px"))),
          tableOutput("diag_table"),
          uiOutput("diag_texte"))
      )
    )
  )
)

server <- function(input, output, session) {
  m <- reactive(modeles[[input$modele]])
  mois <- reactive(if (input$modele == "gompertz") input$mois else 36)
  dom <- reactive(domaine(input$modele, mois()))
  d <- reactive(m()$donnees(mois()))

  # ---- Missions et départs ---------------------------------------------------
  observeEvent(input$mission, {
    mi <- missions[[input$mission]]
    updateRadioButtons(session, "modele", selected = mi$modele)
    updateSliderInput(session, "mois", value = mi$mois)
    if (input$modele == mi$modele && (mi$modele != "gompertz" || input$mois == mi$mois)) {
      sel <- if (input$mission == "m5") "locale" else names(modeles[[mi$modele]]$departs)[1]
      updateSelectInput(session, "preset", selected = sel)
    }
  })
  observeEvent(list(input$modele, input$mois), {
    x <- m()
    choix <- c(setNames(names(x$departs), x$noms_departs[names(x$departs)]), "Personnalisé" = "perso")
    sel <- if (input$mission == "m5" && input$modele == "sinus") "locale" else names(x$departs)[1]
    updateSelectInput(session, "preset", choices = choix, selected = sel)
    v <- x$departs[[sel]]
    updateNumericInput(session, "p1", label = x$p1, value = v[1])
    updateNumericInput(session, "p2", label = x$p2, value = v[2])
    zoom(NULL); essais(list()); texte_suggere(NULL)
  })
  observeEvent(input$preset, {
    x <- m()$departs[[input$preset]]
    if (is.null(x)) return()
    updateNumericInput(session, "p1", value = x[1]); updateNumericInput(session, "p2", value = x[2])
  }, ignoreInit = TRUE)
  appliquer <- function(v, arrondir = TRUE) {
    updateSelectInput(session, "preset", selected = "perso")
    if (arrondir) v <- signif(v, 5)
    updateNumericInput(session, "p1", value = v[1])
    updateNumericInput(session, "p2", value = v[2])
  }
  observeEvent(input$clic_carte, {
    cl <- input$clic_carte; f <- vue()
    req(is.finite(cl$x), is.finite(cl$y), cl$x >= f$r1[1], cl$x <= f$r1[2], cl$y >= f$r2[1], cl$y <= f$r2[2])
    appliquer(c(cl$x, cl$y))
  })
  texte_suggere <- reactiveVal(NULL)
  observeEvent(input$suggere, {
    s <- depart_suggere(input$modele, d())
    texte_suggere(s$texte); appliquer(s$v)
  })

  depart <- debounce(reactive({
    v <- c(suppressWarnings(as.numeric(input$p1)), suppressWarnings(as.numeric(input$p2)))
    if (length(v) != 2 || any(!is.finite(v))) unlist(m()$departs[[1]]) else v
  }), 300)

  # ---- Calculs ---------------------------------------------------------------
  res <- reactive({ v <- depart(); ajuster(d(), m(), v[1], v[2], input$algo) })
  res_autre <- reactive({ v <- depart(); ajuster(d(), m(), v[1], v[2], if (input$algo == "gn") "lm" else "gn") })
  tr <- reactive(res()$trace)
  reference <- reactive({
    p <- dom(); g <- grille_scr(d(), m(), p$r1, p$r2, 101)
    b <- g[which.min(g$scr), ]
    gauss_newton(d(), m(), b$p1, b$p2)
  })

  etape <- reactiveVal(0)
  observeEvent(tr(), {
    n <- nrow(tr()) - 1; etape(0)
    updateSliderInput(session, "etape", min = 0, max = max(n, 1), value = 0)
  })
  observeEvent(input$etape, etape(min(as.integer(input$etape), nrow(tr()) - 1)), ignoreInit = TRUE)
  aller <- function(i) { i <- max(0, min(i, nrow(tr()) - 1)); etape(i); updateSliderInput(session, "etape", value = i) }
  observeEvent(input$premier, aller(0)); observeEvent(input$dernier, aller(nrow(tr()) - 1))
  observeEvent(input$prec, aller(etape() - 1)); observeEvent(input$suiv, aller(etape() + 1))
  tr_vis <- reactive(tr()[seq_len(etape() + 1), , drop = FALSE])
  position <- reactive(tail(tr_vis(), 1))
  au_bout <- reactive(etape() >= nrow(tr()) - 1)

  # ---- Fenêtre de la carte ---------------------------------------------------
  zoom <- reactiveVal(NULL)
  observeEvent(input$brosse, { b <- input$brosse; zoom(list(r1 = c(b$xmin, b$xmax), r2 = c(b$ymin, b$ymax))) })
  observeEvent(input$dbl_carte, zoom(NULL))
  vue <- reactive(if (is.null(zoom())) list(r1 = dom()$vue1, r2 = dom()$vue2) else zoom())
  grille <- reactive({ f <- vue(); grille_scr(d(), m(), f$r1, f$r2, 121) })
  z_val <- function(x) {
    z <- if (input$echelle == "log") log10(pmax(x, 1e-12)) else x
    if (any(!is.finite(z)) && any(is.finite(z))) z[!is.finite(z)] <- max(z[is.finite(z)])
    z
  }
  z_nom <- reactive(if (input$echelle == "log") "log10(SCR)" else "SCR")

  essais <- reactiveVal(list())
  couleurs_essais <- c("#6C3483", "#2874A6", "#B9770E")
  observeEvent(input$memoriser, {
    e <- essais(); if (length(e) >= 3) return()
    e[[length(e) + 1]] <- list(nom = paste("Trajet", length(e) + 1), couleur = couleurs_essais[length(e) + 1],
                               trace = tr(), statut = res()$statut, algo = input$algo)
    essais(e)
  })
  observeEvent(input$vider_essais, essais(list()))
  meilleur_explore <- reactive({
    trajets <- c(list(reference()$trace, res_autre()$trace), lapply(essais(), `[[`, "trace"))
    candidats <- do.call(rbind, lapply(trajets, function(z) tail(z, 1)))
    candidats[which.min(candidats$scr), , drop = FALSE]
  })
  observeEvent(input$reprendre_reference, {
    b <- meilleur_explore()
    appliquer(c(b$p1, b$p2), arrondir = FALSE)
  })
  output$essais_memo <- renderUI({
    e <- essais(); if (!length(e)) return(div(class = "sidebar-note", "Aucun trajet mémorisé (3 au plus)."))
    tags$ul(style = "font-size:15px; padding-left:18px;", lapply(e, function(x) {
      b <- tail(x$trace, 1)
      tags$li(style = paste0("color:", x$couleur), paste0(x$nom, " (", toupper(x$algo), ") : SCR ", fmt(b$scr), " — ", statut_fr[x$statut]))
    }))
  })

  output$formule_modele <- renderUI(withMathJax(div(class = "formule", paste0("$$", m()$formule, "$$"))))

  # ---- Introduction ----------------------------------------------------------
  output$intro <- renderUI(withMathJax(div(class = "interpret-box",
    h3("Ajuster un modèle, c'est chercher le point le plus bas d'une surface"),
    p("Dans un modèle non linéaire, comme une courbe de croissance ou une transition logistique, chaque paire de paramètres donne une courbe, des résidus, et une ",
      strong("somme des carrés des résidus"), " :"),
    p("$$\\text{SCR}(\\theta_1, \\theta_2) = \\sum_{i=1}^{n} \\big(y_i - f(t_i; \\theta_1, \\theta_2)\\big)^2 .$$"),
    p("La ", strong("carte"), " de l'application colore cette somme pour toutes les paires de paramètres : les vallées sombres sont les bons ajustements. ",
      "Contrairement à la régression linéaire, il n'y a pas de formule directe pour trouver le fond de la vallée : un ", strong("algorithme itératif"),
      " part d'un point de départ et descend pas à pas. Selon le départ, il peut trouver le bon minimum, un minimum local, ou s'arrêter sur un plateau."),
    h3("Les onglets"),
    tags$ul(
      tags$li(strong("Laboratoire"), " : la courbe et ses résidus à gauche, la carte de la SCR (ou son relief en 3D) à droite, le trajet de l'algorithme pas à pas."),
      tags$li(strong("Le pas"), " : la formule du pas de Gauss-Newton avec les nombres de l'itération affichée, la surface que l'algorithme « croit voir », et la comparaison avec Levenberg-Marquardt."),
      tags$li(strong("Incertitude"), " : erreurs types, ellipse de confiance linéarisée comparée à la région fondée sur la SCR, profils et coupes."),
      tags$li(strong("Diagnostic"), " : les résidus après convergence et, pour la croissance, l'erreur de prévision sur les mois non utilisés.")),
    h3("Cinq missions"),
    tags$ol(lapply(missions, function(x) tags$li(sub("^[0-9]\\. ", "", x$titre)))),
    p("Pour chaque mission, notez une prédiction avant de changer un réglage, puis ouvrez « Vérifier mon interprétation » sous le laboratoire."),
    actionButton("commencer", "Commencer la première mission", class = "btn-primary"))))
  observeEvent(input$commencer, updateTabsetPanel(session, "onglet", "labo"))

  output$mission_box <- renderUI({
    mi <- missions[[input$mission]]
    div(class = "lecture", div(class = "question", mi$titre), mi$consigne,
        if (!is.null(texte_suggere())) p(style = "margin-top:8px;", strong("Départ suggéré : "), texte_suggere()))
  })

  # ---- Laboratoire : graphiques ------------------------------------------------
  observation <- reactiveVal(1L)
  observeEvent(d(), observation(1L))
  observeEvent(input$clic_obs, {
    v <- nearPoints(d(), input$clic_obs, xvar = "t", yvar = "y", threshold = 20, maxpoints = 1, allRows = TRUE)
    i <- which(v$selected_); if (length(i)) observation(i)
  })

  output$courbe <- renderPlot({
    x <- m(); dd <- d(); b <- position(); t0 <- tr()[1, ]
    gomp <- input$modele == "gompertz"; tmax <- if (gomp) 36 else max(dd$t)
    tt <- sort(unique(c(seq(min(dd$t), tmax, length.out = 300), max(dd$t))))
    cv <- function(p1, p2, nom) data.frame(t = tt, y = if (x$valide(p1, p2)) x$prediction(tt, p1, p2) else NA, courbe = nom,
                                           periode = ifelse(tt <= max(dd$t), "ajustée", "extrapolée"))
    cb <- rbind(cv(t0$p1, t0$p2, "Départ"), cv(b$p1, b$p2, "Itération affichée"))
    dd$pred <- if (x$valide(b$p1, b$p2)) x$prediction(dd$t, b$p1, b$p2) else NA
    i <- min(observation(), nrow(dd))
    memo <- essais()
    courbes_memo <- do.call(rbind, lapply(memo, function(e) {
      a <- tail(e$trace, 1)
      cv(a$p1, a$p2, e$nom)
    }))
    couleurs <- c("Départ" = "#7f8c8d", "Itération affichée" = "#B64618",
                  setNames(vapply(memo, `[[`, "", "couleur"), vapply(memo, `[[`, "", "nom")))
    g <- ggplot(dd, aes(t, y))
    if (gomp && max(dd$t) < 36) {
      fin <- max(dd$t)
      # Inclure la jonction dans les deux segments pour éviter une coupure.
      prolonger <- function(courbes) {
        lignes <- courbes[courbes$t == fin, , drop = FALSE]
        lignes$periode <- rep("extrapolée", nrow(lignes))
        rbind(courbes, lignes)
      }
      cb <- prolonger(cb)
      if (!is.null(courbes_memo)) courbes_memo <- prolonger(courbes_memo)
    }
    if (gomp && max(dd$t) < 36) {
      g <- g + geom_vline(xintercept = max(dd$t), linetype = "dotted", colour = "grey40")
      if (isTRUE(input$reveler)) { r <- x$donnees(36); g <- g + geom_point(data = r[r$t > max(dd$t), ], shape = 1, colour = "#55788D", size = 2.4) }
    }
    if (!is.null(courbes_memo))
      g <- g + geom_line(data = courbes_memo, aes(colour = courbe, linetype = periode), linewidth = .9, na.rm = TRUE)
    g + geom_segment(aes(xend = t, yend = pred), colour = "#B64618", alpha = .45) +
      geom_segment(data = dd[i, ], aes(xend = t, yend = pred), colour = "#B64618", linewidth = 1.6) +
      geom_line(data = cb, aes(t, y, colour = courbe, linetype = periode), linewidth = 1.05, na.rm = TRUE) +
      geom_point(colour = "grey25", size = 1.9) +
      geom_point(data = dd[i, ], shape = 21, size = 3.4, fill = "#F6CE98", colour = "#8A3015") +
      scale_colour_manual(values = couleurs, name = NULL) +
      scale_linetype_manual(values = c("ajustée" = "solid", "extrapolée" = "dashed"), name = NULL) +
      labs(x = if (gomp) "Mois" else "Temps", y = "Réponse", title = x$titre) + theme_rnl(15) +
      theme(legend.box = "vertical", legend.spacing.y = unit(0, "pt"))
  }, res = 96)

  output$carte <- renderPlot({
    x <- m(); g <- grille(); g$z <- z_val(g$scr); tv <- tr_vis(); ref <- tail(reference()$trace, 1)
    f <- vue()
    p <- ggplot(g, aes(p1, p2)) + geom_raster(aes(fill = z), interpolate = TRUE) +
      geom_contour(aes(z = z), colour = "white", alpha = .55, bins = 12) +
      scale_fill_gradientn(colours = palette_relief, name = z_nom()) +
      coord_cartesian(xlim = f$r1, ylim = f$r2, expand = FALSE)
    for (e in essais()) p <- p + geom_path(data = e$trace, aes(p1, p2), colour = e$couleur, linewidth = .9) +
      geom_point(data = tail(e$trace, 1), aes(p1, p2), colour = e$couleur, shape = 21, fill = "white", size = 3.2, stroke = 1.1)
    p + (if (nrow(tv) > 1L) geom_path(data = tv, aes(p1, p2), colour = "#D55E00", linewidth = 1.1)) +
      geom_point(data = tv, aes(p1, p2), colour = "#D55E00", size = 2) +
      geom_point(data = tail(tv, 1), aes(p1, p2), colour = "#D55E00", shape = 21, fill = "white", size = 3.8, stroke = 1.4) +
      geom_point(data = tv[1, ], aes(p1, p2), shape = 1, stroke = 1.4, size = 4.5, colour = "black") +
      geom_point(data = ref, aes(p1, p2), shape = 23, size = 4.5, stroke = 1.1, colour = "#145A32", fill = "#58D68D") +
      labs(x = x$p1, y = x$p2, title = "Carte de la SCR") + theme_rnl(15) + theme(legend.position = "right")
  }, res = 96)

  output$info_obs <- renderUI({
    x <- m(); dd <- d(); b <- position(); i <- min(observation(), nrow(dd))
    req(x$valide(b$p1, b$p2))
    pr <- x$prediction(dd$t, b$p1, b$p2); r <- dd$y - pr
    div(class = "lecture",
      p(strong(sprintf("Observation %d", i)), sprintf(" (t = %s) : observé %s, prédit %s, résidu %s, carré %s.",
        fmt(dd$t[i]), fmt(dd$y[i]), fmt(pr[i]), fmt(r[i]), fmt(r[i]^2))),
      p(sprintf("La SCR additionne les %d carrés : %s. Cliquez sur un point de la courbe pour en choisir un autre.", nrow(dd), fmt(sum(r^2)))))
  })

  output$cartes_etat <- renderUI({
    b <- position(); r <- res(); x <- m(); ref <- meilleur_explore()
    n_it <- nrow(tr()) - 1
    etat <- if (!au_bout()) carte("État", if (etape() == 0) "Départ" else "En route", "metric-target",
                                  "Avancez jusqu'au dernier point pour lire le diagnostic.")
            else carte("État", statut_fr[r$statut], if (r$statut == "convergence") "metric-ok" else "metric-alerte", r$message)
    ecart <- 100 * (tail(tr(), 1)$scr - ref$scr) / max(ref$scr, 1e-12)
    etiquette <- if (abs(ecart) <= 0.1) "SCR comparable"
                  else if (ecart < 0) paste0(fmt(ecart, 1), " %") else paste0("+", fmt(ecart, 1), " %")
    comp <- if (au_bout() && r$statut == "convergence")
      carte("Par rapport au meilleur autre point exploré", etiquette,
            if (ecart <= 0.1) "metric-ok" else "metric-alerte", paste0("SCR de comparaison ", fmt(ref$scr), "."))
    div(class = "metric-grid",
      carte(paste0("Itération ", etape(), " sur ", n_it), paste("SCR =", fmt(b$scr)), note = paste0(x$p1, " = ", fmt(b$p1, 3), " ; ", x$p2, " = ", fmt(b$p2, 4))),
      carte("Réduction depuis le départ", if (is.finite(tr()$scr[1]) && tr()$scr[1] > 0)
        paste0(fmt(100 * (1 - b$scr / tr()$scr[1]), 1), " %") else "—"),
      etat, comp)
  })

  # ---- Corrigés ------------------------------------------------------------------
  output$corrige <- renderUI({
    mi <- input$mission
    fin <- function(nom, mo = 36, v, algo = "gn") { x <- modeles[[nom]]; r <- ajuster(x$donnees(mo), x, v[1], v[2], algo); c(list(r = r), as.list(tail(r$trace, 1))) }
    txt <- switch(mi,
      m1 = {
        a <- fin("lineaire", 36, c(70, -4)); l <- fin("lineaire", 36, c(70, -4), "lm")
        tagList(p(sprintf("Tous les départs mènent à la même droite (ordonnée %s, pente %s) et à la même SCR, %s. Avec Gauss-Newton, un seul pas suffit : le modèle étant linéaire en ses paramètres, l'approximation linéaire est exacte et la surface est un bol parfait (un paraboloïde). Levenberg-Marquardt, plus prudent, prend %d pas depuis le départ « Éloigné ».",
          fmt(a$p1), fmt(a$p2, 3), fmt(a$scr), l$iteration)))
      },
      m2 = {
        d10 <- modeles$gompertz$donnees(10); d36 <- modeles$gompertz$donnees(36)
        a <- fin("gompertz", 10, c(45, .3)); b <- fin("gompertz", 36, c(45, .3)); c2 <- fin("gompertz", 10, c(140, .05))
        i10 <- inference(d10, modeles$gompertz, c(a$p1, a$p2)); i36 <- inference(d36, modeles$gompertz, c(b$p1, b$p2))
        tagList(p(sprintf("Sur 10 mois, le plafond estimé est A = %s (erreur type %s), très loin du vrai plafond de 80 : la croissance n'a pas encore atteint son point d'inflexion (vers le mois 14), et rien dans les données ne dit où elle s'arrêtera. La corrélation entre A et k vaut %s : la vallée est une longue banane. Depuis le départ « Difficile », l'algorithme s'arrête dans une autre vallée, à A = %s (SCR %s contre %s).",
          fmt(a$p1), fmt(i10$se[1]), fmt(i10$corr, 3), fmt(c2$p1), fmt(c2$scr), fmt(a$scr))),
          p(sprintf("Sur 36 mois, A = %s (erreur type %s) et k = %s : la vallée devient étroite et la région de confiance une petite ellipse. Les observations tardives, et non l'algorithme, lèvent l'ambiguïté.", fmt(b$p1), fmt(i36$se[1]), fmt(b$p2, 4))))
      },
      m3 = {
        a <- fin("sinus", 36, c(4, .6)); b <- fin("sinus", 36, c(4, 1.55)); s1 <- fin("sinus", 36, c(0, .75)); s2 <- fin("sinus", 36, c(0, .75), "lm")
        tagList(p(sprintf("« Fréquence basse » converge vers a = %s et ω = %s (SCR %s) ; « Fréquence haute » converge aussi, mais vers ω = %s, avec une SCR de %s : un minimum local. Le critère de convergence renseigne sur le trajet numérique. Les SCR permettent de comparer les ajustements obtenus sur les mêmes données.",
          fmt(a$p1, 3), fmt(a$p2, 3), fmt(a$scr), fmt(b$p2, 3), fmt(b$scr))),
          p(sprintf("Avec une amplitude nulle, la courbe vaut 0 quelle que soit ω : la colonne de ω dans la jacobienne est nulle et Gauss-Newton s'arrête (%s). Levenberg-Marquardt, qui amortit J'J, peut quand même avancer et atteint ici la SCR %s.",
          tolower(statut_fr[s1$r$statut]), fmt(s2$scr))))
      },
      m4 = {
        a <- fin("logistique", 36, c(4, .65)); b <- fin("logistique", 36, c(26, 2.8)); c2 <- fin("logistique", 36, c(26, 2.8), "lm")
        tagList(p(sprintf("Depuis « Dans les données », le calcul converge vers c = %s et k = %s (SCR %s). Avec une transition au temps 26, très raide, la courbe vaut presque 0 sur toute la période observée : déplacer un peu c ou k ne change rien aux prédictions. La surface est presque plate dans ce voisinage, le gradient est très faible, et les deux algorithmes s'arrêtent (%s ; %s).",
          fmt(a$p1, 3), fmt(a$p2, 3), fmt(a$scr), tolower(statut_fr[b$r$statut]), tolower(statut_fr[c2$r$statut]))),
          p("Dans Le pas, la coupe au point affiché permet d’examiner ce plateau, et le tableau montre les tentatives refusées. Rapprocher le milieu de la transition de la période observée peut rendre les prédictions plus sensibles aux paramètres."))
      },
      m5 = {
        s <- depart_suggere("sinus", modeles$sinus$donnees()); a <- fin("sinus", 36, s$v)
        g10 <- depart_suggere("gompertz", modeles$gompertz$donnees(10)); g36 <- depart_suggere("gompertz", modeles$gompertz$donnees(36))
        tagList(p(sprintf("Pour le signal, la pulsation suggérée est ω = %s : la méthode exploite le fait que le modèle est linéaire en a, ce qui ramène la recherche à une seule dimension. Le calcul converge ensuite vers la SCR minimale, %s.", fmt(s$v[2], 3), fmt(a$scr))),
          p(sprintf("Pour la logistique, la linéarisation par le logit donne un départ très proche de la solution. Pour la Gompertz, la même idée réussit sur 36 mois (A ≈ %s) mais échoue sur 10 mois (A ≈ %s, au bord de la grille) : quand les données ne contiennent pas l'information, aucune heuristique ne peut l'inventer.",
            fmt(g36$v[1], 1), fmt(g10$v[1], 1))))
      })
    div(class = "lecture", txt)
  })

  # ---- Le pas ---------------------------------------------------------------------
  essais_affiches <- reactive({
    e <- res()$essais
    if (is.null(e) || !nrow(e)) return(NULL)
    numero <- min(etape() + 1L, max(e$iteration))
    e[e$iteration == numero, , drop = FALSE]
  })
  pas_courant <- reactive({
    e <- essais_affiches()
    if (is.null(e) || !any(e$accepte)) return(NULL)
    x <- m(); dd <- d(); k <- e$iteration[1] - 1L; tt <- tr()
    th <- c(tt$p1[k + 1], tt$p2[k + 1])
    r <- dd$y - x$prediction(dd$t, th[1], th[2]); j <- x$jacobienne(dd$t, th[1], th[2])
    jtj <- crossprod(j); jtr <- drop(crossprod(j, r))
    delta <- tryCatch(drop(solve(jtj, jtr)), error = function(e) c(NA, NA))
    list(k = k, th = th, jtj = jtj, jtr = jtr, delta = delta, suivant = c(tt$p1[k + 2], tt$p2[k + 2]), reglage = tt$reglage[k + 2])
  })
  output$pas_formule <- renderUI({
    s <- pas_courant(); x <- m()
    if (is.null(s)) return(div(class = "lecture",
      if (is.null(essais_affiches())) "Aucun pas n’a été tenté. Consultez l’état du trajet dans le Laboratoire."
      else "Les tentatives à ce point ont toutes été refusées. Consultez le tableau et la coupe de la SCR sous les graphiques."))
    mat <- function(M) paste0("\\begin{pmatrix}", fmj(M[1, 1], 3), " & ", fmj(M[1, 2], 3), "\\\\", fmj(M[2, 1], 3), " & ", fmj(M[2, 2], 3), "\\end{pmatrix}")
    vec <- function(v, dg = 4) paste0("\\begin{pmatrix}", fmj(v[1], dg), "\\\\", fmj(v[2], dg), "\\end{pmatrix}")
    withMathJax(div(class = "lecture",
      p("Au point $\\theta_k$, Gauss-Newton remplace le modèle par son approximation linéaire $f(t; \\theta) \\approx f(t; \\theta_k) + J\\,(\\theta - \\theta_k)$, où $J$ est la jacobienne (dérivées des prédictions par rapport aux paramètres). La SCR devient alors une forme quadratique, dont le minimum est atteint en"),
      p(paste0("$$\\delta = (J'J)^{-1} J' r, \\qquad \\theta_{k+1} = \\theta_k + \\lambda\\, \\delta .$$")),
      p(sprintf("Pas de l'itération %d à %d (choisissez l'itération dans le Laboratoire), avec $\\theta_k = (%s ; %s)$ :", s$k, s$k + 1, fmj(s$th[1], 4), fmj(s$th[2], 4))),
      p(paste0("$$J'J = ", mat(s$jtj), ", \\quad J'r = ", vec(s$jtr, 3), ", \\quad \\delta = ", vec(s$delta), "$$")),
      p(if (input$algo == "gn") sprintf("Le pas retenu utilise λ = %s : le nouveau point est $(%s ; %s)$.", fmt(s$reglage, 4), fmj(s$suivant[1], 4), fmj(s$suivant[2], 4))
        else sprintf("Levenberg-Marquardt résout plutôt $(J'J + \\mu\\, \\mathrm{diag}(J'J))\\,\\delta = J'r$, avec ici μ = %s : le nouveau point est $(%s ; %s)$. Un grand μ réduit le déplacement et privilégie une direction de descente mise à l’échelle par la diagonale ; un petit μ rapproche le pas de celui de Gauss-Newton si la jacobienne est de rang plein.",
                     fsci(s$reglage, 2), fmj(s$suivant[1], 4), fmj(s$suivant[2], 4)))))
  })
  output$pas_carte <- renderPlot({
    s <- pas_courant(); req(!is.null(s)); x <- m(); dd <- d(); p <- dom()
    pts <- rbind(s$th, s$th + s$delta, s$suivant); pts <- pts[apply(pts, 1, function(v) all(is.finite(v))), , drop = FALSE]
    lim <- function(j, r) { a <- range(pts[, j]); w <- max(diff(a), 0.06 * diff(r)); c(max(r[1], a[1] - .6 * w), min(r[2], a[2] + .6 * w)) }
    l1 <- lim(1, p$r1); l2 <- lim(2, p$r2)
    g <- expand.grid(p1 = seq(l1[1], l1[2], length.out = 81), p2 = seq(l2[1], l2[2], length.out = 81))
    g$vraie <- z_val(mapply(function(a, b) scr(dd, x, a, b), g$p1, g$p2))
    g$lin <- z_val(mapply(function(a, b) scr_lineaire(dd, x, s$th, a, b), g$p1, g$p2))
    br <- pretty(range(c(g$vraie[is.finite(g$vraie)], g$lin), na.rm = TRUE), 14)
    ggplot(g, aes(p1, p2)) +
      geom_contour(aes(z = vraie, colour = "SCR réelle"), breaks = br, linewidth = .8) +
      geom_contour(aes(z = lin, colour = "SCR linéarisée"), breaks = br, linetype = "dashed", linewidth = .8) +
      annotate("segment", x = s$th[1], y = s$th[2], xend = s$th[1] + s$delta[1], yend = s$th[2] + s$delta[2],
               arrow = arrow(length = unit(.3, "cm")), colour = "#D55E00", linewidth = 1) +
      annotate("point", x = s$th[1], y = s$th[2], size = 4, shape = 21, fill = "white") +
      annotate("point", x = s$suivant[1], y = s$suivant[2], size = 4, colour = "#117A65") +
      scale_colour_manual(values = c("SCR réelle" = "#1F6B8E", "SCR linéarisée" = "#D55E00"), name = NULL) +
      coord_cartesian(xlim = l1, ylim = l2, expand = FALSE) +
      labs(x = x$p1, y = x$p2, title = "Ce que l'algorithme « croit voir »",
           subtitle = "Flèche : pas complet δ ; vert : point retenu") + theme_rnl(14)
  }, res = 96)
  output$comparer_algos <- renderPlot({
    x <- m(); g <- grille(); g$z <- z_val(g$scr); f <- vue()
    a <- res()$trace; b <- res_autre()$trace
    nomA <- if (input$algo == "gn") "Gauss-Newton" else "Levenberg-Marquardt"; nomB <- if (input$algo == "gn") "Levenberg-Marquardt" else "Gauss-Newton"
    a$algo <- nomA; b$algo <- nomB; ab <- rbind(a, b)
    ggplot(g, aes(p1, p2)) + geom_raster(aes(fill = z), interpolate = TRUE, show.legend = FALSE) +
      geom_contour(aes(z = z), colour = "white", alpha = .5, bins = 12) +
      scale_fill_gradientn(colours = palette_relief) +
      geom_path(data = ab[ab$algo %in% names(which(table(ab$algo) > 1L)), ], aes(colour = algo), linewidth = 1.1) + geom_point(data = ab, aes(colour = algo), size = 1.8) +
      geom_point(data = a[1, ], shape = 1, size = 4.5, stroke = 1.4) +
      scale_colour_manual(values = c("Gauss-Newton" = "#D55E00", "Levenberg-Marquardt" = "#7B3F61"), name = NULL) +
      coord_cartesian(xlim = f$r1, ylim = f$r2, expand = FALSE) +
      labs(x = x$p1, y = x$p2, title = "Deux algorithmes, même départ",
           subtitle = sprintf("Gauss-Newton : %d pas, SCR %s\nLevenberg-Marquardt : %d pas, SCR %s",
             nrow(if (input$algo == "gn") a else b) - 1, fmt(tail(if (input$algo == "gn") a else b, 1)$scr),
             nrow(if (input$algo == "gn") b else a) - 1, fmt(tail(if (input$algo == "gn") b else a, 1)$scr))) + theme_rnl(14)
  }, res = 96)
  output$pas_texte <- renderUI(div(class = "lecture",
    p("À gauche, les contours pleins sont ceux de la vraie SCR ; les tiretés, ceux de la SCR que Gauss-Newton calcule en remplaçant le modèle par son approximation linéaire au point courant. Lorsque la linéarisation est précise dans le voisinage du point courant, les deux familles de contours se ressemblent. Loin du minimum, ou dans une vallée courbée, elles divergent : le pas complet peut alors dépasser la vallée, et l'algorithme réduit λ."),
    p("À droite, Gauss-Newton (orangé) et Levenberg-Marquardt (violet) partent du même point. En amortissant J'J, il fait de plus petits pas quand l'approximation est mauvaise, et des pas de Gauss-Newton quand elle est bonne. Il est plus robuste aux départs difficiles, mais pas infaillible : sur un plateau, aucun algorithme ne trouve de direction.")))
  output$pas_essais <- renderTable({
    e <- essais_affiches(); req(!is.null(e))
    out <- data.frame(reg = if (input$algo == "gn") fmt(e$reglage, 4) else sapply(e$reglage, fsci, 2),
                      a = vapply(e$p1, fsci, "", d = 4), b = vapply(e$p2, fsci, "", d = 4), avant = fmt(e$avant), scr = fmt(e$scr), dec = ifelse(e$accepte, "Accepté", ifelse(is.finite(e$scr), "SCR non réduite", "Prédictions invalides")))
    names(out) <- c(if (input$algo == "gn") "λ" else "μ", m()$p1, m()$p2, "SCR avant", "SCR proposée", "Décision")
    out
  }, striped = TRUE, caption = "Tentatives au point affiché ou, à l’arrivée, au dernier point depuis lequel un pas a été tenté", caption.placement = "top")

  output$coupe_point <- renderPlot({
    b <- position()
    x <- m()
    horizontal <- !identical(input$coupe_axe, "p2")
    centre <- if (horizontal) b$p1 else b$p2
    bornes <- if (horizontal) vue()$r1 else vue()$r2
    v <- sort(unique(c(seq(min(bornes, centre), max(bornes, centre), length.out = 241), centre)))
    t <- data.frame(valeur = v, scr = vapply(v, function(a) {
      if (horizontal) scr(d(), x, a, b$p2) else scr(d(), x, b$p1, a)
    }, numeric(1)))
    ggplot(t[is.finite(t$scr), ], aes(valeur, scr)) +
      geom_line(colour = "#1F6B8E", linewidth = 1) +
      annotate("point", x = centre, y = if (is.finite(b$scr)) b$scr else NA_real_, colour = "#D55E00", size = 3) +
      labs(x = if (horizontal) x$p1 else x$p2, y = "SCR",
           subtitle = paste0(if (horizontal) x$p2 else x$p1, " fixé à ", fmt(if (horizontal) b$p2 else b$p1, 4))) +
      theme_rnl(14)
  }, res = 96)

  # ---- Incertitude ---------------------------------------------------------------
  final <- reactive({
    r <- res()
    b <- tail(r$trace, 1)
    list(ok = r$statut == "convergence", th = c(b$p1, b$p2), scr = b$scr)
  })
  inf_brute <- reactive({
    f <- final()
    if (!f$ok) return(NULL)
    inference(d(), m(), f$th)
  })
  nettement_moins_bon <- reactive({
    f <- final()
    is.finite(f$scr) && f$scr > meilleur_explore()$scr * 1.001 + 1e-10
  })
  output$reprise_utile <- reactive(nettement_moins_bon())
  outputOptions(output, "reprise_utile", suspendWhenHidden = FALSE)
  inf <- reactive({
    req(!nettement_moins_bon())
    i <- inf_brute()
    req(!is.null(i))
    i
  })
  limites_profil <- reactive(domaine_profil(input$modele, mois(), final()$th))
  fen_inc <- reactive({
    f <- final()
    i <- inf()
    p <- limites_profil()
    demi <- pmax(4.5 * i$se, .Machine$double.eps^0.5 * (1 + abs(f$th)))
    list(r1 = c(max(p$r1[1], f$th[1] - demi[1]), min(p$r1[2], f$th[1] + demi[1])),
         r2 = c(max(p$r2[1], f$th[2] - demi[2]), min(p$r2[2], f$th[2] + demi[2])))
  })
  profils <- reactive({
    f <- final()
    w <- fen_inc()
    p <- limites_profil()
    gomp <- input$modele == "gompertz"
    bornes <- list(p$r1, p$r2)
    fen <- list(w$r1, w$r2)
    lapply(1:2, function(j) {
      v <- sort(unique(c(grille_profil(bornes[[j]], 321, gomp),
                         seq(fen[[j]][1], fen[[j]][2], length.out = 101), f$th[j])))
      profil(d(), m(), f$th, j, v, bornes[[3L - j]], gomp)
    })
  })
  output$inc_cartes <- renderUI({
    f <- final()
    if (nettement_moins_bon()) return(div(class = "lecture",
      sprintf("La SCR de l’arrivée vaut %s. Un autre point exploré atteint %s sur ces mêmes données. Utilisez ce point comme départ pour examiner l’incertitude près du meilleur ajustement exploré.",
              fmt(f$scr), fmt(meilleur_explore()$scr))))
    if (!f$ok) return(div(class = "lecture", "Le trajet courant n’a pas convergé. Essayez un autre départ ou l’autre algorithme. La coupe au point affiché reste accessible dans Le pas."))
    i <- inf_brute()
    if (is.null(i)) return(div(class = "lecture", "La covariance locale ne peut pas être estimée à ce point."))
    x <- m()
    div(class = "metric-grid",
      carte(x$p1, paste(fmt(f$th[1], 3), "±", fmt(i$se[1], 3)), note = "Estimation ± erreur type"),
      carte(x$p2, paste(fmt(f$th[2], 4), "±", fmt(i$se[2], 4)), note = "Estimation ± erreur type"),
      carte("Corrélation des estimations", fmt(i$corr, 3), if (abs(i$corr) > .9) "metric-alerte" else "",
            "Près de ±1 : les deux paramètres se compensent, la vallée est allongée."),
      carte("Écart type résiduel s", fmt(i$s, 3), note = paste0("s² = SCR / (n − 2), n = ", i$n)))
  })
  output$inc_region <- renderPlot({
    f <- final(); req(f$ok); i <- inf(); x <- m(); w <- fen_inc()
    g <- grille_scr(d(), m(), w$r1, w$r2, 101)
    el <- ellipse_wald(f$th, i$V, i$Fq)
    ggplot(g, aes(p1, p2)) +
      geom_raster(aes(fill = log10(pmax(scr, 1e-12))), interpolate = TRUE, show.legend = FALSE) +
      scale_fill_gradientn(colours = palette_relief) +
      geom_contour(aes(z = scr, colour = "Région fondée sur la SCR (SCR ≤ seuil)"), breaks = i$seuil2, linewidth = 1.3) +
      geom_path(data = el, aes(colour = "Ellipse linéarisée"), linewidth = 1.1, linetype = "dashed") +
      annotate("point", x = f$th[1], y = f$th[2], shape = 23, size = 4, fill = "#58D68D") +
      scale_colour_manual(values = c("Région fondée sur la SCR (SCR ≤ seuil)" = "white", "Ellipse linéarisée" = "#F39C12"), name = NULL) +
      coord_cartesian(xlim = w$r1, ylim = w$r2, expand = FALSE) +
      labs(x = x$p1, y = x$p2, title = "Région de confiance à 95 %", subtitle = "Vue locale autour de l’estimation") + theme_rnl(14) +
      theme(legend.position = "bottom", legend.direction = "vertical")
  }, res = 96)
  output$inc_profils <- renderPlot({
    f <- final(); req(f$ok); i <- inf(); x <- m(); pr <- profils()
    df <- rbind(data.frame(param = x$p1, v = pr[[1]]$valeur, Profil = pr[[1]]$profil, Coupe = pr[[1]]$coupe),
                data.frame(param = x$p2, v = pr[[2]]$valeur, Profil = pr[[2]]$profil, Coupe = pr[[2]]$coupe))
    long <- rbind(data.frame(df[, 1:2], type = "Profil (l'autre paramètre réoptimisé)", scr = df$Profil),
                  data.frame(df[, 1:2], type = "Coupe (l'autre paramètre fixé)", scr = df$Coupe))
    long$param <- factor(long$param, levels = c(x$p1, x$p2))
    lim <- i$scr + 3 * (i$seuil1 - i$scr)
    g <- ggplot(long[is.finite(long$scr), ], aes(v, scr, colour = type)) + geom_line(linewidth = 1.1) +
      geom_hline(yintercept = i$seuil1, linetype = "dashed") +
      facet_wrap(~param, scales = "free_x") + coord_cartesian(ylim = c(i$scr * .98, lim)) +
      scale_colour_manual(values = c("#1F6B8E", "#D55E00"), name = NULL) +
      labs(x = NULL, y = "SCR", title = "Profils et coupes", subtitle = "Tireté : seuil de l'intervalle de confiance à 95 %") +
      theme_rnl(14) + theme(legend.direction = "vertical")
    if (input$modele == "gompertz") g + scale_x_log10() + labs(x = "Valeur du paramètre, échelle logarithmique") else g
  }, res = 96)
  output$inc_table <- renderTable({
    f <- final(); req(f$ok); i <- inf(); x <- m(); pr <- profils()
    ip <- lapply(pr, ic_profil, seuil = i$seuil1)
    lab <- function(v) {
      if (!nrow(v)) return("Aucune composante détectée")
      bas <- ifelse(v$bord_bas, paste0("≤ ", fmt(v$bas, 4), "*"), fmt(v$bas, 4))
      haut <- ifelse(v$bord_haut, paste0("≥ ", fmt(v$haut, 4), "*"), fmt(v$haut, 4))
      paste(paste0("[", bas, " ; ", haut, "]"), collapse = " ∪ ")
    }
    data.frame(Paramètre = c(x$p1, x$p2), Estimation = fmt(f$th, 4), "Erreur type" = fmt(i$se, 4),
               "IC linéarisé (Wald)" = paste0("[", fmt(i$wald[, 1], 4), " ; ", fmt(i$wald[, 2], 4), "]"),
               "Ensemble par le profil" = vapply(ip, lab, ""), check.names = FALSE)
  }, striped = TRUE)
  output$inc_texte <- renderUI({
    req(final()$ok); i <- inf()
    withMathJax(div(class = "lecture",
      p("L'", strong("ellipse linéarisée"), " (tiretés orangés) suppose que le modèle est linéaire près du minimum : elle utilise la matrice de covariance $s^2 (J'J)^{-1}$, d'où viennent aussi les erreurs types et l'intervalle de Wald. ",
        "La ", strong("région fondée sur la SCR"), " (contour blanc) contient les paires de paramètres dont la SCR ne dépasse pas ",
        sprintf("$\\text{SCR}_{\\min}\\left(1 + \\frac{2}{n-2} F_{0{,}95;\\,2,\\,n-2}\\right) = %s$.", fmj(i$seuil2))),
      p("Leur proximité indique que l’approximation quadratique décrit bien le contour dans la zone affichée. Quand la région fondée sur la SCR est courbée ou asymétrique, l’ensemble tiré du ", strong("profil"),
        " rend cette asymétrie visible. Le profil réoptimise l'autre paramètre à chaque valeur ; la coupe le garde fixe. Une coupe beaucoup plus étroite que le profil signale des paramètres fortement corrélés : fixer l'un donne une fausse impression de précision sur l'autre."),
      p("La vue de gauche montre le voisinage de l’estimation. Les profils à droite explorent une plage plus large et le tableau restitue toutes les composantes détectées. La recherche est numérique et bornée. Un astérisque indique une borne non déterminée dans la plage explorée."),
      p("Le seuil F donne une couverture approximative en régression non linéaire. Pour le modèle linéaire, elle est exacte sous les hypothèses d’erreurs normales, indépendantes et de variance constante.")))
  })

  # ---- Diagnostic ------------------------------------------------------------------
  resid_df <- reactive({
    f <- final(); req(f$ok); x <- m(); dd <- d()
    dd$pred <- x$prediction(dd$t, f$th[1], f$th[2]); dd$res <- dd$y - dd$pred; dd
  })
  output$diag_t <- renderPlot({
    dd <- resid_df()
    ggplot(dd, aes(t, res)) + geom_hline(yintercept = 0, colour = "#B03A2E") + geom_point(colour = "#1F6B8E", size = 2.2) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "grey40", span = .8) +
      labs(x = if (input$modele == "gompertz") "Mois" else "Temps", y = "Résidu", title = "Résidus selon le temps") + theme_rnl(15)
  }, res = 96)
  output$diag_pred <- renderPlot({
    dd <- resid_df()
    ggplot(dd, aes(pred, res)) + geom_hline(yintercept = 0, colour = "#B03A2E") + geom_point(colour = "#1F6B8E", size = 2.2) +
      labs(x = "Valeur prédite", y = "Résidu", title = "Résidus selon la prédiction") + theme_rnl(15)
  }, res = 96)
  output$diag_table <- renderTable({
    req(input$modele == "gompertz", mois() < 36); f <- final(); req(f$ok); x <- m()
    tout <- x$donnees(36); tout$pred <- x$prediction(tout$t, f$th[1], f$th[2]); tout$err <- tout$y - tout$pred
    a <- tout[tout$t <= mois(), ]; b <- tout[tout$t > mois(), ]
    data.frame(Période = c(paste0("Mois 1 à ", mois(), " (ajustement)"), paste0("Mois ", mois() + 1, " à 36 (prévision)")),
               Observations = c(nrow(a), nrow(b)), "Racine de l’erreur quadratique moyenne (RMSE)" = fmt(c(sqrt(mean(a$err^2)), sqrt(mean(b$err^2)))),
               "Erreur au mois 36" = c("—", fmt(tail(b$err, 1))), check.names = FALSE)
  }, striped = TRUE)
  output$diag_texte <- renderUI({
    if (!final()$ok) return(div(class = "lecture", "Le diagnostic porte sur un ajustement qui a convergé."))
    div(class = "lecture",
      p("Si le modèle est adéquat, les résidus fluctuent au hasard autour de zéro, sans tendance selon le temps ni selon la prédiction, et avec une dispersion à peu près constante. Une vague régulière signale une forme mal choisie ; un éventail, une variance qui change."),
      if (input$modele == "gompertz" && mois() < 36)
        p("Le tableau compare l'erreur sur les mois ayant servi à l'ajustement et l'erreur de prévision sur les mois suivants. Un modèle peut très bien décrire la période observée et mal prévoir la suite : la qualité de l'ajustement ne garantit pas celle de l'extrapolation."))
  })

  # ---- Relief 3D -------------------------------------------------------------------
  if (a_plotly) output$relief_3d <- plotly::renderPlotly({
    x <- m(); g <- grille(); g$z <- z_val(g$scr); tv <- tr_vis()
    xs <- sort(unique(g$p1)); ys <- sort(unique(g$p2)); z <- t(matrix(g$z, length(xs), length(ys)))
    dec <- .015 * diff(range(g$z[is.finite(g$z)]))
    fig <- plotly::plot_ly()
    fig <- plotly::add_surface(fig, x = xs, y = ys, z = z, showscale = FALSE,
      colorscale = list(list(0, "#1B4F72"), list(.25, "#2E86C1"), list(.5, "#F7DC6F"), list(.75, "#CA6F1E"), list(1, "#7B241C")))
    fig <- plotly::add_trace(fig, x = tv$p1, y = tv$p2, z = z_val(tv$scr) + dec, type = "scatter3d", mode = "lines+markers",
                             line = list(color = "#D55E00", width = 8), marker = list(color = "#D55E00", size = 4), name = "Trajet", inherit = FALSE)
    plotly::layout(fig, scene = list(xaxis = list(title = x$p1), yaxis = list(title = x$p2), zaxis = list(title = z_nom())),
                   font = list(size = 15), legend = list(orientation = "h"))
  })

  # ---- Téléchargements --------------------------------------------------------------
  output$dl_donnees <- downloadHandler(filename = function() paste0("donnees-", input$modele, ".csv"),
    content = function(f) write.csv2(d(), f, row.names = FALSE, fileEncoding = "UTF-8"))
  output$dl_iter <- downloadHandler(filename = function() paste0("iterations-", input$modele, "-", input$algo, ".csv"),
    content = function(f) { x <- tr(); names(x) <- c("iteration", m()$p1, m()$p2, "SCR", if (input$algo == "gn") "lambda" else "mu")
      write.csv2(x, f, row.names = FALSE, fileEncoding = "UTF-8") })
}

shinyApp(ui, server)
