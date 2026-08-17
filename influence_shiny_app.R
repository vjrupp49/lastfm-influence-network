# =============================================================================
#  influence_shiny_app.R  --  "Wake"
#  A directed influence-network read on 5 Last.fm listening histories.
#  Reads scored objects from results/ (produced by influence_analysis.R).
#  Run with: shiny::runApp("influence_shiny_app.R")
#
#  Visual language matches "Soundings" (Artist Similarity Analysis/03_app.R):
#  same dark palette, type system, and plotly chrome, kept separate here
#  since this is a different project with its own data and story.
#
#  Three tabs:
#    NETWORK    the directed 5-node influence graph -- centerpiece
#    CASCADES   every validated cascade/convergent artist, browsable
#    LEADERBOARD  rankings and summary stats across the whole group
# =============================================================================

suppressPackageStartupMessages({
  library(shiny); library(plotly); library(dplyr); library(tidyr); library(purrr); library(htmltools)
})

RESULTS_DIR <- "results"

graph_edges        <- readRDS(file.path(RESULTS_DIR, "graph_edges.rds"))
graph_nodes        <- readRDS(file.path(RESULTS_DIR, "graph_nodes.rds"))
pairwise_edges      <- readRDS(file.path(RESULTS_DIR, "pairwise_edges.rds"))
validated_cascades  <- readRDS(file.path(RESULTS_DIR, "validated_cascades.rds"))
artist_classification <- readRDS(file.path(RESULTS_DIR, "artist_classification.rds"))
chain_visuals       <- readRDS(file.path(RESULTS_DIR, "chain_visuals.rds"))
full_relay_artists  <- readRDS(file.path(RESULTS_DIR, "full_relay_artists.rds"))
leaderboard_summary <- readRDS(file.path(RESULTS_DIR, "leaderboard_summary.rds"))

USERNAMES <- graph_nodes$person
N <- length(USERNAMES)
widest_reach_n <- if (nrow(chain_visuals) > 0) max(chain_visuals$n_discoverers[chain_visuals$is_full_relay]) else NA

# ------------------------------------------------------------------ palette --
PAL <- list(abyss = "#08171F", shelf = "#0F2C38", panel = "#122F3B",
            isoline = "#1F5566", sand = "#E9DFCB", faint = "#7C8F96",
            beacon = "#E4572E")
person_cols <- setNames(
  grDevices::colorRampPalette(c("#2E7D8F", "#4FA3A5", "#9DC3A4", "#D9C68B", "#C88F6A", "#9A6B7E", "#63698F"))(N),
  USERNAMES
)

css <- sprintf('
@import url("https://fonts.googleapis.com/css2?family=Archivo+Narrow:wght@400;600&family=EB+Garamond:ital@1&family=IBM+Plex+Mono:wght@400;500&display=swap");
:root { --abyss:%s; --shelf:%s; --panel:%s; --iso:%s; --sand:%s; --faint:%s; --beacon:%s; }
html,body { background:var(--abyss); color:var(--sand); font-family:"Archivo Narrow",system-ui,sans-serif; }
.wrap { max-width:1600px; margin:0 auto; padding:26px 30px 60px; }
.masthead { display:flex; align-items:baseline; gap:18px; border-bottom:1px solid var(--iso); padding-bottom:12px; margin-bottom:4px; flex-wrap:wrap; }
.masthead h1 { font-size:30px; font-weight:600; letter-spacing:.14em; text-transform:uppercase; margin:0; }
.masthead .sub { font-family:"IBM Plex Mono",monospace; font-size:11px; color:var(--faint); letter-spacing:.04em; }
.about-toggle { font-family:"IBM Plex Mono",monospace; font-size:10.5px; letter-spacing:.08em; text-transform:uppercase;
  color:var(--faint); cursor:pointer; text-decoration:underline; text-underline-offset:3px; margin-left:auto; background:none; border:none; }
.about-toggle:hover { color:var(--sand); }
.about-panel { background:var(--shelf); border:1px solid var(--iso); border-radius:2px; padding:16px 20px; margin:14px 0 20px;
  font-family:"IBM Plex Mono",monospace; font-size:11.5px; color:var(--faint); line-height:1.7; }
.about-panel b { color:var(--sand); }
.tabbable > .nav-tabs { border-bottom:1px solid var(--iso); margin-bottom:18px; }
.nav-tabs > li > a { color:var(--faint) !important; background:transparent !important; border:0 !important;
  font-family:"IBM Plex Mono",monospace; font-size:11px; letter-spacing:.18em; text-transform:uppercase; padding:12px 18px; }
.nav-tabs > li.active > a { color:var(--sand) !important; box-shadow:inset 0 -2px 0 var(--beacon); }
.rail { background:var(--shelf); border:1px solid var(--iso); border-radius:2px; padding:16px 18px; margin-bottom:14px; }
.rail h4 { font-family:"IBM Plex Mono",monospace; font-size:10px; letter-spacing:.2em; text-transform:uppercase;
  color:var(--faint); margin:0 0 12px; border-bottom:1px solid var(--iso); padding-bottom:7px; }
label, .control-label { font-family:"IBM Plex Mono",monospace; font-size:10.5px; letter-spacing:.1em;
  text-transform:uppercase; color:var(--faint); font-weight:400; }
.note { font-family:"IBM Plex Mono",monospace; font-size:10.5px; color:var(--faint); line-height:1.65; }
.empty { font-family:"IBM Plex Mono",monospace; font-size:11.5px; color:var(--faint); line-height:1.8; }
.detail .big { font-family:"Archivo Narrow",sans-serif; font-size:21px; font-weight:600; display:block; margin-bottom:2px; }
.detail .k { color:var(--faint); font-family:"IBM Plex Mono",monospace; font-size:11px; }
.detail .v { color:var(--sand); font-family:"IBM Plex Mono",monospace; font-size:11px; }
.bar { height:3px; background:var(--iso); margin:3px 0 9px; }
.bar > i { display:block; height:3px; background:var(--beacon); }
table.contrib { width:100%%; font-family:"IBM Plex Mono",monospace; font-size:11px; border-collapse:collapse; margin-top:6px; }
table.contrib td { padding:4px 2px; border-bottom:1px solid rgba(31,85,102,.4); }
table.contrib td.s { text-align:right; color:var(--faint); }
.selectize-input, .selectize-dropdown { background:var(--panel) !important; color:var(--sand) !important;
  border-color:var(--iso) !important; font-family:"IBM Plex Mono",monospace; font-size:12px; border-radius:2px; }
.selectize-dropdown .active { background:var(--iso) !important; }
.irs--shiny .irs-bar, .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background:var(--beacon); border-color:var(--beacon); }
.irs--shiny .irs-line { background:var(--iso); }
.irs--shiny .irs-handle { background:var(--sand); border:0; box-shadow:none; }
.irs--shiny .irs-min,.irs--shiny .irs-max,.irs--shiny .irs-grid-text { color:var(--faint); background:transparent; font-family:"IBM Plex Mono",monospace; }
.radio label, .checkbox label { text-transform:none; letter-spacing:.02em; font-size:12px; color:var(--sand); }

/* ---- Cascades tab cards ---- */
.hero-card { background:linear-gradient(160deg, var(--panel) 0%%, var(--shelf) 100%%); border:1px solid var(--beacon);
  border-radius:3px; padding:20px 24px; margin-bottom:22px; }
.hero-label { font-family:"IBM Plex Mono",monospace; font-size:10px; letter-spacing:.22em; text-transform:uppercase; color:var(--beacon); margin-bottom:8px; }
.cascade-card { background:var(--shelf); border:1px solid var(--iso); border-radius:2px; padding:14px 18px; margin-bottom:10px; }
.cascade-card .artist-name { font-family:"Archivo Narrow",sans-serif; font-size:18px; font-weight:600; color:var(--sand); }
.cascade-card .meta { font-family:"IBM Plex Mono",monospace; font-size:10.5px; color:var(--faint); margin-top:2px; }
.chain { display:flex; align-items:center; flex-wrap:wrap; gap:0; margin-top:10px; font-family:"IBM Plex Mono",monospace; font-size:11.5px; }
.chain .node { padding:3px 9px; border-radius:12px; color:#08171F; font-weight:600; white-space:nowrap; }
.chain .arrow { color:var(--faint); margin:0 6px; font-size:13px; }
.chain .lag { font-size:9.5px; color:var(--faint); display:block; text-align:center; margin-top:1px; }
.conv-badge { display:inline-block; background:var(--isoline); color:var(--sand); font-family:"IBM Plex Mono",monospace;
  font-size:9.5px; letter-spacing:.1em; text-transform:uppercase; padding:2px 8px; border-radius:10px; margin-left:8px; }
.section-divider { border:0; border-top:1px solid var(--iso); margin:28px 0 18px; }
.section-title { font-family:"IBM Plex Mono",monospace; font-size:11px; letter-spacing:.2em; text-transform:uppercase; color:var(--faint); margin-bottom:12px; }

/* ---- Leaderboard tab ---- */
.stat-row { display:flex; gap:14px; flex-wrap:wrap; margin-bottom:22px; }
.stat-tile { background:var(--shelf); border:1px solid var(--iso); border-radius:2px; padding:14px 18px; flex:1 1 150px; min-width:140px; }
.stat-tile .num { font-family:"Archivo Narrow",sans-serif; font-size:26px; font-weight:600; color:var(--sand); display:block; }
.stat-tile .lbl { font-family:"IBM Plex Mono",monospace; font-size:9.5px; letter-spacing:.1em; text-transform:uppercase; color:var(--faint); }
.acknowledgment { font-family:"EB Garamond",serif; font-style:italic; font-size:15px; color:var(--faint); line-height:1.6;
  border-left:2px solid var(--iso); padding:4px 0 4px 16px; margin-top:10px; }
', PAL$abyss, PAL$shelf, PAL$panel, PAL$isoline, PAL$sand, PAL$faint, PAL$beacon)

blank_ax <- list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE, title = "")
plotly_chrome <- function(p)
  layout(p, paper_bgcolor = PAL$abyss, plot_bgcolor = PAL$abyss,
         font = list(family = "IBM Plex Mono, monospace", color = PAL$sand, size = 11),
         margin = list(l = 10, r = 10, t = 10, b = 10), showlegend = FALSE,
         hoverlabel = list(bgcolor = PAL$shelf, bordercolor = PAL$isoline,
                            font = list(family = "IBM Plex Mono, monospace", color = PAL$sand, size = 11)))

# ---------------------------------------------------------- node layout -----
NODE_R <- 0.16
angles <- seq(pi / 2, pi / 2 - 2 * pi, length.out = N + 1)[1:N]
node_pos <- tibble::tibble(person = USERNAMES, x = cos(angles), y = sin(angles))

fmt_pct <- function(x) sprintf("%.0f%%", 100 * x)
fmt_days <- function(d) if (is.na(d)) "—" else sprintf("%.0f days", d)

about_text <- tagList(
  p(HTML(sprintf(
    "<b>What this is:</b> across %d shared artists heard by at least 3 of the 5 of you within the %.0f-day window all five histories overlap, this looks for cases where one person's listening burst on an artist plausibly came before another's -- not proof anyone influenced anyone, just a pattern that <i>looks like</i> it.",
    leaderboard_summary$total_shared_artists, leaderboard_summary$overlap_window_days))),
  p(HTML(sprintf(
    "<b>Cascade</b> = staggered discovery across %d+ people within %d weeks, in an order that's at least somewhat more consistent with each person's usual early/late tendency than a random shuffle would be. <b>Convergent</b> = %d+ people picked it up within about a week of each other -- too simultaneous to call a direction. <b>Isolated</b> = no clean pattern (own thing, too spread out, or only caught on for one person).",
    2, 12, 2))),
  p(HTML("<b>Caveats:</b> directionality is an assumption from timing, not a causal claim -- someone could easily be influenced by a source outside this group of 5. With only 5 people, formal statistical significance (after correcting for testing dozens of artists at once) is essentially unreachable by construction, so the <b>confidence</b> score shown per cascade is a continuous, hedged blend of reach / timing-tightness / how well the order matches each person's overall tendency -- not a p-value pass/fail. listener_d's listening history is comparatively light in this window, so she's naturally under-represented as an originator; that's a reflection of the data, not the method.")),
  p(class = "note", "Built on Last.fm scrobble history for all 5 accounts. Artist names are matched by a lowercased, punctuation-stripped string key.")
)

# -------------------------------------------------------------------- ui ----
ui <- fluidPage(
  tags$head(tags$title("Wake"), tags$style(HTML(css))),
  div(class = "wrap",
      div(class = "masthead",
          h1("Wake"),
          span(class = "sub", sprintf("%d people · %d shared artists · %d cascades · %d convergent · window %s–%s",
                                       N, leaderboard_summary$total_shared_artists, leaderboard_summary$n_cascade,
                                       leaderboard_summary$n_convergent,
                                       format(min(chain_visuals$discovery_date, na.rm = TRUE), "%b %Y"),
                                       format(Sys.Date(), "%b %Y"))),
          actionButton("toggle_about", "About & caveats", class = "about-toggle")
      ),
      conditionalPanel("output.about_visible == true",
                        div(class = "about-panel", about_text)),

      tabsetPanel(
        # -------------------------------------------------------- network ----
        tabPanel("Network",
                 fluidRow(
                   column(3,
                          div(class = "rail", h4("Selection"),
                              selectInput("sel_node", NULL, choices = c("Whole network" = "", setNames(USERNAMES, USERNAMES))),
                              radioButtons("direction_filter", "Show",
                                           choices = c("Both directions" = "both", "Outbound only" = "out", "Inbound only" = "in"),
                                           selected = "both")),
                          div(class = "rail", h4("Legend"),
                              div(class = "note",
                                  "Edge thickness = combined influence weight, decayed by how close together the two discovery dates were. Edge opacity = average confidence of its contributing cascades. Arrowhead points from earlier discoverer to later discoverer. Node size = taste-leader (outbound) score.")),
                          div(class = "rail",
                              div(class = "note", "This is a read on timing correlation, not causation. See About & caveats above."))
                   ),
                   column(6, plotlyOutput("network_graph", height = "700px")),
                   column(3, div(class = "rail detail", h4("Details"), uiOutput("network_detail")))
                 )
        ),

        # ------------------------------------------------------- cascades ----
        tabPanel("Cascades",
                 fluidRow(
                   column(3,
                          div(class = "rail", h4("Filter"),
                              textInput("search_artist", "Search artist", placeholder = "type to filter…"),
                              selectInput("filter_originator", "Originator", choices = c("Anyone" = "", setNames(USERNAMES, USERNAMES))),
                              sliderInput("filter_spread", "Spread (days)", min = 0,
                                          max = ceiling(max(chain_visuals$spread_days, 1)), value = c(0, ceiling(max(chain_visuals$spread_days, 1)))),
                              sliderInput("filter_confidence", "Confidence", min = 0, max = 1, value = c(0, 1), step = 0.05),
                              selectInput("sort_by", "Sort by",
                                          choices = c("Confidence (high→low)" = "conf_desc",
                                                      "Reach (most people first)" = "reach_desc",
                                                      "Spread (tightest first)" = "spread_asc",
                                                      "Most recent first" = "recent_desc"))
                          )
                   ),
                   column(9,
                          uiOutput("hero_section"),
                          div(class = "section-title", "Cascades"),
                          uiOutput("cascade_list"),
                          tags$hr(class = "section-divider"),
                          div(class = "section-title", "Convergent — too simultaneous to call a direction"),
                          uiOutput("convergent_list")
                   )
                 )
        ),

        # ----------------------------------------------------- leaderboard ----
        tabPanel("Leaderboard",
                 uiOutput("summary_stats"),
                 fluidRow(
                   column(4, div(class = "rail", h4("Patient Zero — originated a cascade reaching 3+ people"),
                                  plotlyOutput("chart_patient_zero", height = "260px"))),
                   column(4, div(class = "rail", h4("Most Influenced — tends to follow, not lead"),
                                  plotlyOutput("chart_most_influenced", height = "260px"))),
                   column(4, div(class = "rail", h4("Taste Leader — overall early-adopter weight"),
                                  plotlyOutput("chart_taste_leader", height = "260px")))
                 ),
                 fluidRow(
                   column(12, div(class = "rail", h4("Cascade / Convergent / Isolated breakdown"),
                                   plotlyOutput("chart_breakdown", height = "140px"),
                                   div(class = "acknowledgment", htmlOutput("isolated_note"))))
                 )
        )
      )
  )
)

artist_lookup <- chain_visuals %>% dplyr::distinct(artist_norm, artist_display)

# ---------------------------------------------------------------- server ----
server <- function(input, output, session) {

  about_visible <- reactiveVal(FALSE)
  observeEvent(input$toggle_about, about_visible(!about_visible()))
  output$about_visible <- reactive({ about_visible() })
  outputOptions(output, "about_visible", suspendWhenHidden = FALSE)

  selected_node <- reactiveVal(NULL)
  selected_edge <- reactiveVal(NULL)

  observeEvent(input$sel_node, {
    if (nzchar(input$sel_node)) { selected_node(input$sel_node); selected_edge(NULL) }
    else { selected_node(NULL) }
  }, ignoreInit = TRUE)

  observeEvent(event_data("plotly_click", source = "network"), {
    cd <- event_data("plotly_click", source = "network")$customdata
    if (is.null(cd)) return()
    parts <- strsplit(cd, "\\|")[[1]]
    if (identical(parts[1], "node")) {
      selected_node(parts[2]); selected_edge(NULL)
      updateSelectInput(session, "sel_node", selected = parts[2])
    } else if (identical(parts[1], "edge")) {
      selected_edge(list(from = parts[2], to = parts[3]))
    }
  })

  # -------------------------------------------------------------- network ----
  output$network_graph <- renderPlotly({
    sel <- selected_node()
    dir <- input$direction_filter

    edges <- graph_edges %>% dplyr::filter(weight > 0)
    if (!is.null(sel)) {
      edges <- switch(dir,
                       out = edges %>% dplyr::filter(from == sel),
                       `in` = edges %>% dplyr::filter(to == sel),
                       edges %>% dplyr::filter(from == sel | to == sel))
    }

    p <- plot_ly(source = "network") %>% event_register("plotly_click")

    node_join <- node_pos %>% dplyr::left_join(graph_nodes, by = "person")
    max_out <- max(graph_nodes$outbound_sum, 0.001)
    sizes <- 26 + 44 * sqrt(node_join$outbound_sum / max_out)
    is_dim <- if (!is.null(sel)) node_join$person != sel else rep(FALSE, N)
    is_sel <- if (!is.null(sel)) node_join$person == sel else rep(FALSE, N)

    p <- add_trace(p, type = "scatter", mode = "markers", x = node_join$x, y = node_join$y,
                    customdata = paste0("node|", node_join$person),
                    marker = list(size = sizes, color = person_cols[node_join$person],
                                  opacity = ifelse(is_dim, 0.3, 0.95),
                                  line = list(color = PAL$sand, width = ifelse(is_sel, 2.5, 0))),
                    text = sprintf("<b>%s</b><br>taste-leader %.2f · most-influenced %.2f<br>Patient Zero x%d",
                                   node_join$person, node_join$outbound_sum, node_join$inbound_sum, node_join$patient_zero_count),
                    hoverinfo = "text")

    lx <- node_pos$x * 1.34; ly <- node_pos$y * 1.34
    p <- add_trace(p, type = "scatter", mode = "text", x = lx, y = ly, text = node_pos$person,
                    textfont = list(family = "IBM Plex Mono, monospace", size = 11, color = PAL$sand),
                    hoverinfo = "skip")

    annotations <- list()
    if (nrow(edges) > 0) {
      seg <- purrr::pmap_dfr(
        list(edges$from, edges$to, edges$weight, edges$avg_confidence, edges$n_contributing_artists),
        function(f, t, w, conf, n) {
          p1 <- node_pos[node_pos$person == f, c("x", "y")]
          p2 <- node_pos[node_pos$person == t, c("x", "y")]
          d <- c(p2$x - p1$x, p2$y - p1$y)
          len <- sqrt(sum(d^2))
          u <- d / len
          perp <- c(-u[2], u[1])
          has_recip <- any(edges$from == t & edges$to == f)
          off <- if (has_recip) 0.05 else 0
          start <- c(p1$x + u[1] * NODE_R + perp[1] * off, p1$y + u[2] * NODE_R + perp[2] * off)
          end   <- c(p2$x - u[1] * NODE_R * 1.7 + perp[1] * off, p2$y - u[2] * NODE_R * 1.7 + perp[2] * off)
          mid   <- c((p1$x + p2$x) / 2 + perp[1] * off, (p1$y + p2$y) / 2 + perp[2] * off)
          tibble::tibble(from = f, to = t, weight = w, conf = conf, n = n,
                         sx = start[1], sy = start[2], ex = end[1], ey = end[2], mx = mid[1], my = mid[2])
        })

      for (i in seq_len(nrow(seg))) {
        annotations[[length(annotations) + 1]] <- list(
          x = seg$ex[i], y = seg$ey[i], ax = seg$sx[i], ay = seg$sy[i],
          xref = "x", yref = "y", axref = "x", ayref = "y",
          showarrow = TRUE, arrowhead = 2, arrowsize = 0.9,
          arrowwidth = 1 + 7 * seg$weight[i], arrowcolor = person_cols[seg$from[i]],
          opacity = 0.25 + 0.7 * seg$conf[i]
        )
      }

      p <- add_trace(p, type = "scattergl", mode = "markers", x = seg$mx, y = seg$my,
                      customdata = paste0("edge|", seg$from, "|", seg$to),
                      marker = list(size = 8 + 14 * seg$weight, color = person_cols[seg$from], opacity = 0.55,
                                    line = list(color = PAL$sand, width = 0.5)),
                      text = sprintf("<b>%s &rarr; %s</b><br>weight %.2f · confidence %.0f%%<br>%d contributing artist(s)",
                                     seg$from, seg$to, seg$weight, 100 * seg$conf, seg$n),
                      hoverinfo = "text")
    }

    plotly_chrome(p) %>%
      layout(xaxis = c(blank_ax, list(range = c(-1.6, 1.6))),
             yaxis = c(blank_ax, list(range = c(-1.6, 1.6), scaleanchor = "x", scaleratio = 1)),
             annotations = annotations, dragmode = FALSE) %>%
      config(displayModeBar = FALSE)
  })

  output$network_detail <- renderUI({
    ed <- selected_edge(); nd <- selected_node()
    if (!is.null(ed)) {
      row <- graph_edges %>% dplyr::filter(from == ed$from, to == ed$to)
      contrib <- pairwise_edges %>% dplyr::filter(from == ed$from, to == ed$to) %>%
        dplyr::left_join(artist_lookup, by = "artist_norm") %>%
        dplyr::arrange(dplyr::desc(pair_weight))
      if (nrow(contrib) == 0) {
        return(div(class = "empty", sprintf("No recorded influence weight from %s to %s.", ed$from, ed$to)))
      }
      tagList(
        span(class = "big", HTML(sprintf("%s &rarr; %s", ed$from, ed$to))),
        div(class = "k", "combined weight"), div(class = "v", sprintf("%.2f · avg confidence %.0f%%", row$weight[1], 100 * row$avg_confidence[1])),
        br(),
        div(class = "k", "contributing cascades"),
        tags$table(class = "contrib",
                   lapply(seq_len(nrow(contrib)), function(i)
                     tags$tr(tags$td(contrib$artist_display[i]),
                             tags$td(class = "s", sprintf("%.0fd gap · %.2f", contrib$gap_days[i], contrib$pair_weight[i])))))
      )
    } else if (!is.null(nd)) {
      n <- graph_nodes %>% dplyr::filter(person == nd)
      tagList(
        span(class = "big", nd),
        div(class = "k", "taste-leader (outbound)"), div(class = "v", sprintf("%.2f", n$outbound_sum)),
        div(class = "bar", tags$i(style = sprintf("width:%.0f%%", 100 * n$outbound_sum / max(graph_nodes$outbound_sum, 0.001)))),
        div(class = "k", "most-influenced (inbound)"), div(class = "v", sprintf("%.2f", n$inbound_sum)),
        div(class = "bar", tags$i(style = sprintf("width:%.0f%%", 100 * n$inbound_sum / max(graph_nodes$inbound_sum, 0.001)))),
        div(class = "k", "Patient Zero count"), div(class = "v", sprintf("%d", n$patient_zero_count)),
        p(class = "note", "Click an edge to see which cascades feed it.")
      )
    } else {
      div(class = "empty", "Click a node to isolate its edges, or click an edge to see which cascades it's made of.")
    }
  })

  # ------------------------------------------------------------- cascades ----
  chain_html <- function(a_norm) {
    rows <- chain_visuals %>% dplyr::filter(artist_norm == a_norm) %>% dplyr::arrange(step)
    els <- list()
    for (i in seq_len(nrow(rows))) {
      if (i > 1) els[[length(els) + 1]] <- tags$span(class = "arrow", HTML("&rarr;"))
      lag_lbl <- if (i == 1) "start" else sprintf("+%.0fd", rows$lag_from_previous_days[i])
      els[[length(els) + 1]] <- tags$span(
        tags$span(class = "node", style = sprintf("background:%s", person_cols[rows$person[i]]), rows$person[i]),
        tags$span(class = "lag", lag_lbl)
      )
    }
    div(class = "chain", els)
  }

  cascades_all <- validated_cascades %>%
    dplyr::filter(classification == "Cascade") %>%
    dplyr::mutate(originator = purrr::map2_chr(discoverers, dates, function(people, dates) people[which.min(dates)]))

  filtered_cascades <- reactive({
    d <- cascades_all
    if (nzchar(input$search_artist)) d <- d %>% dplyr::filter(grepl(input$search_artist, artist_display, ignore.case = TRUE))
    if (nzchar(input$filter_originator)) d <- d %>% dplyr::filter(originator == input$filter_originator)
    d <- d %>% dplyr::filter(spread_days >= input$filter_spread[1], spread_days <= input$filter_spread[2],
                              confidence >= input$filter_confidence[1], confidence <= input$filter_confidence[2])
    switch(input$sort_by,
           conf_desc   = d %>% dplyr::arrange(dplyr::desc(confidence)),
           reach_desc  = d %>% dplyr::arrange(dplyr::desc(n_discoverers), dplyr::desc(confidence)),
           spread_asc  = d %>% dplyr::arrange(spread_days),
           recent_desc = d %>% dplyr::arrange(dplyr::desc(last_date)),
           d)
  })

  output$hero_section <- renderUI({
    hero <- cascades_all %>% dplyr::filter(artist_norm %in% full_relay_artists) %>% dplyr::arrange(dplyr::desc(confidence))
    if (nrow(hero) == 0) return(NULL)
    div(class = "hero-card",
        div(class = "hero-label", sprintf("Widest reach found — %d of %d people", widest_reach_n, N)),
        lapply(seq_len(nrow(hero)), function(i) {
          row <- hero[i, ]
          tagList(
            span(class = "artist-name", row$artist_display),
            div(class = "meta", sprintf("spread %.0f days · confidence %s", row$spread_days, fmt_pct(row$confidence))),
            chain_html(row$artist_norm)
          )
        })
    )
  })

  output$cascade_list <- renderUI({
    d <- filtered_cascades()
    if (nrow(d) == 0) return(div(class = "empty", "No cascades match these filters."))
    tagList(lapply(seq_len(nrow(d)), function(i) {
      row <- d[i, ]
      div(class = "cascade-card",
          span(class = "artist-name", row$artist_display),
          div(class = "meta", sprintf("reached %d of %d · spread %.0f days · confidence %s",
                                       row$n_discoverers, N, row$spread_days, fmt_pct(row$confidence))),
          chain_html(row$artist_norm))
    }))
  })

  output$convergent_list <- renderUI({
    d <- validated_cascades %>% dplyr::filter(classification == "Convergent") %>% dplyr::arrange(dplyr::desc(confidence))
    if (nrow(d) == 0) return(div(class = "empty", "None found."))
    tagList(lapply(seq_len(nrow(d)), function(i) {
      row <- d[i, ]
      div(class = "cascade-card",
          span(class = "artist-name", row$artist_display), tags$span(class = "conv-badge", "convergent"),
          div(class = "meta", sprintf("%d people within %.0f days · confidence %s", row$n_discoverers, row$spread_days, fmt_pct(row$confidence))),
          chain_html(row$artist_norm))
    }))
  })

  # ----------------------------------------------------------- leaderboard ----
  output$summary_stats <- renderUI({
    s <- leaderboard_summary
    div(class = "stat-row",
        div(class = "stat-tile", span(class = "num", s$total_shared_artists), div(class = "lbl", "shared artists")),
        div(class = "stat-tile", span(class = "num", s$n_cascade), div(class = "lbl", "cascades")),
        div(class = "stat-tile", span(class = "num", s$n_convergent), div(class = "lbl", "convergent")),
        div(class = "stat-tile", span(class = "num", sprintf("%.0f", s$avg_spread_days_cascade)), div(class = "lbl", "avg cascade spread (days)")),
        div(class = "stat-tile", span(class = "num", ifelse(is.na(s$fastest_full_relay_days), "—", sprintf("%.0f", s$fastest_full_relay_days))),
            div(class = "lbl", sprintf("fastest %d-of-%d relay (days)", widest_reach_n, N)))
    )
  })

  bar_chart <- function(d, val_col, hover_fmt) {
    d <- d %>% dplyr::arrange(.data[[val_col]])
    plot_ly(x = d[[val_col]], y = factor(d$person, levels = d$person), type = "bar", orientation = "h",
            marker = list(color = person_cols[d$person]),
            hovertemplate = paste0(hover_fmt, "<extra></extra>")) %>%
      plotly_chrome() %>%
      layout(xaxis = list(title = "", showgrid = FALSE, color = PAL$faint),
             yaxis = list(tickfont = list(size = 10), color = PAL$faint),
             margin = list(l = 110, r = 15, t = 5, b = 30)) %>%
      config(displayModeBar = FALSE)
  }

  output$chart_patient_zero <- renderPlotly({
    bar_chart(graph_nodes, "patient_zero_count", "%{x} cascade(s) originated")
  })
  output$chart_most_influenced <- renderPlotly({
    bar_chart(graph_nodes, "inbound_sum", "%{x:.2f} inbound weight")
  })
  output$chart_taste_leader <- renderPlotly({
    bar_chart(graph_nodes, "outbound_sum", "%{x:.2f} outbound weight")
  })

  output$chart_breakdown <- renderPlotly({
    s <- leaderboard_summary
    df <- tibble::tibble(cat = c("Cascade", "Convergent", "Isolated"), n = c(s$n_cascade, s$n_convergent, s$n_isolated))
    cols <- c(Cascade = PAL$beacon, Convergent = PAL$isoline, Isolated = PAL$faint)
    p <- plot_ly()
    for (i in seq_len(nrow(df))) {
      p <- add_trace(p, type = "bar", orientation = "h", x = df$n[i], y = "", name = df$cat[i],
                      marker = list(color = cols[[df$cat[i]]]),
                      hovertemplate = sprintf("%s: %%{x}<extra></extra>", df$cat[i]))
    }
    p %>% plotly_chrome() %>%
      layout(barmode = "stack", showlegend = TRUE,
             legend = list(orientation = "h", font = list(color = PAL$faint, size = 10)),
             xaxis = list(showgrid = FALSE, color = PAL$faint), yaxis = list(showticklabels = FALSE),
             margin = list(l = 10, r = 10, t = 10, b = 10)) %>%
      config(displayModeBar = FALSE)
  })

  output$isolated_note <- renderText({
    s <- leaderboard_summary
    sprintf("%d shared artists didn't show a clean cascade or convergence pattern &mdash; just individual taste, a spread too loose to call, or a burst that only caught on for one person. Not a failure of the method; most shared listening just doesn't resolve into a tidy story.", s$n_isolated)
  })
}

shinyApp(ui, server)
