library(shiny)
library(tidyverse)
library(bslib)
library(plotly)
library(DT)

# ---------------------------------------------------------------
# PALETA (mude as cores aqui e o app inteiro acompanha)
# ---------------------------------------------------------------
pal <- list(
  pepper = "#0F180A",  # Pinch of Pepper    -> texto e destaques escuros
  forest = "#1F2D13",  # Darkest Forest     -> barra de navegação
  nettle = "#384929",  # Nettle Green       -> tons escuros dos gradientes, cabeçalho de tabelas
  hinter = "#37460F",  # Hinterlands Green  -> cor de apoio (caixas de valor)
  death  = "#5A6A31",  # Deathworld Forest  -> cor principal (botões, títulos de cards)
  specs  = "#838E57",  # Special Ops        -> tons médios, bordas
  rejuv  = "#C6C7A6",  # Rejuvenate         -> fundo da página
  cartao = "#EDEEDF"   # tom bem claro da Rejuvenate -> fundo dos cards
)

# ---------------------------------------------------------------
# Dados (carregados uma única vez, usados por todas as abas)
# ---------------------------------------------------------------
base_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2021/2021-06-01/"

summary_df <- read_csv(paste0(base_url, "summary.csv"),    show_col_types = FALSE)
viewers    <- read_csv(paste0(base_url, "viewers.csv"),    show_col_types = FALSE)
castaways  <- read_csv(paste0(base_url, "castaways.csv"),  show_col_types = FALSE)
jury_votes <- read_csv(paste0(base_url, "jury_votes.csv"), show_col_types = FALSE)
challenges <- read_csv(paste0(base_url, "challenges.csv"), show_col_types = FALSE)

# IMPORTANTE: confira os nomes das colunas com glimpse() e ajuste se preciso
temporadas <- sort(unique(viewers$season))

# Tipo de episódio: primeiro da temporada = Estreia, último = Final, resto = Normal
viewers <- viewers %>%
  group_by(season) %>%
  mutate(tipo_ep = case_when(
    episode == min(episode, na.rm = TRUE) ~ "Estreia",
    episode == max(episode, na.rm = TRUE) ~ "Final",
    TRUE                                  ~ "Normal"
  )) %>%
  ungroup()

# Opções dos filtros de país e formato (vêm da base summary)
paises   <- sort(unique(na.omit(summary_df$country)))
formatos <- sort(unique(na.omit(summary_df$tribe_setup)))

# ==== PARTE DO MATHEUS: dados da Visão geral e do Resumo da temporada ====
# Todos os objetos começam com "mt_" para não conflitar com o resto do código.

# audiência média pela tabela viewers (ignora vazios, inclui reuniões)
mt_audiencia <- viewers %>%
  group_by(season) %>%
  summarise(episodios = n(),
            sem_audiencia = sum(is.na(viewers)),
            media = mean(viewers, na.rm = TRUE))

mt_temporadas <- summary_df %>%
  mutate(ano = as.integer(format(premiered, "%Y"))) %>%
  left_join(mt_audiencia, by = "season") %>%
  arrange(season)

mt_opcoes <- setNames(mt_temporadas$season,
                      paste(mt_temporadas$season, mt_temporadas$season_name, sep = " - "))

# ---- Funções de estilo (usadas em todas as abas) ----
mt_milhoes <- function(x) {
  if (is.na(x)) return("sem dado")
  paste(format(round(x, 2), nsmall = 2, decimal.mark = ","), "milhões")
}

# número com 2 casas e vírgula decimal
mt_num <- function(x) {
  if (is.na(x)) return("sem dado")
  format(round(x, 2), nsmall = 2, decimal.mark = ",")
}

mt_titulo <- function(texto) {
  card_header(
    class = "bg-primary text-white",
    tags$div(texto,
             style = "width: 100%; text-align: center; font-size: 1.4rem; font-weight: bold; color: #FFFFFF;"))
}

mt_linha <- function(rotulo, valor) {
  p(style = paste0("color: ", pal$pepper, "; font-weight: bold;"), paste(rotulo, "-", valor))
}

# tema dos gráficos ggplot (usado em todas as abas)
mt_tema_grafico <- theme_minimal(base_size = 14) +
  theme(
    text = element_text(colour = pal$pepper, face = "bold"),
    axis.text = element_text(colour = pal$pepper, face = "bold"),
    axis.title = element_text(colour = pal$death),
    panel.grid.major = element_line(colour = scales::alpha(pal$pepper, 0.12)),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.position = "top")

mt_altura <- function(n) max(380, 26 * n + 90)

# gradiente da paleta (do verde mais escuro ao mais claro)
mt_gradiente <- c(pal$pepper, pal$nettle, pal$death, pal$specs)

# estilo das tabelas e caixas de valor
mt_css <- tags$style(HTML(paste0("
  .mt-tabela table { --bs-table-bg: ", pal$cartao, "; --bs-table-color: ", pal$pepper, ";
                     --bs-table-border-color: ", pal$specs, "; margin: 0; }
  .mt-tabela th, .mt-tabela td { background-color: ", pal$cartao, " !important;
                                 color: ", pal$pepper, " !important; }
  .mt-tabela th { color: ", pal$death, " !important; position: sticky; top: 0; }
  .mt-caixas .bslib-value-box, .mt-caixas .bslib-value-box * { color: #FFFFFF !important; }
")))

mt_tabela <- function(id, altura = "420px") {
  div(class = "mt-tabela", style = paste0("max-height:", altura, "; overflow:auto;"),
      tableOutput(id))
}

# =================== MÓDULO: VISÃO GERAL ===================
overviewUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      fill = FALSE,
      value_box("Temporadas", nrow(mt_temporadas),
                p(paste("estreias de", min(mt_temporadas$ano), "a", max(mt_temporadas$ano))),
                theme = "primary"),
      value_box("Episódios", nrow(viewers), p("registros, incluindo reuniões"), theme = "secondary"),
      value_box("Audiência média", mt_milhoes(mean(viewers$viewers, na.rm = TRUE)),
                p("de espectadores por episódio"), theme = "dark"),
      value_box("Pessoas diferentes", n_distinct(castaways$full_name), p("por nome completo"),
                theme = "primary")
    ),
    card(mt_titulo("Linha do tempo: audiência média por temporada"),
         card_body(plotOutput(ns("g_tempo"), height = "380px")),
         full_screen = TRUE),
    layout_columns(
      col_widths = c(4, 8),
      card(mt_titulo("Destaque da temporada"),
           card_body(selectInput(ns("temp"), "Temporada", choices = mt_opcoes, width = "100%"),
                     uiOutput(ns("destaque"))),
           full_screen = TRUE),
      card(mt_titulo("Galeria de vencedores"),
           card_body(mt_tabela(ns("tabela"))),
           full_screen = TRUE)
    )
  )
}

overviewServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    sel <- reactive(filter(mt_temporadas, season == as.integer(input$temp)))
    
    output$g_tempo <- renderPlot({
      ggplot(mt_temporadas, aes(premiered, media)) +
        geom_line(colour = pal$death, linewidth = 1) +
        geom_point(colour = pal$death, size = 2.5) +
        geom_point(data = sel(), colour = pal$pepper, size = 6) +
        geom_text(aes(label = season), vjust = -1, size = 3.5, colour = pal$pepper) +
        scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
        scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
        labs(x = "Estreia", y = "Milhões de espectadores") +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$destaque <- renderUI({
      t <- sel()
      tagList(
        mt_linha("Ano de estreia", t$ano),
        mt_linha("Vencedor(a)", t$full_name),
        mt_linha("Placar final", t$final_vote),
        mt_linha("Participantes", n_distinct(castaways$full_name[castaways$season == t$season])),
        mt_linha("Episódios", t$episodios),
        mt_linha("Audiência média", mt_milhoes(t$media)),
        if (t$sem_audiencia > 0)
          mt_linha("Registros sem audiência", t$sem_audiencia)
      )
    })
    
    output$tabela <- renderTable({
      mt_temporadas %>%
        transmute(Temporada = as.integer(season), Nome = season_name, Ano = ano,
                  `Vencedor(a)` = full_name, `Vice(s)` = runner_ups,
                  `Placar final` = final_vote)
    }, width = "100%")
  })
}

# =================== MÓDULO: RESUMO DA TEMPORADA ===================
resumoUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3",
    mt_css,
    layout_columns(
      col_widths = c(3, 3, 6),
      card(card_body(selectInput(ns("temp"), "Temporada", choices = mt_opcoes))),
      card(mt_titulo("Resumo da temporada"), card_body(uiOutput(ns("info")))),
      card(mt_titulo("Tribos originais e resultado"),
           card_body(plotOutput(ns("g_tribos"), height = "340px")),
           full_screen = TRUE)
    ),
    card(mt_titulo("Caminho de cada participante pelas tribos"),
         card_body(mt_tabela(ns("tab_tribos"))),
         full_screen = TRUE),
    layout_columns(
      col_widths = c(6, 6),
      card(mt_titulo("Votos recebidos"),
           card_body(uiOutput(ns("ui_votos"))),
           full_screen = TRUE),
      card(mt_titulo("Votos do júri"),
           card_body(uiOutput(ns("aviso_juri")), uiOutput(ns("ui_juri"))),
           full_screen = TRUE)
    )
  )
}

resumoServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    info <- reactive(filter(mt_temporadas, season == as.integer(input$temp)))
    
    # uma linha por pessoa (o último registro de quem saiu mais de uma vez)
    elenco <- reactive({
      castaways %>%
        filter(season == as.integer(input$temp)) %>%
        arrange(order) %>%
        group_by(full_name) %>%
        slice_tail(n = 1) %>%
        ungroup() %>%
        mutate(
          tribo = coalesce(original_tribe, "Sem registro"),
          situacao = factor(case_when(
            result == "Sole Survivor" ~ "Vencedor(a)",
            grepl("runner-up", result, ignore.case = TRUE) ~ "Finalista",
            TRUE ~ "Saiu antes do final"),
            levels = c("Vencedor(a)", "Finalista", "Saiu antes do final")))
    })
    
    juri <- reactive(filter(jury_votes, season == as.integer(input$temp)))
    
    output$info <- renderUI({
      t <- info()
      vencedor <- filter(elenco(), situacao == "Vencedor(a)")
      tagList(
        mt_linha("Vencedor(a)", t$full_name),
        mt_linha("Tribo original", paste(vencedor$tribo, collapse = ", ")),
        mt_linha("Participantes", nrow(elenco())),
        mt_linha("Tribos originais",
                 n_distinct(elenco()$original_tribe, na.rm = TRUE)),
        mt_linha("Placar final", t$final_vote)
      )
    })
    
    output$g_tribos <- renderPlot({
      ggplot(count(elenco(), tribo, situacao), aes(n, tribo, fill = situacao)) +
        geom_col(position = position_stack(reverse = TRUE)) +
        geom_text(aes(label = n, colour = situacao),
                  position = position_stack(vjust = 0.5, reverse = TRUE),
                  fontface = "bold") +
        scale_fill_manual(values = c("Vencedor(a)" = pal$pepper, "Finalista" = pal$death,
                                     "Saiu antes do final" = pal$specs)) +
        scale_colour_manual(values = c("Vencedor(a)" = "#FFFFFF", "Finalista" = "#FFFFFF",
                                       "Saiu antes do final" = pal$pepper),
                            guide = "none") +
        scale_x_continuous(breaks = function(l) unique(floor(pretty(l)))) +
        labs(x = "Participantes", y = NULL, fill = NULL) +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$tab_tribos <- renderTable({
      elenco() %>%
        arrange(tribo, desc(order)) %>%
        transmute(Participante = full_name,
                  `Tribo original` = tribo,
                  `1ª troca` = swapped_tribe,
                  `2ª troca` = swapped_tribe2,
                  `Tribo após a fusão` = merged_tribe,
                  Resultado = as.character(situacao))
    }, na = "-", width = "100%")
    
    output$ui_votos <- renderUI(
      plotOutput(ns("g_votos"), height = mt_altura(nrow(elenco()))))
    
    output$g_votos <- renderPlot({
      ggplot(elenco(), aes(total_votes_received, reorder(full_name, total_votes_received))) +
        geom_col(fill = pal$death) +
        geom_text(aes(label = total_votes_received), hjust = -0.3, colour = pal$pepper) +
        scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
        labs(x = "Votos recebidos", y = NULL) +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$aviso_juri <- renderUI({
      totais <- juri() %>% group_by(finalist) %>% summarise(v = sum(vote))
      placar <- paste(sort(totais$v, decreasing = TRUE), collapse = "-")
      if (placar != info()$final_vote)
        p(style = paste0("color: ", pal$pepper, "; font-weight: bold;"),
          paste0("Atenção: os votos detalhados somam ", placar,
                 ", mas o placar final registrado é ", info()$final_vote, "."))
    })
    
    output$ui_juri <- renderUI(
      plotOutput(ns("g_juri"), height = mt_altura(n_distinct(juri()$castaway))))
    
    output$g_juri <- renderPlot({
      juri() %>%
        ggplot(aes(finalist, castaway, fill = vote == 1)) +
        geom_tile(colour = pal$cartao, linewidth = 1.5) +
        geom_text(aes(label = ifelse(vote == 1, "Votou", "")),
                  colour = "#FFFFFF", fontface = "bold") +
        scale_fill_manual(values = c("TRUE" = pal$death,
                                     "FALSE" = scales::alpha(pal$pepper, 0.08)),
                          guide = "none") +
        scale_x_discrete(position = "top") +
        labs(x = "Finalista", y = "Jurado(a)") +
        mt_tema_grafico + theme(panel.grid.major = element_blank())
    }, bg = "transparent")
  })
}

# =================== MÓDULO: DESAFIOS ===================
# (código original da aba "Um", agora em módulo e no padrão visual do app)
desafiosUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      col_widths = c(3, 3, 6),
      card(
        mt_titulo("Filtros"),
        card_body(
          selectInput(
            inputId = ns("Desa"),
            choices = unique(challenges$season_name),
            selected = "Survivor: Borneo",
            label = "Temporada"
          ),
          radioButtons(
            inputId = ns("EixoTempo"),
            label = "Eixo temporal",
            choices = c("Episódio" = "episode", "Dia da temporada" = "day"),
            selected = "episode"
          ),
          selectInput(
            inputId = ns("DesafioP"),
            label = "Desafio",
            choices = c("Todos" = "Todos", sort(unique(na.omit(challenges$challenge_type)))),
            selected = "Todos"
          ),
          checkboxInput(
            inputId = ns("Outronao"),
            label = "Desligar Valor 'Outro'",
            value = FALSE
          )
        )
      ),
      card(mt_titulo("Resumo do ganhador"), card_body(uiOutput(ns("resumo")))),
      card(mt_titulo("Vitórias por tribo"),
           card_body(plotOutput(ns("Grafico_desafio"))),
           full_screen = TRUE)
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(mt_titulo("Evolução das vitórias"),
           card_body(plotlyOutput(ns("Grafico_Tempo"))),
           full_screen = TRUE),
      card(mt_titulo("Ranking de vitórias por jogador"),
           card_body(plotOutput(ns("Grafico_ranking"))),
           full_screen = TRUE)
    )
  )
}

desafiosServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # grafico desafio ------------------------------------------------------------
    output$Grafico_desafio <- renderPlot({
      req(input$Desa)
      filtrodesafio <- challenges %>%
        filter(season_name == input$Desa) %>%
        distinct(season, episode, day, winning_tribe, .keep_all = TRUE)
      
      if (input$DesafioP != "Todos") {
        filtrodesafio <- filtrodesafio %>% filter(challenge_type == input$DesafioP)
      }
      if (isTRUE(input$Outronao)) {
        filtrodesafio <- filtrodesafio %>%
          filter(is.na(winning_tribe) | winning_tribe != "Outro")
      }
      
      ggplot(filtrodesafio) +
        aes(x = winning_tribe) +
        labs(title = paste0("Vitórias por Tribo - ", input$Desa), x = "Tribos", y = "Vitórias") +
        geom_bar(fill = pal$death) +
        geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.1,
                  color = pal$pepper, fontface = "bold", size.unit = "cm", size = 0.5) +
        mt_tema_grafico +
        theme(panel.grid.major.x = element_blank()) +
        facet_wrap(vars(season_name), scales = "free")
    }, bg = "transparent")
    
    # grafico tempo --------------------------------------------------------------
    output$Grafico_Tempo <- renderPlotly({
      req(input$Desa, input$EixoTempo, input$DesafioP)
      
      base_tempo <- challenges %>%
        filter(season_name == input$Desa)
      
      if (input$DesafioP != "Todos") {
        base_tempo <- base_tempo %>% filter(challenge_type == input$DesafioP)
      }
      if (isTRUE(input$Outronao)) {
        base_tempo <- base_tempo %>%
          filter(is.na(winning_tribe) | winning_tribe != "Outro")
      }
      
      rotulo_tempo <- if (input$EixoTempo == "day") "Dia da temporada" else "Episódio"
      
      Vitorias_tempo <- base_tempo %>%
        distinct(season, episode, day, winning_tribe, .keep_all = TRUE) %>%
        arrange(.data[[input$EixoTempo]], episode, day) %>%
        group_by(winning_tribe) %>%
        mutate(
          vitorias_acumuladas = row_number(),
          tooltip_txt = paste0(
            "<b>", rotulo_tempo, ":</b> ", .data[[input$EixoTempo]], "<br>",
            "<b>Vitórias acumuladas:</b> ", vitorias_acumuladas, "<br>",
            "<b>Tribo:</b> ", winning_tribe
          )
        ) %>%
        ungroup()
      
      # uma cor da paleta para cada tribo
      cores_tribos <- colorRampPalette(mt_gradiente)(n_distinct(Vitorias_tempo$winning_tribe))
      
      p <- ggplot(
        Vitorias_tempo,
        aes(
          x = .data[[input$EixoTempo]],
          y = vitorias_acumuladas,
          color = winning_tribe,
          group = winning_tribe
        )
      ) +
        geom_step(linewidth = 1) +
        geom_point(aes(text = tooltip_txt), size = 2.5) +
        scale_color_manual(values = cores_tribos) +
        labs(
          x = rotulo_tempo,
          y = "Vitórias acumuladas",
          color = "Tribo",
          title = paste0("Evolução das vitórias - ", input$DesafioP)
        ) +
        mt_tema_grafico +
        theme(legend.position = "right")
      
      ggplotly(p, tooltip = "text") %>%
        layout(
          hoverlabel = list(
            bgcolor = pal$pepper,
            bordercolor = pal$specs,
            align = "left",
            font = list(color = pal$cartao, size = 13)
          )
        )
    })
    
    # grafico ranking ------------------------------------------------------------
    output$Grafico_ranking <- renderPlot({
      req(input$Desa, input$DesafioP)
      
      dados_filtrados <- challenges %>%
        filter(season_name == input$Desa)
      
      if (input$DesafioP != "Todos") {
        dados_filtrados <- dados_filtrados %>%
          filter(challenge_type == input$DesafioP)
      }
      
      if (isTRUE(input$Outronao)) {
        dados_filtrados <- dados_filtrados %>%
          filter(winners != "Outro")
      }
      
      ranking_jogadores <- dados_filtrados %>%
        distinct(season, episode, day, challenge_type, winners, .keep_all = TRUE) %>%
        count(winners, challenge_type, name = "n_vitorias") %>%
        group_by(winners) %>%
        mutate(total = sum(n_vitorias)) %>%
        ungroup()
      
      top_jogadores <- ranking_jogadores %>%
        distinct(winners, total) %>%
        arrange(desc(total), winners) %>%
        slice_head(n = 15) %>%
        pull(winners)
      
      ranking_jogadores <- ranking_jogadores %>%
        filter(winners %in% top_jogadores)
      
      req(nrow(ranking_jogadores) > 0)
      
      totais <- ranking_jogadores %>%
        distinct(winners, total)
      
      ggplot(
        ranking_jogadores,
        aes(x = reorder(winners, total), y = n_vitorias, fill = challenge_type)
      ) +
        geom_col(position = "stack", width = 0.7, color = pal$cartao) +
        geom_text(
          data = totais,
          aes(x = winners, y = total, label = total),
          hjust = -0.3,
          fontface = "bold",
          inherit.aes = FALSE,
          color = pal$pepper
        ) +
        coord_flip() +
        scale_fill_manual(
          values = c("reward" = pal$specs, "immunity" = pal$death),
          labels = c("reward" = "Recompensa", "immunity" = "Imunidade"),
          name = "Tipo"
        ) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
        labs(
          title = paste("Ranking de vitórias por jogador —", input$Desa),
          x = NULL,
          y = "Vitórias"
        ) +
        mt_tema_grafico
    }, bg = "transparent")
    
    # resumo do ganhador ---------------------------------------------------------
    output$resumo <- renderUI({
      req(input$Desa)
      t <- summary_df %>% filter(season_name == input$Desa)
      g <- castaways %>%
        filter(season_name == input$Desa, full_name == t$full_name) %>%
        slice_tail(n = 1)
      
      tagList(
        mt_linha("Temporada", input$Desa),
        mt_linha("Ganhador", t$full_name),
        mt_linha("Idade", g$age),
        mt_linha("País de gravação", t$country),
        mt_linha("Personalidade do ganhador", g$personality_type),
        mt_linha("Tribo original", g$original_tribe)
      )
    })
  })
}

# ==== PARTES DOS COLEGAS: Produção das temporadas e Perfil do elenco ====

regiao_de <- function(pais) {
  case_when(
    pais %in% c("Malaysia", "Thailand", "Cambodia", "China", "Philippines") ~ "Ásia",
    pais %in% c("Australia", "Polynesia", "Vanuatu", "Islands", "Cook Islands",
                "Samoa", "Fiji", "Palau") ~ "Oceania",
    pais %in% c("Kenya", "Gabon") ~ "África",
    pais %in% c("Brazil", "Panama", "Guatemala", "Nicaragua") ~ "Américas",
    TRUE ~ "Outras"
  )
}

preparar_temporadas <- function(dados) {
  dados |>
    mutate(
      dias_gravacao    = as.numeric(filming_ended - filming_started) + 1,
      dias_exibicao    = as.numeric(ended - premiered),
      dias_ate_estreia = as.numeric(premiered - filming_ended),
      regiao           = regiao_de(country)
    )
}

preparar_elenco <- function(dados) {
  dados |>
    mutate(
      resultado_grupo = case_when(
        str_detect(result, "Sole Survivor") ~ "Vencedor(a)",
        str_detect(result, "unner-up")      ~ "Finalista",
        !is.na(jury_status)                 ~ "Jurado",
        TRUE                                ~ "Eliminado(a) antes do júri"
      ),
      resultado_grupo = factor(resultado_grupo,
                               levels = c("Vencedor(a)", "Finalista", "Jurado", "Eliminado(a) antes do júri"))
    )
}

# antes vinham de data/summary.rds e data/castaways.rds; agora usam as bases já carregadas
df_summary   <- summary_df |> preparar_temporadas()
df_castaways <- castaways  |> preparar_elenco()

opcoes_dt <- list(
  pageLength = 10,
  scrollX    = TRUE,
  language   = list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")
)

# estilo comum dos gráficos plotly (na paleta do app)
estilo_plotly <- function(p) {
  p |>
    layout(
      font          = list(family = "Helvetica, Arial, sans-serif", color = pal$pepper),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      hoverlabel    = list(font = list(family = "Helvetica, Arial, sans-serif")),
      xaxis         = list(gridcolor = "rgba(15,24,10,0.12)", zerolinecolor = "rgba(15,24,10,0.12)"),
      yaxis         = list(gridcolor = "rgba(15,24,10,0.12)", zerolinecolor = "rgba(15,24,10,0.12)")
    ) |>
    config(displaylogo = FALSE)
}

# escala de calor em tons de verde (do mais claro ao mais escuro)
escala_calor <- list(
  list(0,    pal$rejuv),
  list(0.33, pal$specs),
  list(0.66, pal$death),
  list(1,    pal$pepper)
)

# cor dos estados/países sem dados
cor_vazio <- "#E1E2CC"

# quanto mais escuro, mais longe o participante chegou
cores_res <- c(
  "Vencedor(a)"                = pal$pepper,
  "Finalista"                  = pal$death,
  "Jurado"                     = pal$specs,
  "Eliminado(a) antes do júri" = pal$rejuv
)

# ---------- Produção das temporadas ----------
coords_pais <- data.frame(
  country = c("Malaysia", "Australia", "Kenya", "Polynesia", "Thailand", "Brazil",
              "Panama", "Vanuatu", "Guatemala", "China", "Palau", "Nicaragua",
              "Samoa", "Gabon", "Islands", "Cook Islands", "Philippines",
              "Cambodia", "Fiji"),
  lat = c(6.3, -19.0, 0.6, -8.9, 7.0, -3.0, 8.5, -17.7, 16.9, 29.3, 7.5, 12.5,
          -13.9, -1.0, -18.9, -18.9, 13.8, 10.7, -17.7),
  lon = c(117.0, 145.0, 37.9, -140.1, 99.0, -60.0, -79.0, 168.3, -89.9, 115.5,
          134.6, -87.0, -171.8, 11.5, -159.8, -159.8, 123.9, 103.3, 177.1)
)

metricas_globo <- c(
  "Número de temporadas"                      = "temporadas",
  "Intervalo médio gravação → estreia (dias)" = "gap_medio",
  "Primeira temporada gravada no país"        = "primeira"
)

mod_temporadas_ui <- function(id, dados) {
  ns <- NS(id)
  
  div(
    class = "p-3 mt-caixas",
    mt_css,
    
    card(
      mt_titulo("Filtros"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          sliderInput(ns("temporadas"), "Temporadas",
                      min = min(dados$season), max = max(dados$season),
                      value = range(dados$season), step = 1, sep = ""),
          selectizeInput(ns("paises"), "País de gravação",
                         choices = sort(unique(dados$country)),
                         multiple = TRUE,
                         options = list(placeholder = "Todos os países")),
          selectInput(ns("metrica_globo"), "Filtro das bolhas", choices = metricas_globo),
          radioButtons(ns("projecao"), "Mapa",
                       choices = c("Globo 3D" = "globo", "Plano" = "plano"),
                       inline = TRUE)
        )
      )
    ),
    
    card(
      mt_titulo("Onde 'Survivor' foi gravado"),
      card_body(
        p(class = "text-muted mb-0",
          "Arraste para girar o globo. Tamanho da bolha = temporadas gravadas no país."),
        textOutput(ns("nota_mapa"), container = function(...) p(class = "text-muted mb-0", ...)),
        plotlyOutput(ns("globo"), height = "600px")
      ),
      full_screen = TRUE
    ),
    
    card(
      mt_titulo("Painel por país de gravação"),
      card_body(DTOutput(ns("tabela"))),
      full_screen = TRUE
    )
  )
}

mod_temporadas_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    
    filtrado <- reactive({
      req(input$temporadas)
      d <- dados |>
        filter(season >= input$temporadas[1], season <= input$temporadas[2])
      if (!is.null(input$paises)) d <- d |> filter(country %in% input$paises)
      d
    })
    
    # Países do filtro que não têm coordenada cadastrada
    output$nota_mapa <- renderText({
      sem <- setdiff(unique(filtrado()$country), coords_pais$country)
      if (length(sem) == 0) "" else
        paste("Sem coordenada no mapa (aparecem só na tabela):", paste(sem, collapse = ", "))
    })
    
    # globo 3d
    output$globo <- renderPlotly({
      d <- filtrado() |> arrange(season); req(nrow(d) > 0)
      met <- input$metrica_globo
      rot <- names(metricas_globo)[metricas_globo == met]
      
      p <- d |>
        group_by(country) |>
        summarise(
          temporadas = n(),
          lista      = paste(season, collapse = ", "),
          local      = first(location),
          gap_medio  = round(mean(dias_ate_estreia, na.rm = TRUE)),
          primeira   = min(season),
          .groups = "drop"
        ) |>
        left_join(coords_pais, by = "country") |>
        filter(!is.na(lat))
      req(nrow(p) > 0)
      
      p$z   <- p[[met]]
      p$tam <- 14 + 5 * p$temporadas
      p$tip <- paste0("<b>", p$country, "</b><br>", p$local,
                      "<br>Temporadas (", p$temporadas, "): ", p$lista,
                      "<br>Intervalo médio até a estreia: ", p$gap_medio, " dias")
      
      proj <- if (input$projecao == "globo") {
        list(type = "orthographic", rotation = list(lon = 140, lat = -5))
      } else {
        list(type = "natural earth")
      }
      
      plot_ly(p, type = "scattergeo", mode = "markers",
              lat = ~lat, lon = ~lon, text = ~tip, hoverinfo = "text",
              marker = list(size = ~tam, color = ~z, colorscale = escala_calor,
                            showscale = TRUE, colorbar = list(title = rot, len = 0.7),
                            opacity = 0.92,
                            line = list(color = "white", width = 1.5))) |>
        layout(geo = list(
          projection = proj,
          showland = TRUE, landcolor = pal$rejuv,
          showocean = TRUE, oceancolor = pal$cartao,
          showcountries = TRUE, countrycolor = "#FFFFFF",
          showcoastlines = TRUE, coastlinecolor = pal$specs,
          bgcolor = "rgba(0,0,0,0)"),
          margin = list(l = 0, r = 0, t = 0, b = 0)) |>
        estilo_plotly()
    })
    
    # tabela
    output$tabela <- renderDT({
      d <- filtrado() |> arrange(season); req(nrow(d) > 0)
      
      res <- d |>
        group_by(country) |>
        summarise(
          temporadas = n(),
          lista      = paste(season, collapse = ", "),
          locais     = paste(unique(location), collapse = " | "),
          gap        = round(mean(dias_ate_estreia, na.rm = TRUE)),
          grav       = round(mean(dias_gravacao, na.rm = TRUE), 1),
          .groups = "drop"
        ) |>
        arrange(desc(temporadas), country) |>
        select(
          "País"                                 = country,
          "Temporadas"                           = temporadas,
          "Quais temporadas"                     = lista,
          "Locais de gravação"                   = locais,
          "Intervalo médio até a estreia (dias)" = gap,
          "Duração média da gravação (dias)"     = grav
        )
      
      maxi <- function(x) max(1, x, na.rm = TRUE)
      barra <- function(tab, coluna, cor) {
        formatStyle(tab, coluna,
                    background = styleColorBar(c(0, maxi(res[[coluna]])), cor),
                    backgroundSize = "98% 70%",
                    backgroundRepeat = "no-repeat",
                    backgroundPosition = "center")
      }
      
      datatable(res, rownames = FALSE, class = "hover compact",
                options = modifyList(opcoes_dt, list(pageLength = 8, dom = "tp"))) |>
        barra("Temporadas", pal$specs) |>
        barra("Intervalo médio até a estreia (dias)", pal$rejuv) |>
        barra("Duração média da gravação (dias)", "#D5D6BA")
    })
  })
}

# ---------- Perfil do elenco ----------
metricas_mapa <- c(
  "Número de participantes" = "participantes",
  "Idade média"             = "idade_media",
  "% que chegou ao júri"    = "pct_juri",
  "Número de vencedores"    = "vencedores"
)

# Resume o elenco por estado
resumir_estados <- function(d) {
  d |>
    filter(!is.na(state)) |>
    mutate(sigla = ifelse(state == "District of Columbia", "DC",
                          state.abb[match(state, state.name)])) |>
    filter(!is.na(sigla)) |>
    group_by(state, sigla) |>
    summarise(
      participantes = n(),
      idade_media   = round(mean(age, na.rm = TRUE), 1),
      vencedores    = sum(resultado_grupo == "Vencedor(a)"),
      pct_juri      = round(mean(resultado_grupo != "Eliminado(a) antes do júri") * 100, 1),
      .groups = "drop"
    )
}

mod_elenco_ui <- function(id, dados) {
  ns <- NS(id)
  idades <- range(dados$age, na.rm = TRUE)
  
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      col_widths = c(4, 8),
      
      # coluna esquerda: filtros
      card(
        mt_titulo("Filtros"),
        card_body(
          sliderInput(ns("temporadas"), "Temporadas",
                      min = min(dados$season), max = max(dados$season),
                      value = range(dados$season), step = 1, sep = ""),
          sliderInput(ns("idade"), "Faixa de idade",
                      min = idades[1], max = idades[2], value = idades, step = 1),
          selectizeInput(ns("personalidade"), "Tipo de personalidade",
                         choices = sort(unique(na.omit(dados$personality_type))),
                         multiple = TRUE,
                         options = list(placeholder = "Todos os tipos")),
          selectizeInput(ns("resultado"), "Resultado",
                         choices = names(cores_res),
                         multiple = TRUE,
                         options = list(placeholder = "Todos os resultados")),
          hr(),
          selectInput(ns("metrica_mapa"), "Mapa: o que colorir", choices = metricas_mapa),
          radioButtons(ns("modo_calor"), "Grade: mostrar",
                       choices = c("Percentual da linha" = "pct", "Número de pessoas" = "n")),
          checkboxInput(ns("pontos"), "Violino: mostrar cada participante", value = TRUE)
        )
      ),
      
      # coluna direita: caixas de valor e análises
      layout_columns(
        col_widths = 12,
        layout_columns(
          fill = FALSE,
          value_box("Participantes", textOutput(ns("vb_n")), theme = "primary"),
          value_box("Idade média", textOutput(ns("vb_media")), theme = "secondary"),
          value_box("Estado mais frequente", textOutput(ns("vb_estado")), theme = "dark"),
          value_box("Personalidade mais comum", textOutput(ns("vb_pers")), theme = "primary")
        ),
        
        card(
          mt_titulo("Quem participa de 'Survivor'?"),
          card_body(
            navset_tab(
              nav_panel(
                "De onde vêm",
                p(class = "text-muted",
                  "Mapa de calor dos estados de origem. Passe o mouse para ver os detalhes de cada estado. Estados em bege claro não tiveram participantes com os filtros atuais."),
                plotlyOutput(ns("mapa"), height = "460px"),
                h6("Ranking de estados"),
                DTOutput(ns("tabela_estados"))
              ),
              
              nav_panel(
                "Personalidade × resultado",
                p(class = "text-muted",
                  "Cada linha é um tipo de personalidade. A cor mostra a intensidade relativa dentro de cada coluna; os números são os valores reais."),
                plotlyOutput(ns("mapa_calor"), height = "600px"),
                h6("Resumo por tipo de personalidade"),
                DTOutput(ns("tabela_pers"))
              ),
              
              nav_panel(
                "Idade e resultado",
                p(class = "text-muted",
                  "Distribuição de idade de quem venceu, chegou à final, ao júri ou foi eliminado antes. A linha tracejada é a média."),
                plotlyOutput(ns("violino"), height = "460px"),
                h6("Participantes"),
                DTOutput(ns("tabela"))
              )
            )
          ),
          full_screen = TRUE
        )
      )
    )
  )
}

mod_elenco_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    
    filtrado <- reactive({
      req(input$temporadas, input$idade)
      d <- dados |>
        filter(season >= input$temporadas[1], season <= input$temporadas[2],
               age >= input$idade[1], age <= input$idade[2])
      if (!is.null(input$personalidade)) {
        d <- d |> filter(personality_type %in% input$personalidade)
      }
      if (!is.null(input$resultado)) {
        d <- d |> filter(resultado_grupo %in% input$resultado)
      }
      d
    })
    
    por_estado <- reactive(resumir_estados(filtrado()))
    
    # caixas de resumo
    output$vb_n <- renderText(nrow(filtrado()))
    
    output$vb_media <- renderText({
      d <- filtrado(); req(nrow(d) > 0)
      paste(round(mean(d$age, na.rm = TRUE), 1), "anos")
    })
    
    output$vb_estado <- renderText({
      est <- na.omit(filtrado()$state); req(length(est) > 0)
      names(sort(table(est), decreasing = TRUE))[1]
    })
    
    output$vb_pers <- renderText({
      p <- na.omit(filtrado()$personality_type); req(length(p) > 0)
      names(sort(table(p), decreasing = TRUE))[1]
    })
    
    # mapa de calor dos estados
    output$mapa <- renderPlotly({
      e <- por_estado(); req(nrow(e) > 0)
      met <- input$metrica_mapa
      rot <- names(metricas_mapa)[metricas_mapa == met]
      e$z <- e[[met]]
      e$tip <- paste0("<b>", e$state, "</b><br>",
                      "Participantes: ", e$participantes, "<br>",
                      "Idade média: ", e$idade_media, " anos<br>",
                      "Chegaram ao júri: ", e$pct_juri, "%<br>",
                      "Vencedores: ", e$vencedores)
      
      # estados sem nenhum participante no filtro atual
      todos <- data.frame(
        sigla = c(state.abb, "DC"),
        state = c(state.name, "District of Columbia")
      )
      vazios <- todos |> filter(!sigla %in% e$sigla)
      vazios$z <- 0
      vazios$tip <- paste0("<b>", vazios$state, "</b><br>Sem participantes")
      
      p <- plot_ly()
      
      # camada 1: estados sem participantes
      if (nrow(vazios) > 0) {
        p <- p |>
          add_trace(data = vazios, type = "choropleth", locationmode = "USA-states",
                    locations = ~sigla, z = ~z,
                    colorscale = list(list(0, cor_vazio), list(1, cor_vazio)),
                    showscale = FALSE, text = ~tip, hoverinfo = "text",
                    marker = list(line = list(color = "white", width = 1)))
      }
      
      # camada 2: estados com participantes (escala de calor)
      p |>
        add_trace(data = e, type = "choropleth", locationmode = "USA-states",
                  locations = ~sigla, z = ~z, text = ~tip, hoverinfo = "text",
                  colorscale = escala_calor,
                  marker = list(line = list(color = "white", width = 1)),
                  colorbar = list(title = rot)) |>
        layout(geo = list(scope = "usa",
                          projection = list(type = "albers usa"),
                          showlakes = TRUE, lakecolor = "#FFFFFF",
                          bgcolor = "rgba(0,0,0,0)", landcolor = cor_vazio),
               margin = list(l = 0, r = 0, t = 0, b = 0)) |>
        estilo_plotly()
    })
    
    output$tabela_estados <- renderDT({
      d <- por_estado() |>
        arrange(desc(participantes)) |>
        select(
          "Estado"               = state,
          "Participantes"        = participantes,
          "Idade média"          = idade_media,
          "Vencedores"           = vencedores,
          "% que chegou ao júri" = pct_juri
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
    
    # grade de calor
    output$mapa_calor <- renderPlotly({
      d <- filtrado() |> filter(!is.na(personality_type)); req(nrow(d) > 0)
      niveis <- names(cores_res)
      modo <- input$modo_calor
      
      cont <- d |>
        mutate(resultado_grupo = as.character(resultado_grupo)) |>
        count(personality_type, resultado_grupo) |>
        tidyr::complete(personality_type, resultado_grupo = niveis, fill = list(n = 0)) |>
        group_by(personality_type) |>
        mutate(total = sum(n), pct = n / total * 100) |>
        ungroup()
      
      cont$valor <- if (modo == "pct") cont$pct else cont$n
      cont <- cont |>
        group_by(resultado_grupo) |>
        mutate(intensidade = ifelse(max(valor) > 0, valor / max(valor), 0)) |>
        ungroup()
      
      cont$rotulo <- if (modo == "pct") paste0(round(cont$valor), "%") else as.character(cont$n)
      cont$tip <- paste0("<b>", cont$personality_type, "</b><br>",
                         cont$resultado_grupo, ": ", cont$n, " de ", cont$total,
                         " (", round(cont$pct, 1), "%)")
      
      ordem <- cont |> distinct(personality_type, total) |>
        arrange(desc(total)) |> pull(personality_type)
      
      anot <- lapply(seq_len(nrow(cont)), function(i) {
        list(x = cont$resultado_grupo[i], y = cont$personality_type[i],
             text = cont$rotulo[i], showarrow = FALSE,
             font = list(size = 12,
                         color = if (cont$intensidade[i] > 0.5) "white" else pal$pepper))
      })
      
      plot_ly(cont, x = ~resultado_grupo, y = ~personality_type, z = ~intensidade,
              type = "heatmap", colorscale = escala_calor, showscale = FALSE,
              xgap = 3, ygap = 3, text = ~tip, hoverinfo = "text") |>
        layout(annotations = anot,
               xaxis = list(title = "", side = "top",
                            categoryorder = "array", categoryarray = niveis),
               yaxis = list(title = "", categoryorder = "array",
                            categoryarray = rev(ordem))) |>
        estilo_plotly()
    })
    
    output$tabela_pers <- renderDT({
      d <- filtrado() |>
        filter(!is.na(personality_type)) |>
        group_by(personality_type) |>
        summarise(
          participantes = n(),
          vencedores    = sum(resultado_grupo == "Vencedor(a)"),
          finalistas    = sum(resultado_grupo == "Finalista"),
          jurados       = sum(resultado_grupo == "Jurado"),
          pct_juri      = round(mean(resultado_grupo != "Eliminado(a) antes do júri") * 100, 1),
          .groups = "drop"
        ) |>
        arrange(desc(participantes)) |>
        select(
          "Personalidade"        = personality_type,
          "Participantes"        = participantes,
          "Vencedores"           = vencedores,
          "Finalistas"           = finalistas,
          "Jurados"              = jurados,
          "% que chegou ao júri" = pct_juri
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
    
    # violino
    output$violino <- renderPlotly({
      d <- filtrado() |> filter(!is.na(age)); req(nrow(d) > 0)
      d$grupo <- as.character(d$resultado_grupo)
      d$tip <- paste0(d$full_name, " (temp. ", d$season, ")")
      
      plot_ly(d, x = ~grupo, y = ~age, color = ~grupo, colors = cores_res,
              type = "violin",
              box = list(visible = TRUE),
              meanline = list(visible = TRUE),
              points = if (isTRUE(input$pontos)) "all" else FALSE,
              jitter = 0.35, pointpos = 0,
              marker = list(opacity = 0.5, size = 4),
              text = ~tip, hoverinfo = "y+text") |>
        layout(showlegend = FALSE,
               xaxis = list(title = "", categoryorder = "array",
                            categoryarray = names(cores_res)),
               yaxis = list(title = "Idade")) |>
        estilo_plotly()
    })
    
    output$tabela <- renderDT({
      d <- filtrado() |>
        arrange(season, order) |>
        select(
          "Temporada"         = season,
          "Participante"      = full_name,
          "Idade"             = age,
          "Cidade"            = city,
          "Estado"            = state,
          "Personalidade"     = personality_type,
          "Resultado"         = result,
          "Dia da eliminação" = day,
          "Votos recebidos"   = total_votes_received
        )
      datatable(d, rownames = FALSE, options = opcoes_dt)
    })
  })
}

# ==== PARTES DOS COLEGAS: Disputa nas finais e Novatos vs. Veteranos ====

# ---------- dados: disputa nas finais ----------
resumo_finais <- jury_votes %>%
  group_by(season, season_name, finalist) %>%
  summarise(votos = sum(vote), .groups = "drop") %>%
  group_by(season, season_name) %>%
  summarise(
    n_finalistas = n(),
    formato_final = ifelse(n_finalistas == 2, "Final 2", "Final 3"),
    total_votos = sum(votos),
    votos_vencedor = max(votos),
    votos_segundo = sort(votos, decreasing = TRUE)[2],
    margem = votos_vencedor - votos_segundo,
    pct_vencedor = round((votos_vencedor / total_votos) * 100, 1),
    .groups = "drop"
  ) %>%
  mutate(
    tipo_vitoria = case_when(
      pct_vencedor == 100 ~ "Unânime (100%)",
      margem == 1 ~ "Apertada (dif. de 1 voto)",
      TRUE ~ "Normal"
    )
  )

# ---------- dados: novatos vs. veteranos ----------
elenco_status <- castaways %>%
  arrange(season, order) %>%
  group_by(season, season_name, full_name) %>%
  slice_tail(n = 1) %>% # remover duplicatas
  ungroup() %>%
  arrange(full_name, season) %>%
  group_by(full_name) %>%
  mutate(
    num_participacao = row_number(),
    status_jogador = ifelse(num_participacao == 1, "Novato", "Veterano")
  ) %>%
  ungroup()

resumo_vet <- elenco_status %>%
  group_by(season, season_name) %>%
  summarise(
    total_elenco = n(),
    n_novatos = sum(status_jogador == "Novato"),
    n_veteranos = sum(status_jogador == "Veterano"),
    pct_veteranos = round((n_veteranos / total_elenco) * 100, 1),
    vencedor = first(full_name[result == "Sole Survivor"]),
    vencedor_tipo = first(status_jogador[result == "Sole Survivor"]),
    .groups = "drop"
  ) %>%
  mutate(
    tipo_temporada = case_when(
      n_veteranos == 0 ~ "Só novatos",
      n_novatos == 0 ~ "Só veteranos",
      TRUE ~ "Mista"
    )
  )

# cores desses gráficos (na paleta do app)
cores_vitoria  <- c("Unânime (100%)"            = pal$pepper,
                    "Apertada (dif. de 1 voto)" = pal$death,
                    "Normal"                    = pal$specs)
cores_vencedor <- c("Novato" = pal$death, "Veterano" = pal$pepper)

# caixa de informação do plotly na paleta do app
mt_hover <- function(p) {
  layout(p, hoverlabel = list(bgcolor = pal$pepper, bordercolor = pal$specs,
                              align = "left",
                              font = list(color = pal$cartao, size = 13)))
}

# =================== MÓDULO: DISPUTA NAS FINAIS ===================
finaisUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      col_widths = c(4, 8),
      
      # coluna esquerda: filtros
      card(
        mt_titulo("Filtros"),
        card_body(
          sliderInput(
            inputId = ns("f_temporadas"),
            label = "Temporadas",
            min = min(resumo_finais$season), max = max(resumo_finais$season),
            value = range(resumo_finais$season), step = 1, sep = ""
          ),
          checkboxGroupInput(
            inputId = ns("f_formato"),
            label = "Formato da Final:",
            choices = c("Final 2", "Final 3"),
            selected = c("Final 2", "Final 3")
          )
        )
      ),
      
      # coluna direita: caixas de valor, gráficos e tabela
      layout_columns(
        col_widths = 12,
        layout_columns(
          fill = FALSE,
          value_box("Temporadas no filtro", textOutput(ns("vb_n")), theme = "primary"),
          value_box("Média % do vencedor", textOutput(ns("vb_media")), theme = "secondary"),
          value_box("Unânimes | Apertadas", textOutput(ns("vb_extremos")), theme = "dark")
        ),
        card(
          mt_titulo("Percentual de votos do vencedor por temporada"),
          card_body(
            p(class = "text-muted",
              "Passe o mouse sobre as barras para ver o placar e a diferença para o 2° lugar."),
            plotlyOutput(ns("graf_temporadas"))
          ),
          full_screen = TRUE
        ),
        card(
          mt_titulo("Distribuição por tipo de vitória"),
          card_body(
            p(class = "text-muted",
              "Compare Final com 2 ou 3 participantes no filtro ao lado para ver como muda a taxa de vitórias unânimes e apertadas."),
            plotlyOutput(ns("graf_tipos"))
          ),
          full_screen = TRUE
        ),
        card(
          mt_titulo("Detalhamento das finais"),
          card_body(DTOutput(ns("tabela_finais"))),
          full_screen = TRUE
        )
      )
    )
  )
}

finaisServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    dados_filtrados <- reactive({
      resumo_finais %>%
        filter(
          season >= input$f_temporadas[1],
          season <= input$f_temporadas[2],
          formato_final %in% input$f_formato
        )
    })
    
    # Kpis
    output$vb_n <- renderText({
      nrow(dados_filtrados())
    })
    
    output$vb_media <- renderText({
      df <- dados_filtrados()
      req(nrow(df) > 0)
      paste0(round(mean(df$pct_vencedor), 1), "%")
    })
    
    output$vb_extremos <- renderText({
      df <- dados_filtrados()
      req(nrow(df) > 0)
      paste0(sum(df$pct_vencedor == 100), " | ", sum(df$margem == 1))
    })
    
    # Gráfico 1: colunas por temporada
    output$graf_temporadas <- renderPlotly({
      df <- dados_filtrados()
      req(nrow(df) > 0)
      
      p <- ggplot(df) +
        aes(
          x = season,
          y = pct_vencedor,
          fill = tipo_vitoria,
          text = paste0(
            "<b>Temporada ", season, ": ", season_name, "</b><br>",
            "Formato: ", formato_final, "<br>",
            "Tipo: ", tipo_vitoria, "<br>",
            "Vencedor: ", pct_vencedor, "% (", votos_vencedor, " de ", total_votos, " votos)<br>",
            "Diferença p/ 2º lugar: ", margem, " voto(s)"
          )
        ) +
        geom_col() +
        scale_fill_manual(values = cores_vitoria) +
        labs(
          x = "Temporada",
          y = "% de votos do vencedor",
          fill = "Tipo de vitória"
        ) +
        mt_tema_grafico +
        theme(legend.position = "right")
      
      ggplotly(p, tooltip = "text") %>% mt_hover()
    })
    
    # Gráfico 2: barras horizontais
    output$graf_tipos <- renderPlotly({
      df <- dados_filtrados()
      req(nrow(df) > 0)
      
      resumo_tipos <- df %>%
        count(tipo_vitoria) %>%
        mutate(pct = round((n / sum(n)) * 100, 1))
      
      p <- ggplot(resumo_tipos) +
        aes(
          x = reorder(tipo_vitoria, pct),
          y = pct,
          fill = tipo_vitoria,
          text = paste0(
            "<b>", tipo_vitoria, "</b><br>",
            n, " temporadas (", pct, "%)"
          )
        ) +
        geom_col() +
        coord_flip() +
        scale_fill_manual(values = cores_vitoria) +
        labs(
          x = "",
          y = "Porcentagem de temporadas (%)",
          fill = "Tipo de vitória"
        ) +
        mt_tema_grafico +
        theme(legend.position = "right")
      
      ggplotly(p, tooltip = "text") %>% mt_hover()
    })
    
    # Tabela interativa DT
    output$tabela_finais <- renderDT({
      df <- dados_filtrados()
      req(nrow(df) > 0)
      
      tab <- df %>%
        arrange(season) %>%
        select(
          "Temporada"       = season,
          "Nome"            = season_name,
          "Formato"         = formato_final,
          "Jurados"         = total_votos,
          "Votos vencedor"  = votos_vencedor,
          "Margem"          = margem,
          "% Vencedor"      = pct_vencedor,
          "Tipo de vitória" = tipo_vitoria
        )
      
      datatable(tab, rownames = FALSE, class = "hover compact", options = opcoes_dt)
    })
  })
}

# =================== MÓDULO: NOVATOS VS. VETERANOS ===================
veteranosUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      col_widths = c(4, 8),
      
      # coluna esquerda: filtros
      card(
        mt_titulo("Filtros"),
        card_body(
          sliderInput(
            inputId = ns("vet_temp"),
            label = "Temporadas",
            min = min(resumo_vet$season), max = max(resumo_vet$season),
            value = range(resumo_vet$season), step = 1, sep = ""
          ),
          checkboxGroupInput(
            inputId = ns("vet_tipo"),
            label = "Tipo de temporada",
            choices = c("Só novatos", "Mista", "Só veteranos"),
            selected = c("Só novatos", "Mista", "Só veteranos")
          )
        )
      ),
      
      # coluna direita: caixas de valor, gráfico e tabela
      layout_columns(
        col_widths = 12,
        layout_columns(
          fill = FALSE,
          value_box("Temporadas no filtro", textOutput(ns("vet_vb_n")), theme = "primary"),
          value_box("Veteranos campeões", textOutput(ns("vet_vb_mistas")),
                    p("em temporadas mistas (com novatos e veteranos)"),
                    theme = "secondary")
        ),
        card(
          mt_titulo("% de veteranos no elenco e quem venceu cada temporada"),
          card_body(
            p(class = "text-muted",
              "A linha mostra a parcela de veteranos no elenco; a cor do ponto indica se o campeão foi Novato ou Veterano."),
            plotlyOutput(ns("vet_graf_evolucao"))
          ),
          full_screen = TRUE
        ),
        card(
          mt_titulo("Detalhamento por temporada"),
          card_body(DTOutput(ns("vet_tabela"))),
          full_screen = TRUE
        )
      )
    )
  )
}

veteranosServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    vet_temp_filt <- reactive({
      req(input$vet_tipo)
      resumo_vet %>%
        filter(
          season >= input$vet_temp[1],
          season <= input$vet_temp[2],
          tipo_temporada %in% input$vet_tipo
        )
    })
    
    output$vet_vb_n <- renderText({
      nrow(vet_temp_filt())
    })
    
    output$vet_vb_mistas <- renderText({
      df <- vet_temp_filt() %>% filter(tipo_temporada == "Mista")
      if (nrow(df) == 0) return("Sem mistas")
      n_vet <- sum(df$vencedor_tipo == "Veterano", na.rm = TRUE)
      pct <- round((n_vet / nrow(df)) * 100, 1)
      paste0(n_vet, " de ", nrow(df), " (", pct, "%)")
    })
    
    output$vet_graf_evolucao <- renderPlotly({
      df <- vet_temp_filt()
      req(nrow(df) > 0)
      
      # gráfico de linhas
      p <- ggplot(df, aes(x = season, y = pct_veteranos)) +
        geom_line(colour = pal$specs, linewidth = 1) +
        geom_point(
          aes(
            color = vencedor_tipo,
            text = paste0(
              "<b>Temporada ", season, ": ", season_name, "</b><br>",
              "Tipo: ", tipo_temporada, "<br>",
              "Veteranos no elenco: ", n_veteranos, " de ", total_elenco, " (", pct_veteranos, "%)<br>",
              "Campeão(ã): ", vencedor, " (<b>", vencedor_tipo, "</b>)"
            )
          ),
          size = 3.5
        ) +
        scale_color_manual(values = cores_vencedor) +
        labs(
          x = "Temporada",
          y = "% de veteranos no elenco",
          color = "Quem venceu?"
        ) +
        mt_tema_grafico +
        theme(legend.position = "right")
      
      ggplotly(p, tooltip = "text") %>% mt_hover()
    })
    
    output$vet_tabela <- renderDT({
      df <- vet_temp_filt()
      req(nrow(df) > 0)
      
      tab <- df %>%
        arrange(season) %>%
        select(
          "Temporada"      = season,
          "Nome"           = season_name,
          "Tipo"           = tipo_temporada,
          "Total elenco"   = total_elenco,
          "Novatos"        = n_novatos,
          "Veteranos"      = n_veteranos,
          "% Veteranos"    = pct_veteranos,
          "Campeão(ã)"     = vencedor,
          "Status campeão" = vencedor_tipo
        )
      
      datatable(tab, rownames = FALSE, class = "hover compact", options = opcoes_dt)
    })
  })
}

# =================== MÓDULO: RECORDES E CURIOSIDADES ===================

# vencedores (uma linha por temporada), usado em duas categorias
rec_vencedores <- castaways %>%
  filter(result == "Sole Survivor", !is.na(age)) %>%
  arrange(season, order) %>%
  group_by(season, full_name) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  transmute(rotulo  = paste0(full_name, " (T", season, ")"),
            valor   = age,
            detalhe = paste0("Temporada ", season, ": ", season_name))

# Cada categoria tem: descrição, unidade, se o ranking é crescente e os dados
# (colunas: rotulo, valor, detalhe)
rec_categorias <- list(
  
  "Quem jogou mais temporadas" = list(
    descricao = "Participantes que disputaram mais temporadas (cada temporada conta uma vez).",
    unidade   = "temporadas",
    crescente = FALSE,
    dados = castaways %>%
      distinct(full_name, season) %>%
      group_by(full_name) %>%
      summarise(valor   = n(),
                detalhe = paste("Temporadas:", paste(sort(season), collapse = ", ")),
                .groups = "drop") %>%
      transmute(rotulo = full_name, valor, detalhe)
  ),
  
  "Mais votos recebidos em uma temporada" = list(
    descricao = "Quem mais recebeu votos contra si em uma única temporada.",
    unidade   = "votos",
    crescente = FALSE,
    dados = castaways %>%
      filter(!is.na(total_votes_received)) %>%
      arrange(season, order) %>%
      group_by(season, season_name, full_name) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      transmute(rotulo  = paste0(full_name, " (T", season, ")"),
                valor   = total_votes_received,
                detalhe = paste0("Temporada ", season, ": ", season_name))
  ),
  
  "Mais vitórias em desafios em uma temporada" = list(
    descricao = "Jogadores com mais vitórias em desafios numa mesma temporada (exclui o valor 'Outro').",
    unidade   = "vitórias",
    crescente = FALSE,
    dados = challenges %>%
      filter(!is.na(winners), winners != "Outro") %>%
      distinct(season, season_name, episode, day, challenge_type, winners) %>%
      count(season, season_name, winners, name = "valor") %>%
      transmute(rotulo  = paste0(winners, " (T", season, ")"),
                valor,
                detalhe = paste0("Temporada ", season, ": ", season_name))
  ),
  
  "Finais mais apertadas" = list(
    descricao = "Temporadas em que a diferença de votos entre o vencedor e o segundo lugar foi menor.",
    unidade   = "voto(s) de diferença",
    crescente = TRUE,
    dados = resumo_finais %>%
      left_join(mt_temporadas %>% select(season, full_name), by = "season") %>%
      transmute(rotulo  = paste0("T", season, ": ", season_name),
                valor   = margem,
                detalhe = paste0("Vencedor(a): ", full_name, " - ",
                                 votos_vencedor, " de ", total_votos, " votos"))
  ),
  
  "Vitórias mais folgadas" = list(
    descricao = "Temporadas em que o vencedor levou a maior parcela dos votos do júri.",
    unidade   = "% dos votos",
    crescente = FALSE,
    dados = resumo_finais %>%
      left_join(mt_temporadas %>% select(season, full_name), by = "season") %>%
      transmute(rotulo  = paste0("T", season, ": ", season_name),
                valor   = pct_vencedor,
                detalhe = paste0("Vencedor(a): ", full_name, " - ",
                                 votos_vencedor, " de ", total_votos, " votos"))
  ),
  
  "Vencedores mais velhos" = list(
    descricao = "Vencedores com maior idade na época da temporada.",
    unidade   = "anos",
    crescente = FALSE,
    dados     = rec_vencedores
  ),
  
  "Vencedores mais jovens" = list(
    descricao = "Vencedores com menor idade na época da temporada.",
    unidade   = "anos",
    crescente = TRUE,
    dados     = rec_vencedores
  ),
  
  "Episódios mais vistos" = list(
    descricao = "Episódios com maior audiência (inclui estreias, finais e reuniões).",
    unidade   = "milhões de espectadores",
    crescente = FALSE,
    dados = viewers %>%
      filter(!is.na(viewers)) %>%
      transmute(rotulo  = paste0("T", season, " E", episode, ": ", str_trunc(title, 30)),
                valor   = viewers,
                detalhe = paste0("Temporada ", season, ", episódio ", episode, ": ", title))
  )
)

# mostra inteiro sem casas e decimal com vírgula
rec_fmt <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) "sem dado"
    else if (v %% 1 == 0) as.character(v)
    else format(round(v, 2), nsmall = 2, decimal.mark = ",")
  }, character(1))
}

recordesUI <- function(id) {
  ns <- NS(id)
  div(
    class = "p-3 mt-caixas",
    mt_css,
    layout_columns(
      col_widths = c(4, 8),
      
      # coluna esquerda: escolha do recorde
      card(
        mt_titulo("Escolha o recorde"),
        card_body(
          selectInput(ns("categoria"), "Categoria", choices = names(rec_categorias)),
          sliderInput(ns("top_n"), "Quantos mostrar",
                      min = 5, max = 20, value = 10, step = 1),
          textOutput(ns("descricao"),
                     container = function(...) p(class = "text-muted", ...))
        )
      ),
      
      # coluna direita: caixas de valor, ranking e tabela
      layout_columns(
        col_widths = 12,
        layout_columns(
          fill = FALSE,
          value_box("Recordista", textOutput(ns("vb_nome")), theme = "primary"),
          value_box("Valor do recorde", textOutput(ns("vb_valor")), theme = "secondary"),
          value_box("Empatados no topo", textOutput(ns("vb_empate")), theme = "dark")
        ),
        card(
          mt_titulo("Ranking"),
          card_body(uiOutput(ns("ui_grafico"))),
          full_screen = TRUE
        ),
        card(
          mt_titulo("Detalhes"),
          card_body(DTOutput(ns("tabela"))),
          full_screen = TRUE
        )
      )
    )
  )
}

recordesServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    cat_atual <- reactive({
      req(input$categoria)
      rec_categorias[[input$categoria]]
    })
    
    # ranking completo da categoria (com desempate por nome)
    ranking <- reactive({
      cat <- cat_atual()
      d <- if (cat$crescente) arrange(cat$dados, valor, rotulo)
      else arrange(cat$dados, desc(valor), rotulo)
      d %>% mutate(posicao = row_number())
    })
    
    topo <- reactive(head(ranking(), input$top_n))
    
    output$descricao <- renderText(cat_atual()$descricao)
    
    output$vb_nome  <- renderText(ranking()$rotulo[1])
    output$vb_valor <- renderText(paste(rec_fmt(ranking()$valor[1]), cat_atual()$unidade))
    output$vb_empate <- renderText({
      r <- ranking()
      sum(r$valor == r$valor[1])
    })
    
    output$ui_grafico <- renderUI(
      plotOutput(ns("g_rank"), height = mt_altura(input$top_n)))
    
    output$g_rank <- renderPlot({
      d <- topo() %>%
        mutate(rotulo   = factor(rotulo, levels = rev(rotulo)),
               destaque = posicao == 1,
               texto    = rec_fmt(valor))
      
      ggplot(d, aes(valor, rotulo, fill = destaque)) +
        geom_col() +
        geom_text(aes(label = texto), hjust = -0.2, colour = pal$pepper, fontface = "bold") +
        scale_fill_manual(values = c("TRUE" = pal$pepper, "FALSE" = pal$death),
                          guide = "none") +
        scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(x = cat_atual()$unidade, y = NULL) +
        mt_tema_grafico
    }, bg = "transparent")
    
    output$tabela <- renderDT({
      d <- topo() %>%
        transmute(
          "Posição"  = posicao,
          "Item"     = rotulo,
          "Valor"    = valor,
          "Detalhes" = detalhe
        )
      datatable(d, rownames = FALSE, class = "hover compact",
                options = modifyList(opcoes_dt, list(pageLength = 10, dom = "tp")))
    })
  })
}

# ---------------------------------------------------------------
# Tema (único para o app inteiro)
# ---------------------------------------------------------------
tema_survivor <- bs_theme(
  version = 5,
  bg        = pal$rejuv,
  fg        = pal$pepper,
  primary   = pal$death,
  secondary = pal$hinter,
  info      = pal$specs,
  dark      = pal$pepper,
  base_font    = font_collection("Helvetica", "Arial", "sans-serif"),
  heading_font = font_google("Bebas Neue", local = FALSE)
) %>%
  bs_add_rules(paste0("
    .navbar { background-color: ", pal$forest, " !important; }
    .navbar .navbar-brand, .navbar .nav-link { color: ", pal$rejuv, " !important; }
    .navbar .nav-link.active, .navbar .nav-link:hover { color: #FFFFFF !important; }
    .card { --bs-card-bg: ", pal$cartao, "; --bs-card-border-color: ", pal$specs, "; }
    table.dataTable thead th { background-color: ", pal$nettle, "; color: #FFFFFF; }
    #bslib-full-screen-overlay { background-color: ", pal$rejuv, " !important; }
    .bslib-full-screen-exit { color: ", pal$death, " !important; }
  "))

# ---------------------------------------------------------------
# UI
# ---------------------------------------------------------------
ui <- page_navbar(
  title = tags$span("Survivors!",
                    style = "color: #ffffff; font-family: 'Georgia', serif; font-size: 1.4rem; font-weight: 1000;"),
  theme = tema_survivor,
  fillable = FALSE,
  
  # Abas do Matheus --------------------------------------------------
  nav_panel("Visão geral",          overviewUI("visao")),
  nav_panel("Resumo da temporada",  resumoUI("resumo")),
  
  # Desafios e finais ------------------------------------------------------
  nav_panel("Desafios",           desafiosUI("desafios")),
  nav_panel("Disputa nas finais", finaisUI("finais")),
  
  # Elenco -------------------------------------------------------------
  nav_panel("Perfil do elenco",      mod_elenco_ui("elenco", df_castaways)),
  nav_panel("Novatos vs. Veteranos", veteranosUI("veteranos")),
  
  # Produção das temporadas --------------------------------------------
  nav_panel("Produção das temporadas", mod_temporadas_ui("temporadas", df_summary)),
  
  # Audiência por episódio ---------------------------------------------
  nav_panel("Audiência por temporada",
            div(
              class = "p-3 mt-caixas",
              mt_css,
              layout_columns(
                col_widths = c(4, 8),
                
                # coluna esquerda: filtros
                card(
                  mt_titulo("Filtros"),
                  card_body(
                    selectInput("filtro_pais", "País de gravação:",
                                choices = c("Todos", paises)),
                    selectInput("filtro_formato", "Formato das tribos:",
                                choices = c("Todos", formatos)),
                    textOutput("n_disponiveis"),
                    hr(),
                    
                    selectizeInput("temps_aud", "Temporadas:", choices = temporadas,
                                   selected = c(1, 20, 40), multiple = TRUE),
                    div(style = "display:flex; flex-wrap:wrap; gap:6px; margin-bottom:15px;",
                        actionButton("btn_todas",  "Todas",           class = "btn-sm btn-primary"),
                        actionButton("btn_limpar", "Limpar",          class = "btn-sm btn-primary"),
                        actionButton("btn_ult5",   "Últimas 5",       class = "btn-sm btn-primary"),
                        actionButton("btn_top5",   "Top 5 audiência", class = "btn-sm btn-primary")
                    ),
                    hr(),
                    
                    checkboxGroupInput("tipos_ep", "Tipo de episódio:",
                                       choices = c("Estreia", "Normal", "Final"),
                                       selected = c("Estreia", "Normal", "Final"))
                  )
                ),
                
                # coluna direita: caixas de média, gráfico e detalhes
                layout_columns(
                  col_widths = 12,
                  uiOutput("medias_aud"),
                  card(
                    mt_titulo("Audiência por episódio"),
                    card_body(
                      plotOutput("plot_audiencia", click = "click_ep"),
                      helpText("Clique em um ponto para ver os detalhes do episódio.")
                    ),
                    full_screen = TRUE
                  ),
                  uiOutput("info_episodio")
                )
              )
            )
  ),
  
  # Estreia x final x reunião -------------------------------------------
  nav_panel("Estreia, final e reunião",
            div(
              class = "p-3 mt-caixas",
              mt_css,
              layout_columns(
                col_widths = c(4, 8),
                
                # coluna esquerda: controles
                card(
                  mt_titulo("Controles"),
                  card_body(
                    radioButtons("var_y", "Comparar a audiência da estreia com:",
                                 choices = c("Final" = "viewers_finale",
                                             "Reunião" = "viewers_reunion",
                                             "Média da temporada" = "viewers_mean")),
                    checkboxInput("mostrar_reta", "Mostrar reta de regressão", TRUE),
                    radioButtons("metodo_cor", "Método de correlação:",
                                 choices = c("Pearson" = "pearson", "Spearman" = "spearman")),
                    sliderInput("temp_min", "Usar temporadas a partir da:",
                                min = min(temporadas), max = max(temporadas) - 5,
                                value = min(temporadas), step = 1)
                  )
                ),
                
                # coluna direita: caixas de valor, gráfico e detalhes
                layout_columns(
                  col_widths = 12,
                  uiOutput("cor_estreia"),
                  card(
                    mt_titulo("Estreia x outras audiências"),
                    card_body(
                      plotOutput("plot_estreia", click = "click_temp"),
                      helpText("Clique em um ponto para ver os detalhes da temporada.")
                    ),
                    full_screen = TRUE
                  ),
                  uiOutput("info_temporada")
                )
              )
            )
  ),
  
  # Recordes e curiosidades -------------------------------------------
  nav_panel("Recordes e curiosidades", recordesUI("recordes"))
)

# ---------------------------------------------------------------
# Server
# ---------------------------------------------------------------
server <- function(input, output, session) {
  
  # Módulos dos colegas
  overviewServer("visao")
  resumoServer("resumo")
  desafiosServer("desafios")
  mod_temporadas_server("temporadas", df_summary)
  mod_elenco_server("elenco", df_castaways)
  finaisServer("finais")
  veteranosServer("veteranos")
  recordesServer("recordes")
  
  # ===== Aba: audiência por temporada =====
  # Temporadas que respeitam os filtros de país e formato
  temporadas_filtro <- reactive({
    s <- summary_df
    if (input$filtro_pais != "Todos")    s <- s %>% filter(country == input$filtro_pais)
    if (input$filtro_formato != "Todos") s <- s %>% filter(tribe_setup == input$filtro_formato)
    sort(intersect(s$season, temporadas))
  })
  
  output$n_disponiveis <- renderText({
    n <- length(temporadas_filtro())
    paste0(n, ifelse(n == 1, " temporada disponível", " temporadas disponíveis"))
  })
  
  # Ao mudar país/formato, o seletor passa a mostrar só as temporadas compatíveis
  observeEvent(list(input$filtro_pais, input$filtro_formato), {
    t <- temporadas_filtro()
    filtrando <- input$filtro_pais != "Todos" || input$filtro_formato != "Todos"
    sel <- if (filtrando) t else intersect(isolate(input$temps_aud), t)
    updateSelectizeInput(session, "temps_aud", choices = t, selected = sel)
  }, ignoreInit = TRUE)
  
  # Botões de atalho
  observeEvent(input$btn_todas, {
    updateSelectizeInput(session, "temps_aud", selected = temporadas_filtro())
  })
  
  observeEvent(input$btn_limpar, {
    updateSelectizeInput(session, "temps_aud", selected = character(0))
  })
  
  observeEvent(input$btn_ult5, {
    updateSelectizeInput(session, "temps_aud", selected = tail(temporadas_filtro(), 5))
  })
  
  observeEvent(input$btn_top5, {
    top5 <- viewers %>%
      filter(season %in% temporadas_filtro()) %>%
      group_by(season) %>%
      summarise(media = mean(viewers, na.rm = TRUE), .groups = "drop") %>%
      slice_max(media, n = 5) %>%
      pull(season)
    updateSelectizeInput(session, "temps_aud", selected = top5)
  })
  
  # Dados usados no gráfico, nas médias e no clique
  dados_aud <- reactive({
    req(input$temps_aud, input$tipos_ep)
    viewers %>%
      filter(season %in% input$temps_aud, tipo_ep %in% input$tipos_ep) %>%
      mutate(temporada = factor(season))
  })
  
  # Caixas de valor com as médias das temporadas selecionadas
  output$medias_aud <- renderUI({
    d <- dados_aud()
    n_temp <- n_distinct(d$season)
    
    layout_columns(
      fill = FALSE,
      value_box("Audiência média", mt_num(mean(d$viewers, na.rm = TRUE)),
                p("milhões de espectadores"), theme = "primary"),
      value_box("Nota média", mt_num(mean(d$rating_18_49, na.rm = TRUE)),
                p("rating 18-49"), theme = "secondary"),
      value_box("Base das médias", paste(n_temp, ifelse(n_temp == 1, "temporada", "temporadas")),
                p(paste(nrow(d), "episódios")), theme = "dark")
    )
  })
  
  output$plot_audiencia <- renderPlot({
    d <- dados_aud()
    # gradiente com as cores da paleta, uma cor por temporada
    cores <- colorRampPalette(mt_gradiente)(n_distinct(d$season))
    
    ggplot(d, aes(episode, viewers, color = temporada, group = temporada)) +
      geom_line() + geom_point(size = 3) +
      scale_color_manual(values = cores) +
      labs(x = "Episódio", y = "Audiência (milhões)", color = "Temporada") +
      mt_tema_grafico
  }, bg = "transparent")
  
  # Detalhes do episódio clicado
  output$info_episodio <- renderUI({
    req(input$click_ep)
    ep <- nearPoints(dados_aud(), input$click_ep,
                     xvar = "episode", yvar = "viewers",
                     threshold = 15, maxpoints = 1)
    req(nrow(ep) == 1)
    
    card(
      mt_titulo(ep$title),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          div(
            mt_linha("Temporada", paste0(ep$season, " (", ep$season_name, ")")),
            mt_linha("Episódio na temporada", ep$episode),
            mt_linha("Episódio geral", ep$episode_number_overall),
            mt_linha("Data de exibição", format(ep$episode_date, "%d/%m/%Y"))
          ),
          div(
            mt_linha("Audiência", mt_milhoes(ep$viewers)),
            mt_linha("Rating (18-49)", ep$rating_18_49),
            mt_linha("Share (18-49)", ep$share_18_49)
          )
        )
      )
    )
  })
  
  # ===== Aba: estreia, final e reunião =====
  dados_estreia <- reactive({
    summary_df %>%
      filter(season >= input$temp_min) %>%
      drop_na(viewers_premier, all_of(input$var_y))
  })
  
  # Caixas de valor: correlação e nº de temporadas usadas
  output$cor_estreia <- renderUI({
    d <- dados_estreia()
    req(nrow(d) >= 3)
    r <- cor(d$viewers_premier, d[[input$var_y]], method = input$metodo_cor)
    
    layout_columns(
      fill = FALSE,
      value_box(paste("Correlação de", tools::toTitleCase(input$metodo_cor)),
                mt_num(r), p("entre a estreia e a variável escolhida"),
                theme = "primary"),
      value_box("Temporadas usadas", nrow(d), p("depois do filtro de temporada"),
                theme = "secondary")
    )
  })
  
  output$plot_estreia <- renderPlot({
    rotulos <- c(viewers_finale  = "Audiência do final (milhões)",
                 viewers_reunion = "Audiência da reunião (milhões)",
                 viewers_mean    = "Audiência média da temporada (milhões)")
    
    p <- ggplot(dados_estreia(), aes(viewers_premier, .data[[input$var_y]], color = season)) +
      geom_point(size = 3) +
      geom_text(aes(label = season), vjust = -0.8, size = 3, colour = pal$pepper,
                show.legend = FALSE) +
      scale_color_gradientn(colours = mt_gradiente) +
      labs(x = "Audiência da estreia (milhões)", y = rotulos[[input$var_y]],
           color = "Temporada") +
      mt_tema_grafico
    if (input$mostrar_reta) p <- p + geom_smooth(method = "lm", se = TRUE, color = pal$pepper)
    p
  }, bg = "transparent")
  
  # Detalhes da temporada clicada
  output$info_temporada <- renderUI({
    req(input$click_temp)
    t <- nearPoints(dados_estreia(), input$click_temp,
                    xvar = "viewers_premier", yvar = input$var_y,
                    threshold = 15, maxpoints = 1)
    req(nrow(t) == 1)
    
    card(
      mt_titulo(paste0("Temporada ", t$season, ": ", t$season_name)),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          div(
            mt_linha("Local", paste0(t$location, " (", t$country, ")")),
            mt_linha("Formato das tribos", t$tribe_setup),
            mt_linha("Vencedor(a)", t$full_name)
          ),
          div(
            mt_linha("Audiência da estreia", mt_milhoes(t$viewers_premier)),
            mt_linha("Audiência do final", mt_milhoes(t$viewers_finale)),
            mt_linha("Audiência da reunião", mt_milhoes(t$viewers_reunion))
          )
        )
      )
    )
  })
}

shinyApp(ui, server)
