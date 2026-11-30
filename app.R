library(shiny)
library(bslib)
library(bsicons)
library(readxl)
library(dplyr)
library(tidyr)
library(echarts4r)
library(reactable)

# 1. Carregamento e Preparação Estatística -------------------------------------
ordem_meses <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", 
                 "Jul", "Ago", "Set", "Out", "Nov", "Dez")

dados_raw <- read_excel("Lei_Seca_Detran-PR.xlsx", sheet = 1) |>
  rename(
    mes          = `Mes`,
    ano          = `Ano`,
    abordagens   = `Nº de Abordagens`,
    infracao_165 = `Infração (Art. 165)`,
    crime_306    = `Crimes de Trânsito (Art. 306)`,
    recusa_165a  = `Recusa ao Teste do Etilômetro (Art. 165-A)`,
    testes       = `Nº de Testes de Alcoolemia Realizados`,
    veiculos_rem = `Nº de Veículos Removidos (Art. 270)`,
    aft          = `AFT`,
    educativa    = `Nº de Abordagens pela Campanha Educativa`
  ) |>
  mutate(
    mes = trimws(mes),
    mes_num = match(mes, ordem_meses),
    ano_chr = as.character(ano),
    total_delitos = recusa_165a + infracao_165 + crime_306,
    taxa_delito_pct = round(total_delitos / abordagens * 100, 2)
  ) |>
  arrange(ano, mes_num)

# Dicionário de storytelling para o Gráfico 1 (Esforço Operacional)
meta_operacional <- list(
  "abordagens" = list(
    nome = "Nº de Abordagens",
    insight = "Em 10 meses, 2026 (vermelho) já supera todo o volume de abordagens registrado em 2025 (azul)."
  ),
  "testes" = list(
    nome = "Testes de Alcoolemia Realizados",
    insight = "Jan/2025 representa um pico atípico de testagem (2.921 testes; 96,9% das abordagens realizadas)."
  ),
  "veiculos_rem" = list(
    nome = "Veículos Removidos (Art. 270)",
    insight = "As remoções cresceram 17% em 2026 mesmo com 2 meses a menos, atingindo o recorde em Abr/2026 (170 veículos)."
  )
)

# Ícone SVG customizado de Etilômetro (Bafômetro)
icone_etilometro <- tags$svg(
  xmlns = "http://www.w3.org/2000/svg",
  width = "46",
  height = "46",
  viewBox = "0 0 24 24",
  fill = "none",
  stroke = "currentColor",
  `stroke-width` = "1.8",
  `stroke-linecap` = "round",
  `stroke-linejoin` = "round",
  # Corpo do aparelho
  tags$rect(x = "6", y = "7", width = "11", height = "15", rx = "2.5"),
  # Visor digital
  tags$rect(x = "8.5", y = "9.5", width = "6", height = "4", rx = "0.8", fill = "currentColor", `fill-opacity` = "0.25"),
  # Botões indicadores
  tags$circle(cx = "9.5", cy = "16.5", r = "0.8", fill = "currentColor"),
  tags$circle(cx = "11.5", cy = "16.5", r = "0.8", fill = "currentColor"),
  tags$circle(cx = "13.5", cy = "16.5", r = "0.8", fill = "currentColor"),
  tags$line(x1 = "9", y1 = "19", x2 = "14", y2 = "19"),
  # Bocal superior de sopro
  tags$path(d = "M13 7V4.5a1 1 0 0 1 1-1h4.5"),
  # Ondas de sopro
  tags$path(d = "M20.5 2.5c.8.8.8 2.2 0 3"),
  tags$path(d = "M22 1.5c1.3 1.3 1.3 3.7 0 5")
)

# 2. Interface do Usuário (UI - Bootstrap 5) -----------------------------------
ui <- page_sidebar(
  title = tags$span(
    bs_icon("shield-check", size = "1.3em"),
    " Inteligência Operacional — Lei Seca (Detran-PR)"
  ),
  theme = bs_theme(
    version = 5,
    preset = "zephyr",
    primary = "#0F4C81",
    secondary = "#475569",
    base_font = "system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif"
  ),
  
  # CSS Customizado para KPIs Vibrantes com Gradiente e Elevação
  tags$head(
    tags$style(HTML("
      .kpi-card-azul {
        background: linear-gradient(135deg, #1E3A8A 0%, #2563EB 100%) !important;
        color: #FFFFFF !important;
        border: none !important;
        box-shadow: 0 10px 20px -5px rgba(37, 99, 235, 0.35) !important;
        border-radius: 14px !important;
      }
      .kpi-card-verde {
        background: linear-gradient(135deg, #065F46 0%, #059669 100%) !important;
        color: #FFFFFF !important;
        border: none !important;
        box-shadow: 0 10px 20px -5px rgba(5, 150, 105, 0.35) !important;
        border-radius: 14px !important;
      }
      .kpi-card-ambar {
        background: linear-gradient(135deg, #B45309 0%, #D97706 100%) !important;
        color: #FFFFFF !important;
        border: none !important;
        box-shadow: 0 10px 20px -5px rgba(217, 119, 6, 0.35) !important;
        border-radius: 14px !important;
      }
      .kpi-card-vermelho {
        background: linear-gradient(135deg, #991B1B 0%, #DC2626 100%) !important;
        color: #FFFFFF !important;
        border: none !important;
        box-shadow: 0 10px 20px -5px rgba(220, 38, 38, 0.35) !important;
        border-radius: 14px !important;
      }
      .bslib-value-box .value-box-showcase {
        opacity: 0.9 !important;
        color: rgba(255, 255, 255, 0.88) !important;
      }
      .bslib-value-box .value-box-title {
        font-weight: 600 !important;
        letter-spacing: 0.3px;
        opacity: 0.92;
      }
      .bslib-value-box .value-box-value {
        font-weight: 800 !important;
      }
    "))
  ),
  
  # Menu Lateral à Esquerda
  sidebar = sidebar(
    width = 270,
    title = "DASHBOARD DETRAN-PR",
    selectInput(
      inputId = "kpi_ano",
      label = "PERÍODO:",
      choices = c("Acumulado" = "Todos", "2025" = "2025", "2026 (até Out)" = "2026"),
      selected = "Todos"
    ),
    hr(),
    radioButtons(
      inputId = "modo_visualizacao",
      label = "História Analisada (1 por vez):",
      choices = c(
        "1. Esforço Operacional" = "grafico1",
        "2. Autuções" = "grafico2",
        "3. Base de Dados" = "tabela"
      ),
      selected = "grafico1"
    ),
    hr(),
    tags$div(
      class = "small text-muted",
      tags$strong("Rigor Estatístico:"),
      tags$p(class = "mt-1 mb-2", "Eixo único de 12 meses (Jan–Dez), rótulos diretos nas linhas e sem imputação de zeros em Nov–Dez/2026.")
    ),
    downloadButton("baixar_csv", "Baixar Base Tratada (.csv)", class = "btn-outline-primary btn-sm w-100 mt-2")
  ),
  
  # 1ª Camada: KPIs Executivos Vibrantes no Topo
  layout_columns(
    fill = FALSE,
    value_box(
      title = "ABORDAGENS",
      value = textOutput("kpi_abordagens"),
      showcase = bs_icon("car-front-fill"),
      class = "kpi-card-azul",
      p(textOutput("kpi_media_abordagens", inline = TRUE))
    ),
    value_box(
      title = "TESTES DE ALCOOLEMIA",
      value = textOutput("kpi_testes"),
      showcase = icone_etilometro,
      class = "kpi-card-verde",
      p(textOutput("kpi_taxa_testagem", inline = TRUE))
    ),
    value_box(
      title = "AUTUAÇÕES (Infrações)",
      value = textOutput("kpi_autuacoes"),
      showcase = bs_icon("exclamation-triangle-fill"),
      class = "kpi-card-ambar",
      p(textOutput("kpi_detalhe_autuacoes", inline = TRUE))
    ),
    value_box(
      title = "VEÍCULOS REMOVIDOS (Art. 270)",
      value = textOutput("kpi_removidos"),
      showcase = bs_icon("truck-flatbed"),
      class = "kpi-card-vermelho",
      p(textOutput("kpi_aft_sub", inline = TRUE))
    )
  ),
  
  # 2ª Camada: Corpo Principal Limpo (Um elemento por vez)
  uiOutput("corpo_principal")
)

# 3. Lógica do Servidor (Server) -----------------------------------------------
server <- function(input, output, session) {
  
  fmt_int <- function(x) {
    format(round(sum(x, na.rm = TRUE)), big.mark = ".", decimal.mark = ",", scientific = FALSE)
  }
  
  # KPIs do Topo
  dados_kpi <- reactive({
    if (input$kpi_ano == "Todos") {
      dados_raw
    } else {
      dados_raw |> filter(ano_chr == input$kpi_ano)
    }
  })
  
  output$kpi_abordagens <- renderText({ fmt_int(dados_kpi()$abordagens) })
  output$kpi_media_abordagens <- renderText({
    m <- mean(dados_kpi()$abordagens, na.rm = TRUE)
    paste0("Média mensal: ", format(round(m), big.mark = ".", decimal.mark = ","), " abordagens")
  })
  
  output$kpi_testes <- renderText({ fmt_int(dados_kpi()$testes) })
  output$kpi_taxa_testagem <- renderText({
    df <- dados_kpi()
    taxa <- sum(df$testes, na.rm = TRUE) / sum(df$abordagens, na.rm = TRUE) * 100
    paste0(format(round(taxa, 1), big.mark = ".", decimal.mark = ","), "% das abordagens testadas")
  })
  
  output$kpi_autuacoes <- renderText({ fmt_int(dados_kpi()$total_delitos) })
  output$kpi_detalhe_autuacoes <- renderText({
    df <- dados_kpi()
    paste0(fmt_int(df$recusa_165a), " recusas | ", fmt_int(df$infracao_165 + df$crime_306), " positivos")
  })
  
  output$kpi_removidos <- renderText({ fmt_int(dados_kpi()$veiculos_rem) })
  output$kpi_aft_sub <- renderText({
    paste0(fmt_int(dados_kpi()$aft), " autos (AFT) lavrados")
  })
  
  # Renderização Condicional do Corpo Principal
  output$corpo_principal <- renderUI({
    
    # --- TELA 1: GRÁFICO 1 (ESFORÇO OPERACIONAL) ---
    if (input$modo_visualizacao == "grafico1") {
      card(
        full_screen = TRUE,
        card_body(
          padding = "24px",
          layout_columns(
            col_widths = c(7, 3, 2),
            fill = FALSE,
            div(
              h4(textOutput("titulo_story_g1"), class = "fw-bold text-dark mb-1"),
              p(textOutput("subtitulo_story_g1"), class = "text-muted mb-0")
            ),
            selectInput(
              inputId = "indicador_g1",
              label = "Indicador Operacional:",
              choices = c(
                "Nº de Abordagens" = "abordagens",
                "Testes Realizados" = "testes",
                "Veículos Removidos (Art. 270)" = "veiculos_rem"
              ),
              selected = "abordagens",
              width = "100%"
            ),
            selectInput(
              inputId = "filtro_ano_g1",
              label = "Filtrar Ano:",
              choices = c("2025 vs 2026" = "Todos", "Somente 2025" = "2025", "Somente 2026" = "2026"),
              selected = "Todos",
              width = "100%"
            )
          ),
          hr(class = "my-3"),
          echarts4rOutput("echarts_operacional", width = "100%", height = "440px")
        )
      )
      
      # --- TELA 2: GRÁFICO 2 (APENAS OS 3 ARTIGOS DO CTB - LIMPO E DIRETO) ---
    } else if (input$modo_visualizacao == "grafico2") {
      card(
        full_screen = TRUE,
        card_body(
          padding = "24px",
          layout_columns(
            col_widths = c(9, 3),
            fill = FALSE,
            div(
              h4(textOutput("titulo_story_g2"), class = "fw-bold text-dark mb-1"),
              p(textOutput("subtitulo_story_g2"), class = "text-muted mb-0")
            ),
            selectInput(
              inputId = "filtro_ano_g2",
              label = "Período Analisado:",
              choices = c(
                "Média Mensal (2025–2026)" = "Todos",
                "Ano 2025" = "2025",
                "Ano 2026 (até Out)" = "2026"
              ),
              selected = "2026",
              width = "100%"
            )
          ),
          hr(class = "my-3"),
          echarts4rOutput("echarts_delitos", width = "100%", height = "440px")
        )
      )
      
      # --- TELA 3: BASE DE DADOS ---
    } else {
      card(
        full_screen = TRUE,
        card_body(
          padding = "24px",
          div(
            class = "mb-3",
            h4("Registro Mensal Completo (2025–2026)", class = "fw-bold text-dark mb-1"),
            p("Valores ausentes (—) indicam meses sem campanha educativa registrada ou períodos futuros de 2026.", class = "text-muted")
          ),
          reactableOutput("tabela_dados")
        )
      )
    }
  })
  
  # Storytelling Dinâmico Gráfico 1
  output$titulo_story_g1 <- renderText({
    req(input$indicador_g1)
    paste0("Esforço Operacional: ", meta_operacional[[input$indicador_g1]]$nome)
  })
  
  output$subtitulo_story_g1 <- renderText({
    req(input$indicador_g1)
    meta_operacional[[input$indicador_g1]]$insight
  })
  
  # Storytelling Dinâmico Gráfico 2 (Focado nos 3 Artigos)
  output$titulo_story_g2 <- renderText({
    req(input$filtro_ano_g2)
    if (input$filtro_ano_g2 == "2026") {
      "Desvio de Conduta em 2026: Recusa (165-A) Lidera Acima das Infrações (165) e Crimes (306)"
    } else if (input$filtro_ano_g2 == "2025") {
      "Desvio de Conduta em 2025: Pico de Infrações (165) e Crimes (306) Concentrado em Julho e Agosto"
    } else {
      "Comportamento Sazonal (2025–2026): Recusa ao Etilômetro Supera Infrações em Todos os Meses"
    }
  })
  
  output$subtitulo_story_g2 <- renderText({
    req(input$filtro_ano_g2)
    if (input$filtro_ano_g2 == "2026") {
      "Em 2026, a Recusa (Art. 165-A) soma 690 registros — 87,5% acima das infrações constatadas pelo Art. 165 (368 casos)."
    } else if (input$filtro_ano_g2 == "2025") {
      "Agosto/2025 registrou o maior volume histórico de delitos (115 recusas, 95 infrações Art. 165 e 28 crimes Art. 306)."
    } else {
      "Média mensal consolidada por enquadramento legal ao longo dos 12 meses do calendário."
    }
  })
  
  # GRÁFICO 1: Esforço Operacional (Linhas Azul 2025 vs Vermelho 2026)
  output$echarts_operacional <- renderEcharts4r({
    req(input$indicador_g1, input$filtro_ano_g1)
    
    var_sel <- input$indicador_g1
    ano_sel <- input$filtro_ano_g1
    
    df_wide <- dados_raw |>
      select(mes, mes_num, ano_chr, valor = all_of(var_sel)) |>
      pivot_wider(names_from = ano_chr, values_from = valor, names_prefix = "ano_") |>
      arrange(mes_num)
    
    valores_media <- if (ano_sel == "2025") df_wide$ano_2025 else if (ano_sel == "2026") df_wide$ano_2026 else c(df_wide$ano_2025, df_wide$ano_2026)
    media_geral <- round(mean(valores_media, na.rm = TRUE), 1)
    df_wide <- df_wide |> mutate(linha_media = media_geral)
    
    cor_2025 <- "#1D4ED8"
    cor_2026 <- "#DC2626"
    cor_media <- "#D97706"
    
    e <- df_wide |> e_charts(mes)
    
    if (ano_sel %in% c("Todos", "2025")) {
      e <- e |>
        e_line(
          ano_2025,
          name = "2025",
          symbol = "circle",
          symbolSize = 9,
          itemStyle = list(color = cor_2025, borderColor = "#FFFFFF", borderWidth = 2),
          lineStyle = list(width = 4.5, color = cor_2025, shadowColor = "rgba(29, 78, 216, 0.38)", shadowBlur = 12, shadowOffsetY = 6),
          areaStyle = list(color = "rgba(29, 78, 216, 0.08)"),
          endLabel = list(show = TRUE, formatter = "  2025", color = cor_2025, fontWeight = "bold", fontSize = 14)
        ) |>
        e_mark_point(data = list(type = "max", name = "Pico 2025"), symbolSize = 44, itemStyle = list(color = cor_2025))
    }
    
    if (ano_sel %in% c("Todos", "2026")) {
      e <- e |>
        e_line(
          ano_2026,
          name = "2026",
          symbol = "circle",
          symbolSize = 10,
          itemStyle = list(color = cor_2026, borderColor = "#FFFFFF", borderWidth = 2),
          lineStyle = list(width = 4.5, color = cor_2026, shadowColor = "rgba(220, 38, 38, 0.38)", shadowBlur = 12, shadowOffsetY = 6),
          areaStyle = list(color = "rgba(220, 38, 38, 0.08)"),
          endLabel = list(show = TRUE, formatter = "  2026", color = cor_2026, fontWeight = "bold", fontSize = 14)
        ) |>
        e_mark_point(data = list(type = "max", name = "Pico 2026"), symbolSize = 44, itemStyle = list(color = cor_2026))
    }
    
    label_media <- paste0("  Média (", format(media_geral, big.mark = ".", decimal.mark = ","), ")")
    
    e |>
      e_line(
        linha_media,
        name = "Média",
        symbol = "none",
        lineStyle = list(width = 2, type = "dashed", color = cor_media),
        endLabel = list(show = TRUE, formatter = label_media, color = "#B45309", fontWeight = "bold", fontSize = 12)
      ) |>
      e_legend(show = FALSE) |>
      e_tooltip(trigger = "axis", backgroundColor = "rgba(255, 255, 255, 0.96)", borderColor = "#CBD5E1", textStyle = list(color = "#1E293B")) |>
      e_x_axis(name = "Mês", nameLocation = "middle", nameGap = 32, axisLine = list(lineStyle = list(color = "#CBD5E1")), axisLabel = list(color = "#334155", fontSize = 12)) |>
      e_y_axis(name = "Quantidade", splitLine = list(lineStyle = list(type = "dotted", color = "#E2E8F0")), axisLabel = list(color = "#334155", fontSize = 12)) |>
      e_grid(left = "6%", right = "14%", top = "10%", bottom = "12%")
  })
  
  # GRÁFICO 2: Exclusivo dos 3 Artigos (165-A, 165 e 306) em Linhas Limpas
  output$echarts_delitos <- renderEcharts4r({
    req(input$filtro_ano_g2)
    
    ano_sel <- input$filtro_ano_g2
    
    df_plot <- if (ano_sel == "Todos") {
      dados_raw |>
        group_by(mes, mes_num) |>
        summarise(
          recusa_165a  = round(mean(recusa_165a, na.rm = TRUE), 1),
          infracao_165 = round(mean(infracao_165, na.rm = TRUE), 1),
          crime_306    = round(mean(crime_306, na.rm = TRUE), 1),
          .groups = "drop"
        ) |>
        arrange(mes_num)
    } else {
      dados_raw |>
        filter(ano_chr == ano_sel) |>
        arrange(mes_num)
    }
    
    df_plot |>
      e_charts(mes) |>
      e_line(
        recusa_165a,
        name = "Recusa (Art. 165-A)",
        symbol = "circle",
        symbolSize = 9,
        itemStyle = list(color = "#D97706", borderColor = "#FFFFFF", borderWidth = 2),
        lineStyle = list(
          width = 4.5,
          color = "#D97706",
          shadowColor = "rgba(217, 119, 6, 0.35)",
          shadowBlur = 12,
          shadowOffsetY = 5
        ),
        areaStyle = list(color = "rgba(217, 119, 6, 0.08)"),
        endLabel = list(
          show = TRUE,
          formatter = "  Recusa (165-A)",
          color = "#B45309",
          fontWeight = "bold",
          fontSize = 13
        )
      ) |>
      e_mark_point(
        data = list(type = "max", name = "Pico Recusa"),
        symbolSize = 42,
        itemStyle = list(color = "#D97706")
      ) |>
      e_line(
        infracao_165,
        name = "Infração (Art. 165)",
        symbol = "circle",
        symbolSize = 9,
        itemStyle = list(color = "#DC2626", borderColor = "#FFFFFF", borderWidth = 2),
        lineStyle = list(
          width = 4.5,
          color = "#DC2626",
          shadowColor = "rgba(220, 38, 38, 0.35)",
          shadowBlur = 12,
          shadowOffsetY = 5
        ),
        areaStyle = list(color = "rgba(220, 38, 38, 0.08)"),
        endLabel = list(
          show = TRUE,
          formatter = "  Infração (165)",
          color = "#DC2626",
          fontWeight = "bold",
          fontSize = 13
        )
      ) |>
      e_line(
        crime_306,
        name = "Crime (Art. 306)",
        symbol = "circle",
        symbolSize = 9,
        itemStyle = list(color = "#1D4ED8", borderColor = "#FFFFFF", borderWidth = 2),
        lineStyle = list(
          width = 4.5,
          color = "#1D4ED8",
          shadowColor = "rgba(29, 78, 216, 0.35)",
          shadowBlur = 12,
          shadowOffsetY = 5
        ),
        areaStyle = list(color = "rgba(29, 78, 216, 0.08)"),
        endLabel = list(
          show = TRUE,
          formatter = "  Crime (306)",
          color = "#1D4ED8",
          fontWeight = "bold",
          fontSize = 13
        )
      ) |>
      e_legend(show = FALSE) |>
      e_tooltip(
        trigger = "axis",
        backgroundColor = "rgba(255, 255, 255, 0.96)",
        borderColor = "#CBD5E1",
        textStyle = list(color = "#1E293B")
      ) |>
      e_x_axis(
        name = "Mês",
        nameLocation = "middle",
        nameGap = 32,
        axisLine = list(lineStyle = list(color = "#CBD5E1")),
        axisLabel = list(color = "#334155", fontSize = 12)
      ) |>
      e_y_axis(
        name = "Nº de Ocorrências",
        splitLine = list(lineStyle = list(type = "dotted", color = "#E2E8F0")),
        axisLabel = list(color = "#334155", fontSize = 12)
      ) |>
      e_grid(left = "6%", right = "16%", top = "10%", bottom = "12%")
  })
  
  # Tabela Interativa
  output$tabela_dados <- renderReactable({
    df_tab <- dados_raw |>
      mutate(Período = paste0(mes, "/", ano)) |>
      select(
        Período,
        Abordagens = abordagens,
        Testes = testes,
        `Infração (165)` = infracao_165,
        `Recusa (165-A)` = recusa_165a,
        `Crime (306)` = crime_306,
        `Taxa Delito (%)` = taxa_delito_pct,
        `Veíc. Removidos` = veiculos_rem,
        AFT = aft,
        `Camp. Educativa` = educativa
      )
    
    reactable(
      df_tab,
      searchable = TRUE,
      striped = TRUE,
      highlight = TRUE,
      defaultPageSize = 12,
      defaultColDef = colDef(
        align = "right",
        format = colFormat(separators = TRUE, digits = 0),
        na = "—"
      ),
      columns = list(
        Período = colDef(align = "left", style = list(fontWeight = "bold")),
        Abordagens = colDef(style = list(fontWeight = "600", color = "#0F4C81")),
        `Taxa Delito (%)` = colDef(format = colFormat(digits = 2, suffix = "%"))
      )
    )
  })
  
  # Download CSV
  output$baixar_csv <- downloadHandler(
    filename = function() { "lei_seca_detran_pr_tratada.csv" },
    content = function(file) {
      write.csv2(dados_raw, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui, server)