# Carregar as bibliotecas necessárias
library(shiny)
library(DT)
library(dplyr)
library(ggplot2)
library(shinydashboard)
library(ggrepel)
library(scales)# Carregar o pacote lubridate, se necessário
library(lubridate)
library(bslib) # Tema visual moderno (cores, fontes, componentes Bootstrap 5)
library(stringi)
library(writexl)

# ---------------------------------------------------------------------------
# Configuração do projeto
# ---------------------------------------------------------------------------
# Edite estas variáveis para adaptar o painel a outra instituição, cidade(s)
# ou equipe, sem precisar procurar strings espalhadas pelo arquivo.
PROJETO_NOME       <- "Cidadania Financeira [FURB]"
PROJETO_URL        <- "https://bttomio.shinyapps.io/cidadaniafinanceira/"
REPO_URL           <- "https://github.com/bttomio/cidadania-financeira-cesta-basica"  # ajuste para a URL real do seu repositório
INSTITUICAO_NOME   <- "Universidade Regional de Blumenau (FURB)"
INSTITUICAO_URL    <- "https://www.furb.br"
CONTATO_EMAIL      <- "bttomio@furb.br"
LOGO_PATH          <- "logo.jpg"  # deve estar na pasta www/
YOUTUBE_PLAYLIST   <- "https://youtube.com/playlist?list=PLAL8vVk6Z3KDgc7DBFHEa8ddIM5dTgBh-&si=0QSsK_77HA874AxZ"
GLOBOPLAY_URL      <- "https://globoplay.globo.com/v/13715431/"

# Objetivos de Desenvolvimento Sustentável (ODS) mostrados na página inicial:
# arquivo do ícone oficial (em www/) e nome do objetivo.
ODS <- c(
  "ods-2.png"  = "ODS 2: Fome Zero e Agricultura Sustentável",
  "ods-4.png"  = "ODS 4: Educação de Qualidade",
  "ods-17.png" = "ODS 17: Parcerias e Meios de Implementação"
)
ODS_URL            <- "https://brasil.un.org/pt-br/sdgs"
ODS_DIRETRIZES_URL <- "https://www.un.org/sustainabledevelopment/wp-content/uploads/2023/09/E_SDG_Guidelines_Sep20238.pdf"

# Salário mínimo nacional (R$) e jornada mensal (horas), usados na sub-aba
# "Salário Mínimo". Acrescente uma linha a cada reajuste: sem o valor do ano,
# os meses dele ficam fora da sub-aba.
# Jornada: a Emenda Constitucional 141/2026 reduz as 220 horas para 210 em
# 16/12/2026 e para 200 em 16/12/2027. Como a coleta é feita no início do mês,
# cada mudança entra aqui em janeiro (use 200 na linha de 2028).
SALARIO_MINIMO <- tibble::tribble(
  ~Início,       ~Valor, ~Jornada,
  "2023-01-01",  1302,   220,
  "2023-05-01",  1320,   220,
  "2024-01-01",  1412,   220,
  "2025-01-01",  1518,   220,
  "2026-01-01",  1621,   220,
  "2027-01-01",  1743,   210
)
DESCONTO_INSS <- 0.075   # contribuição de quem recebe um salário mínimo

# Nomes dos meses em português, usados para exibição sem depender da
# configuração de locale do sistema operacional (mais portável entre
# Windows/Mac/Linux e entre serviços de hospedagem).
NOMES_MES_PT <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
                  "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")

formatar_mes_ano <- function(data) {
  paste(NOMES_MES_PT[as.integer(format(data, "%m"))], format(data, "%Y"), sep = "/")
}

formatar_mes_ano_extenso <- function(data) {
  paste0(tolower(NOMES_MES_PT[as.integer(format(data, "%m"))]),
         " de ", format(data, "%Y"))
}

NOMES_MES_ABREV <- c("jan", "fev", "mar", "abr", "mai", "jun",
                     "jul", "ago", "set", "out", "nov", "dez")

rotulo_mes_ano <- function(x) {
  paste0(NOMES_MES_ABREV[as.integer(format(x, "%m"))], "/", format(x, "%Y"))
}
formato_pct <- function(v) {
  paste0(scales::number(v, decimal.mark = ",", accuracy = 0.01), "%")
}

formato_reais <- function(v) {
  paste0("R$ ", scales::number(v, decimal.mark = ",", accuracy = 0.01))
}

# Horas decimais como "110h33"
formato_horas <- function(h) {
  minutos <- round(h * 60)
  ifelse(is.na(h), NA_character_, sprintf("%.0fh%02.0f", minutos %/% 60, minutos %% 60))
}

# Gráficos
grafico_serie <- function(dados, coluna, formato, titulo, y_lab,
                          x_lab = "Período", linha_zero = FALSE,
                          y_labels = waiver(), cor_sem_variacao = NA_character_) {
  dados <- dados %>%
    arrange(Período) %>%
    mutate(valor   = .data[[coluna]],
           cor     = coalesce(ifelse(`Variação (%)` >= 0, COR_NEGATIVA, COR_POSITIVA),
                              cor_sem_variacao),
           cor_seg = dplyr::lead(cor),
           rotulo  = formato(valor),
           xend    = dplyr::lead(Período),
           yend    = dplyr::lead(valor))
  
  g <- ggplot(dados, aes(x = Período, y = valor)) +
    geom_segment(aes(xend = xend, yend = yend, color = cor_seg),
                 linewidth = 0.9, na.rm = TRUE) +
    geom_point(aes(color = cor), size = 2) +
    geom_text_repel(aes(label = rotulo, color = cor),
                    size = 4, max.overlaps = 20, show.legend = FALSE) +
    labs(title = titulo, x = x_lab, y = y_lab) +
    scale_y_continuous(labels = y_labels) +
    scale_x_date(labels = rotulo_mes_ano, breaks = scales::date_breaks("1 month")) +
    scale_color_identity() +
    theme_bw() +
    theme(axis.text.x  = element_text(angle = 45, hjust = 1, size = 12),
          axis.text.y  = element_text(size = 12),
          axis.title   = element_text(size = 12),
          plot.title   = element_text(size = 12, face = "bold"),
          legend.position = "none",
          panel.border = element_rect(color = COR_PRIMARIA, linewidth = 0.6))
  
  if (linha_zero) {
    g <- g + geom_hline(yintercept = 0, color = "#9CA3AF",
                        linetype = "dashed", linewidth = 0.7)
  }
  g
}
# ---------------------------------------------------------------------------
# Paleta e tipografia da identidade visual "Cidadania Financeira"
# ---------------------------------------------------------------------------
COR_PRIMARIA   <- "#1B3A4B"  # azul-petróleo profundo (navbar, títulos)
COR_SECUNDARIA <- "#2D6E7E"  # teal (links, linhas de gráfico, hover)
COR_DESTAQUE   <- "#E8A23D"  # âmbar/dourado (CTAs, destaques)
COR_POSITIVA   <- "#3B7A57"  # verde (queda de preço / variação favorável)
COR_NEGATIVA   <- "#C1502E"  # terracota (alta de preço / variação desfavorável)
COR_FUNDO      <- "#F7F5F0"  # fundo neutro levemente quente

# Tema Bootstrap 5 customizado
meu_tema <- bs_theme(
  version = 5,
  bg = COR_FUNDO,
  fg = "#1A1A1A",
  primary = COR_PRIMARIA,
  secondary = COR_SECUNDARIA,
  success = COR_POSITIVA,
  danger = COR_NEGATIVA,
  warning = COR_DESTAQUE,
  base_font = font_google("Inter"),
  heading_font = font_google("Source Serif 4"),
  code_font = font_google("IBM Plex Mono"),
  "navbar-bg" = COR_PRIMARIA,
  "border-radius" = "0.6rem",
  link_color = COR_SECUNDARIA,          # links em teal
  "link-hover-color" = COR_PRIMARIA,    # hover em azul-petróleo
)

# Configurar o locale para português do Brasil, se disponível no sistema.
# Isso afeta apenas nomes de dia/mês vindos de format()/strftime() nativos;
# as datas do painel usam formatar_mes_ano() acima, que não depende disso.
# Tenta variações comuns entre Linux, macOS e Windows, sem interromper o
# app caso nenhuma esteja instalada (comum em servidores de hospedagem).
locale_ok <- FALSE
for (loc in c("pt_BR.UTF-8", "pt_BR", "Portuguese_Brazil.1252", "Portuguese_Brazil")) {
  resultado <- suppressWarnings(tryCatch(Sys.setlocale("LC_TIME", loc), error = function(e) ""))
  if (nzchar(resultado)) {
    locale_ok <- TRUE
    break
  }
}
if (!locale_ok) {
  message("Locale pt_BR não encontrado no sistema — usando nomes de mês em português definidos manualmente (NOMES_MES_PT).")
}

# Carregar os dados
CT       <- readRDS("CT.rds")
VAR_PROD <- readRDS("VAR_PROD.rds")
PRECOS   <- readRDS("PRECOS.rds")

# Converter a coluna 'Período' para o formato Date
CT$Período       <- as.Date(CT$Período)
VAR_PROD$Período <- as.Date(VAR_PROD$Período)
PRECOS$Período   <- as.Date(PRECOS$Período)

# Garantir que a coluna 'Mês' seja tratada como um fator ordenado cronologicamente
CT$Mês       <- factor(CT$Mês,       levels = NOMES_MES_PT, ordered = TRUE)
VAR_PROD$Mês <- factor(VAR_PROD$Mês, levels = NOMES_MES_PT, ordered = TRUE)

# Cesta em relação ao salário mínimo: horas de trabalho para comprá-la e parte
# do salário líquido que ela consome (cálculo do DIEESE)
SALARIO_MINIMO$Início <- as.Date(SALARIO_MINIMO$Início)
CESTA_SM <- CT %>%
  mutate(linha = findInterval(Período, SALARIO_MINIMO$Início),
         linha = ifelse(Ano > format(max(SALARIO_MINIMO$Início), "%Y"), NA, linha),
         `Salário mínimo`         = SALARIO_MINIMO$Valor[linha],
         `Horas de trabalho`      = Cesta * SALARIO_MINIMO$Jornada[linha] / `Salário mínimo`,
         `% do salário líquido`   = 100 * Cesta / (`Salário mínimo` * (1 - DESCONTO_INSS))) %>%
  arrange(Cidade, Período) %>%
  group_by(Cidade) %>%
  mutate(`Variação (%)` = 100 * (`Horas de trabalho` / lag(`Horas de trabalho`) - 1)) %>%
  ungroup() %>%
  select(Cidade, Ano, Mês, Cesta, `Salário mínimo`, `Horas de trabalho`,
         `% do salário líquido`, `Variação (%)`, Período)

# Tabela de referência: embalagem, unidade e quantidade padrão de cada produto
TABELA_REFERENCIA <- tibble::tribble(
  ~Produto,           ~Embalagem, ~Unidade, ~Quantidade,
  "Arroz tipo 1",     "Pacote",   "Kg",     1.000,
  "Açúcar Refinado",  "Pacote",   "Kg",     1.000,
  "Café em pó",       "Pacote",   "Kg",     0.500,
  "Farinha de Trigo", "Pacote",   "Kg",     1.000,
  "Feijão Preto",     "Pacote",   "Kg",     1.000,
  "Manteiga",         "Pote",     "Kg",     0.500,
  "Óleo de Soja",     "Garrafa",  "L",      0.900,
  "Carne",            "Granel",   "Kg",     1.000,
  "Pão Francês",      "Granel",   "Kg",     1.000,
  "Batata",           "Granel",   "Kg",     1.000,
  "Tomate",           "Granel",   "Kg",     1.000,
  "Leite",            "Caixa",    "L",      1.000,
  "Banana",           "Granel",   "Kg",     1.000
)

# Vetor com os nomes dos estudantes colaboradores(as)
# Basta adicionar novos nomes aqui — a lista é ordenada automaticamente
ESTUDANTES_COLABORADORES <- c(
  "Adriane Cristini Migliorini",
  "Bruna Laís Knopf",
  "Carlos Teixeira Junior",
  "Dyan Paolo de Souza",
  "Enzo Duarte Crozeta",
  "Enzo Morales Poli",
  "Ernesto Celva Neto",
  "Fernando José Tavares Poletti",
  "Gabriela Cristina Froehlich",
  "Kailane Karolina Duarte",
  "Kamilly Roberta Viola",
  "Lara Helen Theiss",
  "Luan Gabriel Constantino Stein",
  "Luana Gnewuch",
  "Maria Eduarda Thomaz",
  "Maria Eduarda Viana Gonçalves"
)

# Novo formulário de envio de dados pela página diretamente
ENVIO_DISPONIVEL <- tryCatch({
  source("envio_dados.R", encoding = "UTF-8", local = TRUE)
  TRUE
}, error = function(e) {
  message("Falha ao carregar envio_dados.R: ", conditionMessage(e))
  FALSE
})

# Link que abre uma aba do menu (pelo título do tabPanel).
link_aba <- function(titulo) {
  tags$a(titulo, href = "#",
         onclick = sprintf("$('.navbar a[data-value=\"%s\"]').first().click(); return false;", titulo))
}

# Definir a interface do usuário
ui <- navbarPage(
  title = div(
    tags$a(
      href = PROJETO_URL,
      PROJETO_NOME,
      style = "text-decoration: none; color: inherit; font-family: 'Source Serif 4', serif; font-weight: 600; letter-spacing: 0.2px;"
    )
  ),
  theme = meu_tema,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),  # Link the CSS file
    tags$style(HTML(paste0("
      /* ---------- Tipografia ---------- */
      h1, h2, h3, h4, h5, .inicio-title {
        font-family: 'Source Serif 4', serif;
      }
      body, p, label, .selectize-input, table {
        font-family: 'Inter', sans-serif;
      }
      .valor-mono {
        font-family: 'IBM Plex Mono', monospace;
        font-weight: 600;
      }

      /* ---------- Navbar ---------- */
      .navbar {
        background-color: ", COR_PRIMARIA, " !important;
        box-shadow: 0 2px 8px rgba(0,0,0,0.12);
      }
      .navbar .navbar-brand,
      .navbar .nav-link {
        color: #F2F2F0 !important;
        font-weight: 500;
      }
      .navbar .nav-link:hover {
        color: ", COR_DESTAQUE, " !important;
      }
      .navbar .nav-link.active,
      .navbar .nav-link.active:hover {
        color: #FFFFFF !important;
        background-color: transparent !important;
        border-bottom: 3px solid ", COR_DESTAQUE, ";
      }
      
      /* ---------- Alinhamento do título no navbar ---------- */
      .navbar .container-fluid {
        display: flex;
        align-items: center;
      }
      .navbar-brand {
        display: flex;
        align-items: center;
        padding-top: 0 !important;
        padding-bottom: 0 !important;
      }
      .navbar-nav {
        align-items: center;
      }


      /* ---------- Cards (substituindo o visual padrão do shinydashboard) ---------- */
      .box {
        border-radius: 10px !important;
        border-top: none !important;
        box-shadow: 0 2px 10px rgba(27,58,75,0.08) !important;
        overflow: hidden;
      }
      .box-header {
        background-color: #FFFFFF !important;
      }
      .box-title {
        font-family: 'Source Serif 4', serif;
        font-weight: 600;
        color: ", COR_PRIMARIA, " !important;
      }
      .box.box-solid.box-primary > .box-header {
        background-color: ", COR_PRIMARIA, " !important;
        color: #FFFFFF !important;
      }
      .box.box-solid.box-primary > .box-header .box-title { color: #FFFFFF !important; }
      .box.box-solid.box-success > .box-header {
        background-color: ", COR_SECUNDARIA, " !important;
        color: #FFFFFF !important;
      }
      .box.box-solid.box-success > .box-header .box-title { color: #FFFFFF !important; }

      /* ---------- Sidebar de filtros ---------- */
      .well, .sidebar-panel, .form-group {
        background-color: #FFFFFF;
      }
      .well {
        border-radius: 10px;
        border: 1px solid #E5E1D8;
        box-shadow: 0 1px 4px rgba(0,0,0,0.04);
      }

      /* ---------- Abas internas (tabsetPanel) ---------- */
      .nav-tabs .nav-link.active {
        color: ", COR_PRIMARIA, " !important;
        font-weight: 600;
        border-bottom: 3px solid ", COR_DESTAQUE, " !important;
      }

      /* ---------- Cartão de destaque (etiqueta de preço) ---------- */
      .destaque-cesta {
        display: flex;
        flex-direction: column;
        width: 160px;
        border: 1.5px solid ", COR_PRIMARIA, ";
        border-radius: 12px;
        overflow: hidden;
        box-shadow: 0 4px 14px rgba(27,58,75,0.10);
        text-align: center;
        margin-bottom: 10px;
      }
      .destaque-cesta .topo-cidade {
        background-color: ", COR_DESTAQUE, ";
        color: #000000;
        font-size: 14px;
        font-weight: 700;
        padding: 10px 12px;
      }
      .destaque-cesta .base-variacao {
        color: #000000;
        padding: 14px 12px;
      }
      .destaque-cesta .base-variacao.fundo-alta  { background-color: ", COR_NEGATIVA, "; }
      .destaque-cesta .base-variacao.fundo-queda { background-color: ", COR_POSITIVA, "; }
      .destaque-cesta .valor {
        font-family: 'IBM Plex Mono', monospace;
        font-size: 16px;
        font-weight: 700;
        color: #000000;
      }
      .destaque-cesta .variacao {
        font-family: 'IBM Plex Mono', monospace;
        font-size: 14px;
        font-weight: 600;
        color: #000000;
        display: block;
        margin-top: 4px;
      }
      /* ---------- Cartões de download (aba Dados) ---------- */
      .card-download {
        display: inline-block;
        background-color: #FFFFFF;
        border: 1.5px solid ", COR_PRIMARIA, ";
        border-radius: 12px;
        padding: 18px 28px;
        box-shadow: 0 4px 14px rgba(27,58,75,0.10);
        text-align: center;
        margin-bottom: 10px;
      }
      .card-download .rotulo {
        font-size: 13px;
        text-transform: uppercase;
        letter-spacing: 1px;
        color: #6b7280;
        margin-bottom: 4px;
      }
      /* ---------- Elementos diversos ---------- */
      .media-link {
        font-size: 18px;
        color: ", COR_SECUNDARIA, ";
        text-decoration: none;
        font-weight: 500;
      }
      .media-link:hover {
        text-decoration: underline;
        color: ", COR_PRIMARIA, ";
      }
      /* ---------- Páginas Início, Mídia e Equipe ---------- */
      .inicio-container {
        text-align: center;
        padding: 40px 20px;
      }
      .inicio-logo {
        max-width: 200px;
        margin-top: 20px;
      }
      .logos-inicio {
        display: flex;
        flex-wrap: wrap;
        justify-content: center;
        align-items: center;
        gap: 24px;
        margin-top: 20px;
      }
      .logos-inicio .inicio-logo {
        margin-top: 0;
      }
      .logos-ods {
        display: flex;
        gap: 10px;
        padding-left: 24px;
        border-left: 1px solid #000000;
      }
      .logos-ods img {
        width: 90px;
        height: 90px;
      }
      .nota-ods {
        margin-top: 12px;
        font-size: 12px;
        color: #6b7280;
      }
      @media (max-width: 575px) {
        .logos-ods {
          padding-left: 0;
          border-left: none;
        }
      }
      .inicio-title {
        font-size: 32px;
        font-weight: bold;
        margin-bottom: 10px;
        color: #2c3e50;
      }
      .inicio-text {
        font-size: 18px;
        margin-bottom: 20px;
        color: #34495e;
      }
      .info-box {
        display: inline-block;
        background-color: #f5f5f5;
        border-left: 5px solid ", COR_SECUNDARIA, ";
        padding: 15px 20px;
        font-size: 16px;
        color: #2c3e50;
        border-radius: 8px;
      }
      /* ---------- Fundo branco (Início e Equipe) ---------- */
      .fundo-branco {
        background-color: #FFFFFF !important;
        min-height: calc(100vh - 50px);
        padding: 20px 0;
      }
    ")))
  ),
  
  # Página inicial (Capa)
  tabPanel("Início",
           div(class = "fundo-branco",
               fluidPage(
                 div(class = "inicio-container",
                     div(class = "inicio-title", "Bem-vindo(a)! Agradecemos muito sua visita!"),
                     br(),
                     br(),
                     div(class = "inicio-text",
                         HTML(paste0(
                           "Esta plataforma divulga os dados coletados pelo projeto de extensão <strong>",
                           PROJETO_NOME, "</strong> da <a href='", INSTITUICAO_URL, "' target='_blank'>",
                           INSTITUICAO_NOME, "</a>."
                         ))
                     ),
                     div(class = "inicio-text",
                         "Escolha uma das opções no menu acima para visualizar os dados da cesta básica e dos produtos analisados. ",
                         HTML(paste0(
                           "Você também pode contribuir com o projeto enviando preços coletados no seu mercado em ",
                           as.character(link_aba("Enviar Dados")),
                           ", ver as reportagens sobre o projeto na mídia em ",
                           as.character(link_aba("Mídia")),
                           " e conhecer a equipe em ",
                           as.character(link_aba("Equipe")),
                           "."
                         ))
                     ),
                     uiOutput("texto_destaque_ui"),
                     uiOutput("destaque_cesta_ui"),
                     br(),
                     uiOutput("ultima_atualizacao_ui"),
                     br(),
                     div(class = "inicio-text",
                         "O projeto contribui para os ",
                         tags$a(href = ODS_URL, target = "_blank",
                                "Objetivos de Desenvolvimento Sustentável (ODS)"),
                         " 2, 4 e 17 da ONU."
                     ),
                     div(class = "logos-inicio",
                         img(src = LOGO_PATH, class = "inicio-logo", alt = INSTITUICAO_NOME),
                         div(class = "logos-ods",
                             lapply(names(ODS), function(arquivo) {
                               img(src = arquivo, alt = ODS[[arquivo]], title = ODS[[arquivo]])
                             }))
                     ),
                     div(class = "nota-ods",
                         "Ícones dos ODS usados conforme as ",
                         tags$a(href = ODS_DIRETRIZES_URL, target = "_blank", "diretrizes da ONU", .noWS = "after"),
                         ". O uso não implica endosso da ONU ao projeto."
                     )
                 )
               )
           )
  ),
  
  # Página "Cesta Básica" - agora com sub-abas: Cesta Básica, Produtos da Cesta, Preços da Cesta, Salário Mínimo e Metodologia da Cesta
  tabPanel("Cesta Básica",
           fluidPage(
             tabsetPanel(
               id = "cesta_subtabs",
               
               # Sub-aba: Cesta Básica (variação mensal)
               tabPanel("Cesta Básica",
                        fluidPage(
                          tags$div(style = "font-size: 20px; font-weight: bold; color: #1a1a1a; margin: 20px 0;", 
                                   "Para visualizar um gráfico, selecione: Cidade."),
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("cidade", "Selecione a Cidade", choices = c("Todos", sort(unique(CT$Cidade))), selected = "Todos"),
                              selectInput("mes", "Selecione o Mês", choices = c("Todos", NOMES_MES_PT), selected = "Todos"),
                              selectInput("ano", "Selecione o Ano", choices = c("Todos", unique(CT$Ano)), selected = "Todos")
                            ),
                            mainPanel(
                              box(
                                title = "Tabela de Dados",
                                status = "primary",
                                solidHeader = TRUE,
                                width = 12,
                                DTOutput("tabela_cesta")
                              ),
                              br(),
                              conditionalPanel(
                                condition = "input.cidade != 'Todos'",
                                box(
                                  title = "Gráfico de Variação da Cesta Básica",
                                  status = "success",
                                  solidHeader = TRUE,
                                  width = 12,
                                  plotOutput("grafico_cesta")
                                )
                              )                            )
                          )
                        )
               ),
               
               # Sub-aba: Produtos da Cesta
               tabPanel("Produtos da Cesta",
                        fluidPage(
                          tags$div(style = "font-size: 20px; font-weight: bold; color: #1a1a1a; margin: 20px 0;", 
                                   "Para visualizar um gráfico, selecione: Produto e Cidade."),
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("produto", "Selecione o Produto", choices = c("Todos", unique(VAR_PROD$Produto)), selected = "Todos"),
                              selectInput("cidade_produto", "Selecione a Cidade", choices = c("Todos", sort(unique(VAR_PROD$Cidade))), selected = "Todos"),
                              selectInput("mes_produto", "Selecione o Mês", choices = c("Todos", NOMES_MES_PT), selected = "Todos"),
                              selectInput("ano_produto", "Selecione o Ano", choices = c("Todos", unique(VAR_PROD$Ano)), selected = "Todos")
                            ),
                            mainPanel(
                              box(
                                title = "Tabela de Dados dos Produtos da Cesta",
                                status = "primary",
                                solidHeader = TRUE,
                                width = 12,
                                DTOutput("tabela_produtos")
                              ),
                              br(),
                              conditionalPanel(
                                condition = "input.produto != 'Todos' && input.cidade_produto != 'Todos'",
                                box(
                                  title = "Gráfico de Variação dos Produtos",
                                  status = "success",
                                  solidHeader = TRUE,
                                  width = 12,
                                  plotOutput("grafico_produtos")
                                )
                              )
                            )
                          )
                        )
               ),
               
               # Sub-aba: Preços da Cesta
               tabPanel("Preços da Cesta",
                        fluidPage(
                          tags$div(style = "font-size: 20px; font-weight: bold; color: #1a1a1a; margin: 20px 0;",
                                   "Para visualizar um gráfico, selecione: Produto e Cidade."),
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("preco_produto", "Selecione o Produto",
                                          choices = c("Todos", unique(PRECOS$Produto)), selected = "Todos"),
                              selectInput("preco_cidade", "Selecione a Cidade", choices = c("Todos", sort(unique(PRECOS$Cidade))), selected = "Todos"),
                              selectInput("preco_mes", "Selecione o Mês",
                                          choices = c("Todos", NOMES_MES_PT), selected = "Todos"),
                              selectInput("preco_ano", "Selecione o Ano",
                                          choices = c("Todos", unique(PRECOS$Ano)), selected = "Todos")
                            ),
                            mainPanel(
                              box(
                                title = "Tabela de Preços dos Produtos da Cesta",
                                status = "primary",
                                solidHeader = TRUE,
                                width = 12,
                                DTOutput("tabela_precos")
                              ),
                              br(),
                              conditionalPanel(
                                condition = "input.preco_produto != 'Todos' && input.preco_cidade != 'Todos'",
                                box(
                                  title = "Gráfico de Preço Médio e Variação Mensal",
                                  status = "success",
                                  solidHeader = TRUE,
                                  width = 12,
                                  plotOutput("grafico_precos")
                                )
                              )
                            )
                          )
                        )
               ),
               
               # Sub-aba: Salário Mínimo (horas de trabalho para comprar a cesta)
               tabPanel("Salário Mínimo",
                        fluidPage(
                          tags$div(style = "font-size: 20px; font-weight: bold; color: #1a1a1a; margin: 20px 0;",
                                   "Para visualizar um gráfico, selecione: Cidade."),
                          p("Quanto tempo quem recebe o salário mínimo nacional precisa trabalhar para comprar a cesta básica de uma pessoa. O cálculo é o do ",
                            tags$a(href = "https://www.dieese.org.br/metodologia/metodologiaCestaBasica2016.pdf",
                                   target = "_blank",
                                   rel = "noopener noreferrer",
                                   "DIEESE", .noWS = "after"),
                            paste0(": valor da cesta × jornada mensal ÷ salário mínimo. O salário líquido desconta ",
                                   scales::number(100 * DESCONTO_INSS, accuracy = 0.1, decimal.mark = ","),
                                   "% de contribuição ao INSS.")),
                          p("A jornada é de 220 horas por mês até dezembro de 2026 e de 210 horas a partir de janeiro de 2027, com a redução para 42 horas semanais (Emenda Constitucional 141/2026)."),
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("cidade_sm", "Selecione a Cidade", choices = c("Todos", sort(unique(CESTA_SM$Cidade))), selected = "Todos"),
                              selectInput("mes_sm", "Selecione o Mês", choices = c("Todos", NOMES_MES_PT), selected = "Todos"),
                              selectInput("ano_sm", "Selecione o Ano", choices = c("Todos", sort(unique(CESTA_SM$Ano))), selected = "Todos")
                            ),
                            mainPanel(
                              box(
                                title = "Tabela da Cesta em Relação ao Salário Mínimo",
                                status = "primary",
                                solidHeader = TRUE,
                                width = 12,
                                DTOutput("tabela_sm")
                              ),
                              br(),
                              conditionalPanel(
                                condition = "input.cidade_sm != 'Todos'",
                                box(
                                  title = "Gráfico de Horas de Trabalho para Comprar a Cesta",
                                  status = "success",
                                  solidHeader = TRUE,
                                  width = 12,
                                  plotOutput("grafico_sm")
                                )
                              )
                            )
                          )
                        )
               ),
               
               # Sub-aba: Metodologia da Cesta
               tabPanel("Metodologia da Cesta",
                        fluidPage(
                          br(),
                          p("A cesta é baseada na ",
                            tags$a(href = "https://www.dieese.org.br/cesta/",
                                   target = "_blank",
                                   rel = "noopener noreferrer",
                                   "Cesta Básica de Alimentos do DIEESE"),
                            " (Departamento Intersindical de Estatística e Estudos Socioeconômicos), pesquisada mensalmente em várias capitais brasileiras. É uma cesta de alimentos composta por 13 produtos alimentícios em quantidades suficientes para garantir, durante um mês, o sustento e bem-estar de uma pessoa adulta."),
                          h4("Composição da Cesta Básica - Região 3, que inclui Santa Catarina"),
                          tableOutput("regiao3_table"),
                          p("A banana é pesquisada por quilo e convertida em unidades com os fatores do DIEESE: 1,2 kg por dúzia para a prata (branca) e 1,8 kg por dúzia para a caturra (nanica).")
                        )
               ),
               # Sub-aba: Dados
               tabPanel("Dados",
                        fluidPage(
                          br(),
                          tags$div(style = "font-size: 20px; font-weight: bold; color: #1a1a1a; margin: 20px 0;",
                                   paste0("Baixe as bases de dados completas do projeto ", PROJETO_NOME, ".")),
                          
                          fluidRow(
                            column(4,
                                   div(class = "card-download",
                                       div(class = "rotulo", "Cesta Básica"),
                                       br(),
                                       p("Valor mensal da cesta básica por cidade."),
                                       br(),
                                       downloadButton("download_CT_xlsx", ".xlsx"),
                                       br(), br(),
                                       downloadButton("download_CT_rds",  ".rds")
                                   )
                            ),
                            column(4,
                                   div(class = "card-download",
                                       div(class = "rotulo", "Variação de Produtos"),
                                       br(),
                                       p("Variação percentual mensal por produto e cidade."),
                                       br(),
                                       downloadButton("download_VAR_xlsx", ".xlsx"),
                                       br(), br(),
                                       downloadButton("download_VAR_rds",  ".rds")
                                   )
                            ),
                            column(4,
                                   div(class = "card-download",
                                       div(class = "rotulo", "Preços"),
                                       br(),
                                       p("Preço médio mensal por produto e cidade."),
                                       br(),
                                       downloadButton("download_PRECOS_xlsx", ".xlsx"),
                                       br(), br(),
                                       downloadButton("download_PRECOS_rds",  ".rds")
                                   )
                            )
                          )
                        )
               )
             )
           )
  ),
  
  # Aba de envio de dados
  if (ENVIO_DISPONIVEL) aba_envio,
  
  # Página de "Mídia"
  tabPanel(
    "Mídia",
    div(class = "fundo-branco",
        fluidPage(
          div(class = "inicio-container",
              div(class = "inicio-text",
                  paste0("Confira divulgações do projeto ", PROJETO_NOME, ":")),
              br(),
              div(class = "inicio-text",
                  tags$a(
                    href = YOUTUBE_PLAYLIST,
                    target = "_blank",
                    class = "media-link",
                    "Colunas no Boletim de Economia da FURB FM (107,1)"
                  )
              ),
              div(class = "inicio-text",
                  tags$a(
                    href = GLOBOPLAY_URL,
                    target = "_blank",
                    class = "media-link",
                    "Participação ao vivo no Jornal do Almoço (Blumenau) - NSC TV [GloboPlay]"
                  )
              ),
              br(),
              img(src = LOGO_PATH, class = "inicio-logo")
          )
        )
    )
  ),
  # Página de "Equipe"
  tabPanel(
    "Equipe",
    div(class = "fundo-branco",
        fluidPage(
          div(class = "inicio-container",
              div(class = "inicio-text",
                  HTML("<strong>Prof. Dr. Bruno Thiago Tomio</strong><br>Coordenador/Criador do projeto<br>")),
              
              br(),
              
              div(class = "inicio-text",
                  HTML(paste0(
                    "<strong>Estudantes Colaboradores(as)</strong><br>",
                    paste(
                      stri_sort(ESTUDANTES_COLABORADORES, locale = "pt_BR"),
                      collapse = "<br>"
                    )
                  ))
              ),
              
              br(),
              
              div(class = "inicio-text",
                  "Entre em contato conosco: ",
                  tags$a(href = paste0("mailto:", CONTATO_EMAIL,
                                       "?subject=Contato&body=Olá! Tudo bem? Por gentileza, escreva sua mensagem aqui..."),
                         CONTATO_EMAIL)),
              div(class = "inicio-text",
                  "Estamos sempre à disposição!"),
              br(),
              div(class = "inicio-text",
                  "Este é um projeto de código aberto — o código-fonte está disponível no ",
                  tags$a(href = REPO_URL, target = "_blank",
                         icon("github"), " GitHub")),
              br(),
              div(class = "inicio-text",
                  tags$a(href = INSTITUICAO_URL, target = "_blank",
                         img(src = LOGO_PATH, class = "inicio-logo"))
              )
          )
        )
    )
  )
)

# Definir a lógica do servidor
server <- function(input, output, session) {
  
  # Aba "Enviar Dados" (formulário de envio)
  if (ENVIO_DISPONIVEL) servidor_envio(input, output, session)
  
  # Cesta Básica
  output$download_CT_xlsx <- downloadHandler(
    filename = function() paste0("cesta_basica_", Sys.Date(), ".xlsx"),
    content  = function(file) write_xlsx(CT, file)
  )
  output$download_CT_rds <- downloadHandler(
    filename = function() paste0("cesta_basica_", Sys.Date(), ".rds"),
    content  = function(file) saveRDS(CT, file)
  )
  
  # Variação de Produtos
  output$download_VAR_xlsx <- downloadHandler(
    filename = function() paste0("variacao_produtos_", Sys.Date(), ".xlsx"),
    content  = function(file) write_xlsx(VAR_PROD, file)
  )
  output$download_VAR_rds <- downloadHandler(
    filename = function() paste0("variacao_produtos_", Sys.Date(), ".rds"),
    content  = function(file) saveRDS(VAR_PROD, file)
  )
  
  # Preços
  output$download_PRECOS_xlsx <- downloadHandler(
    filename = function() paste0("precos_", Sys.Date(), ".xlsx"),
    content  = function(file) write_xlsx(PRECOS, file)
  )
  output$download_PRECOS_rds <- downloadHandler(
    filename = function() paste0("precos_", Sys.Date(), ".rds"),
    content  = function(file) saveRDS(PRECOS, file)
  )
  
  # Tabela com os itens da cesta
  output$regiao3_table <- renderTable({
    data.frame(
      Produto = c("Açúcar", "Arroz", "Batata", "Café em pó", "Carne bovina", "Farinha", "Feijão", "Fruta (banana)", "Leite", "Manteiga", "Óleo de soja", "Pão francês", "Tomate"),
      Quantidade = c("3,0 kg", "3,0 kg", "6,0 kg", "600 g", "6,6 kg", "1,5 kg", "4,5 kg", "90 unidades", "7,5 l", "750 g", "900 ml", "6,0 kg", "9,0 kg")
    )
  })
  
  # Filtrar o último valor da cesta básica
  ultimo_valor_cesta <- reactive({
    if (nrow(CT) == 0) return(NULL)
    
    ultimo_periodo <- max(CT$Período, na.rm = TRUE)
    
    dados <- CT %>%
      filter(Período == ultimo_periodo,
             !is.na(Cesta),
             !is.na(`Variação (%)`)) |> 
      arrange(desc(Cesta))
    
    if (nrow(dados) == 0) NULL else dados
  })
  
  # Texto dinâmico para o destaque na página inicial com o valor mais recente da cesta básica
  
  output$texto_destaque_ui <- renderUI({
    dados <- ultimo_valor_cesta()
    if (is.null(dados)) return(NULL)
    
    periodo_atual    <- dados$Período[1]
    periodo_anterior <- lubridate::floor_date(periodo_atual, "month") %m-% months(1)
    
    div(class = "inicio-text",
        HTML(paste0(
          "Para <strong>", formatar_mes_ano_extenso(periodo_atual), "</strong>",
          ", estes são os valores e as variações em relação a ",
          formatar_mes_ano_extenso(periodo_anterior),
          " para cada cidade:"
        )))
  })
  
  # Cartão de destaque na página inicial com o valor mais recente da cesta básica
  output$destaque_cesta_ui <- renderUI({
    dados <- ultimo_valor_cesta()
    if (is.null(dados)) return(NULL)
    
    cards <- lapply(seq_len(nrow(dados)), function(i) {
      linha <- dados[i, ]
      variacao <- linha$`Variação (%)`
      classe_fundo <- if (variacao >= 0) "fundo-alta" else "fundo-queda"
      sinal <- if (variacao >= 0) "+" else ""
      
      div(class = "destaque-cesta",
          div(class = "topo-cidade", linha$Cidade),
          div(class = paste("base-variacao", classe_fundo),
              div(class = "valor",
                  paste0("R$ ", scales::number(linha$Cesta, decimal.mark = ",", big.mark = ".", accuracy = 0.01))),
              span(class = "variacao",
                   paste0(sinal, scales::number(variacao, decimal.mark = ",", accuracy = 0.01), "%"))
          )
      )
    })
    
    div(style = "display: flex; flex-wrap: wrap; gap: 16px; justify-content: center;",
        cards)
  })
  
  # Data da última coleta disponível na base (calculada a partir dos
  # dados, em vez de um texto fixo que precisaria ser atualizado à mão)
  output$ultima_atualizacao_ui <- renderUI({
    if (nrow(CT) == 0 || all(is.na(CT$Período))) return(NULL)
    ultima_data <- max(CT$Período, na.rm = TRUE)
    div(class = "info-box", paste("Última atualização:", formatar_mes_ano(ultima_data)))
  })
  
  
  # Filtrar dados da Cesta Básica com base nas seleções do usuário
  dados_filtrados <- reactive({
    CT %>%
      filter(
        (input$cidade == "Todos" | Cidade == input$cidade),
        (input$mes == "Todos" | Mês == input$mes),
        (input$ano == "Todos" | Ano == input$ano)
      )
  })
  
  # Filtrar dados dos Produtos com base nas seleções do usuário
  dados_produtos_filtrados <- reactive({
    VAR_PROD %>%
      filter(
        (input$produto == "Todos" | Produto == input$produto),
        (input$cidade_produto == "Todos" | Cidade == input$cidade_produto),
        (input$mes_produto == "Todos" | Mês == input$mes_produto),
        (input$ano_produto == "Todos" | Ano == input$ano_produto)
      )
  })
  
  # Filtrar dados de Preços com base nas seleções do usuário
  dados_precos_filtrados <- reactive({
    PRECOS %>%
      filter(
        (input$preco_produto == "Todos" | Produto == input$preco_produto),
        (input$preco_cidade  == "Todos" | Cidade  == input$preco_cidade),
        (input$preco_mes     == "Todos" | Mês     == input$preco_mes),
        (input$preco_ano     == "Todos" | Ano     == input$preco_ano)
      )
  })
  
  # Renderizar a tabela de Cesta Básica
  output$tabela_cesta <- renderDT({
    datatable(
      dados_filtrados(),
      options = list(
        scrollY = "300px",
        scrollCollapse = TRUE,
        paging = FALSE,
        order = list(list(0, 'asc')),
        columnDefs = list(
          list(targets = which(names(dados_filtrados()) == "Período"), visible = FALSE)
        )
      )
    ) %>%
      formatStyle(
        'Variação (%)',
        color = styleInterval(0, c(COR_POSITIVA, COR_NEGATIVA))
      ) %>%
      formatRound(
        c("Cesta", "Variação (%)"),
        digits = 2,
        mark = ".",
        dec.mark = ","
      )
  })
  
  # Filtrar a cesta em relação ao salário mínimo com base nas seleções do usuário
  dados_sm_filtrados <- reactive({
    CESTA_SM %>%
      filter(
        (input$cidade_sm == "Todos" | Cidade == input$cidade_sm),
        (input$mes_sm == "Todos" | Mês == input$mes_sm),
        (input$ano_sm == "Todos" | Ano == input$ano_sm)
      )
  })
  
  # Renderizar a tabela da cesta em relação ao salário mínimo
  output$tabela_sm <- renderDT({
    df <- dados_sm_filtrados() %>%
      filter(!is.na(`Horas de trabalho`)) %>%
      select(-`Variação (%)`, -Período)
    datatable(
      df,
      options = list(
        scrollX = TRUE,   # no celular, permite deslizar até as últimas colunas
        scrollY = "300px",
        scrollCollapse = TRUE,
        paging = FALSE,
        order = list(list(0, 'asc')),
        # Mostra as horas como "110h33", mas ordena pelo número
        columnDefs = list(list(
          targets = which(names(df) == "Horas de trabalho"),
          render = JS("function(h, tipo) {
            if (tipo !== 'display' || h === null) return h;
            var min = Math.round(h * 60);
            return Math.floor(min / 60) + 'h' + String(min % 60).padStart(2, '0');
          }")
        ))
      )
    ) %>%
      formatRound(
        c("Cesta", "Salário mínimo", "% do salário líquido"),
        digits = 2,
        mark = ".",
        dec.mark = ","
      )
  })
  
  # Renderizar a tabela de Dados dos Produtos
  output$tabela_produtos <- renderDT({
    datatable(
      dados_produtos_filtrados(),
      options = list(
        scrollY = "300px",
        scrollCollapse = TRUE,
        paging = FALSE,
        order = list(list(0, 'asc')),
        columnDefs = list(
          list(targets = which(names(dados_produtos_filtrados()) == "Período"), visible = FALSE)
        )
      )
    ) %>%
      formatStyle(
        'Variação (%)',
        color = styleInterval(0, c(COR_POSITIVA, COR_NEGATIVA))
      ) %>%
      formatRound(
        c("Média (produto)", "Variação (%)"),
        digits = 2,
        mark = ".",
        dec.mark = ","
      )
  })
  
  # Renderizar a tabela de Preços
  output$tabela_precos <- renderDT({
    df <- dados_precos_filtrados() %>%
      left_join(TABELA_REFERENCIA, by = "Produto") %>%
      select(Cidade, Ano, Mês, Produto, Embalagem, Unidade, Quantidade,
             `Média (produto)`, `Variação (%)`)
    datatable(
      df,
      options = list(
        scrollY = "300px",
        scrollCollapse = TRUE,
        paging = FALSE,
        order = list(list(0, 'asc'))
      )
    ) %>%
      formatStyle(
        'Variação (%)',
        color = styleInterval(0, c(COR_POSITIVA, COR_NEGATIVA))
      ) %>%
      formatRound(
        c("Média (produto)", "Variação (%)"),
        digits = 2,
        mark = ".",
        dec.mark = ","
      )
  })
  
  # Renderizar os gráficos
  # Gráfico de Preço Médio e Variação Mensal
  output$grafico_precos <- renderPlot({
    dados <- PRECOS %>%
      filter(Produto == input$preco_produto,
             Cidade  == input$preco_cidade)
    req(nrow(dados) > 0)
    
    grafico_serie(dados,
                  coluna  = "Média (produto)",
                  formato = formato_reais,
                  titulo  = paste("Preço Médio —", input$preco_produto, "em", input$preco_cidade),
                  y_lab   = "Preço Médio (R$)")
  })
  
  # Gráfico de Variação Mensal da Cesta Básica
  output$grafico_cesta <- renderPlot({
    dados <- dados_filtrados()
    req(nrow(dados) > 0)
    
    grafico_serie(dados,
                  coluna     = "Variação (%)",
                  formato    = formato_pct,
                  titulo     = paste("Variação Percentual da Cesta Básica em", input$cidade),
                  y_lab      = "Variação (%)",
                  x_lab      = NULL,
                  linha_zero = TRUE,
                  y_labels   = label_percent(scale = 1))
  })
  
  # Gráfico de Horas de Trabalho para Comprar a Cesta
  output$grafico_sm <- renderPlot({
    dados <- dados_sm_filtrados()
    req(any(!is.na(dados$`Horas de trabalho`)))
    
    grafico_serie(dados,
                  coluna  = "Horas de trabalho",
                  formato = formato_horas,
                  titulo  = paste("Horas de Trabalho para Comprar a Cesta Básica em", input$cidade_sm),
                  y_lab   = "Horas de trabalho no mês",
                  x_lab   = NULL,
                  y_labels = label_number(decimal.mark = ","),
                  cor_sem_variacao = COR_SECUNDARIA)
  })
  
  # Gráfico de Variação Mensal dos Produtos
  output$grafico_produtos <- renderPlot({
    dados <- dados_produtos_filtrados()
    req(nrow(dados) > 0)
    
    grafico_serie(dados,
                  coluna     = "Variação (%)",
                  formato    = formato_pct,
                  titulo     = paste("Variação do Produto:", input$produto),
                  y_lab      = "Variação (%)",
                  linha_zero = TRUE,
                  y_labels   = label_percent(scale = 1))
  })
}

# Executar o aplicativo Shiny
shinyApp(ui = ui, server = server)
