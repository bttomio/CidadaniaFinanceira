# ===========================================================================
# envio_dados.R — Aba "Enviar Dados" (formulário online) do painel
#
# Fluxo: a pessoa lê as orientações de coleta e confirma que as seguiu, informa
# nome, cidade e mercado, preenche marcas e preços dos 13 produtos e clica em
# "Enviar". O mês de referência é sempre o mês atual. O app valida e grava na
# pasta `uploads/` do repositório no GitHub:
#   - um arquivo .csv com os preços (sem o nome da pessoa), por envio;
#   - uma linha no arquivo único `registro_envios.csv` (nome, cidade, mercado,
#     período e nome do arquivo de preços).
#
# Carregado pelo app.R com source("envio_dados.R"). Usa objetos do app.R:
# CT, NOMES_MES_PT e TABELA_REFERENCIA.
# ===========================================================================

library(httr2)
library(base64enc)

# ---------------------------------------------------------------------------
# Configuração
# ---------------------------------------------------------------------------
GITHUB_OWNER  <- "bttomio"
GITHUB_REPO   <- "cidadania-financeira-cesta-basica"
GITHUB_BRANCH <- "main"
GITHUB_PASTA  <- "uploads"
GITHUB_REGISTRO <- "registro_envios.csv"   # fica em uploads/

# Produtos vendidos a granel sem marca (como na planilha): só um preço.
PRODUTOS_SEM_MARCA <- c("Pão Francês", "Batata", "Tomate")
# Produtos com um único campo de nome + preço (sem várias marcas).
PRODUTOS_UM_CAMPO  <- c("Banana")
N_MARCAS           <- 3   # máximo de marcas/preços por produto

# Produtos cuja embalagem de coleta difere da embalagem de referência do painel.
# `quantidade` está na mesma unidade da TABELA_REFERENCIA (Kg ou L). O preço digitado
# é convertido proporcionalmente para a quantidade de referência ao exportar
# (ex.: manteiga de 200 g -> preço x 500/200 = preço x 2,5, para 500 g).
EMBALAGEM_FORM <- list(
  Manteiga = list(texto = "200 g", quantidade = 0.2)
)

# Dicas exibidas em cada cartão de produto (conforme o PDF "Orientações para coleta
# de dados"). Os nomes precisam ser iguais aos da coluna Produto da TABELA_REFERENCIA.
DICAS_PRODUTO <- list(
  "Arroz tipo 1"     = "Tipo 1 parboilizado. Se o preço por quilo da embalagem de 5 kg for mais barato, informe o valor por quilo dessa embalagem.",
  "Açúcar Refinado"  = "Açúcar refinado. Se o preço por quilo da embalagem de 5 kg for mais barato, informe o valor por quilo dessa embalagem.",
  "Farinha de Trigo" = "Se o preço por quilo da embalagem de 5 kg for mais barato, informe o valor por quilo dessa embalagem.",
  "Feijão Preto"     = "Feijão preto, pacote de 1 kg.",
  "Manteiga"         = "Digite o preço da embalagem de 200 g (o formulário converte para 500 g). Se só houver embalagem de 1 kg, digite o preço dela dividido por 5.",
  "Carne"            = "Carne bovina de primeira, sem osso, preço por quilo. Informe um corte em cada campo: coxão mole, coxão duro e patinho.",
  "Pão Francês"      = "Pão francês (pãozinho), preço por quilo.",
  "Batata"           = "Batata inglesa lavada, preço por quilo.",
  "Leite"            = "Leite integral UHT, caixa de 1 litro.",
  "Banana"           = "Tipo prata ou caturra, preço por quilo. Informe o tipo no campo Nome."
)

# Aviso no console se algum nome de DICAS_PRODUTO não existir na TABELA_REFERENCIA.
.dicas_sem_produto <- setdiff(names(DICAS_PRODUTO), TABELA_REFERENCIA$Produto)
if (length(.dicas_sem_produto))
  message("DICAS_PRODUTO: produto(s) sem correspondência na TABELA_REFERENCIA: ",
          paste(.dicas_sem_produto, collapse = ", "))

# ---------------------------------------------------------------------------
# Funções auxiliares
# ---------------------------------------------------------------------------
texto_input <- function(x) if (is.null(x) || is.na(x)) "" else trimws(as.character(x))

n_slots_produto <- function(produto) {
  if (produto %in% c(PRODUTOS_SEM_MARCA, PRODUTOS_UM_CAMPO)) 1L else N_MARCAS
}

# O produto tem campo de marca/nome? (só os de preço único sem marca não têm)
usa_marca <- function(produto) !produto %in% PRODUTOS_SEM_MARCA

rotulo_marca_produto <- function(produto) {
  if (produto == "Carne") "Corte" else if (produto %in% PRODUTOS_UM_CAMPO) "Nome" else "Marca"
}

# Período de referência = mês atual (fuso de Brasília, pois o servidor pode estar em UTC).
# Devolve o 1º dia do mês.
periodo_atual <- function() {
  as.Date(format(Sys.time(), "%Y-%m-01", tz = "America/Sao_Paulo"))
}

# Aceita só nome e sobrenome (pelo menos duas palavras).
nome_completo_valido <- function(nome) {
  length(strsplit(gsub("\\s+", " ", trimws(nome)), " ")[[1]]) >= 2
}

# Se a cidade digitada já existe na base (ignorando maiúsculas/acentos), usa o nome
# oficial; caso contrário, usa o que a pessoa digitou (cidade nova).
resolver_cidade <- function(cidade_digitada) {
  digitada <- gsub("\\s+", " ", trimws(cidade_digitada))
  chave <- function(x) tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
  existentes <- unique(as.character(CT$Cidade))
  achou <- existentes[chave(existentes) == chave(digitada)]
  if (length(achou)) achou[1] else digitada
}

# Lê o formulário e devolve os dados em formato longo + lista de erros.
# `input` pode ser o input do Shiny ou uma lista simples (para testes).
coletar_formulario <- function(input) {
  linhas <- list(); erros <- character()
  
  for (i in seq_len(nrow(TABELA_REFERENCIA))) {
    ref   <- TABELA_REFERENCIA[i, ]
    n     <- n_slots_produto(ref$Produto)
    antes <- length(erros)
    n_ok  <- 0
    fator <- if (ref$Produto %in% names(EMBALAGEM_FORM)) {
      ref$Quantidade / EMBALAGEM_FORM[[ref$Produto]]$quantidade
    } else 1
    
    for (k in seq_len(n)) {
      txt   <- texto_input(input[[sprintf("preco_%d_%d", i, k)]])
      marca <- if (usa_marca(ref$Produto)) texto_input(input[[sprintf("marca_%d_%d", i, k)]]) else ""
      
      if (!nzchar(txt)) {
        if (nzchar(marca))
          erros <- c(erros, sprintf("%s: informe o preço de %s.", ref$Produto, marca))
        next
      }
      preco <- suppressWarnings(as.numeric(gsub(",", ".", gsub("R\\$|\\s", "", txt))))
      if (is.na(preco) || preco <= 0 || preco > 1000) {
        erros <- c(erros, sprintf("%s: o preço \"%s\" não é válido.", ref$Produto, txt))
        next
      }
      n_ok <- n_ok + 1
      linhas[[length(linhas) + 1]] <- data.frame(
        Produto = ref$Produto, Embalagem = ref$Embalagem, Unidade = ref$Unidade,
        Quantidade = ref$Quantidade, Marca = toupper(marca), `Preço` = round(preco * fator, 2),
        check.names = FALSE, stringsAsFactors = FALSE)
    }
    
    if (n_ok == 0 && length(erros) == antes)
      erros <- c(erros, sprintf("%s: informe pelo menos um preço.", ref$Produto))
  }
  
  dados <- if (length(linhas)) do.call(rbind, linhas) else NULL
  list(dados = dados, erros = erros)
}

# Grava um arquivo no repositório via API do GitHub.
# O token fica na variável de ambiente GITHUB_PAT (nunca no código).
enviar_para_github <- function(caminho_local, nome_remoto, mensagem) {
  token <- Sys.getenv("GITHUB_PAT")
  if (!nzchar(token)) stop("Token do GitHub não configurado no servidor.")
  
  url <- sprintf("https://api.github.com/repos/%s/%s/contents/%s/%s",
                 GITHUB_OWNER, GITHUB_REPO, GITHUB_PASTA, nome_remoto)
  
  resp <- request(url) |>
    req_auth_bearer_token(token) |>
    req_headers(Accept = "application/vnd.github+json") |>
    req_body_json(list(message = mensagem,
                       content = base64enc::base64encode(caminho_local),
                       branch  = GITHUB_BRANCH)) |>
    req_method("PUT") |>
    req_error(is_error = function(r) FALSE) |>
    req_perform()
  
  corpo <- tryCatch(resp_body_json(resp),
                    error = function(e) list(message = "Resposta inesperada do GitHub."))
  list(ok = resp_status(resp) %in% c(200, 201), status = resp_status(resp), corpo = corpo)
}

# Acrescenta uma linha ao arquivo único de registro no GitHub.
# Cria o arquivo (com cabeçalho) se ainda não existir; refaz a tentativa em caso de conflito.
registrar_envio <- function(registro, nome_remoto = GITHUB_REGISTRO, tentativas = 5) {
  token <- Sys.getenv("GITHUB_PAT")
  if (!nzchar(token)) stop("Token do GitHub não configurado no servidor.")
  
  url <- sprintf("https://api.github.com/repos/%s/%s/contents/%s/%s",
                 GITHUB_OWNER, GITHUB_REPO, GITHUB_PASTA, nome_remoto)
  
  csv_texto <- function(df, cabecalho) {
    paste0(paste(utils::capture.output(
      utils::write.table(df, sep = ",", row.names = FALSE, col.names = cabecalho,
                         qmethod = "double")), collapse = "\n"), "\n")
  }
  
  ultimo <- list(ok = FALSE, corpo = list(message = "Sem resposta do GitHub."))
  
  for (t in seq_len(tentativas)) {
    # 1. Lê a versão atual (se existir) para obter conteúdo e sha
    r_get <- request(url) |>
      req_auth_bearer_token(token) |>
      req_headers(Accept = "application/vnd.github+json") |>
      req_url_query(ref = GITHUB_BRANCH) |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    
    sha <- NULL
    if (resp_status(r_get) == 200) {
      corpo <- resp_body_json(r_get)
      sha   <- corpo$sha
      atual <- rawToChar(base64enc::base64decode(gsub("\\s", "", corpo$content)))
      Encoding(atual) <- "UTF-8"
      if (!endsWith(atual, "\n")) atual <- paste0(atual, "\n")
      novo <- paste0(atual, csv_texto(registro, cabecalho = FALSE))
    } else if (resp_status(r_get) == 404) {
      novo <- csv_texto(registro, cabecalho = TRUE)   # primeiro envio: cria com cabeçalho
    } else {
      return(list(ok = FALSE,
                  corpo = list(message = paste("Falha ao ler o registro (HTTP", resp_status(r_get), ")."))))
    }
    
    # 2. Grava a nova versão
    corpo_put <- list(message = paste0("Registro: ", registro$Cidade, " / ", registro$Mercado),
                      content = base64enc::base64encode(charToRaw(enc2utf8(novo))),
                      branch  = GITHUB_BRANCH)
    if (!is.null(sha)) corpo_put$sha <- sha
    
    r_put <- request(url) |>
      req_auth_bearer_token(token) |>
      req_headers(Accept = "application/vnd.github+json") |>
      req_body_json(corpo_put) |>
      req_method("PUT") |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    
    st <- resp_status(r_put)
    ultimo <- list(ok = st %in% c(200, 201), status = st,
                   corpo = tryCatch(resp_body_json(r_put), error = function(e) list(message = "Resposta inesperada do GitHub.")))
    
    if (ultimo$ok) return(ultimo)
    if (!st %in% c(409, 422)) return(ultimo)   # só repete em caso de conflito
    Sys.sleep(runif(1, 0.3, 1.2))              # espera aleatória antes de reler
  }
  ultimo
}

# ---------------------------------------------------------------------------
# Interface
# ---------------------------------------------------------------------------
cartao_produto <- function(i) {
  ref   <- TABELA_REFERENCIA[i, ]
  n     <- n_slots_produto(ref$Produto)
  rotulo_marca <- rotulo_marca_produto(ref$Produto)
  detalhe <- if (ref$Produto %in% names(EMBALAGEM_FORM)) {
    sprintf("%s · %s (o preço será convertido para %s %s)", ref$Embalagem,
            EMBALAGEM_FORM[[ref$Produto]]$texto,
            format(ref$Quantidade * 1000, decimal.mark = ","), if (ref$Unidade == "L") "ml" else "g")
  } else {
    sprintf("%s · %s %s", ref$Embalagem,
            format(ref$Quantidade, decimal.mark = ","), ref$Unidade)
  }
  
  slots <- lapply(seq_len(n), function(k) {
    div(class = "slot-preco",
        if (usa_marca(ref$Produto)) textInput(sprintf("marca_%d_%d", i, k), rotulo_marca, width = "100%"),
        textInput(sprintf("preco_%d_%d", i, k), "Preço (R$)",
                  placeholder = "0,00", width = "100%"))
  })
  
  dica <- DICAS_PRODUTO[[ref$Produto]]
  
  div(class = "cartao-produto",
      div(class = "cartao-titulo", ref$Produto,
          span(class = "cartao-detalhe", detalhe)),
      if (!is.null(dica)) div(class = "cartao-dica", dica),
      div(class = "slots", slots))
}

# Orientações gerais de coleta + confirmação obrigatória.
# O PDF completo deve estar em www/Orientacoes.pdf.
orientacoes_coleta <- div(
  class = "orientacoes",
  tags$details(
    open = NA,   # remova `open = NA` para o bloco começar recolhido
    tags$summary("Orientações para a coleta de preços"),
    tags$ul(
      tags$li("Faça a coleta sempre no mesmo dia da semana, entre o 1º dia do mês e o 5º dia útil. ",
              "Se nesse dia for feriado ou houver outra ocorrência (como greve de ônibus), ",
              "faça a coleta no mesmo dia da semana na segunda semana do mês."),
      tags$li("Pesquise três marcas ou tipos por produto, priorizando as de menor valor. ",
              "Mantenha as mesmas marcas em todas as coletas; se uma faltar, escolha a mais barata ",
              "como substituta e passe a usá-la sempre."),
      tags$li("Siga o tipo e a embalagem indicados em cada produto, logo abaixo."),
      tags$li("Fique atento às unidades de medida das embalagens."),
      tags$li("Digite o preço em reais, com vírgula (ex.: 5,99).")
    ),
    tags$a("Abrir as orientações completas (PDF)", href = "Orientações.pdf",
           target = "_blank", rel = "noopener")
  ),
  checkboxInput("confirma_orientacoes",
                "Confirmo que segui as orientações de coleta de preços.", value = FALSE)
)

aba_envio <- tabPanel(
  "Enviar Dados",
  tags$head(
    tags$style(HTML("
      .form-envio { max-width: 900px; margin: 0 auto; text-align: left; }
      .cartao-produto { background:#FFFFFF; border:1px solid #E5E1D8; border-radius:10px;
                        padding:12px 16px; margin-bottom:12px; }
      .cartao-titulo  { font-weight:700; font-size:16px; margin-bottom:6px; }
      .cartao-detalhe { font-weight:400; font-size:13px; color:#6b7280; margin-left:10px; }
      .slots { display:flex; flex-wrap:wrap; gap:12px; }
      .slot-preco { flex:1 1 200px; min-width:180px; }
      .slot-preco .form-group { margin-bottom:6px; }
      .cartao-dica { font-size:13px; color:#6b7280; background:#FAF7F0; border-radius:6px;
                     padding:4px 10px; margin-bottom:8px; }
      .orientacoes { background:#FAF7F0; border:1px solid #E5E1D8; border-left:4px solid #E8A23D;
                     border-radius:10px; padding:10px 16px; margin-bottom:16px; }
      .orientacoes summary { font-weight:700; font-size:16px; cursor:pointer; }
      .orientacoes ul { margin:10px 0 8px 0; padding-left:20px; }
      .orientacoes li { margin-bottom:4px; }
      .orientacoes .form-group { margin:10px 0 0 0; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        $('input[id^=\"preco_\"]').attr('inputmode', 'decimal');
      });
    "))
  ),
  div(class = "fundo-branco",
      fluidPage(
        div(class = "inicio-container",
            uiOutput("titulo_envio_ui"),
            div(class = "inicio-text",
                "Preencha os preços coletados em um mercado. Para outro mercado, envie novamente."),
            div(class = "form-envio",
                orientacoes_coleta,
                fluidRow(
                  column(6, textInput("nome_envio", "Seu nome completo", width = "100%")),
                  column(6, radioButtons("equipe_envio", "Incluir meu nome na equipe do projeto?",
                                         choices = c("Sim", "Não"), selected = "Não", inline = TRUE))
                ),
                fluidRow(
                  column(4, selectInput("cidade_envio", "Cidade",
                                        choices = c(sort(unique(CT$Cidade)), "Outra"),
                                        width = "100%")),
                  column(4, conditionalPanel(
                    condition = "input.cidade_envio == 'Outra'",
                    textInput("cidade_outra", "Nome da cidade", width = "100%"))),
                  column(4, textInput("mercado_envio", "Mercado", placeholder = "Ex.: Bistek", width = "100%"))
                ),
                hr(),
                lapply(seq_len(nrow(TABELA_REFERENCIA)), cartao_produto),
                br(),
                actionButton("btn_enviar", "Enviar", class = "btn btn-warning btn-lg"),
                br(), br(),
                uiOutput("status_envio")
            )
        )
      )
  )
)

# ---------------------------------------------------------------------------
# Servidor (chamar dentro de server(): servidor_envio(input, output, session))
# ---------------------------------------------------------------------------
servidor_envio <- function(input, output, session) {
  
  status         <- reactiveVal(NULL)
  ultimo_enviado <- reactiveVal(NULL)
  
  caixa <- function(conteudo, cor) {
    div(class = "info-box", style = paste0("border-left-color:", cor, "; text-align:left;"), conteudo)
  }
  caixa_erros <- function(titulo, erros) {
    caixa(tagList(tags$strong(titulo), tags$ul(lapply(erros, tags$li))), "#C1502E")
  }
  
  limpar_formulario <- function() {
    updateTextInput(session, "mercado_envio", value = "")
    for (i in seq_len(nrow(TABELA_REFERENCIA))) {
      for (k in seq_len(n_slots_produto(TABELA_REFERENCIA$Produto[i]))) {
        updateTextInput(session, sprintf("preco_%d_%d", i, k), value = "")
        if (usa_marca(TABELA_REFERENCIA$Produto[i]))
          updateTextInput(session, sprintf("marca_%d_%d", i, k), value = "")
      }
    }
  }
  
  observeEvent(input$btn_enviar, {
    
    # 0. Confirmação de que seguiu as orientações de coleta
    if (!isTRUE(input$confirma_orientacoes)) {
      status(caixa("Confirme que seguiu as orientações de coleta antes de enviar.", "#C1502E")); return()
    }
    
    # 1. Campos gerais
    nome <- gsub("\\s+", " ", trimws(input$nome_envio))
    if (!nome_completo_valido(nome)) {
      status(caixa("Informe seu nome completo (nome e sobrenome).", "#C1502E")); return()
    }
    
    cidade <- if (identical(input$cidade_envio, "Outra")) texto_input(input$cidade_outra) else input$cidade_envio
    if (!nzchar(cidade)) {
      status(caixa("Digite o nome da cidade.", "#C1502E")); return()
    }
    cidade <- resolver_cidade(cidade)
    
    mercado <- toupper(trimws(input$mercado_envio))
    if (!nzchar(mercado)) {
      status(caixa("Informe o nome do mercado.", "#C1502E")); return()
    }
    
    # 2. Produtos e preços
    form <- coletar_formulario(input)
    if (length(form$erros)) {
      status(caixa_erros("Corrija os itens abaixo e envie novamente:", form$erros)); return()
    }
    
    data_ref <- periodo_atual()   # sempre o mês atual; não é escolhido pela pessoa
    
    agora <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/Sao_Paulo")
    
    dados <- cbind(Cidade = cidade, Mercado = mercado, Data = format(data_ref),
                   form$dados, Enviado_em = agora,
                   stringsAsFactors = FALSE)
    
    # 3. Evita envio duplicado do mesmo conteúdo
    chave <- paste(cidade, mercado, format(data_ref),
                   paste(dados$Produto, dados$Marca, dados$`Preço`, collapse = "|"))
    if (identical(ultimo_enviado(), chave)) {
      status(caixa("Estes dados já foram enviados.", "#E8A23D")); return()
    }
    
    # 4. Envia os preços e, se der certo, acrescenta a linha ao registro único
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(dados, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    
    nome_remoto <- sprintf("%s_%s_%s_%s.csv", format(data_ref, "%Y-%m"),
                           stringi::stri_trans_general(cidade, "Latin-ASCII"),
                           stringi::stri_trans_general(mercado, "Latin-ASCII"),
                           format(Sys.time(), "%Y%m%d%H%M%S"))
    nome_remoto <- gsub("[^A-Za-z0-9._-]", "_", nome_remoto)
    
    res <- withProgress(message = "Enviando...", value = 0.5, {
      r <- tryCatch(
        enviar_para_github(tmp, nome_remoto,
                           paste0("Dados: ", cidade, " / ", mercado, " / ", format(data_ref, "%m/%Y"))),
        error = function(e) list(ok = FALSE, corpo = list(message = conditionMessage(e)))
      )
      if (isTRUE(r$ok)) {
        registro <- data.frame(
          `Responsável`     = nome,
          Incluir_na_equipe = if (identical(input$equipe_envio, "Sim")) "Sim" else "Não",
          Cidade            = cidade,
          Mercado           = mercado,
          `Período`         = format(data_ref, "%Y-%m"),
          Arquivo           = nome_remoto,
          Enviado_em        = agora,
          check.names = FALSE, stringsAsFactors = FALSE)
        r$registro <- tryCatch(
          registrar_envio(registro),
          error = function(e) list(ok = FALSE, corpo = list(message = conditionMessage(e)))
        )
      }
      r
    })
    
    if (isTRUE(res$ok)) {
      ultimo_enviado(chave)
      limpar_formulario()
      if (isTRUE(res$registro$ok)) {
        status(caixa(sprintf("Dados de %s (%s) enviados com sucesso. Obrigado!", mercado, cidade),
                     "#3B7A57"))
      } else {
        status(caixa(sprintf("Os preços de %s (%s) foram enviados, mas não foi possível gravar o registro do seu nome. Avise a coordenação do projeto.",
                             mercado, cidade), "#E8A23D"))
      }
    } else {
      status(caixa(paste("Falha no envio:", res$corpo$message), "#C1502E"))
    }
  })
  
  # Título com o período de referência (sempre o mês atual; não é escolhido)
  output$titulo_envio_ui <- renderUI({
    div(class = "inicio-title",
        paste0("Envio dos dados de ", formatar_mes_ano_extenso(periodo_atual())))
  })
  
  output$status_envio <- renderUI(status())
}