# =============================================================================
# Painel do mercado de trabalho formal: Lista de Relação Nominal 2015-2025
# DADOS FICTÍCIOS (painel simulado, escala 1:20), apenas para ilustração.
#
# Corre com:  shiny::runApp("pasta_desta_app")
# Precisa de "agregados.rds", criado por preparar_dados.R.
# Pacotes: shiny, bslib, data.table, ggplot2, DT, scales
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(data.table); library(ggplot2); library(DT); library(scales)
})

A <- readRDS("agregados.rds")
precisos <- c("lrn", "struct", "desc", "dist", "wages", "cross", "occ4", "univ", "chain", "flows", "mat", "pchg", "pcall", "ladder", "prate")
em_falta <- precisos[!precisos %in% names(A) | vapply(precisos, function(k) is.null(A[[k]]), logical(1))]
if (length(em_falta)) stop("O ficheiro agregados.rds está desactualizado (falta: ", paste(em_falta, collapse = ", "),
                           "). Corra primeiro preparar_dados.R com a versão mais recente e volte a abrir a app.")
setkeyv(A$univ, c("ano","sec","prov")); setkeyv(A$flows, c("ano","sec","prov","kind")); setkeyv(A$chain, c("sec","prov","ano"))
setkeyv(A$wages, c("ano","sec","prov","dim","cat"))

# ---- rótulos -----------------------------------------------------------------
SEC <- c(A="Agricultura, floresta e pesca", B="Indústrias extractivas", C="Indústrias transformadoras",
         D="Electricidade e gás", E="Água, saneamento e resíduos", F="Construção",
         G="Comércio e reparação de veículos", H="Transportes e armazenagem", I="Alojamento e restauração",
         J="Informação e comunicação", K="Actividades financeiras e seguros", L="Actividades imobiliárias",
         M="Consultoria e actividades técnicas", N="Serviços administrativos e de apoio", P="Educação",
         Q="Saúde e apoio social", R="Artes e lazer", S="Outros serviços")
PROV <- A$lab$prov
OCC <- c("1"="Dirigentes e gestores", "2"="Especialistas (profissões intelectuais)",
         "3"="Técnicos de nível intermédio", "4"="Pessoal administrativo", "5"="Serviços, segurança e vendas",
         "6"="Agricultura e pesca (qualificados)", "7"="Operários e artífices",
         "8"="Operadores de máquinas e condutores", "9"="Trabalhadores não qualificados")
EDU <- c("1"="Nenhum ou só alfabetizado", "2"="Primário (EP1, EP2, ETE)", "3"="Secundário 1.º ciclo (ESG1, ETB)",
         "4"="Secundário 2.º ciclo (ESG2, ETM)", "5"="Superior")
EDUS <- c("1"="Nenhum", "2"="Primário", "3"="Sec. 1.º ciclo", "4"="Sec. 2.º ciclo", "5"="Superior")
DIMS <- list(
  occ  = list("Profissão", OCC), edu = list("Escolaridade", EDU),
  size = list("Dimensão da empresa", c("1"="Micro (1–4)", "2"="Pequena (5–49)", "3"="Média (50–100)", "4"="Grande (>100)")),
  sex  = list("Sexo", c("1"="Homens", "2"="Mulheres")),
  age  = list("Idade", c("15-24"="15–24 anos", "25-34"="25–34 anos", "35-44"="35–44 anos", "45-54"="45–54 anos", "55+"="55+ anos")),
  ten  = list("Antiguidade", c("0"="Menos de 1 ano", "1"="1–2 anos", "2"="3–5 anos", "3"="6–10 anos", "4"="11+ anos")))
STR <- list(
  sex = list("Sexo", c("1"="Homens", "2"="Mulheres")), age = list("Idade", DIMS$age[[2]]),
  edu = list("Escolaridade", EDUS),
  ctr = list("Contrato (por conta de outrem)", c("1"="Sem termo", "2"="Prazo certo", "3"="Prazo incerto")),
  cat = list("Categoria ocupacional", c("1"="Dirigente", "2"="Quadro sup.", "3"="Quadro médio", "4"="Encarregado",
                                       "5"="Qualificado", "6"="Semiqualif.", "7"="Não qualif.", "8"="Aprendiz")),
  nat = list("Nacionalidade", c("1"="Moçambicana", "0"="Estrangeira")))
FLOWLAB <- c(h_new="Sem registo anterior na LRN", h_j2j="Entre diferentes empregadores", h_ret="Regresso após ausência da LRN",
             s_exit="Saem da LRN")

# ---- cores e formatos --------------------------------------------------------
VERDE <- "#11804a"; VERDE2 <- "#9fd3b3"; ESCURO <- "#0b4a2c"; AMARELO <- "#f4c20d"; VERMELHO <- "#c4122f"; TINTA <- "#141a17"
RAMPA <- function(n) colorRampPalette(c("#cfe9d9", "#4fa978", "#0b4a2c", "#062a19"))(n)
num <- function(x, d = 0) ifelse(is.na(x), "x", formatC(round(x, d), format = "f", digits = d, big.mark = " ", decimal.mark = ","))
n10 <- function(x) num(round(x / 10) * 10)
mt  <- function(x) ifelse(is.na(x), "x", paste(n10(x), "MT"))
pct <- function(x, d = 1) ifelse(is.na(x), "x", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), num(abs(x), d), "%"))
grande <- function(x) ifelse(is.na(x), "x", ifelse(x >= 1e6, paste(num(x / 1e6, 2), "mi"), n10(x)))
eixo_mt <- label_number(big.mark = " ", decimal.mark = ",")
tema <- theme_minimal(base_size = 14, base_family = "") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        plot.title.position = "plot", legend.position = "bottom", axis.title = element_text(colour = "#5b6660"),
        strip.text = element_text(face = "bold", hjust = 0, size = 13))
vazio <- function(msg = "Sem dados publicáveis para esta selecção (células suprimidas).")
  ggplot() + annotate("text", x = 0, y = 0, label = msg, colour = "#5b6660", size = 5) + theme_void()

# ---- acesso aos agregados ----------------------------------------------------
univ1 <- function(y, s, p) A$univ[.(y, s, p)]
taxa <- function(tipo, y, s, p) {
  f <- A$flows[.(y, s, p, tipo), n]; b <- A$flows[.(y, s, p, "den"), n]
  if (length(f) == 0 || is.na(f) || length(b) == 0 || is.na(b)) NA_real_ else 100 * f / b
}
# crescimento encadeado nos empregadores que submeteram em anos seguidos
cresc_enc <- function(y0, y1, s, p) {
  if (y1 <= y0) return(NA_real_)
  r <- A$chain[.(s, p, (y0 + 1L):y1), r]
  if (length(r) != y1 - y0 || anyNA(r)) NA_real_ else 100 * (prod(r) - 1)
}
salario <- function(y, s, p, d = "all") A$wages[.(y, s, p, d), nomatch = 0]
nome_sel <- function(s, p) {
  pr <- if (p == "T") "Moçambique" else PROV[[p]]
  if (s == "T") pr else paste0(SEC[[s]], ", ", pr)
}
ANOS <- 2015:2025

# gráfico de intervalos salariais (quartis + mediana + traço nacional)
grafico_intervalos <- function(cur, labs, nat = NULL, ordenar = FALSE) {
  d <- data.table(cat = names(labs), lab = unname(labs))
  d <- merge(d, cur[, .(cat, n, p25, p50, p75)], by = "cat", all.x = TRUE, sort = FALSE)
  if (!is.null(nat)) d <- merge(d, nat[, .(cat, nat = p50)], by = "cat", all.x = TRUE, sort = FALSE)
  if (all(is.na(d$p50))) return(vazio())
  d[, lab := factor(lab, levels = if (ordenar) lab[order(p50, na.last = FALSE)] else rev(labs))]
  d[, txt := mt(p50)]
  xm <- max(c(d$p75, d$nat), na.rm = TRUE) * 1.4
  g <- ggplot(d, aes(y = lab)) +
    geom_segment(aes(x = p25, xend = p75, yend = lab), linewidth = 4, colour = VERDE2, lineend = "round", na.rm = TRUE)
  if (!is.null(nat)) g <- g + geom_point(aes(x = nat), shape = "|", size = 9, colour = TINTA, na.rm = TRUE)
  g + geom_point(aes(x = p50), size = 4.5, colour = VERDE, na.rm = TRUE) +
    geom_text(aes(x = xm, label = txt), hjust = 1, size = 4, colour = TINTA) +
    scale_x_continuous(labels = eixo_mt, limits = c(0, xm), expand = expansion(mult = c(0, .01))) +
    labs(x = "Remuneração total mensal (MT)", y = NULL) + tema
}

# ---- interface ---------------------------------------------------------------
aviso <- div(style = paste0("background:", AMARELO, ";color:#141a17;font-weight:600;padding:6px 12px;border-radius:6px;margin-bottom:8px"),
             "Dados fictícios: painel simulado (escala 1:20) apenas para ilustração. Não são estatísticas oficiais.")
nota <- function(...) p(class = "text-muted small", ...)
card_g <- function(titulo, ..., altura = 420) card(full_screen = TRUE, card_header(titulo), card_body(..., min_height = altura, fillable = FALSE))

IND_DIST <- c("Pessoas declaradas" = "pessoas", "Crescimento em 5 anos" = "cresc", "Salário mediano" = "sal_mediano",
              "% mulheres" = "pct_mulheres", "% ensino superior" = "pct_superior")
card_distrito <- function(pref) card_g(textOutput(paste0(pref, "_dist_t")),
  radioButtons(paste0(pref, "_dind"), NULL, inline = TRUE, choices = IND_DIST),
  plotOutput(paste0(pref, "_dist"), height = "auto"),
  nota(textOutput(paste0(pref, "_dist_n"))), altura = 300)

ui <- page_navbar(
  fillable = FALSE, bg = ESCURO, inverse = TRUE,
  title = "Painel do mercado de trabalho formal · LRN",
  theme = bs_theme(version = 5, primary = VERDE, base_font = font_collection("Source Sans 3", "Segoe UI", "system-ui", "sans-serif"),
                   heading_font = font_collection("Archivo", "Segoe UI", "system-ui", "sans-serif")),
  sidebar = sidebar(
    width = 290,
    selectInput("ano", "Ano (Março)", choices = rev(ANOS), selected = 2025),
    selectInput("sec", "Sector de actividade (CAE)", choices = c("Todos os sectores" = "T", setNames(names(SEC), paste(names(SEC), SEC, sep = " · ")))),
    selectInput("prov", "Província", choices = c("Todas as províncias" = "T", setNames(names(PROV), PROV))),
    nota("Os filtros aplicam-se às duas páginas. Células com poucos registos ou poucos empregadores aparecem como x.")
  ),
  nav_panel("Para empregadores",
    aviso, h3(textOutput("e_titulo")),
    layout_column_wrap(width = 1/4, fill = FALSE,
      value_box("Pessoas declaradas na LRN", textOutput("e_k1"), p(textOutput("e_k1d"))),
      value_box("Empregadores que submeteram", textOutput("e_k2"), p(textOutput("e_k2d"))),
      value_box("Salário mediano mensal", textOutput("e_k3"), p(textOutput("e_k3d"))),
      value_box("Contratações por 100", textOutput("e_k4"), p(textOutput("e_k4d")))),
    card_g("Referência salarial: onde se situa a sua remuneração",
      radioButtons("wdim", NULL, inline = TRUE, choices = setNames(names(DIMS), sapply(DIMS, `[[`, 1))),
      nota("Remuneração total mensal de trabalhadores por conta de outrem a tempo inteiro (MT nominais). Barra: 1.º a 3.º quartil; ponto: mediana; traço preto: mediana nacional."),
      plotOutput("e_wage", height = 380)),
    card_g("Estrutura da força de trabalho: selecção comparada com o total nacional", plotOutput("e_struct", height = 560),
      nota("Cores da mais clara à mais escura, por esta ordem: ",
           HTML(paste(sapply(STR, function(z) paste0("<b>", z[[1]], ":</b> ", paste(z[[2]], collapse = " · "))), collapse = "; ")), "."),
      altura = 600),
    card_g("Estatísticas descritivas do pessoal",
      layout_columns(col_widths = c(6, 6), fill = FALSE,
        radioButtons("ddim", "Desagregar por", inline = TRUE, choices = c("Dimensão da empresa" = "size", "Profissão (grande grupo)" = "occ")),
        radioButtons("dind", "Indicador", inline = TRUE, choices = c("Sexo" = "sex", "Idade" = "age", "Escolaridade" = "edu", "Antiguidade" = "ten"))),
      plotOutput("e_descg", height = 440),
      nota("Todas as pessoas declaradas na LRN (folhas aceites). Barras escuras: total da selecção e total nacional, para comparação. Grupos sem barra: suprimidos (x)."),
      accordion(open = FALSE, accordion_panel("Ver tabela completa", DTOutput("e_desc", fill = FALSE))),
      altura = 560),
    card_distrito("e"),
    layout_columns(col_widths = c(6, 6),
      card_g("Contratações e saídas por 100 trabalhadores", plotOutput("e_flow", height = 340),
             nota("Por 100 trabalhadores do ano anterior, em empregadores que submeteram nos dois anos; derivado ligando cada trabalhador entre anos. Linhas tracejadas: nacional.")),
      card_g(textOutput("e_comp_t"), plotOutput("e_comp", height = 340), nota("Traço preto: nacional."))),
    card_g(textOutput("e_rank_t"), DTOutput("e_rank", fill = FALSE), altura = 300)
  ),
  nav_panel("Para trabalhadores",
    aviso, h3(textOutput("w_titulo")),
    layout_column_wrap(width = 1/4, fill = FALSE,
      value_box("Pessoas declaradas na LRN", textOutput("w_k1")),
      value_box(textOutput("w_k2t"), textOutput("w_k2"), p(textOutput("w_k2d"))),
      value_box("Salário mediano mensal", textOutput("w_k3")),
      value_box("Contratados sem registo anterior na LRN", textOutput("w_k4"))),
    layout_columns(col_widths = c(7, 5),
      card_g(textOutput("w_grow_t"),
        radioButtons("gdim", NULL, inline = TRUE, choices = c("Por sector" = "sec", "Por província" = "prov")),
        plotOutput("w_grow", height = 520),
        nota("Barras: variação das pessoas declaradas, que inclui empresas novas mas também empregadores que só agora começaram a submeter. Traço preto: crescimento nos empregadores que já submetiam (encadeado ano a ano), que exclui empresas novas. O crescimento real tende a ficar entre os dois."), altura = 600),
      card_g("Pessoas declaradas, 2015–2025", plotOutput("w_trend", height = 520),
        nota("Linha cheia: pessoas declaradas na LRN (sobe também com a melhoria da resposta). Tracejada: índice encadeado dos mesmos empregadores, reportado ao nível de 2025."), altura = 600)),
    card_distrito("w"),
    layout_columns(col_widths = c(6, 6),
      card_g("Quanto se paga, por escolaridade", plotOutput("w_edu", height = 320), textOutput("w_edu_n")),
      card_g(textOutput("w_prov_t"), plotOutput("w_prov", height = 380), nota("Traço preto: mediana nacional da selecção de sector."))),
    card_g("Quanto se paga, por profissão (CIUO-08)", nota(textOutput("w_occ_n")), DTOutput("w_occ", fill = FALSE), altura = 450),
    layout_columns(col_widths = c(6, 6),
      card_g("Como o salário evolui com a antiguidade", plotOutput("w_ten", height = 360),
             nota("Mediana por anos na empresa e nível de escolaridade.")),
      card_g("Promoções mais comuns entre profissões, 2016–2025", plotOutput("w_ladder", height = 360),
             nota("Pessoas que ficaram no mesmo empregador e subiram de grande grupo profissional de um ano para o outro, e variação mediana do salário base."))),
    layout_column_wrap(width = 1/4, fill = FALSE,
      value_box("Ficar no mesmo posto", textOutput("w_c3"), p("variação mediana do salário base em 12 meses")),
      value_box("Promoção no mesmo empregador", textOutput("w_c2"), p("variação mediana do salário base em 12 meses")),
      value_box("Mudar de empregador", textOutput("w_c1"), p("variação mediana do salário base em 12 meses")),
      value_box("Descer de categoria", textOutput("w_c4"), p("variação mediana do salário base em 12 meses"))),
    layout_columns(col_widths = c(6, 6),
      card_g(textOutput("w_mob_t"), plotOutput("w_mob", height = 360), nota(textOutput("w_mob_n"))),
      card_g(textOutput("w_pr_t"), plotOutput("w_pr", height = 360),
             nota("Trabalhadores por conta de outrem com promoção declarada nos 12 meses até Março (campo «data da última promoção»), por 100 do grupo (nacional).")))
  ),
  nav_panel("Sobre os dados",
    aviso,
    card(card_body(
      h4("Natureza dos dados"),
      p("Este painel usa o painel simulado da Lista de Relação Nominal (LRN) para 2015–2025. Nenhum registo corresponde a uma pessoa ou empresa real. Os totais foram calibrados nos Censos de Empresas (CEMPRE 2014-15 e 2025-26), mas os valores não devem ser citados como estatísticas."),
      p("Cada registo simulado representa 20 pessoas ou empregadores reais; todos os números mostrados já estão multiplicados por 20."),
      h4("Só as três tabelas da LRN"),
      p("Todos os indicadores vêm apenas do que os empregadores declaram no formulário (tabelas de empregador, estabelecimento e trabalhador). Usam-se só folhas com estado «Aceite» e excluem-se linhas com erros de teste injectados."),
      tags$ul(
        tags$li(strong("Emprego: "), "pessoas declaradas na LRN. Como a resposta melhora com o tempo, mostra-se também o crescimento encadeado dos empregadores que submeteram em anos seguidos."),
        tags$li(strong("Contratações e saídas: "), "ligando o identificador pseudonimizado de cada trabalhador entre anos, só em empregadores que submeteram nos dois anos. Contratação: está no empregador em Março de t e não estava em t−1; saída: o inverso. «Entre diferentes empregadores» exige que a pessoa apareça noutro empregador da LRN no ano anterior; «regresso» é quem já tinha aparecido antes de t−1."),
        tags$li(strong("O que não se vê: "), "um empregador que deixa de submeter pode ter fechado ou não ter respondido; uma saída da LRN pode ser demissão, despedimento, reforma ou ida para um empregador que não submete."),
        tags$li(strong("Promoções: "), "pelo campo «data da última promoção»; variação salarial e subidas de grupo profissional vêm da ligação entre anos.")),
      h4("Validação contra a verdade do simulador"),
      nota("Taxas nacionais por 100 trabalhadores: derivadas da LRN (como em produção) e verdadeiras (ficheiros do simulador, que não existirão em produção)."),
      tableOutput("d_val"), textOutput("d_gval"),
      h4("Regras de confidencialidade"),
      p("Só se publicam agregados, calculados por preparar_dados.R; a app nunca lê microdados. Uma célula é suprimida (x) quando assenta em menos de 10 registos (≈200 pessoas), em menos de 3 empregadores, ou quando um só empregador representa mais de 50% da célula. Fluxos exigem 3 empregadores e 5 registos; mudanças entre sectores exigem 10 registos e 3 empregadores na origem e no destino."),
      h4("Limitações"),
      tags$ul(tags$li("Salários nominais, sem correcção da inflação (crescem cerca de 7% ao ano no modelo)."),
              tags$li("A administração pública (secção O) não faz parte do painel."),
              tags$li("O forte crescimento da Electricidade vem da calibração ao CEMPRE 2025-26, não de um choque real."),
              tags$li("As mudanças directas entre empregadores ficam subestimadas (cerca de metade): quando o outro empregador não submete, a mudança aparece como entrada ou saída da LRN."),
              tags$li("Só com a LRN não se separa o crescimento real da melhoria da resposta; para isso é preciso uma base externa (CEMPRE ou registo de empresas)."),
              tags$li("Parâmetros de mobilidade, promoções e escolaridade são pressupostos do simulador.")))))
)

# ---- servidor ----------------------------------------------------------------
server <- function(input, output, session) {
  sel <- reactive(list(y = as.integer(input$ano), s = input$sec, p = input$prov))
  nacional <- reactive(input$sec == "T" && input$prov == "T")

  # ======== EMPREGADORES ========
  output$e_titulo <- renderText({
    x <- sel(); w <- salario(x$y, x$s, x$p); wn <- salario(x$y, "T", "T")
    if (!nrow(w)) return(paste0(nome_sel(x$s, x$p), ": dados salariais suprimidos por confidencialidade"))
    if (nacional()) return(paste0("Salário mediano nacional de ", mt(w$p50), " em ", x$y))
    d <- 100 * (w$p50 / wn$p50 - 1)
    paste0(nome_sel(x$s, x$p), ": salário mediano de ", mt(w$p50), ", ", num(abs(d)), "% ",
           ifelse(d >= 0, "acima", "abaixo"), " da mediana nacional (", x$y, ")")
  })
  var_ano <- function(a, b, y) if (length(a) && length(b) && !is.na(a) && !is.na(b)) paste(pct(100 * (a / b - 1)), "vs", y - 1) else ""
  output$e_k1  <- renderText({ x <- sel(); grande(univ1(x$y, x$s, x$p)$emp) })
  output$e_k1d <- renderText({ x <- sel(); var_ano(univ1(x$y, x$s, x$p)$emp, univ1(x$y - 1L, x$s, x$p)$emp, x$y) })
  output$e_k2  <- renderText({ x <- sel(); n10(univ1(x$y, x$s, x$p)$firms) })
  output$e_k2d <- renderText({ x <- sel(); var_ano(univ1(x$y, x$s, x$p)$firms, univ1(x$y - 1L, x$s, x$p)$firms, x$y) })
  output$e_k3  <- renderText({ x <- sel(); w <- salario(x$y, x$s, x$p); if (nrow(w)) mt(w$p50) else "x" })
  output$e_k3d <- renderText({ x <- sel(); var_ano(salario(x$y, x$s, x$p)$p50, salario(x$y - 1L, x$s, x$p)$p50, x$y) })
  output$e_k4  <- renderText({ x <- sel(); num(taxa("h_all", x$y, x$s, x$p), 1) })
  output$e_k4d <- renderText({ x <- sel(); paste(num(taxa("s_all", x$y, x$s, x$p), 1), "saídas por 100") })

  output$e_wage <- renderPlot({
    x <- sel(); d <- input$wdim
    grafico_intervalos(salario(x$y, x$s, x$p, d), DIMS[[d]][[2]], if (nacional()) NULL else salario(x$y, "T", "T", d))
  }, res = 96)

  output$e_struct <- renderPlot({
    x <- sel()
    pega <- function(s, p, quem) rbindlist(lapply(names(STR), function(d) {
      labs <- STR[[d]][[2]]
      z <- A$struct[ano == x$y & sec == s & prov == p & dim == d]
      if (!nrow(z) || anyNA(z$n)) return(data.table(dim = d, quem = quem, cat = NA_character_, ord = NA_integer_, pc = NA_real_))
      z <- merge(data.table(cat = names(labs), ord = seq_along(labs)), z[, .(cat, n)], by = "cat")
      z[, .(dim = d, quem, cat = labs[cat], ord, pc = 100 * n / sum(n))]
    }))
    d <- pega(x$s, x$p, if (nacional()) "Nacional" else "Selecção")
    if (!nacional()) d <- rbind(d, pega("T", "T", "Nacional"))
    d[, dim := factor(sapply(STR, `[[`, 1)[dim], levels = sapply(STR, `[[`, 1))]
    d[, quem := factor(quem, levels = c("Nacional", "Selecção"))]
    sup <- d[is.na(pc)]; d <- d[!is.na(pc)]
    if (!nrow(d)) return(vazio())
    d[, n_ord := max(ord), by = dim]
    d[, cor := RAMPA(8)[pmin(8, round(1 + (ord - 1) * 7 / pmax(1, n_ord - 1)))]]
    d[, txtcor := ifelse(ord / n_ord <= .4, TINTA, "white")]
    d[, rot := ifelse(pc >= 22, paste0(cat, "\n", round(pc), "%"), ifelse(pc >= 8, paste0(round(pc), "%"), ""))]
    setorder(d, dim, quem, ord)
    g <- ggplot(d, aes(x = pc, y = quem, group = ord)) +
      geom_col(aes(fill = cor), colour = "white", linewidth = .6, width = .8, position = position_stack(reverse = TRUE)) +
      geom_text(aes(label = rot, colour = txtcor), position = position_stack(vjust = .5, reverse = TRUE), size = 3, lineheight = .9) +
      scale_fill_identity() + scale_colour_identity() +
      facet_wrap(~dim, ncol = 2) + scale_x_continuous(labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
      labs(x = NULL, y = NULL, caption = if (nrow(sup)) "Painéis sem barra para a selecção: categorias suprimidas (x)." else NULL) +
      tema + theme(panel.grid = element_blank(), panel.spacing.x = unit(1.5, "lines"))
    g
  }, res = 96)

  desc_linhas <- reactive({
    x <- sel(); d0 <- input$ddim; labs <- if (d0 == "size") DIMS$size[[2]] else OCC
    cur <- A$desc[ano == x$y & sec == x$s & prov == x$p]
    tot <- cur[dim == "total"]
    l <- rbind(
      merge(data.table(cat = names(labs), Grupo = unname(labs), ord = seq_along(labs)), cur[dim == d0], by = "cat", all.x = TRUE),
      if (nrow(tot)) tot[, `:=`(Grupo = paste("Total:", nome_sel(x$s, x$p)), ord = 98L)] else data.table(Grupo = paste("Total:", nome_sel(x$s, x$p)), ord = 98L),
      if (!nacional()) A$desc[ano == x$y & sec == "T" & prov == "T" & dim == "total"][, `:=`(Grupo = "Total nacional", ord = 99L)],
      fill = TRUE)
    setorder(l, ord)[, total := ord >= 98L][]
  })

  output$e_descg <- renderPlot({
    d <- copy(desc_linhas()); ind <- input$dind
    d[, Grupo := factor(Grupo, levels = rev(Grupo))]
    d[, cor := fifelse(total, ESCURO, VERDE)]
    base <- function(g, rot, titulo_x, lim = NULL, mult = .9) {
      g + geom_col(aes(fill = cor), width = .68, na.rm = TRUE) + scale_fill_identity() +
        geom_text(aes(label = rot), hjust = -.06, size = 3.7, na.rm = TRUE) +
        geom_text(data = d[is.na(valor)], aes(x = 0, label = "x"), hjust = -.5, size = 3.7, colour = "#5b6660") +
        scale_x_continuous(expand = expansion(mult = c(0, mult)), limits = lim) +
        labs(x = titulo_x, y = NULL) + tema +
        theme(axis.text.y = element_text(face = ifelse(rev(d$total), "bold", "plain")))
    }
    if (ind == "sex") {
      d[, valor := pct_mulheres]
      return(base(ggplot(d, aes(valor, Grupo)), ifelse(is.na(d$valor), NA, paste0(num(d$valor, 1), "%")), "% de mulheres", c(0, 100), mult = .08))
    }
    if (ind == "age") {
      d[, valor := idade_mediana]
      return(base(ggplot(d, aes(valor, Grupo)),
        ifelse(is.na(d$valor), NA, paste0(num(d$valor), " anos   (15–24: ", num(d$pct_15_24), "%; 55+: ", num(d$pct_55m), "%)")),
        "Idade mediana (anos)"))
    }
    if (ind == "ten") {
      d[, valor := antig_mediana]
      return(base(ggplot(d, aes(valor, Grupo)),
        ifelse(is.na(d$valor), NA, paste0(num(d$valor, 1), " anos   (média ", num(d$antig_media, 1), "; menos de 1 ano: ", num(d$pct_antig_1), "%)")),
        "Antiguidade mediana na empresa (anos)"))
    }
    # escolaridade: barras 100% empilhadas
    e <- melt(d[, .(Grupo, total, edu1, edu2, edu3, edu4, edu5)], id.vars = c("Grupo", "total"), variable.name = "nivel", value.name = "pc")
    e[, nivel := factor(EDUS[sub("edu", "", nivel)], levels = EDUS)]
    sup <- d[is.na(edu1)]
    ggplot(e[!is.na(pc)], aes(pc, Grupo, fill = nivel)) +
      geom_col(width = .68, colour = "white", linewidth = .5, position = position_stack(reverse = TRUE)) +
      geom_text(aes(label = ifelse(pc >= 6, paste0(round(pc), "%"), ""), colour = nivel %in% EDUS[3:5]),
                position = position_stack(vjust = .5, reverse = TRUE), size = 3.4, show.legend = FALSE) +
      { if (nrow(sup)) geom_text(data = sup, aes(x = 1, y = Grupo, label = "x"), inherit.aes = FALSE, colour = "#5b6660", size = 3.7) } +
      scale_fill_manual(values = setNames(c("#cfe9d9", "#8fcaa6", "#3f9c6b", "#17693f", "#062a19"), EDUS), name = NULL) +
      scale_colour_manual(values = c("TRUE" = "white", "FALSE" = TINTA), guide = "none") +
      scale_x_continuous(labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
      labs(x = "% do grupo, por nível de escolaridade", y = NULL) + tema +
      theme(plot.margin = margin(5, 18, 5, 5), axis.text.y = element_text(face = ifelse(rev(d$total), "bold", "plain")), legend.position = "top")
  }, res = 96)

  output$e_desc <- renderDT({
    linhas <- desc_linhas()
    f1 <- function(v) ifelse(is.na(v), "x", num(v, 1)); f0 <- function(v) ifelse(is.na(v), "x", n10(v))
    out <- linhas[, .(Grupo, Pessoas = f0(n), `% mulheres` = f1(pct_mulheres),
      `Idade média` = f1(idade_media), `Idade mediana` = f1(idade_mediana), `% 15–24` = f1(pct_15_24), `% 55+` = f1(pct_55m),
      `% nenhum` = f1(edu1), `% primário` = f1(edu2), `% sec. 1.º ciclo` = f1(edu3), `% sec. 2.º ciclo` = f1(edu4), `% superior` = f1(edu5),
      `Antiguidade média` = f1(antig_media), `Antiguidade mediana` = f1(antig_mediana), `% menos de 1 ano` = f1(pct_antig_1))]
    cab <- htmltools::withTags(table(class = "display", thead(
      tr(th(rowspan = 2, "Grupo"), th(rowspan = 2, "Pessoas"), th(rowspan = 2, "% mulheres"), th(colspan = 4, "Idade (anos)"),
         th(colspan = 5, "Escolaridade (% do grupo)"), th(colspan = 3, "Antiguidade na empresa (anos)")),
      tr(th("média"), th("mediana"), th("% 15–24"), th("% 55+"),
         th("nenhum"), th("primário"), th("sec. 1.º ciclo"), th("sec. 2.º ciclo"), th("superior"),
         th("média"), th("mediana"), th("% < 1 ano")))))
    datatable(out, container = cab, rownames = FALSE, class = "compact stripe",
              options = list(dom = "t", ordering = FALSE, pageLength = 20, scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = 1:14)))) |>
      formatStyle("Grupo", target = "row", fontWeight = styleEqual(out$Grupo[grepl("^Total", out$Grupo)], rep("bold", sum(grepl("^Total", out$Grupo)))))
  })

  output$e_flow <- renderPlot({
    x <- sel()
    serie <- function(s, p, quem) rbindlist(lapply(2016:2025, function(y)
      data.table(ano = y, quem = quem, tipo = c("Contratações", "Saídas"),
                 v = c(taxa("h_all", y, s, p), taxa("s_all", y, s, p)))))
    d <- serie(x$s, x$p, "Selecção"); if (!nacional()) d <- rbind(d, serie("T", "T", "Nacional"))
    if (all(is.na(d[quem == "Selecção", v]))) return(vazio())
    ggplot(d, aes(ano, v, colour = tipo, linetype = quem)) + geom_line(linewidth = 1, na.rm = TRUE) +
      geom_point(data = d[ano == x$y & quem == "Selecção"], size = 3, na.rm = TRUE) +
      scale_colour_manual(values = c("Contratações" = VERDE, "Saídas" = VERMELHO), name = NULL) +
      scale_linetype_manual(values = c("Selecção" = "solid", "Nacional" = "22"), name = NULL) +
      scale_x_continuous(breaks = 2016:2025) + scale_y_continuous(limits = c(0, NA)) +
      labs(x = NULL, y = "por 100 trabalhadores") + tema + theme(panel.grid.major.y = element_line(colour = "#e5e9e7"))
  }, res = 96)

  ano_fluxo <- reactive(max(2016L, sel()$y))
  output$e_comp_t <- renderText(paste0("Tipos de contratação e saída, ", ano_fluxo(), " (por 100 trabalhadores)"))
  output$e_comp <- renderPlot({
    x <- sel(); y <- ano_fluxo()
    d <- data.table(kind = names(FLOWLAB), lab = unname(FLOWLAB))
    d[, `:=`(v = sapply(kind, taxa, y = y, s = x$s, p = x$p), vn = sapply(kind, taxa, y = y, s = "T", p = "T"))]
    d[, grupo := ifelse(substr(kind, 1, 1) == "h", "Contratações", "Saídas")]
    d[, lab := factor(lab, levels = rev(FLOWLAB))]
    ggplot(d, aes(y = lab)) + geom_col(aes(x = v, fill = grupo), width = .65, na.rm = TRUE) +
      { if (!nacional()) geom_point(aes(x = vn), shape = "|", size = 8, colour = TINTA, na.rm = TRUE) } +
      geom_text(aes(x = 0, label = ""), na.rm = TRUE) +
      geom_text(aes(x = pmax(v, vn, na.rm = TRUE), label = num(v, 1)), hjust = -.3, size = 3.8, na.rm = TRUE) +
      scale_fill_manual(values = c("Contratações" = VERDE, "Saídas" = VERMELHO), name = NULL) +
      scale_x_continuous(expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = NULL) + tema
  }, res = 96)

  output$e_rank_t <- renderText(paste0("Rotatividade por sector: ", if (input$prov == "T") "Moçambique" else PROV[[input$prov]], ", ", ano_fluxo()))
  output$e_rank <- renderDT({
    x <- sel(); y <- ano_fluxo()
    d <- rbindlist(lapply(names(SEC), function(c) {
      u <- univ1(y, c, x$p)$emp; if (!length(u) || is.na(u)) return(NULL)
      h <- taxa("h_all", y, c, x$p); s <- taxa("s_all", y, c, x$p)
      data.table(Sector = SEC[[c]], `Pessoas declaradas` = round(u / 10) * 10,
                 `Contratações /100` = round(h, 1), `Saídas /100` = round(s, 1), `Saldo /100` = round(h - s, 1))
    }))
    datatable(d, rownames = FALSE, options = list(pageLength = 20, dom = "t", order = list(list(2, "desc")),
              language = list(emptyTable = "Sem dados"))) |>
      formatRound(2, 0, mark = " ") |> formatRound(3:5, 1, mark = " ", dec.mark = ",") |>
      formatStyle("Sector", target = "row", backgroundColor = styleEqual(if (x$s == "T") "" else SEC[[x$s]], "#fbefb8"))
  })

  # ======== POR DISTRITO (comum aos dois separadores) ========
  dados_dist <- function(ind) {
    x <- sel(); y0 <- max(2015L, x$y - 5L)
    d <- A$dist[ano == x$y & sec == x$s & (x$p == "T" | prov == x$p)]
    if (ind == "cresc") {
      b <- A$dist[ano == y0 & sec == x$s, .(dist, base = pessoas)]
      d <- merge(d, b, by = "dist", all.x = TRUE)[, valor := if (x$y > y0) 100 * (pessoas / base - 1) else NA_real_]
    } else d[, valor := get(ind)]
    d[, lab := paste0(A$lab$dist[dist], if (x$p == "T") paste0(" (", PROV[prov], ")") else "")]
    if (x$p == "T") d <- d[!is.na(pessoas)][order(-pessoas)][1:min(20, .N)]
    d[order(-is.na(valor), valor)]
  }
  for (pref in c("e", "w")) local({
    pf <- pref
    output[[paste0(pf, "_dist_t")]] <- renderText({
      x <- sel(); paste0("Por distrito: ", if (x$p == "T") "os 20 distritos com mais emprego" else PROV[[x$p]],
                         if (x$s == "T") "" else paste0(", ", tolower(SEC[[x$s]])), ", ", x$y)
    })
    output[[paste0(pf, "_dist_n")]] <- renderText({
      x <- sel(); ind <- input[[paste0(pf, "_dind")]]
      paste0("Distrito do estabelecimento (onde as pessoas trabalham). ",
             switch(ind, pessoas = "Pessoas declaradas na LRN.",
                    cresc = paste0("Variação das pessoas declaradas entre ", max(2015L, x$y - 5L), " e ", x$y, "; inclui o efeito da melhoria da resposta."),
                    sal_mediano = "Remuneração total mensal mediana, por conta de outrem a tempo inteiro (MT).",
                    pct_mulheres = "% de mulheres entre as pessoas declaradas.", pct_superior = "% de pessoas com ensino superior."),
             " Distritos sem barra (x): suprimidos por confidencialidade.",
             if (x$p == "T") " Escolha uma província para ver todos os seus distritos." else "")
    })
    output[[paste0(pf, "_dist")]] <- renderPlot({
      ind <- input[[paste0(pf, "_dind")]]; if (is.null(ind)) ind <- "pessoas"
      d <- dados_dist(ind); if (!nrow(d)) return(vazio())
      d[, lab := factor(lab, levels = unique(lab))]
      fmt <- switch(ind, pessoas = n10, cresc = function(v) pct(v), sal_mediano = mt,
                    function(v) ifelse(is.na(v), "x", paste0(num(v, 1), "%")))
      d[, txt := ifelse(is.na(valor), "x", fmt(valor))]
      ggplot(d, aes(x = fcoalesce(valor, 0), y = lab)) +
        geom_col(aes(fill = ifelse(fcoalesce(valor, 0) < 0, VERMELHO, VERDE)), width = .7) + scale_fill_identity() +
        geom_text(aes(x = pmax(fcoalesce(valor, 0), 0), label = txt), hjust = -.08, size = 3.6) +
        geom_vline(xintercept = 0, colour = "#5b6660") +
        scale_x_continuous(labels = eixo_mt, expand = expansion(mult = c(.02, .25))) +
        labs(x = NULL, y = NULL) + tema
    }, height = function() { x <- sel(); n <- if (x$p == "T") 20 else nrow(A$dist[ano == x$y & sec == x$s & prov == x$p]); max(260, 26 * n + 60) }, res = 96)
  })

  # ======== TRABALHADORES ========
  base_ano <- reactive(max(2015L, sel()$y - 5L))
  cresc <- reactive({
    x <- sel(); y0 <- base_ano()
    itens <- if (input$gdim == "sec") names(SEC) else names(PROV)
    rbindlist(lapply(itens, function(c) {
      s <- if (input$gdim == "sec") c else x$s; p <- if (input$gdim == "sec") x$p else c
      a <- univ1(x$y, s, p)$emp; b <- univ1(y0, s, p)$emp
      data.table(cod = c, lab = if (input$gdim == "sec") SEC[[c]] else PROV[[c]], a = a, b = b,
                 g = if (!is.na(a) && !is.na(b)) 100 * (a / b - 1) else NA_real_, gc = cresc_enc(y0, x$y, s, p))
    }))[order(-g)]
  })
  output$w_titulo <- renderText({
    x <- sel(); d <- cresc(); y0 <- base_ano()
    if (x$y == 2015) return(paste0("Emprego formal em ", nome_sel(x$s, x$p), ": ponto de partida do painel"))
    t <- d[!is.na(g)][1]; if (!nrow(t)) return("Crescimento do emprego: sem dados publicáveis")
    paste0("Onde o emprego declarado mais cresceu entre ", y0, " e ", x$y, ": ", t$lab, " (", pct(t$g), ")")
  })
  output$w_k1  <- renderText({ x <- sel(); grande(univ1(x$y, x$s, x$p)$emp) })
  output$w_k2t <- renderText(paste0("Crescimento do emprego declarado ", base_ano(), "–", sel()$y))
  output$w_k2d <- renderText({ x <- sel(); paste("Nos mesmos empregadores:", pct(cresc_enc(base_ano(), x$y, x$s, x$p))) })
  output$w_k2  <- renderText({ x <- sel(); if (x$y == 2015) "x" else pct(100 * (univ1(x$y, x$s, x$p)$emp / univ1(base_ano(), x$s, x$p)$emp - 1)) })
  output$w_k3  <- renderText({ x <- sel(); w <- salario(x$y, x$s, x$p); if (nrow(w)) mt(w$p50) else "x" })
  output$w_k4  <- renderText({ x <- sel(); n10(A$flows[.(x$y, x$s, x$p, "h_new"), n]) })
  output$w_grow_t <- renderText(paste0("Onde o emprego está a crescer, ", base_ano(), "–", sel()$y))
  output$w_grow <- renderPlot({
    x <- sel(); if (x$y == 2015) return(vazio("Escolha um ano posterior a 2015."))
    d <- cresc()[!is.na(g)]; if (!nrow(d)) return(vazio())
    marca <- if (input$gdim == "sec") x$s else x$p
    d[, lab := factor(lab, levels = rev(lab))]
    d[, cor := fifelse(cod == marca, AMARELO, fifelse(g < 0, VERMELHO, VERDE))]
    d[, txt := paste0(pct(g), "  (", ifelse(a >= b, "+", "−"), n10(abs(a - b)), ")")]
    ggplot(d, aes(x = g, y = lab)) + geom_col(aes(fill = cor), width = .7) + scale_fill_identity() +
      geom_vline(xintercept = 0, colour = "#5b6660") +
      geom_point(aes(x = gc), shape = "|", size = 7, colour = TINTA, na.rm = TRUE) +
      geom_text(aes(x = pmax(g, 0), label = txt), hjust = -.05, size = 3.6) +
      scale_x_continuous(labels = function(v) paste0(v, "%"), expand = expansion(mult = c(.08, .8))) +
      labs(x = "Variação das pessoas declaradas (entre parênteses: postos)", y = NULL) + tema
  }, res = 96)
  output$w_trend <- renderPlot({
    x <- sel()
    d <- data.table(ano = ANOS, v = sapply(ANOS, function(y) univ1(y, x$s, x$p)$emp))
    if (all(is.na(d$v))) return(vazio())
    e25 <- d[ano == 2025, v]
    d[, enc := sapply(ano, function(y) if (y == 2025) e25 else e25 / (1 + cresc_enc(y, 2025L, x$s, x$p) / 100))]
    ggplot(d, aes(ano, v)) + geom_line(colour = VERDE, linewidth = 1.2, na.rm = TRUE) + geom_point(colour = VERDE, size = 2, na.rm = TRUE) +
      geom_line(aes(y = enc), colour = "#5b6660", linetype = "22", linewidth = 1, na.rm = TRUE) +
      geom_point(data = d[ano == x$y], colour = VERDE, size = 3.5, na.rm = TRUE) +
      scale_y_continuous(labels = eixo_mt, limits = c(0, NA)) + scale_x_continuous(breaks = seq(2015, 2025, 2)) +
      labs(x = NULL, y = NULL, subtitle = nome_sel(x$s, x$p)) + tema + theme(panel.grid.major.y = element_line(colour = "#e5e9e7"))
  }, res = 96)

  output$w_edu <- renderPlot({
    x <- sel(); grafico_intervalos(salario(x$y, x$s, x$p, "edu"), EDU, if (nacional()) NULL else salario(x$y, "T", "T", "edu"))
  }, res = 96)
  output$w_edu_n <- renderText({
    x <- sel(); w <- salario(x$y, x$s, x$p, "edu"); a <- w[cat == "5", p50]; b <- w[cat == "4", p50]
    if (length(a) && length(b)) paste0("Com ensino superior ganha-se, em mediana, ", num(a / b, 1), " vezes mais do que com o secundário completo.") else ""
  })
  output$w_prov_t <- renderText(paste0("Quanto se paga, por província", if (input$sec == "T") "" else paste0(": ", tolower(SEC[[input$sec]]))))
  output$w_prov <- renderPlot({
    x <- sel()
    cur <- rbindlist(lapply(names(PROV), function(p) salario(x$y, x$s, p)[, cat := p]))
    nat <- salario(x$y, x$s, "T")
    if (!nrow(cur)) return(vazio())
    grafico_intervalos(cur, PROV, if (nrow(nat)) data.table(cat = names(PROV), p50 = nat$p50) else NULL, ordenar = TRUE)
  }, res = 96)

  occ_chave <- reactive({ x <- sel(); if (x$s != "T" && x$p != "T") list(s = x$s, p = "T", nota = TRUE) else list(s = x$s, p = x$p, nota = FALSE) })
  output$w_occ_n <- renderText({
    k <- occ_chave(); x <- sel()
    paste0(x$y, ", ", nome_sel(k$s, k$p), ". Só aparecem profissões com dados suficientes; as restantes estão suprimidas.",
           if (k$nota) " A combinação sector × província é demasiado fina para profissões: mostra-se o sector em todo o país." else "")
  })
  output$w_occ <- renderDT({
    x <- sel(); k <- occ_chave()
    d <- A$occ4[ano == x$y & sec == k$s & prov == k$p][order(-p50)]
    d <- d[, .(`Profissão` = A$lab$prof[prof], `Código` = prof, `1.º quartil (MT)` = round(p25, -1),
               `Mediana (MT)` = round(p50, -1), `3.º quartil (MT)` = round(p75, -1), Pessoas = round(n, -1))]
    datatable(d, rownames = FALSE, options = list(pageLength = 15, order = list(list(3, "desc")),
              language = list(search = "Procurar profissão:", emptyTable = "Nenhuma profissão publicável",
                              info = "_START_–_END_ de _TOTAL_", paginate = list(previous = "Anterior", `next` = "Seguinte"),
                              lengthMenu = "Mostrar _MENU_"))) |>
      formatRound(3:6, 0, mark = " ") |> formatStyle("Mediana (MT)", fontWeight = "bold")
  })

  output$w_ten <- renderPlot({
    x <- sel(); p <- if (x$s != "T" && x$p != "T") "T" else x$p
    d <- A$cross[ano == x$y & sec == x$s & prov == p]
    if (!nrow(d)) return(vazio())
    d[, `:=`(ten = as.integer(ten), Escolaridade = factor(EDUS[edu], levels = rev(EDUS)))]
    ggplot(d, aes(ten, p50, colour = Escolaridade)) + geom_line(linewidth = 1.3) + geom_point(size = 2.5) +
      geom_text(data = d[, .SD[which.max(ten)], by = edu], aes(label = Escolaridade), hjust = -.1, size = 3.6, show.legend = FALSE) +
      scale_colour_manual(values = setNames(rev(RAMPA(6)[2:6]), rev(EDUS)), name = NULL) +
      scale_x_continuous(breaks = 0:4, labels = c("<1", "1–2", "3–5", "6–10", "11+"), expand = expansion(mult = c(.03, .28))) +
      scale_y_continuous(labels = eixo_mt, limits = c(0, NA)) + labs(x = "Anos na empresa", y = "MT por mês") +
      tema + theme(legend.position = "none", panel.grid.major.y = element_line(colour = "#e5e9e7"))
  }, res = 96)

  output$w_ladder <- renderPlot({
    d <- copy(A$ladder)[order(-n)][1:min(8, .N)]
    d[, lab := factor(paste0(OCC[de], " → ", OCC[para]), levels = rev(paste0(OCC[de], " → ", OCC[para])))]
    ggplot(d, aes(n, lab)) + geom_col(fill = VERDE, width = .65) +
      geom_text(aes(label = paste0(n10(n), "  ", pct(vs))), hjust = -.08, size = 3.6) +
      scale_x_continuous(expand = expansion(mult = c(0, .35)), labels = eixo_mt) + labs(x = "Promoções (2016–2025)", y = NULL) + tema
  }, res = 96)

  vs_ev <- function(e) { x <- sel(); v <- A$pchg[evento == e & ano == x$y, med]; if (length(v)) pct(v) else paste(pct(A$pcall[evento == e, med]), "(2016–25)") }
  output$w_c1 <- renderText(vs_ev("mudanca_emprego")); output$w_c2 <- renderText(vs_ev("promocao"))
  output$w_c3 <- renderText(vs_ev("permanencia")); output$w_c4 <- renderText(vs_ev("despromocao"))

  periodo <- reactive(if (sel()$y <= 2020) "2016-2020" else "2021-2025")
  output$w_mob_t <- renderText(if (input$sec == "T") "Mudanças entre sectores mais frequentes" else paste0("Para onde vão os que saem de ", tolower(SEC[[input$sec]])))
  output$w_mob_n <- renderText(paste0("Pessoas que mudaram de empregador, ", sub("-", "–", periodo()), ", todo o país.",
                                      if (input$sec != "T") " Percentagem dos destinos publicáveis." else ""))
  output$w_mob <- renderPlot({
    m <- A$mat[per == periodo()]
    if (input$sec == "T") {
      d <- m[orig != dest & !is.na(n)][order(-n)][1:8]
      d[, lab := factor(paste0(SEC[orig], " → ", SEC[dest]), levels = rev(paste0(SEC[orig], " → ", SEC[dest])))]
      d[, txt := n10(n)]; d[, cor := VERDE]
    } else {
      d <- m[orig == input$sec]; tot <- sum(d$n, na.rm = TRUE); d <- d[!is.na(n)][order(-n)][1:min(8, .N)]
      if (!nrow(d)) return(vazio())
      d[, lab := factor(ifelse(dest == orig, "Mesmo sector", SEC[dest]), levels = rev(ifelse(dest == orig, "Mesmo sector", SEC[dest])))]
      d[, txt := paste0(num(100 * n / tot, 1), "%")]; d[, cor := ifelse(dest == orig, AMARELO, VERDE)]
    }
    ggplot(d, aes(n, lab)) + geom_col(aes(fill = cor), width = .65) + scale_fill_identity() +
      geom_text(aes(label = txt), hjust = -.1, size = 3.6) +
      scale_x_continuous(expand = expansion(mult = c(0, .2)), labels = eixo_mt) + labs(x = "Pessoas", y = NULL) + tema
  }, res = 96)

  output$w_pr_t <- renderText(paste0("Promoções por grupo profissional, ", sel()$y))
  output$w_pr <- renderPlot({
    d <- A$prate[ano == sel()$y]; if (!nrow(d)) return(vazio("Sem promoções em 2015 (primeiro ano do painel)."))
    d[, lab := factor(OCC[occ], levels = rev(OCC))]
    ggplot(d, aes(taxa, lab)) + geom_col(fill = VERDE, width = .65) + geom_text(aes(label = num(taxa, 1)), hjust = -.2, size = 3.6) +
      scale_x_continuous(expand = expansion(mult = c(0, .15))) + labs(x = "por 100 trabalhadores", y = NULL) + tema
  }, res = 96)

  # ======== SOBRE ========
  output$d_val <- renderTable({
    v <- A$meta$validacao; if (is.null(v)) return(NULL)
    st <- A$meta$parou
    d <- merge(v, st, by = "ano", all.x = TRUE)
    setnames(d, c("Ano", "Contratações LRN", "verdade", "Saídas LRN", "verdade ", "Entre empregadores LRN", "verdade  ",
                  "Promoções LRN", "verdade   ", "Empregadores que deixaram de submeter"))
    d[, Ano := as.character(Ano)]; d
  }, digits = 1, dec = ",")
  output$d_gval <- renderText({
    g <- A$meta$gval; if (is.null(g)) return("")
    paste0("Crescimento do emprego 2020–2025 (nacional): declarado na LRN ", pct(g[["declarado"]]), "; nos mesmos empregadores ",
           pct(g[["encadeado"]]), "; verdadeiro ", pct(g[["verdadeiro"]]), ".")
  })
}

shinyApp(ui, server)
