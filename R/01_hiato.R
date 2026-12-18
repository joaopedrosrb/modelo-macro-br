# Hiato do produto: PIB trimestral do IBGE e produto potencial pelo filtro HP
# Rode a partir da raiz do projeto (modelo-macro-br).

library(sidrar)
library(ggplot2)

# 1. Dados -------------------------------------------------------------------
# Tabela 1621: PIB a preços de mercado, índice de volume com ajuste sazonal
# (média de 1995 = 100). A série começa em 1996T1.
pib <- get_sidra(api = "/t/1621/n1/all/v/584/p/all/c11255/90707")

codigo <- pib[["Trimestre (Código)"]]          # ex.: "199601"
ano    <- as.integer(substr(codigo, 1, 4))
tri    <- as.integer(substr(codigo, 5, 6))
y      <- pib[["Valor"]]

# O filtro exige uma série sem buracos e em ordem
stopifnot(!anyNA(y), all(diff(ano * 4 + tri) == 1))

# 2. Produto potencial ---------------------------------------------------------
# Filtro HP: a tendência resolve (I + lambda * D'D) * tendencia = serie,
# em que D calcula as segundas diferenças.
filtro_hp <- function(x, lambda = 1600) {
  n <- length(x)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), x))
}

potencial <- exp(filtro_hp(log(y)))

# 3. Tabela ----------------------------------------------------------------------
# Hiato em % do potencial: positivo = economia acima do potencial
hiato <- data.frame(
  Trimestre = paste0(ano, "T", tri),
  PIB       = y,
  Potencial = round(potencial, 2),
  Hiato     = round(100 * (y / potencial - 1), 2)
)

# Separador ";" e vírgula decimal: abre direto no Excel em português.
# Para ler no R: read.csv2("dados/hiato.csv")
write.csv2(hiato, "dados/hiato.csv", row.names = FALSE, quote = FALSE)

# 4. Gráfico -----------------------------------------------------------------------
dados_graf <- transform(hiato, data = ano + (tri - 1) / 4)

grafico <- ggplot(dados_graf, aes(data, Hiato, fill = Hiato >= 0)) +
  geom_col(width = 0.19) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey25") +
  scale_fill_manual(
    values = c("TRUE" = "#2a78d6", "FALSE" = "#e34948"),
    breaks = c("TRUE", "FALSE"),
    labels = c("Acima do potencial", "Abaixo do potencial")
  ) +
  scale_x_continuous(breaks = seq(1996, max(ano), by = 2), expand = expansion(add = 0.4)) +
  scale_y_continuous(breaks = seq(-20, 20, by = 2)) +
  labs(
    title = "Hiato do produto no Brasil",
    subtitle = paste0("% do produto potencial, ", hiato$Trimestre[1], " a ", tail(hiato$Trimestre, 1)),
    x = NULL, y = "Hiato (%)", fill = NULL,
    caption = paste(
      "Fonte: IBGE (SIDRA, tabela 1621). Potencial estimado com filtro HP (lambda = 1600).",
      "Os últimos trimestres são os mais sujeitos a revisão."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.caption = element_text(colour = "grey40", hjust = 0),
    plot.caption.position = "plot",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top",
    legend.justification = "left"
  )

ggsave("graficos/hiato.png", grafico, width = 11, height = 5.5, dpi = 150, bg = "white")

# No VS Code, mostra a tabela e o gráfico em abas
if (interactive()) {
  View(hiato)
  print(grafico)
}
