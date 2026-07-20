#### Bibliotecas
library(animation)
library(dplyr)
library(ggplot2)
library(purrr)


#### Funções
new <- function(old) {
    if (old == -5 || old == 5) {
        if (old == -5) {
            new <- sample(c(0, 1), 1)
        } else {
            new <- sample(c(-1, 0), 1)
        }
    } else {
        new <- sample(c(-1, 0, 1), 1)
    }
    old + new
}

# obtem os vizinhos adjacentes do ponto
zona_risco <- function(x, y) {
    adjacente <- expand.grid(x = -1:1, y = -1:1)

    # removendo o proprio ponto, ja que ele não está suscetível a doença pos já esta doente
    adjacente <- adjacente[!(adjacente$x == 0 & adjacente$y == 0), ]

    zona_perigo <- data.frame(
        x = adjacente$x + x,
        y = adjacente$y + y
    )
    zona_perigo
}


# individuo possui uma coordenada (x, y), indo de (-5, 5) tanto para x quanto para y
# individuo so pode se mover 1 unidade por tempo, ou seja, somente se move para as casas adjacentes
# com mesma probabilidade de ir para qualquer direção
# não pode ultrapassar o limite do mapa
mapa <- expand.grid(x = seq(-5, 5, by = 0.5), y = seq(-5, 5, by = 0.5))
attach(mapa)


# criando matriz de historico dos pontos


for (t in seq_len(tempo)) {
    for (p in seq_len(n_pontos)) {
        atual_x <- historico[[p]][[t]][[1]]
        atual_y <- historico[[p]][[t]][[2]]

        novo_x <- new_x(atual_x)
        novo_y <- new_y(atual_y)

        estado <- historico[[p]][[t]][[3]]

        historico[[p]][[t + 1]] <- c(atual_x + novo_x, atual_y + novo_y, estado)
    }
}


saveHTML({
    for (t in seq_len(tempo)) {
        plot(
            x = historico[[1]][[t]][[1]],
            y = historico[[1]][[t]][[2]],
            xlab = "x",
            ylab = "y",
            xlim = c(-6, 6),
            ylim = c(-6, 6),
            col = ifelse(historico[[1]][[t]][[3]] == 1, "red", "black"),
            pch = ifelse(historico[[1]][[t]][[3]] == 1, 2, 1),
            cex = 1.3
        )

        points(
            x = historico[[2]][[t]][[1]],
            y = historico[[2]][[t]][[2]],
            col = ifelse(historico[[2]][[t]][[3]] == 1, "red", "black"),
            pch = ifelse(historico[[2]][[t]][[3]] == 1, 2, 1),
            cex = 1.3
        )
    }
})

# tenho que deixar o dataframe no fromato longo,

# tempo   ponto     x     y     estado
# 1         1       2     03      1
# 1         2       0     2       0
# ...

# porque assim consigo dar um filter(estado == 1)), e acessar todos os valores de X e Y com o
# select e desta forma calcuular a zona de perigo para os outros pontos.

tempo <- 3
n_pontos <- 5

inicial <- expand.grid(tempo = 1, ponto = 1:n_pontos)
inicial$x <- inicial$y <- inicial$doente <- NA

historico <- expand.grid(tempo = 2:tempo, ponto = 1:n_pontos)
historico <- historico[order(historico$t), ]
historico$x <- historico$y <- historico$doente <- NA

# condição inicial
set.seed(123)
inicial <- inicial |>
    mutate(doente = c(rbinom(n_pontos, 1, 0.1))) |>
    mutate(x = c(sample(-5:5, n_pontos)), y = sample(-5:5, n_pontos))

historico <- rbind(inicial, historico)

for (t in seq_len(tempo - 1)) {
    # criando um mapa para identificar as linhas que devem ser alteradas no tempo atual
    # ou seja, quando o tempo é 1, buscamos todas as linhas para todos os pontos cujo tempo
    # seja 1, quando o tempo for 2, esse vetor de TRUE e FALSE indica quais linhas do dataframe
    # correspondem ao tempo 2, e assim por diante
    old_t <- historico$tempo == t
    new_t <- historico$tempo == t + 1

    # para coluna x, seleciona somente as linhas cujo tempo é igual a t
    # após isso, a nova posição x é calculada
    historico[new_t, "x"] <- as.double(historico[old_t, "x"] |> lapply(new))

    historico[new_t, "y"] <- as.double(historico[old_t, "y"] |> lapply(new))

    historico |>
        filter(tempo == t) |>
        select(x, y) |>
        lappy(zona_risco())
}


historico |>
    filter(tempo == 1) |>
    filter(doente == 1) |>
    select(x, y) |>
    pmap(\(x, y) zona_risco(x, y))

#
historico[4, "doente"] <- 1




historico |>
    filter(tempo == 1) |>
    semi_join(zona_risco, by = c("x", "y"))

historico |>
    filter(tempo == 1) |>
    ggplot(aes(x = x, y = y)) +
    geom_point(aes(col = as.factor(doente)), size = 3) +
    scale_color_manual(values = c("0" = "black", "1" = "red")) +
    scale_x_continuous(breaks = -5:5, limits = c(-5, 5)) +
    scale_y_continuous(breaks = -5:5, limits = c(-5, 5)) +
    theme_bw() +
    labs(color = "Doente")
