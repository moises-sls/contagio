library(animation)


mapa <- expand.grid(x = seq(-3, 3, by = 0.5), y = seq(-3, 3, by = 0.5))
attach(mapa)

plot(x, y)

# individuo possui uma coordenada (x, y), indo de (-3, 3) tanto para x quanto para y
# individuo so pode se mover 1 unidade por tempo, ou seja, somente se move para as casas adjacentes
# com mesma probabilidade de ir para qualquer direção
# não pode ultrapassar o limite do mapa

new_x <- function(old_x) {
    if (old_x == -3 || old_x == 3) {
        if (old_x == -3) {
            x <- sample(c(0, 1), 1)
        } else {
            x <- sample(c(-1, 0), 1)
        }
    } else {
        x <- sample(c(-1, 0, 1), 1)
    }
    x
}

new_y <- function(old_y) {
    if (old_y == -3 || old_y == 3) {
        if (old_y == -3) {
            y <- sample(c(0, 1), 1)
        } else {
            y <- sample(c(-1, 0), 1)
        }
    } else {
        y <- sample(c(-1, 0, 1), 1)
    }
    y
}

tempo <- 100

historico <- data.frame(x = numeric(tempo), y = numeric(tempo))

# posição inicial
historico[1, 1] <- 0
historico[1, 2] <- 0


# tenho que ajeitar os indices, da forma atual a posição 11 é calculada mas não
# é mostrada porque o tempo so vai ate 10
for (t in seq_len(tempo)) {
    novo_x <- new_x(historico[t, 1])
    novo_y <- new_y(historico[t, 2])

    historico[t + 1, 1] <- historico[t, 1] + novo_x
    historico[t + 1, 2] <- historico[t, 2] + novo_y

    x <- historico[t + 1, 1]
    y <- historico[t + 1, 2]
}


saveHTML({
    for (t in seq_len(tempo)) {
        plot(historico[t, ], xlim = c(-3, 3), ylim = c(-3, 3))
        points(historico[t, ], col = "red", pch = 2)
    }
})

distancia <- function(x, y) {
    1
}
