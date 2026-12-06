library(faraway)
library(nlme)
library(ggplot2)

data(fruitfly)
fly <- fruitfly

# Наша финальная модель
M10_final <- gls(
  longevity ~ thorax + activity,
  weights = varComb(varIdent(form = ~1 | activity), varFixed(~thorax)),
  method  = "REML",
  data    = fly
)

# Линейка предиктора для предсказаний
levels_act <- levels(fly$activity)

newdata <- fly %>% group_by(activity) %>%
  do(data.frame(thorax = seq(min(.$thorax), max(.$thorax), length.out = 100)))

####### Непараметрический бутстреп ##############

# Использовать параметрический бутстреп для такой сложной модели - плохая идея!

set.seed(123)
B <- 1000

# Матрица-заготовка
pred_boot <- matrix(NA, nrow = B, ncol = nrow(newdata))
n_ok <- 0


# Циклы ресамплинга #####################
for (i in 1:B) {
  # Ключевая строка: ресэмплируем СТРОКИ с возвращением
  idx <- sample(nrow(fly), size = nrow(fly), replace = TRUE) #Номера строк, которые попадают в выборку ресамплинга
  fly_b <- fly[idx, ] #Собственно ресамплинг строк

  # Вписываем модель в новую выборку
  fit_b <- try( #Это чисто программерский ход, чтобы цикл не падал, при ошибке
    gls(
      longevity ~ thorax + activity,
      weights = varComb(varIdent(form = ~1 | activity), varFixed(~thorax)),
      method  = "REML",
      data    = fly_b
    ),
    silent = TRUE
  )

  if (inherits(fit_b, "try-error")) next

  n_ok <- n_ok + 1
  pred_boot[n_ok, ] <- predict(fit_b, newdata = newdata)
}
###########################


# Обрезаем матрицу до числа успешных повторов
# Важно! Модель сложная поэтому не всегда модель будет сходиться для новых комбинаций данных

pred_boot <- pred_boot[seq_len(n_ok), , drop = FALSE]

# Число успешных ресамплингов
n_ok


# Находим границы доверительного коридора
ci_low  <- apply(pred_boot, 2, quantile, probs = 0.025, na.rm = TRUE)
ci_high <- apply(pred_boot, 2, quantile, probs = 0.975, na.rm = TRUE)


# Рисуем график

newdata$fit     <- predict(M10_final, newdata = newdata)
newdata$ci_low  <- ci_low
newdata$ci_high <- ci_high

Pl_CI_bootstrap <-
ggplot() +
  geom_point(data = fly,
             aes(thorax, longevity, color = activity),
             alpha = 0.5, size = 1.5) +
  geom_ribbon(data = newdata,
              aes(thorax, ymin = ci_low, ymax = ci_high, fill = activity, color= activity),
              alpha = 0.25) +
  geom_line(data = newdata,
            aes(thorax, fit, color = activity),
            linewidth = 1) +
  labs(x = "Thorax", y = "Longevity")

#######Строим по стандартному шаблону #####################

new_data <- fly %>% group_by(activity) %>%
  do(data.frame(thorax = seq(min(.$thorax), max(.$thorax), length.out = 100)))

X <- model.matrix(~ thorax + activity, data = new_data)
b <- coef(M10_final)

new_data$fitted <- X%*%b

new_data$SE <- sqrt(diag(X %*% vcov(M10_final) %*% t(X)))

Pl_CI_usual <-
ggplot(new_data, aes(x = thorax, y = fitted, color = activity)) +
  geom_line() +
  geom_ribbon(aes(ymin = fitted - 2 * SE,
                  ymax = fitted + 2 * SE,
                  fill = activity), alpha = 0.5) +
  geom_point(data = fly, aes(x = thorax, y = longevity))


library(cowplot)

plot_grid(Pl_CI_bootstrap, Pl_CI_usual)
