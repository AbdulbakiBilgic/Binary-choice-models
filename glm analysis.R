# ==============================================================================
# Clear environment and graphics
rm(list = ls()); cat("\f"); graphics.off()
# ==============================================================================
# ==============================================================================
# load necessities:
library(tidyverse); library(DHARMa); library(sjPlot); library(vip); library(Epi)
library(emmeans)
# ==============================================================================
theme_set(theme_bw())
# ==============================================================================
# load your data:
d <- carData::TitanicSurvival |> filter(!(is.na(age)))
# ==============================================================================
# fit the binary model:
formula = survived ~ sex + age + passengerClass
m       <- glm(formula, data = d, family = binomial)
# ==============================================================================
# predictor variables:
predictor_vars <- names(d)[sapply(d, is.factor)]
predictor_vars <- setdiff(predictor_vars, "survived")

for (var in predictor_vars) {
  cat("\n", paste(rep("=", 80), collapse=""), "\n")
  cat(" EMMeans (type = 'link', infer = TRUE) for variable:", var, "\n")
  cat(paste(rep("-", 80), collapse=""), "\n\n")
  
  fmla <- as.formula(paste0("~", var))
  
  # EMMeans table:
  emms <- emmeans(m, specs = fmla, type = "link", infer = TRUE)
  print(emms)
  
  cat("\n", paste(rep("-", 80), collapse=""), "\n")
  cat(" Odds Ratios (selected contrasts) for variable:", var, "\n")
  cat(paste(rep("-", 80), collapse=""), "\n\n")
  
  # Select desired contrasts:
  if (var == "sex") {
    contr <- contrast(emms,
                      method = list("female - male" = c(1, -1)),
                      infer  = c(TRUE, TRUE))
  } else if (var == "passengerClass") {
    contr <- contrast(emms,
                      method = list(
                        "1st - 2nd" = c(1, -1,  0),
                        "1st - 3rd" = c(1,  0, -1),
                        "2nd - 3rd" = c(0,  1, -1)
                      ),
                      infer = c(TRUE, TRUE))
  }
  # Odds ratio table:
  contr <- contr %>%
    as.data.frame() %>%
    mutate(
      OR      = exp(estimate),
      OR.LCL  = exp(asymp.LCL),
      OR.UCL  = exp(asymp.UCL)
    ) %>%
    select(contrast, OR, OR.LCL, OR.UCL, z.ratio, p.value)
  
  print(contr, row.names = FALSE)
  
  cat("\n", paste(rep("=", 80), collapse=""), "\n")
}
# ==============================================================================
