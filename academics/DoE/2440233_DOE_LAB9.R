# lab assignment 9: main and interaction effects in a 2x2 factorial design
# student id: 2440233

# data description and experimental setup
# question 1: factors fert (low, high) and irr (no, yes) with 3 replicates
# question 2: factors variety (v1, v2) and spacing (s1, s2) with 4 replicates

cat("=== start of lab assignment 9 computations (id: 2440233) ===\n\n")

# question 1

# data entry
fert <- factor(rep(c("Low", "High"), each = 6), levels = c("Low", "High"))
irr  <- factor(rep(c("No", "Yes", "No", "Yes"), each = 3), levels = c("No", "Yes"))
yield1 <- c(26, 23, 29, 22, 20, 24, 20, 25, 31, 38, 37, 34)

q1_df <- data.frame(fert = fert, irr = irr, yield = yield1)

# part a: fit two way anova model
model1 <- aov(yield ~ fert * irr, data = q1_df)
anova1 <- summary(model1)

print("--- question 1(a): anova table ---")
print(anova1)

# part b: hypotheses testing and decisions
alpha <- 0.05
p_fert <- anova1[[1]][["Pr(>F)"]][1]
p_irr  <- anova1[[1]][["Pr(>F)"]][2]
p_int1 <- anova1[[1]][["Pr(>F)"]][3]

print("--- question 1(b): hypotheses and decisions at alpha = 0.05 ---")
cat("1. fertilizer main effect:\n")
cat("   h0: no difference in mean yield between low and high fertilizer doses.\n")
cat("   h1: difference exists in mean yield between low and high fertilizer doses.\n")
cat(sprintf("   p-value = %.5f -> decision: %s\n\n", 
            p_fert, ifelse(p_fert < alpha, "reject h0 (significant effect)", "fail to reject h0 (not significant)")))

cat("2. irrigation main effect:\n")
cat("   h0: no difference in mean yield between irrigation levels (no vs yes).\n")
cat("   h1: difference exists in mean yield between irrigation levels (no vs yes).\n")
cat(sprintf("   p-value = %.5f -> decision: %s\n\n", 
            p_irr, ifelse(p_irr < alpha, "reject h0 (significant effect)", "fail to reject h0 (not significant)")))

cat("3. fertilizer x irrigation interaction effect:\n")
cat("   h0: effect of fertilizer dose does not depend on irrigation level.\n")
cat("   h1: effect of fertilizer dose depends on irrigation level.\n")
cat(sprintf("   p-value = %.5f -> decision: %s\n\n", 
            p_int1, ifelse(p_int1 < alpha, "reject h0 (significant interaction)", "fail to reject h0 (no interaction)")))

# part c: cell and marginal means + interaction plot
cell_means1 <- tapply(q1_df$yield, list(q1_df$fert, q1_df$irr), mean)
fert_means1 <- tapply(q1_df$yield, q1_df$fert, mean)
irr_means1  <- tapply(q1_df$yield, q1_df$irr, mean)

print("--- question 1(c): cell and marginal means ---")
print("cell means (fertilizer x irrigation):")
print(cell_means1)
cat("\nmarginal means for fertilizer:\n")
print(fert_means1)
cat("\nmarginal means for irrigation:\n")
print(irr_means1)

interaction.plot(x.factor = q1_df$irr, 
                 trace.factor = q1_df$fert, 
                 response = q1_df$yield,
                 fun = mean,
                 type = "b", 
                 col = c("blue", "red"), 
                 pch = c(16, 18),
                 legend = TRUE,
                 xlab = "irrigation", 
                 ylab = "mean yield (q/ha)", 
                 trace.label = "fertilizer",
                 main = "interaction plot: fertilizer x irrigation")

print("--- question 1(c): plot interpretation ---")
cat("inference: the non-parallel lines in the interaction plot visually confirm a strong interaction.\n")
cat("at 'no' irrigation, high fertilizer slightly decreases yield (from 26 to 25.33 q/ha).\n")
cat("at 'yes' irrigation, high fertilizer dramatically increases yield (from 22 to 36.33 q/ha).\n")
cat("thus, the effect of fertilizer heavily depends on whether irrigation is applied.\n\n")

# part d: simple effects analysis
print("--- question 1(d): simple effects analysis ---")
model_fert_at_irrNo  <- lm(yield ~ fert, data = q1_df[q1_df$irr == "No", ])
model_fert_at_irrYes <- lm(yield ~ fert, data = q1_df[q1_df$irr == "Yes", ])

model_irr_at_fertLow  <- lm(yield ~ irr, data = q1_df[q1_df$fert == "Low", ])
model_irr_at_fertHigh <- lm(yield ~ irr, data = q1_df[q1_df$fert == "High", ])

cat("1. effect of fertilizer given no irrigation:\n")
print(summary(model_fert_at_irrNo)$coefficients)
cat("2. effect of fertilizer given yes irrigation:\n")
print(summary(model_fert_at_irrYes)$coefficients)
cat("3. effect of irrigation given low fertilizer:\n")
print(summary(model_irr_at_fertLow)$coefficients)
cat("4. effect of irrigation given high fertilizer:\n")
print(summary(model_irr_at_fertHigh)$coefficients)

print("--- question 1(d): conclusion ---")
cat("inference: interpreting main effects alone is highly misleading because the overall main effect of fertilizer\n")
cat("averages out two opposite responses (a slight yield decrease without irrigation and a massive increase with irrigation).\n")
cat("simple effects reveal that high fertilizer is beneficial only in the presence of irrigation.\n\n")


# question 2

# data entry
variety <- factor(rep(c("V1", "V1", "V2", "V2"), each = 4), levels = c("V1", "V2"))
spacing <- factor(rep(c("S1", "S2", "S1", "S2"), each = 4), levels = c("S1", "S2"))
yield2   <- c(40, 42, 41, 39, 46, 47, 45, 48, 44, 45, 43, 46, 50, 51, 49, 52)

q2_df <- data.frame(variety = variety, spacing = spacing, yield = yield2)

# part a: fit two way anova model
model2 <- aov(yield ~ variety * spacing, data = q2_df)
anova2 <- summary(model2)

print("--- question 2(a): anova table ---")
print(anova2)

# part b: main effects and significance
var_means2 <- tapply(q2_df$yield, q2_df$variety, mean)
spc_means2 <- tapply(q2_df$yield, q2_df$spacing, mean)

main_effect_variety <- var_means2["V2"] - var_means2["V1"]
main_effect_spacing <- spc_means2["S2"] - spc_means2["S1"]

p_var2 <- anova2[[1]][["Pr(>F)"]][1]
p_spc2 <- anova2[[1]][["Pr(>F)"]][2]

print("--- question 2(b): main effects & decision at alpha = 0.05 ---")
cat(sprintf("main effect of variety (v2 - v1) = %.2f q/ha\n", main_effect_variety))
cat(sprintf("variety p-value = %.5e -> decision: %s\n\n", 
            p_var2, ifelse(p_var2 < alpha, "reject h0 (statistically significant)", "fail to reject h0")))

cat(sprintf("main effect of spacing (s2 - s1) = %.2f q/ha\n", main_effect_spacing))
cat(sprintf("spacing p-value = %.5e -> decision: %s\n\n", 
            p_spc2, ifelse(p_spc2 < alpha, "reject h0 (statistically significant)", "fail to reject h0")))

# part c: interaction assessment and main effects interpretation
cell_means2 <- tapply(q2_df$yield, list(q2_df$variety, q2_df$spacing), mean)
spacing_diff_V1 <- cell_means2["V1", "S2"] - cell_means2["V1", "S1"]
spacing_diff_V2 <- cell_means2["V2", "S2"] - cell_means2["V2", "S1"]
p_int2 <- anova2[[1]][["Pr(>F)"]][3]

print("--- question 2(c): interaction & justification ---")
cat(sprintf("spacing effect for variety v1 (s2 - s1) = %.2f q/ha\n", spacing_diff_V1))
cat(sprintf("spacing effect for variety v2 (s2 - s1) = %.2f q/ha\n", spacing_diff_V2))
cat(sprintf("interaction p-value = %.5f -> decision: %s\n\n", 
            p_int2, ifelse(p_int2 < alpha, "reject h0", "fail to reject h0 (no significant interaction)")))

print("--- question 2(c): conclusion ---")
cat("inference: yes, it is appropriate to interpret the main effects in this experiment.\n")
cat("reasoning: the interaction term is not statistically significant (p = 1.00), and the simple spacing effect\n")
cat("is identical (+6 q/ha) for both varieties. because the factors act additively and independently,\n")
cat("the overall main effects accurately reflect the response across all conditions.\n")

# conclusion summary
# question 1 shows significant interaction: fertilizer needs irrigation to be effective.
# question 2 shows additive main effects with no interaction: wide spacing and variety v2 independently increase yield.

cat("\n=== end of lab assignment 9 computations ===\n")