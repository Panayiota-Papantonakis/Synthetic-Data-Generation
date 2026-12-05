###' #### Generating Multivariate Data
###' Panayiota Papantonakis
###' Given a dataset with 2 continuous variables, n1 and n2, 2 categorical variables, c1 and c2, and one count variable, p1, we aim to generate new data using model-based bootstrapping methods while preserving the conditional relationships between the variables.
###' ===============================================
library(readr)
dt1 <- read_csv("dt1.csv")

###' Checking Probability Distributions of c2 and c1|c2:

p_c2 <- prop.table(table(dt1$c2))
p_c2

p_c1_given_c2 <- prop.table(table(dt1$c2, dt1$c1), margin = 1)
p_c1_given_c2

###' DATA GENERATION: c1, c2
set.seed(8)

n = 10000
c2_new = sample(names(p_c2), size = n, replace = TRUE, prob = p_c2)

c1_new = integer(n)
for (i in names(p_c2)) {
  index = which(c2_new==i)
  probs = p_c1_given_c2[i,]
  c1_new[index] = sample(as.integer(colnames(p_c1_given_c2)), size = length(index), replace = TRUE, prob = probs)
}

newdata1 = data.frame(c1=c1_new, c2 = as.integer(c2_new))

###' DATA GENERATION: n1, n2
newdata1$n1 = NA
newdata1$n2 = NA
n_models = list()

for (a in 0:1) {
  for (b in 0:2) {
    key = paste0("c1=",a,",c2=", b)
    g = dt1[dt1$c1 == a & dt1$c2 ==b, ]
    index = which(newdata1$c1==a & newdata1$c2 == b)
    m = mean(g$n1); v = var(g$n1)
    shape = m^2/v
    rate = m/v
    newdata1$n1[index] = rgamma(length(index), shape = shape, rate = rate)
    fit = lm(n2~n1, data=g)
    sigma = summary(fit)$sigma
    mu = predict(fit, newdata = data.frame(n1 = newdata1$n1[index]))
    newdata1$n2[index] = rnorm(length(index), mean = mu, sd = sigma)
    n_models[[key]] = list(shape = shape, rate = rate, fit = fit, sigma = sigma)
    cat(key, ": shape =", round(shape, 2), " slope =", round(coef(fit)[2], 3),
        " sigma =", round(sigma, 3), "\n")
  }
}

###' DATA GENERATION: p1

library(MASS)
newdata1$p1 = NA
p_models = list()

for (a in 0:1) {
  for (b in 0:2) {
    key = paste0("c1=", a, ",c2=", b)
    g = dt1[dt1$c1 == a & dt1$c2 == b, ]
    index = which(newdata1$c1 == a & newdata1$c2 == b)
    
    # Negative Binomial: p1 depends on log(n1) and n2 
    g$logn1 = log(g$n1)
    fit_p = glm.nb(p1 ~ logn1 + n2, data = g)
    theta = fit_p$theta
    
    # Expected p1 for each generated row, using the new n1 and n2 that was previously generated:.
    newd = data.frame(logn1 = log(newdata1$n1[index]), n2 = newdata1$n2[index])
    mu_p = predict(fit_p, newdata = newd, type = "response")
    
    # Drawing from the negative binomial distribution:
    newdata1$p1[index] = rnbinom(length(index), size = theta, mu = mu_p)
    
    p_models[[key]] = list(fit = fit_p, theta = theta)
    cat(key, ": theta =", round(theta, 2), "\n")
  }
}

summary(newdata1)

write.csv(newdata1, "newdata1.csv", row.names = FALSE)