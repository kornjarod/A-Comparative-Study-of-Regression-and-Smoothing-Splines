# Load Packages -----------------------------------------------------------
library(tidyverse)
library(splines)
library(splines2)
library(npreg)
library(animation)
library(RColorBrewer)
library(mgcv)
library(gt)

# Choosing a Degree for the Splines ---------------------------------------
#---- Simulate Data -----------------------------------------------------------
rm(list = ls())
graphics.off()

fn = function(x) {
  5*x^4*(x+1)*(x-1)-5
}

set.seed(17)

df = 5
n = 500
rnorm
x = runif(n,-1.25,1.25)
sort.x = sort(x)
sort.y = rnorm(n,fn(sort.x),0.75)
x.lab = "X"
y.lab = "Y"

#---- Plot Splines with Degrees 1-4 ----------------------------------------------------------
par(mfrow = c(2,2))

#---- Linear Spline
b_matrix = bsp(sort.x, df = df, degree = 1)
knots = attr(b_matrix, 'knots')
spline = lm(sort.y ~ b_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Linear Spline", cex.main = 2, bty = 'l')
abline(v = knots, lty = 2, col = 'lightskyblue1')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred$fit, lwd = 2, col = "black")

#---- Quadratic Spline
b_matrix = bsp(sort.x, df = df+1, degree = 2)
knots = attr(b_matrix, 'knots')
spline = lm(sort.y ~ b_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Quadratic Spline",cex.main = 2,  bty = 'l')
abline(v = knots, lty = 2, col = 'lightskyblue1')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred$fit, lwd = 2, col = "black")

#---- Cubic Spline
b_matrix = bsp(sort.x, df = df+2, degree = 3)
knots = attr(b_matrix, 'knots')
spline = lm(sort.y ~ b_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Cubic Spline", cex.main = 2, bty = 'l')
abline(v = knots, lty = 2, col = 'lightskyblue1')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred$fit, lwd = 2, col = "black")

#---- Quartic Spline
b_matrix = bsp(sort.x, df = df+3, degree = 4)
knots = attr(b_matrix, 'knots')
spline = lm(sort.y ~ b_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Quartic Spline", cex.main = 2, bty = 'l')
abline(v = knots, lty = 2, col = 'lightskyblue1')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred$fit, lwd = 2, col = "black")

#---- Animation of Spline Degrees ----------------------------------------------------------

dgList = c(1,2,3,4,5,10,20,40,60)
saveGIF({
  for(i in 1:length(dgList))
  {
    b_matrix = bsp(sort.x, df = df-1+dgList[i], degree = dgList[i])
    knots = attr(b_matrix, 'knots')
    spline = lm(sort.y ~ b_matrix)
    pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
    se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab, 
         main = paste("Spline with Degree = ",dgList[i]), cex.main = 3, bty = 'l')
    abline(v = knots, lty = 2, col = 'lightskyblue1')
    polygon(x = c(sort.x, rev(sort.x)),
            y = c(se.bands[,1], rev(se.bands[,2])),
            col = adjustcolor("red",alpha.f = 0.35),
            border = F)
    lines(sort.x, pred$fit, lwd = 2, col = "black")
  }
}, movie.name = "animated_degree.gif", interval = 2, ani.width = 2000, ani.height = 1000
)

dgList = 1:60
saveGIF({
  for(i in 1:length(dgList))
  {
    b_matrix = bsp(sort.x, df = df-1+dgList[i], degree = dgList[i])
    knots = attr(b_matrix, 'knots')
    spline = lm(sort.y ~ b_matrix)
    pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
    se.bands = cbind(pred$fit + 2 * pred$se.fit, pred$fit - 2 * pred$se.fit)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab, 
         main = paste("Spline with Degree = ",dgList[i]), cex.main = 3, bty = 'l')
    abline(v = knots, lty = 2, col = 'lightskyblue1')
    polygon(x = c(sort.x, rev(sort.x)),
            y = c(se.bands[,1], rev(se.bands[,2])),
            col = adjustcolor("red",alpha.f = 0.35),
            border = F)
    lines(sort.x, pred$fit, lwd = 2, col = "black")
  }
}, movie.name = "animated_degree.gif", interval = 0.25, ani.width = 2000, ani.height = 1000
)

# Basis Splines (B-Splines) -----------------------------------------------------------
#---- Simulate Data -----------------------------------------------------------
rm(list = ls())
graphics.off()

fn = function(x) {
  sin(x)
}

set.seed(17)

n = 250
x = runif(n,0,10)
sort.x = sort(x)
sort.y = rnorm(n,fn(sort.x) ,0.25)
x.lab = "X"
y.lab = "Y"

#---- Graph Basis Splines -----------------------------------------------------
my_palette = brewer.pal(6,"Paired")

#-------- B-Spline ----------------------------------------------------------------
par(mfrow = c(1,2))
bs_matrix = bsp(sort.x, df = 5, degree = 3)
matplot(sort.x, bs_matrix, type = "l", lty = 1, lwd = 2, col = my_palette[-1],
        xlab = "X", ylab = "Basis Function Value",
        main = "B-Spline Basis Functions (df = 5)", cex.main = 2, )
spline = lm(sort.y ~ bs_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab, 
     xlim = c(0,10), ylim = c(-1,2), main = "B-Spline and Basis Splines", cex.main = 2, sub = 'f(x) = sin(x)', bty = 'l')
lines(sort.x, pred$fit, lwd = 5, col = "black")
lines(sort.x, spline$coefficients[1]*matrix(1, nrow = n), lwd = 2, col = my_palette[1])
lines(sort.x, spline$coefficients[2]*bs_matrix[,1], lwd = 2, col = my_palette[2])
lines(sort.x, spline$coefficients[3]*bs_matrix[,2], lwd = 2, col = my_palette[3])
lines(sort.x, spline$coefficients[4]*bs_matrix[,3], lwd = 2, col = my_palette[4])
lines(sort.x, spline$coefficients[5]*bs_matrix[,4], lwd = 2, col = my_palette[5])
lines(sort.x, spline$coefficients[6]*bs_matrix[,5], lwd = 2, col = my_palette[6])

#-------- Periodic B-Spline ----------------------------------------------------------------
par(mfrow = c(1,2))
bs_matrix = bsp(sort.x, df = 5, degree = 3, periodic = TRUE)
matplot(sort.x, bs_matrix, type = "l", lty = 1, lwd = 2, col = my_palette[-1],
        xlab = "X", ylab = "Basis Function Value",
        main = "Periodic B-Spline Basis Functions (df = 5)", cex.main = 2)
spline = lm(sort.y ~ bs_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab, 
     xlim = c(0,10), ylim = c(-1,2), main = "Periodic B-Spline and Basis Splines", cex.main = 2, sub = 'f(x) = sin(x)', bty = 'l')
lines(sort.x, pred$fit, lwd = 5, col = "black")
lines(sort.x, spline$coefficients[1]*matrix(1, nrow = n), lwd = 2, col = my_palette[1])
lines(sort.x, spline$coefficients[2]*bs_matrix[,1], lwd = 2, col = my_palette[2])
lines(sort.x, spline$coefficients[3]*bs_matrix[,2], lwd = 2, col = my_palette[3])
lines(sort.x, spline$coefficients[4]*bs_matrix[,3], lwd = 2, col = my_palette[4])
lines(sort.x, spline$coefficients[5]*bs_matrix[,4], lwd = 2, col = my_palette[5])
lines(sort.x, spline$coefficients[6]*bs_matrix[,5], lwd = 2, col = my_palette[6])

#-------- Natural Spline ----------------------------------------------------------------
par(mfrow = c(1,2))
bs_matrix = nsp(sort.x, df = 5)
matplot(sort.x, bs_matrix, type = "l", lty = 1, lwd = 2, col = my_palette[-1],
        xlab = "X", ylab = "Basis Function Value",
        main = "Natural Spline Basis Functions (df = 5)", cex.main = 2)
spline = lm(sort.y ~ bs_matrix)
pred = predict(spline, newdata = list(x = sort.x), se = TRUE)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab, 
     xlim = c(0,10), ylim = c(-1,2), main = "Natural Spline and Basis Splines", cex.main = 2, sub = 'f(x) = sin(x)', bty = 'l')
lines(sort.x, pred$fit, lwd = 5, col = "black")
lines(sort.x, spline$coefficients[1]*matrix(1, nrow = n), lwd = 2, col = my_palette[1])
lines(sort.x, spline$coefficients[2]*bs_matrix[,1], lwd = 2, col = my_palette[2])
lines(sort.x, spline$coefficients[3]*bs_matrix[,2], lwd = 2, col = my_palette[3])
lines(sort.x, spline$coefficients[4]*bs_matrix[,3], lwd = 2, col = my_palette[4])
lines(sort.x, spline$coefficients[5]*bs_matrix[,4], lwd = 2, col = my_palette[5])
lines(sort.x, spline$coefficients[6]*bs_matrix[,5], lwd = 2, col = my_palette[6])

# Overfitting Problem -----------------------------------------------------
#---- Messy Population Model ---------------------------------------------
rm(list = ls())
graphics.off()

fn = function(x) {
  exp(2*x) + 8*sin(8*x)
}

set.seed(17)

n = 500
x = runif(n,-2,2)
sort.x = sort(x)
sort.y = rnorm(n,fn(sort.x),10)
x.lab = "X"
y.lab = "Y"

#---- Plot Splines of Increasing DF ---------------------------------------------
par(mfrow = c(2,3))

#-------- B-Spline Df = 5
spline_bs = lm(sort.y ~ bs(sort.x, df = 5, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 5", cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- B-Spline Df = 10
spline_bs = lm(sort.y ~ bs(sort.x, df = 10, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 10", cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- B-Spline Df = 20
spline_bs = lm(sort.y ~ bs(sort.x, df = 20, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 20", cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- B-Spline Df = 40
spline_bs = lm(sort.y ~ bs(sort.x, df = 40, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 40", cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- B-Spline Df = 60
spline_bs = lm(sort.y ~ bs(sort.x, df = 60, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 60", cex.main = 2)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)

#-------- B-Spline Df = 80
spline_bs = lm(sort.y ~ bs(sort.x, df = 80, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = "B-Spline with DF = 80", cex.main = 2)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)

#-------- Animation of B-Spline DF ----------------------------------------------------------
DfList = c(5,10,20,40,60,80)
saveGIF({
  for(i in 1:6) 
    {
    df_current = DfList[i]
    spline_bs = lm(sort.y ~ bs(sort.x, df = df_current, degree = 3))
    pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
    se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
         main = paste("B-Spline with DF =",df_current))
    polygon(x = c(sort.x, rev(sort.x)),
            y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
            col = adjustcolor("red",alpha.f = 0.35),
            border = F)
    lines(sort.x, pred_bs$fit, lwd = 2, col = "black")
    }
  }, movie.name = "animated_DF.gif", interval = 2, ani.width = 600, ani.height = 400
)

DfList = 5:80
saveGIF({
  for(i in 1:length(DfList)) 
  {
    df_current = DfList[i]
    spline_bs = lm(sort.y ~ bs(sort.x, df = df_current, degree = 3))
    pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
    se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
         main = paste("B-Spline with DF =",df_current))
    polygon(x = c(sort.x, rev(sort.x)),
            y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
            col = adjustcolor("red",alpha.f = 0.35),
            border = F)
    lines(sort.x, pred_bs$fit, lwd = 2, col = "black")
  }
}, movie.name = "animated_DF.gif", interval = 0.25, ani.width = 600, ani.height = 400
)

# Smoothing Splines -------------------------------------------------------
#---- Messy Population Model ---------------------------------------------
rm(list = ls())
graphics.off()

fn = function(x) {
  exp(2*x) + 8*sin(8*x)
}

set.seed(17)

n = 500
x = runif(n,-2,2)
sort.x = sort(x)
sort.y = rnorm(n,fn(sort.x),10)
x.lab = "X"
y.lab = "Y"

#-------- Smoothing Spline Lambda Penalty Plots ----------------------------------------------------------
lambda0 = 0.000000001
lambdas = lambda0 * 5^(1:6)
lambdas = format(lambdas, format = 'e', digits = 3)
par(mfrow = c(2,3))

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[1])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[1]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[2])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[2]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[3])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[3]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[4])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[4]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[5])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[5]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambdas[6])
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with Lambda =",lambdas[6]), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

#-------- Smoothing Spline Lambda Penalty Animation ----------------------------------------------------------
lambda0 = 0.000000001
saveGIF({
  for(i in 1:6) 
  {
    lambda_current = lambda0 * 5^i
    spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambda_current)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
         main = paste("Smoothing Spline with Lambda =",lambda_current))
    plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)
    
  }
}, movie.name = "animated_lambda.gif", interval = 2, ani.width = 600, ani.height = 400
)

lambda0 = 0.00000000001
saveGIF({
  for(i in 1:80) 
  {
    lambda_current = lambda0 * 1.25^i
    spline_ss = ss(sort.x, sort.y, df = 80, lambda = lambda_current)
    plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
         main = paste("Smoothing Spline with Lambda =",lambda_current))
    plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)
    
  }
}, movie.name = "animated_lambda.gif", interval = 0.25, ani.width = 600, ani.height = 400
)

# Simulation Studies -----------------------------------------------------
rm(list = ls())
graphics.off()
df = 7

#---- Polynomial Population Model ---------------------------------------------
rm(list = ls())
graphics.off()

fn = function(x) {
  4*x^2*(x+1)*(x-1)-5
}

set.seed(17)

df = 7
n = 100
x = c(rnorm(n,-0.75,0.2),rnorm(n,0,0.25),rnorm(n,1,0.2))
sort.x = sort(x)
sort.y = rnorm(3*n,fn(sort.x),1)
sort.xy = cbind(sort.x, sort.y)

ix = sample(1:length(x),n)

train.xy = sort.xy[-ix,]
test.xy = sort.xy[ix,]

sort.x = train.xy[,1]
sort.y = train.xy[,2]

x.lab = "X"
y.lab = "Y"

par(mfrow = c(2,2))

#-------- B-Spline
spline_bs = lm(sort.y ~ bs(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- Periodic B-Spline
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = T))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands_ps = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Periodic B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ps[,1], rev(se.bands_ps[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

#-------- Natural Spline
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands_ns = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Natural Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ns[,1], rev(se.bands_ns[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

#-------- Smoothing Spline
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with DF =", df, "and Lambda =", round(spline_ss$lambda,6)), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

#-------- Spline Comparison
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
PolyPopDF = model_summaries %>% 
  mutate(Model = c('Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

PolyPopTable = gt(PolyPopDF)

PolyPopTable %>% gtsave(filename = 'PolyPopTable.tex')

#---- Trigonometric Population Model ---------------------------------------------
fn = function(x) {
  cos(2*x) - 1
}

set.seed(17)

n = 100
x = c(rnorm(n,-3,1),rnorm(2*n,0,1),rnorm(n,3,1))
sort.x = sort(x)
sort.y = rnorm(4*n,fn(sort.x),0.75)
sort.xy = cbind(sort.x, sort.y)

ix = sample(1:length(x),n)

train.xy = sort.xy[-ix,]
test.xy = sort.xy[ix,]

sort.x = train.xy[,1]
sort.y = train.xy[,2]

x.lab = "X"
y.lab = "Y"
par(mfrow = c(2,2))

#-------- B-Spline
spline_bs = lm(sort.y ~ bs(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- Periodic B-Spline
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = T))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands_ps = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Periodic B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ps[,1], rev(se.bands_ps[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

#-------- Natural Spline
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands_ns = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Natural Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ns[,1], rev(se.bands_ns[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

#-------- Smoothing Spline
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with DF =", df, "and Lambda =",round(spline_ss$lambda,4)), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

#-------- Spline Comparison
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
TrigPopDF = model_summaries %>% 
  mutate(Model = c('Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

TrigPopTable = gt(TrigPopDF)

TrigPopTable %>% gtsave(filename = 'TrigPopTable.tex')

#---- Messy Population Model ---------------------------------------------
fn = function(x) {
  2*exp(2*x) + 8*sin(3*x)
}

set.seed(17)

n = 100
x = runif(n,-2,2)
x = c(rnorm(2*n,-1,1),rnorm(n,1,0.5))
sort.x = sort(x)
sort.y = rnorm(3*n,fn(sort.x),10)
sort.xy = cbind(sort.x, sort.y)

ix = sample(1:length(x),150)

train.xy = sort.xy[-ix,]
test.xy = sort.xy[ix,]

sort.x = train.xy[,1]
sort.y = train.xy[,2]

x.lab = "X"
y.lab = "Y"
par(mfrow = c(2,2))

#-------- B-Spline
spline_bs = lm(sort.y ~ bs(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands_bs = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_bs[,1], rev(se.bands_bs[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

#-------- Periodic B-Spline
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = T))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands_ps = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Periodic B-Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ps[,1], rev(se.bands_ps[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

#-------- Natural Spline
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands_ns = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Natural Spline with DF = ",df), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands_ns[,1], rev(se.bands_ns[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

#-------- Smoothing Spline
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="grey50", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline with DF =", df, "and Lambda =",round(spline_ss$lambda,4)), cex.main = 2)
points(test.xy[,1],test.xy[,2], col = 'lightskyblue3', pch = 16)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)

#-------- Spline Comparison
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
CompPopDF = model_summaries %>% 
  mutate(Model = c('Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

CompPopTable = gt(CompPopDF)

CompPopTable %>% gtsave(filename = 'CompPopTable.tex')

#---- Model Comparison ---------------------------------------------
Study = c(rep('Polynomial',4),rep('Trigonometric',4),rep('Complicated',4))
simulationDF = cbind(Study,rbind(PolyPopDF,TrigPopDF,CompPopDF))

simulationTable = simulationDF %>% gt(groupname_col = 'Study')

simulationTable %>% gtsave(filename = 'simulationTable.tex')

# Real Data  ---------------------------------------------------------
rm(list = ls())
graphics.off()

df = 5

ConcreteDF_orig = readxl::read_xls("C:/Users/kornj/University of Akron/Masters Thesis/Concrete_Data.xls")
ConcreteDF = ConcreteDF_orig %>% 
  rename(Cement = `Cement (component 1)(kg in a m^3 mixture)`,
         Slag = `Blast Furnace Slag (component 2)(kg in a m^3 mixture)`,
         FlyAsh = `Fly Ash (component 3)(kg in a m^3 mixture)`,
         Water = `Water  (component 4)(kg in a m^3 mixture)`,
         Superplasticizer = `Superplasticizer (component 5)(kg in a m^3 mixture)`,
         Coarse = `Coarse Aggregate  (component 6)(kg in a m^3 mixture)`,
         Fine = `Fine Aggregate (component 7)(kg in a m^3 mixture)`,
         Age = `Age (day)`,
         Strength = `Concrete compressive strength(MPa, megapascals)`)

ConcreteDF = ConcreteDF %>% mutate(WCRatio = Water / Cement)

predictors <- c("ConcreteDF$Cement",
                "ConcreteDF$Slag",
                "ConcreteDF$FlyAsh",
                "ConcreteDF$Superplasticizer",
                "ConcreteDF$Water",
                "ConcreteDF$Coarse",
                "ConcreteDF$Fine",
                "ConcreteDF$Age",
                "ConcreteDF$WCRatio")

par(mfrow = c(3,3))

plot(ConcreteDF$Cement, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Cement', ylab = 'Strength',
     main = 'Cement', cex.main = 2)
lines(lowess(ConcreteDF$Cement, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Slag, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Slag', ylab = 'Strength',
     main = 'Slag', cex.main = 2)
lines(lowess(ConcreteDF$Slag, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$FlyAsh, ConcreteDF$Strength, col="darkgrey",
     xlab = 'FlyAsh', ylab = 'Strength',
     main = 'FlyAsh', cex.main = 2)
lines(lowess(ConcreteDF$FlyAsh, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Superplasticizer, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Superplasticizer', ylab = 'Strength',
     main = 'Superplasticizer', cex.main = 2)
lines(lowess(ConcreteDF$Superplasticizer, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Water, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Water', ylab = 'Strength',
     main = 'Water', cex.main = 2)
lines(lowess(ConcreteDF$Water, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Coarse, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Coarse', ylab = 'Strength',
     main = 'Coarse', cex.main = 2)
lines(lowess(ConcreteDF$Coarse, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Fine, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Fine', ylab = 'Strength',
     main = 'Fine', cex.main = 2)
lines(lowess(ConcreteDF$Fine, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$Age, ConcreteDF$Strength, col="darkgrey",
     xlab = 'Age', ylab = 'Strength',
     main = 'Age', cex.main = 2)
lines(lowess(ConcreteDF$Age, ConcreteDF$Strength), lwd = 2)

plot(ConcreteDF$WCRatio, ConcreteDF$Strength, col="darkgrey",
     xlab = 'WCRatio', ylab = 'Strength',
     main = 'WCRatio', cex.main = 2)
lines(lowess(ConcreteDF$WCRatio, ConcreteDF$Strength), lwd = 2)

#---- Single Predictor: Discrete Age -----------------------------------------------------

set.seed(17)
n = nrow(ConcreteDF)
xy = as.data.frame(cbind(X = ConcreteDF$Age,Y = ConcreteDF$Strength))
sort.xy = xy %>% arrange(X) %>% filter(X >= 0)
sort.x = sort.xy[,1] 
sort.y = sort.xy[,2]

x.lab = "Age"
y.lab = "Strength"

layout(matrix(c(1,2,3,1,4,5), nrow = 2, byrow = TRUE))

#-------- Simple Linear Regression ----------------------------------------------------------------
#par(mfrow = c(1,1))

SLR = lm(sort.y ~ sort.x)
pred_SLR = predict(SLR, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_SLR$fit + 2 * pred_SLR$se.fit, pred_SLR$fit - 2 * pred_SLR$se.fit)
plot(sort.x, sort.y, col = 'darkgrey', 
     xlab = x.lab, ylab = y.lab,
     main = 'SLR', cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_SLR$fit, lwd = 2, col = "black")

# summary(MLR)

# plot(MLR)

#-------- B-Spline ----------------------------------------------------------------
#par(mfrow = c(2,2))

spline_bs = lm(sort.y ~ bsp(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

# summary(spline_bs)
# par(mfrow = c(2,2))
# plot(spline_bs)

#-------- Periodic B-Spline -------------------------------------------------------
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = TRUE))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Periodic B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

# summary(spline_ps)
# par(mfrow = c(2,2))
# plot(spline_ps)

#-------- Natural Spline ----------------------------------------------------------
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Natural Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

# summary(spline_ns)
# par(mfrow = c(2,2))
# plot(spline_ns)

#-------- Smoothing Spline ----------------------------------------------------------
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline"), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)


# summary(spline_ss)

#-------- Comparison of Models ----------------------------------------------------------
slr_summary = summary(SLR)
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(SLR),AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(slr_summary$r.squared ,bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((slr_summary$residuals^2))),
             sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
singlePredDiscreteAgeDF = model_summaries %>% 
  mutate(Model = c('SLR','Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

singlePredDiscreteAgeTable = gt(singlePredDiscreteAgeDF)

singlePredDiscreteAgeTable %>% gtsave(filename = 'singlePredTableDiscrete.tex')

#---- Single Predictor: Continuous Age -----------------------------------------------------

set.seed(17)
n = nrow(ConcreteDF)
xy = as.data.frame(cbind(X = ConcreteDF$Age + rnorm(n,0,5),Y = ConcreteDF$Strength))
sort.xy = xy %>% arrange(X) %>% filter(X >= 0)
sort.x = sort.xy[,1] 
sort.y = sort.xy[,2]

x.lab = "Age"
y.lab = "Strength"

layout(matrix(c(1,2,3,1,4,5), nrow = 2, byrow = TRUE))

#-------- Simple Linear Regression ----------------------------------------------------------------
#par(mfrow = c(1,1))

SLR = lm(sort.y ~ sort.x)
pred_SLR = predict(SLR, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_SLR$fit + 2 * pred_SLR$se.fit, pred_SLR$fit - 2 * pred_SLR$se.fit)
plot(sort.x, sort.y, col = 'darkgrey', 
     xlab = x.lab, ylab = y.lab,
     main = 'SLR', cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_SLR$fit, lwd = 2, col = "black")

# summary(MLR)

# plot(MLR)

#-------- B-Spline ----------------------------------------------------------------
#par(mfrow = c(2,2))

spline_bs = lm(sort.y ~ bsp(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

# summary(spline_bs)
# par(mfrow = c(2,2))
# plot(spline_bs)

#-------- Periodic B-Spline -------------------------------------------------------
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = TRUE))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Periodic B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

# summary(spline_ps)
# par(mfrow = c(2,2))
# plot(spline_ps)

#-------- Natural Spline ----------------------------------------------------------
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Natural Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

# summary(spline_ns)
# par(mfrow = c(2,2))
# plot(spline_ns)

#-------- Smoothing Spline ----------------------------------------------------------
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline"), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)


# summary(spline_ss)

#-------- Comparison of Models ----------------------------------------------------------
slr_summary = summary(SLR)
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(SLR),AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(slr_summary$r.squared ,bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((slr_summary$residuals^2))),
             sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
singlePredContinuousAgeDF = model_summaries %>% 
  mutate(Model = c('SLR','Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

singlePredContinuousAgeTable = gt(singlePredContinuousAgeDF)

singlePredContinuousAgeTable %>% gtsave(filename = 'singlePredTableContinuous.tex')

#---- Single Predictor: Water -----------------------------------------------------

set.seed(17)
n = nrow(ConcreteDF)
xy = as.data.frame(cbind(X = ConcreteDF$Water,Y = ConcreteDF$Strength))
sort.xy = xy %>% arrange(X) %>% filter(X >= 0)
sort.x = sort.xy[,1] 
sort.y = sort.xy[,2]

x.lab = "Water"
y.lab = "Strength"

layout(matrix(c(1,2,3,1,4,5), nrow = 2, byrow = TRUE))

#-------- Simple Linear Regression ----------------------------------------------------------------
#par(mfrow = c(1,1))

SLR = lm(sort.y ~ sort.x)
pred_SLR = predict(SLR, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_SLR$fit + 2 * pred_SLR$se.fit, pred_SLR$fit - 2 * pred_SLR$se.fit)
plot(sort.x, sort.y, col = 'darkgrey', 
     xlab = x.lab, ylab = y.lab,
     main = 'SLR', cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_SLR$fit, lwd = 2, col = "black")

# summary(MLR)

# plot(MLR)

#-------- B-Spline ----------------------------------------------------------------
#par(mfrow = c(2,2))

spline_bs = lm(sort.y ~ bsp(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

# summary(spline_bs)
# par(mfrow = c(2,2))
# plot(spline_bs)

#-------- Periodic B-Spline -------------------------------------------------------
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = TRUE))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Periodic B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

# summary(spline_ps)
# par(mfrow = c(2,2))
# plot(spline_ps)

#-------- Natural Spline ----------------------------------------------------------
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Natural Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

# summary(spline_ns)
# par(mfrow = c(2,2))
# plot(spline_ns)

#-------- Smoothing Spline ----------------------------------------------------------
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline"), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)


# summary(spline_ss)

#-------- Comparison of Models ----------------------------------------------------------
slr_summary = summary(SLR)
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(SLR),AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(slr_summary$r.squared ,bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((slr_summary$residuals^2))),
             sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
singlePredWaterDF = model_summaries %>% 
  mutate(Model = c('SLR','Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

singlePredWaterTable = gt(singlePredWaterDF)

singlePredWaterTable %>% gtsave(filename = 'singlePredTableWater.tex')

#---- Single Predictor: WaterCement Ratio -----------------------------------------------------

set.seed(17)
n = nrow(ConcreteDF)
xy = as.data.frame(cbind(X = ConcreteDF$WCRatio,Y = ConcreteDF$Strength))
sort.xy = xy %>% arrange(X) %>% filter(X >= 0)
sort.x = sort.xy[,1] 
sort.y = sort.xy[,2]

x.lab = "Water-Cement Ratio"
y.lab = "Strength"

layout(matrix(c(1,2,3,1,4,5), nrow = 2, byrow = TRUE))

#-------- Simple Linear Regression ----------------------------------------------------------------
#par(mfrow = c(1,1))

SLR = lm(sort.y ~ sort.x)
pred_SLR = predict(SLR, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_SLR$fit + 2 * pred_SLR$se.fit, pred_SLR$fit - 2 * pred_SLR$se.fit)
plot(sort.x, sort.y, col = 'darkgrey', 
     xlab = x.lab, ylab = y.lab,
     main = 'SLR', cex.main = 2)
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_SLR$fit, lwd = 2, col = "black")

# summary(MLR)

# plot(MLR)

#-------- B-Spline ----------------------------------------------------------------
#par(mfrow = c(2,2))

spline_bs = lm(sort.y ~ bsp(sort.x, df = df, degree = 3))
pred_bs = predict(spline_bs, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_bs$fit + 2 * pred_bs$se.fit, pred_bs$fit - 2 * pred_bs$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_bs$fit, lwd = 2, col = "black")

# summary(spline_bs)
# par(mfrow = c(2,2))
# plot(spline_bs)

#-------- Periodic B-Spline -------------------------------------------------------
spline_ps = lm(sort.y ~ bsp(sort.x, df = df, degree = 3, periodic = TRUE))
pred_ps = predict(spline_ps, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ps$fit + 2 * pred_ps$se.fit, pred_ps$fit - 2 * pred_ps$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Periodic B-Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ps$fit, lwd = 2, col = "black")

# summary(spline_ps)
# par(mfrow = c(2,2))
# plot(spline_ps)

#-------- Natural Spline ----------------------------------------------------------
spline_ns = lm(sort.y ~ nsp(sort.x, df = df))
pred_ns = predict(spline_ns, newdata = list(x = sort.x), se = TRUE)
se.bands = cbind(pred_ns$fit + 2 * pred_ns$se.fit, pred_ns$fit - 2 * pred_ns$se.fit)
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab, 
     main = "Natural Spline", cex.main = 2, bty = 'l')
polygon(x = c(sort.x, rev(sort.x)),
        y = c(se.bands[,1], rev(se.bands[,2])),
        col = adjustcolor("red",alpha.f = 0.35),
        border = F)
lines(sort.x, pred_ns$fit, lwd = 2, col = "black")

# summary(spline_ns)
# par(mfrow = c(2,2))
# plot(spline_ns)

#-------- Smoothing Spline ----------------------------------------------------------
spline_ss = ss(sort.x, sort.y, df = df, method = 'AIC')
plot(sort.x, sort.y, cex.lab = 1.1, col="darkgrey", xlab = x.lab, ylab = y.lab,
     main = paste("Smoothing Spline"), cex.main = 2)
plot.ss(spline_ss, n = n, xseq = sort.x, add = T ,lwd = 2, col.ci='red', alpha = 0.35)


# summary(spline_ss)

#-------- Comparison of Models ----------------------------------------------------------
slr_summary = summary(SLR)
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(SLR),AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), spline_ss$aic)
rSqrd = rbind(slr_summary$r.squared ,bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.squared)
RMSE = rbind(sqrt(mean((slr_summary$residuals^2))),
             sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((ss_summary$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
singlePredWaterCementDF = model_summaries %>% 
  mutate(Model = c('SLR','Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

singlePredWaterCementTable = gt(singlePredWaterCementDF)

singlePredWaterCementTable %>% gtsave(filename = 'singlePredTableWaterCement.tex')

#---- Multiple Predictors -----------------------------------------------------
#-------- Multiple Linear Regression ----------------------------------------------------------------
MLR = lm(ConcreteDF$Strength ~
           ConcreteDF$Cement +
           ConcreteDF$Slag +
           ConcreteDF$FlyAsh +
           ConcreteDF$Water +
           ConcreteDF$Superplasticizer +
           ConcreteDF$Coarse +
           ConcreteDF$Fine +
           ConcreteDF$Age + 
           ConcreteDF$WCRatio)

model_resp = list()
model_pred = list()
for(i in 1:9)
{
  current_pred = predictors[i]
  
  formula_string = paste0(". ~ . - ", current_pred)
  model_resp[[i]] = update(MLR, as.formula(formula_string))
  
  formula_string = paste0(current_pred, "  ~ . -", current_pred)
  model_pred[[i]] = update(MLR, as.formula(formula_string))
}

par(mfrow = c(3,3))
for(i in 1:9)
{
  resid_resp = model_resp[[i]]$residuals
  resid_pred = model_pred[[i]]$residuals
  
  plot(resid_pred, resid_resp, col = 'grey50', 
       main = paste0(predictors[i]), cex.main = 2)
  lines(lowess(resid_pred, resid_resp), lwd = 2)
}

# summary(MLR)
# par(mfrow = c(2,2))
# plot(MLR)

#-------- B-Spline ----------------------------------------------------------------
spline_bs = lm(ConcreteDF$Strength ~
               bsp(ConcreteDF$Cement, df = df, degree = 3) +
               bsp(ConcreteDF$Slag, df = df, degree = 3) +
               bsp(ConcreteDF$FlyAsh, df = df, degree = 3) +
               bsp(ConcreteDF$Water, df = df, degree = 3) +
               bsp(ConcreteDF$Superplasticizer, df = df, degree = 3) +
               bsp(ConcreteDF$Coarse, df = df, degree = 3) +
               bsp(ConcreteDF$Fine, df = df, degree = 3) +
               bsp(ConcreteDF$Age, df = df, degree = 3) +
               bsp(ConcreteDF$WCRatio, df = df, degree = 3))

model_resp = list()
model_pred = list()
for(i in 1:9)
{
  current_pred = predictors[i]
  
  formula_string = paste0(". ~ . - bsp(", current_pred, ", df = df, degree = 3, periodic = TRUE)")
  model_resp[[i]] = update(spline_bs, as.formula(formula_string))
  
  formula_string = paste0(current_pred, "  ~ . - bsp(", current_pred, ", df = df, degree = 3)")
  model_pred[[i]] = update(spline_bs, as.formula(formula_string))
}

par(mfrow = c(3,3))
for(i in 1:9)
{
  resid_resp = model_resp[[i]]$residuals
  resid_pred = model_pred[[i]]$residuals
  
  plot(resid_pred, resid_resp, col = 'grey50', 
       main = paste0(predictors[i]), cex.main = 2)
  lines(lowess(resid_pred, resid_resp), lwd = 2)
}

# summary(spline_bs)
# par(mfrow = c(2,2))
# plot(spline_bs)

#-------- Periodic B-Spline -------------------------------------------------------
spline_ps = lm(ConcreteDF$Strength ~
               bsp(ConcreteDF$Cement, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Slag, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$FlyAsh, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Water, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Superplasticizer, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Coarse, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Fine, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$Age, df = df, degree = 3, periodic = TRUE) +
               bsp(ConcreteDF$WCRatio, df = df, degree = 3, periodic = TRUE))

model_resp = list()
model_pred = list()
for(i in 1:9)
{
  current_pred = predictors[i]
  
  formula_string = paste0(". ~ . - bsp(", current_pred, ", df = df, degree = 3, periodic = TRUE)")
  model_resp[[i]] = update(spline_ps, as.formula(formula_string))
  
  formula_string = paste0(current_pred, "  ~ . - bsp(", current_pred, ", df = df, degree = 3, periodic = TRUE)")
  model_pred[[i]] = update(spline_ps, as.formula(formula_string))
}

par(mfrow = c(3,3))
for(i in 1:9)
{
  resid_resp = model_resp[[i]]$residuals
  resid_pred = model_pred[[i]]$residuals
  
  plot(resid_pred, resid_resp, col = 'grey50', 
       main = paste0(predictors[i]), cex.main = 2)
  lines(lowess(resid_pred, resid_resp), lwd = 2)
}

# summary(spline_ps)
# par(mfrow = c(2,2))
# plot(spline_ps)

#-------- Natural Spline ----------------------------------------------------------
spline_ns = lm(ConcreteDF$Strength ~
                nsp(ConcreteDF$Cement, df = df) +
                nsp(ConcreteDF$Slag, df = df) +
                nsp(ConcreteDF$FlyAsh, df = df) +
                nsp(ConcreteDF$Water, df = df) +
                nsp(ConcreteDF$Superplasticizer, df = df) +
                nsp(ConcreteDF$Coarse, df = df) +
                nsp(ConcreteDF$Fine, df = df) +
                nsp(ConcreteDF$Age, df = df) +
                nsp(ConcreteDF$WCRatio, df = df))


model_resp = list()
model_pred = list()
for(i in 1:9)
{
  current_pred = predictors[i]
  
  formula_string = paste0(". ~ . - nsp(", current_pred, ", df = df)")
  model_resp[[i]] = update(spline_ns, as.formula(formula_string))
  
  formula_string = paste0(current_pred, "  ~ . - nsp(", current_pred, ", df = df)")
  model_pred[[i]] = update(spline_ns, as.formula(formula_string))
}

par(mfrow = c(3,3))
for(i in 1:9)
{
  resid_resp = model_resp[[i]]$residuals
  resid_pred = model_pred[[i]]$residuals
  
  plot(resid_pred, resid_resp, col = 'grey50', 
       main = paste0(predictors[i]), cex.main = 2)
  lines(lowess(resid_pred, resid_resp), lwd = 2)
}

# summary(spline_ns)
# par(mfrow = c(2,2))
# plot(spline_ns)

#-------- Smoothing Spline ----------------------------------------------------------
spline_ss = gam(ConcreteDF$Strength ~
                 s(ConcreteDF$Cement, bs = 'cr') +
                 s(ConcreteDF$Slag, bs = 'cr') +
                 s(ConcreteDF$FlyAsh, bs = 'cr') +
                 s(ConcreteDF$Water, bs = 'cr') +
                 s(ConcreteDF$Superplasticizer, bs = 'cr') +
                 s(ConcreteDF$Coarse, bs = 'cr') +
                 s(ConcreteDF$Fine, bs = 'cr') +
                 s(ConcreteDF$Age, bs = 'cr') +
                 s(ConcreteDF$WCRatio, bs = 'cr'))

model_resp = list()
model_pred = list()
for(i in 1:9)
{
  current_pred = predictors[i]
  
  formula_string = paste0('. ~ . - s(', current_pred, ', bs = "cr")')
  model_resp[[i]] = update(spline_ss, as.formula(formula_string))
  
  formula_string = paste0(current_pred, '  ~ . - s(', current_pred, ', bs = "cr")')
  model_pred[[i]] = update(spline_ss, as.formula(formula_string))
}

par(mfrow = c(3,3))
for(i in 1:9)
{
  resid_resp = model_resp[[i]]$residuals
  resid_pred = model_pred[[i]]$residuals
  
  plot(resid_pred, resid_resp, col = 'grey50', 
       main = paste0(predictors[i]), cex.main = 2)
  lines(lowess(resid_pred, resid_resp), lwd = 2)
}

#-------- Comparison of Models ----------------------------------------------------------
MLR_summary = summary(MLR)
bs_summary = summary(spline_bs)
ps_summary = summary(spline_ps)
ns_summary = summary(spline_ns)
ss_summary = summary(spline_ss)
AICs = rbind(AIC(MLR),AIC(spline_bs), AIC(spline_ps), AIC(spline_ns), AIC(spline_ss))
rSqrd = rbind(MLR_summary$r.squared ,bs_summary$r.squared, ps_summary$r.squared, ns_summary$r.squared, ss_summary$r.sq)
RMSE = rbind(sqrt(mean((MLR_summary$residuals^2))),
             sqrt(mean((bs_summary$residuals^2))),
             sqrt(mean((ps_summary$residuals^2))),
             sqrt(mean((ns_summary$residuals^2))),
             sqrt(mean((spline_ss$residuals^2))))
model_summaries = as.data.frame(cbind(AICs,rSqrd,RMSE))
multiPredDF = model_summaries %>% 
  mutate(Model = c('MLR','Basis Spline','Periodic Spline','Natural Spline','Smoothing Spline'),
         AIC = round(V1, digits = 3),
         R2 = round(V2, digits = 3),
         RMSE = round(V3, digits = 3),
         V1 = NULL,
         V2 = NULL,
         V3 = NULL,
         df = NULL)

multiPredTable = gt(multiPredDF)

multiPredTable %>% gtsave(filename = 'multiPredTable.tex')


#---- Real Data Study Conclusions -------------------------------------------------------



Study = c(rep('Discrete Age',5),
          rep('Continuous Age',5),
          rep('Water',5),
          rep('WC Ratio',5),
          rep('All Predictors',5))
RealDataDF = cbind(Study,rbind(singlePredDiscreteAgeDF,
                                 singlePredContinuousAgeDF,
                                 singlePredWaterDF,
                                 singlePredWaterCementDF,
                                 multiPredDF))

RealDataTable = RealDataDF %>% gt(groupname_col = 'Study')

RealDataTable %>% gtsave(filename = 'realDataTable.tex')
