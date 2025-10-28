# Install deSolve if needed
#install.packages("deSolve")

#library(deSolve)


# Competitive Lotka-Volterra model function
CR1 <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Equations
    dx1 <- x1 * r[1] * n1
    dn1 <- -n1*(x1)
    list(c(dx1,dn1))
  })
}
# Parameters
params <- c(
  r <- c(1)    
)
#set initial conditions
i_cond <- c(x1 = .1, n1 = 1)

# Time sequence
times <- seq(0, 50, by = 0.1)

# Solve the system
output <- ode(y = i_cond, times = times, func = CR1, parms = params)
o_df <- as.data.frame(output)

#plot
plot(o_df$time, o_df$x1, type = "l", col = "purple", lwd = 4,
     ylim = c(0, 2),
     xlab = "Time", ylab = "Biomass")
lines(o_df$time, o_df$n1, col = "orange", lwd = 1)
legend("topleft", legend = c("X1","N1"),
       col = c("purple",'orange'), lwd = 2, bty = "n")