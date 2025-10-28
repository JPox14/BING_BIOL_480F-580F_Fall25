
# Install deSolve if needed
#install.packages("deSolve")

#library(deSolve)


# Competitive Lotka-Volterra model function
pred_prey <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Equations
    dx <- alpha*x - beta*x*y 
    dy <- -gamma*y + delta*x*y 
    list(c(dx, dy))
  })
}

#set parameters
params <- c(
alpha <- 0.2,
beta <- 0.5,
gamma <- 0.2,
delta <- 0.5
)

#set initial conditions
i_cond <- c(x = .1, y = 0.1)

# Time sequence
times <- seq(0, 100, by = 0.1)

# Solve the system
output <- ode(y = i_cond, times = times, func = pred_prey, parms = params)
o_df <- as.data.frame(output)

#plot
plot(o_df$time, o_df$x, type = "l", col = "magenta", lwd = 4,
     ylim = c(0, 3),
     xlab = "Time", ylab = "Biomass")
lines(o_df$time, o_df$y, col = "cyan", lwd = 4)
legend("topright", legend = c("Prey", "Predator"),
       col = c("magenta", "cyan"), lwd = 4, bty = "n")
