# Install deSolve if needed
#install.packages("deSolve")

#library(deSolve)


# Competitive Lotka-Volterra model function
cLV1 <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Equations
    dx1 <- x1 * (r[1] - s[1]*x1)
    list(c(dx1))
  })
}
# Parameters
params <- c(
  r <- c(1),    
  s <- c(1)
)
#set initial conditions
i_cond <- c(x1 = .1)

# Time sequence
times <- seq(0, 50, by = 0.1)

# Solve the system
output <- ode(y = i_cond, times = times, func = cLV1, parms = params)
o_df <- as.data.frame(output)

#plot
plot(o_df$time, o_df$x1, type = "l", col = "blue", lwd = 4,
     ylim = c(0, 1.2),
     xlab = "Time", ylab = "Biomass")
legend("bottomright", legend = c("Species X1"),
       col = c("blue"), lwd = 4, bty = "n")