# Install deSolve if needed
#install.packages("deSolve")

#library(deSolve)


# Competitive Lotka-Volterra model function
cLV2 <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Equations
    dx1 <- x1 * (r[1] - s[1]*x1 + alpha[1,2]*x2)
    dx2 <- x2 * (r[2] - s[2]*x2 + alpha[2,1]*x1)
    list(c(dx1,dx2))
  })
}
# Parameters
params <- c(
  r <- c(1,1),    
  s <- c(1,1),
  alpha <- matrix(
    c(0, -0.5, -0.5, 0),
    nrow = 2,
    ncol = 2,
    byrow = TRUE)
)
#set initial conditions
i_cond <- c(x1 = .1, x2 = .1)

# Time sequence
times <- seq(0, 50, by = 0.1)

# Solve the system
output <- ode(y = i_cond, times = times, func = cLV2, parms = params)
o_df <- as.data.frame(output)

#plot
plot(o_df$time, o_df$x1, type = "l", col = "blue", lwd = 4,
     ylim = c(0, 2),
     xlab = "Time", ylab = "Biomass")
lines(o_df$time, o_df$x2, col = "pink", lwd = 4)
legend("topleft", legend = c("X1","X2"),
       col = c("blue","pink"), lwd = 4, bty = "n")