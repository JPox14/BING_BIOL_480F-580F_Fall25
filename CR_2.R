# Install deSolve if needed
#install.packages("deSolve")

#library(deSolve)


# Competitive Lotka-Volterra model function
CR2 <- function(t, state, parameters) {
  with(as.list(c(state, parameters)), {
    # Equations
    dx1 <- x1 * r[1] * n1
    dx2 <- x2 *r[2] * n1
    dn1 <- -n1*(x1+x2)
    list(c(dx1,dx2,dn1))
  })
}
# Parameters
params <- c(
  r <- c(1, 1)    
)
#set initial conditions
i_cond <- c(x1 = .1, x2 = 0.1, n1 = 1)

# Time sequence
times <- seq(0, 50, by = 0.1)

# Solve the system
output <- ode(y = i_cond, times = times, func = CR2, parms = params)
o_df <- as.data.frame(output)

#plot
plot(o_df$time, o_df$x1, type = "l", col = "purple", lwd = 4,
     ylim = c(0, 2),
     xlab = "Time", ylab = "Biomass")
lines(o_df$time, o_df$n1, col = "orange", lwd = 1)
lines(o_df$time, o_df$x2, col = "red", lwd = 4)
legend("topleft", legend = c("x1",'x2',"n1"),
       col = c("purple",'red','orange'), lwd = 2, bty = "n")