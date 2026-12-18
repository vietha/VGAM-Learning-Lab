# The app runs exactly the three fits in the downloadable example.
stopping_fits <- r"---(library(VGAM)
data(cars)
# Start with one straight line. Then fit the same mean with a constant SD.
line <- lm(dist ~ speed, data = cars)
fixed <- vglm(dist ~ speed, uninormal(zero = 2), data = cars)
# Allow speed into the second equation for log SD as well.
fit <- vglm(dist ~ speed, uninormal(zero = NULL), data = cars)
print(coef(fit, matrix = TRUE))
print(constraints(fit))
grid <- data.frame(speed = 4:25)
# Use the normal maximum likelihood estimate for a fair comparison with VGAM.
s <- sqrt(mean(residuals(line)^2))
normal_curve <- function(model) {
  eta <- predict(model, newdata = grid, type = "link")
  data.frame(speed = grid$speed, mean = eta[,1], SD = exp(eta[,2]))
}
curves <- list(LM = data.frame(grid, mean = predict(line, grid), SD = s),
               Constant = normal_curve(fixed), Varying = normal_curve(fit))
)---"
stopping_script <- lab_lines(stopping_fits, r"---(# Change the speed to compare the three conditional distributions.
speed_mph <- 15
print(do.call(rbind, lapply(curves, function(z) subset(z, speed == speed_mph))))
# Central 90% of each fitted normal distribution, ignoring estimation uncertainty.
plot(dist ~ speed, data = cars, ylim = range(cars$dist, unlist(lapply(curves,
  function(z) z$mean + outer(z$SD, qnorm(c(.05, .95)))))))
for (j in seq_along(curves)) {
  z <- curves[[j]]
  lines(z$speed, z$mean, col = j, lty = j)
  matlines(z$speed, z$mean + outer(z$SD, qnorm(c(.05, .95))), col = j, lty = 3)
}
legend("topleft", names(curves), col = 1:3, lty = 1:3))---")

stopping_ui <- function() div(class='lab-card',
  h2('How much room do cars need to stop?'),
  p('The cars data record speed in mph and stopping distance in feet. At higher speeds, do the distances also spread out?'),
  div(class='lab-controls',
    selectInput('stop_model','Inspect a fitted distribution',c('Linear model'='LM','VGLM · constant SD'='Constant','VGLM · varying SD'='Varying'),selected='Varying'),
    sliderInput('stop_speed','Speed (mph)',4,25,15,step=1)),
  plotOutput('stop_band',height='310px'),
  p('The shaded band covers the middle 90% of the fitted normal distribution. It ignores estimation uncertainty. Negative distances at low speeds expose a limitation of this family.'),
  uiOutput('stop_values'),plotOutput('stop_curves',height='350px'),
  p('The LM and constant-SD VGLM overlap. Both use the same normal likelihood here. The script divides the residual sum of squares by n for the variance. summary(lm(...)) uses n − 2 instead.'),
  tags$details(tags$summary('Why does the mean line move when SD changes?'),
    p('Both equations are fitted together. Observations with larger fitted SD have less weight in estimating the mean. Compare the SD at 10 and 20 mph. How would a constant band misrepresent the spread?')),
  p('Chapter 7 explains why only the second predictor needs exponentiation. Chapter 9 shows how zero = 2 removes its slope.'))

stopping_server <- function(input,output,current) {
  curves <- reactive({
    req(current()$id=='vglm_framework')
    result <- run_applied(stopping_fits)
    validate(need(is.null(result$error),result$error %||% 'Fit unavailable'),
             need(!length(result$warnings),paste(result$warnings,collapse=' ')))
    result$data$curves
  })
  output$stop_values <- renderUI({
    speed <- req(input$stop_speed)
    z <- curves()
    rows <- do.call(rbind,lapply(z,function(a)a[a$speed==speed,]))
    b <- rows[req(input$stop_model),]
    tagList(h3(sprintf('At %d mph',speed)),
      lab_table(data.frame(Model=names(z),Mean=rows$mean,SD=rows$SD,
        Lower=rows$mean+qnorm(.05)*rows$SD,Upper=rows$mean+qnorm(.95)*rows$SD)),
      if(input$stop_model!='LM')p(sprintf('For this VGLM, η₁ = %.2f feet and η₂ = %.3f. The SD is exp(%.3f) = %.2f feet.',b$mean,log(b$SD),log(b$SD),b$SD)))
  })
  output$stop_band <- renderPlot({
    z <- curves()[[req(input$stop_model)]]
    par(mar=c(4,4,1,1))
    plot(cars$speed,cars$dist,type='n',ylim=c(-25,125),xlab='Speed (mph)',ylab='Stopping distance (ft)')
    polygon(c(z$speed,rev(z$speed)),c(z$mean-qnorm(.95)*z$SD,rev(z$mean+qnorm(.95)*z$SD)),col='#ceebe5',border=NA)
    points(cars$speed,cars$dist,pch=16,col='#30496699')
    lines(z$speed,z$mean,lwd=3,col='#00796d')
    abline(v=req(input$stop_speed),h=0,lty=2)
  })
  output$stop_curves <- renderPlot({
    z <- curves()
    par(mfrow=c(2,1),mar=c(3,4,1,1),mgp=c(1.8,.55,0))
    for(k in c('mean','SD')){
      matplot(z$LM$speed,sapply(z,'[[',k),type='l',lty=1:3,lwd=c(4,2,3),
        col=spread_colours,xlab='Speed (mph)',ylab=paste(k,'(ft)'))
      abline(v=req(input$stop_speed),lty=2)
      if(k=='SD')legend('topleft',names(z),col=spread_colours,lty=1:3,lwd=2,bty='n',cex=.82)
    }
  })
}
