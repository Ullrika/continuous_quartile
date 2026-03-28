

colmid =  "#BAD405"
colout =  "#F0C644"
colext =  "#F2784A"

get_dist <- function(df,nonnegative=FALSE){
  if(nonnegative){
      df_notzero <- df
    if(min(df$value)==0){
      df_notzero <- df[-1,]
    }
    fit <- SHELF::fitdist(probs = df_notzero$probability, vals = df_notzero$value, lower = 0, excludelogt = TRUE)
    }else{
    fit <- SHELF::fitdist(probs= df$probability, vals = df$value, excludelogt = TRUE)
    }
    
    if(fit$best.fitting$best.fit == "lognormal"){
    pars = c(fit$Log.normal$mean.log.X,fit$Log.normal$sd.log.X)
    
    q_fitted_dist <- function(q,pars){
      qlnorm(q, pars[1], pars[2])
    }
    d_fitted_dist <- function(x,pars){
      dlnorm(x, pars[1], pars[2])
    }
    p_fitted_dist <- function(x,pars){
      plnorm(x, pars[1], pars[2])
    }
    xlims <- range(c(0,1.1*q_fitted_dist(0.99, pars),df$value))
    
    }else if(fit$best.fitting$best.fit == "normal"){
      
      pars = c(fit$Normal$mean,fit$Normal$sd)
      q_fitted_dist <- function(q,pars){
        qnorm(q, pars[1], pars[2])
      }
      d_fitted_dist <- function(x,pars){
        dnorm(x, pars[1], pars[2])
      }
      p_fitted_dist <- function(x,pars){
        pnorm(x, pars[1], pars[2])
      } 
      xlims <- range(c(q_fitted_dist(c(0.005,0.995), pars),df$value))
      
    } else if(fit$best.fitting$best.fit == "skewnormal"){
      
      pars = c(fit$Skewnormal$location,fit$Skewnormal$scale,fit$Skewnormal$slant)
      q_fitted_dist <- function(q,pars){
        qsn(q, pars[1], pars[2], pars[3],solver="RFB")
      }
      d_fitted_dist <- function(x,pars){
        dsn(x, pars[1], pars[2], pars[3])
      }
      p_fitted_dist <- function(x,pars){
        psn(x, pars[1], pars[2], pars[3])
      } 
      xlims <- range(c(q_fitted_dist(c(0.005,0.995), pars),df$value))
      
    } else if(fit$best.fitting$best.fit == "t"){
      
      pars = c(fit$Student.t$location,fit$Student.t$scale,fit$Student.t$df)
      q_fitted_dist <- function(q,pars){
        pars[1] + pars[2]*qt(q, pars[3])
      }
      d_fitted_dist <- function(x,pars){
        dt((x-pars[1])/pars[2], pars[3])
      }
      p_fitted_dist <- function(x,pars){
        pt((x-pars[1])/pars[2], pars[3])
      } 
      xlims <- range(c(q_fitted_dist(c(0.005,0.995), pars),df$value))
      
    } else if(fit$best.fitting$best.fit == "gamma"){
      
      pars = c(fit$Gamma$shape,fit$Gamma$rate)
      q_fitted_dist <- function(q,pars){
        qgamma(q, pars[1], pars[2])
      }
      d_fitted_dist <- function(x,pars){
        dgamma(x, pars[1], pars[2])
      }
      p_fitted_dist <- function(x,pars){
        pgamma(x,pars[1], pars[2])
      } 
      xlims <- range(c(q_fitted_dist(c(0.005,0.995), pars),df$value))
      
    }
 
return(list(df=df,q_fitted_dist=q_fitted_dist,d_fitted_dist=d_fitted_dist,p_fitted_dist=p_fitted_dist,pars=pars,xlims=xlims))
}

make_plot <- function(jdist){
  
  df=jdist$df
  q_fitted_dist=jdist$q_fitted_dist
  d_fitted_dist=jdist$d_fitted_dist
  pars=jdist$pars
  xlims=jdist$xlims
  
    #qntls <- c(0.5,0.05,0.95,0.25,0.75)
    qntls <- c(0.5,0.01,0.99,0.25,0.75)
    qntls_e <- c(0.001, 0.999, qntls)
    p_name=c("xmin","xmax","xmiddle","p_01","p_99","xlower","xupper")
    #p_name=c("xmin","xmax","xmiddle","p_05","p_95","xlower","xupper")
    
    xqntls <- q_fitted_dist(qntls, pars)
    xqntls_e <- q_fitted_dist(qntls_e, pars)
    
    dist_df <- tibble::tibble(
      p=c(qntls_e, ppoints(300)),
      q=q_fitted_dist(p, pars),
      d=d_fitted_dist(q,pars)
    ) %>%  tibble::rowid_to_column()
    
    dist_w_df <- dist_df %>% select(rowid, p,q) %>%
      filter(p %in% qntls_e) %>%
      pivot_longer(-c(rowid, p)) %>%
      mutate(p_name=p_name) %>%
      select(-p,-name) %>%
      pivot_wider(-rowid, values_from="value", names_from="p_name")
    
  p1 <- dist_df %>% ggplot(aes(x=q, y=p)) +
    #geom_ribbon(data=. %>% filter(p >= qntls_e[1] & p<=qntls_e[2]),
    #            aes(ymin=0, ymax=p), fill = colext,
    #            show.legend = FALSE)+
    geom_ribbon(data=. %>% filter(p >= qntls[2] & p<=qntls[3]),
                aes(ymin=0, ymax=p), fill = colout,
                show.legend = FALSE)+
    geom_ribbon(data=. %>% filter(p >= qntls[length(qntls)-1] & p<=qntls[length(qntls)]),
                aes(ymin=0, ymax=p), fill = colmid,
                show.legend = FALSE)+
    geom_linerange(data=. %>% filter(p %in% qntls),
                   aes(xmin=-3, xmax=q), linewidth=0.25,
                   linetype=2, color="grey30")+
    geom_linerange(data=. %>% filter(p %in% qntls),
                   aes(ymin=0, ymax=p), linewidth=0.25,
                   linetype=2, color="grey30")+
    geom_line()+
    #geom_point(data=. %>% filter(p %in% qntls))+
    geom_point(data=df, aes(x=value,y=probability))+
    scale_y_continuous(labels=scales::percent)+
    scale_x_continuous(breaks = xqntls,
                       labels = paste0("P",qntls*100))+
    coord_cartesian(xlim = xlims, ylim=c(0,1), expand = FALSE)+
    labs(y="Probability", fill=NULL, x=NULL)+
    theme_minimal()+
    theme(panel.grid = element_blank())
  
  p2 <- dist_df %>% ggplot(aes(x=q, y=d)) +
    geom_ribbon(data=. %>% filter(p >= qntls_e[1] & p<=qntls_e[2]),
                aes(ymin=0, ymax=d), fill=colext,
                show.legend = FALSE)+
    geom_ribbon(data=. %>% filter(p >= qntls[2] & p<=qntls[3]),
                aes(ymin=0, ymax=d), fill=colout,
                show.legend = FALSE)+
    geom_ribbon(data=. %>% filter(p >= qntls[length(qntls)-1] & p<=qntls[length(qntls)]),
                aes(ymin=0, ymax=d), fill=colmid,
                show.legend = FALSE)+
    geom_linerange(data=. %>% filter(p%in% qntls),
                   aes(ymin=0, ymax=d), linewidth=0.25,
                   linetype=2, color="grey30")+
    geom_line()+
    #geom_point(data=. %>% filter(p %in% qntls), aes(y=0))+
    scale_x_continuous(breaks = xqntls,
                       labels = paste0("P",qntls*100))+
    coord_cartesian(xlim = xlims, ylim=c(0,max(dist_df$d)*1.01), expand = FALSE)+
    labs(y="Density", fill=NULL, x=NULL)+
    theme_minimal()+
    theme(panel.grid = element_blank())
  
  p3 <-  dist_w_df %>%
    ggplot() +
    geom_boxplot(stat="identity",
                 aes(y="one",
                     #xlower  = p_05, xupper  = p_95, xmiddle = xmiddle, xmin   = xmin, xmax   = xmax),
                     xlower  = p_01, xupper  = p_99, xmiddle = xmiddle, xmin   = xmin, xmax   = xmax),
                 show.legend = FALSE, fatten=1,
                 whisker.linewidth = 1, whisker.colour = colext,
                 fill=colout)+
    geom_boxplot(stat="identity", coef = 0,
                 aes(y="one",
                     #xlower  = xlower, xupper  = xupper, xmiddle = xmiddle, xmin   = xmin, xmax   = xmax),
                     xlower  = xlower, xupper  = xupper, xmiddle = xmiddle, xmin   = xlower, xmax   = xupper),
                 show.legend = FALSE, fatten=1,
                 median.colour = "grey50", median.linetype = 2, median.linewidth = 0.5,
                 fill=colmid)+
    #scale_x_continuous(breaks = xqntls_e,
    #                   labels = paste0("P",qntls_e*100))+
    coord_cartesian(xlim = xlims, ylim=c(0,2), expand = FALSE)+
    labs(fill=NULL)+
    #theme_minimal()+
    theme(axis.line.x = element_line("black"),
          axis.ticks.x  = element_line("black"),
          axis.line.y = element_blank(),
          axis.title.y  = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y  = element_blank(),
          panel.grid = element_blank())
  
  p4 <- patchwork::wrap_plots(p1,p2,p3, ncol=1, guides="collect") &
      theme(legend.position = "none")
  return(list(p1=p1,p2=p2,p3=p3,p4=p4))
}


df <- data.frame(label = c("L","Q1","M","Q3","U"), probability = c(0.01,0.25,0.5,0.75,0.99), value = qlnorm(c(0.01,0.25,0.5,0.75,0.99),0,0.5))
df <- data.frame(label = c("L","Q1","M","Q3","U"), probability = c(0.01,0.25,0.5,0.75,0.99), value = c(0,qlnorm(c(0.25,0.5,0.75,0.99),0,0.5)))
#df <- data.frame(label = c("L","Q1","M","Q3","U"), probability = c(0.01,0.25,0.5,0.75,0.99), value = qnorm(c(0.01,0.25,0.5,0.75,0.99),0,0.2))

jdist <- get_dist(df,nonnegative = FALSE)
jdist <- get_dist(df,nonnegative = TRUE)
plot_list <- make_plot(jdist)
plot_list$p4
