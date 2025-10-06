##### Packages ####
require(truncnorm);
require(ltmle);


##### Set parameters ####
n = 1000; 
nrep = 20000;
estim = matrix(NA, nrow = nrep, ncol = 26);


#### Simulation ####
set.seed(8391319);
for(i in 1:nrep){
  A0 = rbinom(n, 1, 0.5);
  H = rtruncnorm(n, a = -2, b = 2);
  R = 1*A0 + 2.5*H + rtruncnorm(n, a = -2, b = 2);
  Q = 1*R + rtruncnorm(n, a = -2, b = 2);
  A1 = rbinom(n, 1, plogis(3*H));
  Y = A1 + Q + rtruncnorm(n, a = -2, b = 2);
  ds = data.frame(H, A0, R, Q, A1, Y);

  ### 0; A0 + Q
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + Q");
  names(Qform) = c("R", "Y");
  estim[i,1] = suppressWarnings(suppressMessages(
                 ltmle(data = ds, 
                 Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
                 Ynodes = "Y", survivalOutcome = FALSE,
                 Qform = Qform,
                 gform = c("A0 ~ 1", "A1 ~ A0 + Q"),
                 abar = c(1,1),
                 SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; A0 + R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + R");
  names(Qform) = c("R", "Y");
  estim[i,2] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

  ### 0; A0 + H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + H");
  names(Qform) = c("R", "Y");
  estim[i,3] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q, A0 + R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + Q + R");
  names(Qform) = c("R", "Y");
  estim[i,4] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + Q + R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

    
  ### 0; Q, A0 + H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + Q + H");
  names(Qform) = c("R", "Y");
  estim[i,5] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

  
  ### 0; A0 + R, H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + R + H");
  names(Qform) = c("R", "Y");
  estim[i,6] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; A0 + Q, R, H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ A0 + Q + R + H");
  names(Qform) = c("R", "Y");
  estim[i,7] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ A0 + Q + R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; A0 + Q, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + Q + H");
  names(Qform) = c("R", "Y");
  estim[i,8] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

  
  ### H; A0 + R, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + R + H");
  names(Qform) = c("R", "Y");
  estim[i,9] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

  
  ### H; A0 + R, Q, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + R + Q + H");
  names(Qform) = c("R", "Y");
  estim[i,10] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + R + Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));


  ### H; H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + H");
  names(Qform) = c("R", "Y");
  estim[i,11] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; Q
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q");
  names(Qform) = c("R", "Y");
  estim[i,12] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ R");
  names(Qform) = c("R", "Y");
  estim[i,13] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; Q + R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + R");
  names(Qform) = c("R", "Y");
  estim[i,14] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q + H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + H");
  names(Qform) = c("R", "Y");
  estim[i,15] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; R + H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ R + H");
  names(Qform) = c("R", "Y");
  estim[i,16] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q + R + H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + R + H");
  names(Qform) = c("R", "Y");
  estim[i,17] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; Q + H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ Q + H");
  names(Qform) = c("R", "Y");
  estim[i,18] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R + H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + H");
  names(Qform) = c("R", "Y");
  estim[i,19] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R + Q + H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + Q + H");
  names(Qform) = c("R", "Y");
  estim[i,20] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### H; A0 + Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + Q");
  names(Qform) = c("R", "Y");
  estim[i,21] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  

  ### H; A0 + R
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + R");
  names(Qform) = c("R", "Y");
  estim[i,22] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  

  ### H; A0 + R  + Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ A0 + R + Q");
  names(Qform) = c("R", "Y");
  estim[i,23] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ A0 + R + Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### H; Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ Q");
  names(Qform) = c("R", "Y");
  estim[i,24] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### H; R
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R");
  names(Qform) = c("R", "Y");
  estim[i,25] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### H; R  + Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + Q");
  names(Qform) = c("R", "Y");
  estim[i,26] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
    if(!i%%100) print(i/nrep*100);               
}

options(scipen = 999);
round(apply(estim, 2, sd), 3);
which.min(apply(estim, 2, sd));
round(apply(estim, 2, sd)/sqrt(nrep), 3)

# > round(apply(estim, 2, sd), 3);
# [1] 0.146 0.175 0.214 0.154 0.165 0.191 0.165 0.148 0.177 0.148 0.201 0.139 0.158
# [14] 0.143 0.165 0.191 0.165 0.148 0.177 0.148 0.128 0.159 0.136 0.119 0.140 0.123
# > which.min(apply(estim, 2, sd));
# [1] 24
# > round(apply(estim, 2, sd)/sqrt(nrep), 3)
# [1] 0.001 0.001 0.002 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001
# [14] 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001 0.001


#### Simulation ####
set.seed(8391319);
for(i in 1:nrep){
  A0 = rbinom(n, 1, 0.5);
  H = rtruncnorm(n, a = -2, b = 2);
  R = 1*A0 + 4*H + rtruncnorm(n, a = -2, b = 2);
  Q = 1*R + rtruncnorm(n, a = -2, b = 2);
  A1 = rbinom(n, 1, plogis(3*H));
  Y = A1 + Q + rtruncnorm(n, a = -2, b = 2);
  ds = data.frame(H, A0, R, Q, A1, Y);
  
  ### 0; Q
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q");
  names(Qform) = c("R", "Y");
  estim[i,1] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ R");
  names(Qform) = c("R", "Y");
  estim[i,2] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### 0; H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ H");
  names(Qform) = c("R", "Y");
  estim[i,3] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q, R
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + R");
  names(Qform) = c("R", "Y");
  estim[i,4] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q, H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + H");
  names(Qform) = c("R", "Y");
  estim[i,5] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; R, H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ R + H");
  names(Qform) = c("R", "Y");
  estim[i,6] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### 0; Q, R, H
  Qform = c("Q.kplus1 ~ 1", "Q.kplus1 ~ Q + R + H");
  names(Qform) = c("R", "Y");
  estim[i,7] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ 1", "A1 ~ Q + R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; Q, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ Q + H");
  names(Qform) = c("R", "Y");
  estim[i,8] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + H");
  names(Qform) = c("R", "Y");
  estim[i,9] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R, Q, H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + Q + H");
  names(Qform) = c("R", "Y");
  estim[i,10] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + Q + H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; H
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ H");
  names(Qform) = c("R", "Y");
  estim[i,11] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ H"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ Q");
  names(Qform) = c("R", "Y");
  estim[i,12] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R");
  names(Qform) = c("R", "Y");
  estim[i,13] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### H; R, Q
  Qform = c("Q.kplus1 ~ H", "Q.kplus1 ~ R + Q");
  names(Qform) = c("R", "Y");
  estim[i,14] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("H", "R", "Q"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ H", "A1 ~ R + Q"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  if(!i%%100) print(i/nrep*100);               
}

options(scipen = 999);
round(apply(estim, 2, sd), 3);
which.min(apply(estim, 2, sd));
round(apply(estim, 2, sd)/sqrt(nrep), 3)

# > round(apply(estim, 2, sd), 3);
# [1] 0.196 0.214 0.248 0.199 0.209 0.230 0.209 0.176 0.201 0.176 0.222 0.160 0.182 0.164
# > which.min(apply(estim, 2, sd));
# [1] 12
# > round(apply(estim, 2, sd)/sqrt(nrep), 3)
# [1] 0.001 0.002 0.002 0.001 0.001 0.002 0.001 0.001 0.001 0.001 0.002 0.001 0.001 0.001




