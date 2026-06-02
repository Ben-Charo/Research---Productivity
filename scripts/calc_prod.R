calc_prod <- function(fmod,tidy_data, niter){


#Calculate Kmax and store predicted values in datagr
datagr <- predKmax(tidy_data, #our dataframe for which predictions will be made
                   dataset = db, #our reference dataset
                   fmod = fmod, #our formula, which models kmax as a function of fmod (see above)
                   niter = niter, #number of xgboost models run for bootstrap procedure 
                   return = 'pred',
                   verbose = 0,
                   print_every = 0
)

datagr1 <- datagr$pred

#predict instantaneous mortality rate 
datagr1$Md <- with (datagr1, 
                    predM (Lmeas = Size, #predM predicts natural mortality rate
                           Lmax = MaxSizeTL, #vector of fish maximum species lengths 
                           Kmax = Kmax, #vector of fish kmax (output by predKmax)
                           method = 'Gislason'))

#Note: there are ~376 fish for which Kmax is less than 0, which means NANs for mortality (takes log kmax at some point)

#Applying schocastic mortality
datagr1$mortality = rfishprod::applyMstoch(datagr1$Md,t=1)
datagr1 <- datagr1[,-c(3,4,6)]
datagr1 <- na.omit(datagr1) #removes NANs (see above)

#Calculate somatic growth after one day. 
datagr1$somagrowth <- with(datagr1, somaGain(a = a,
                                             b = b, #a and b are length-weight parameters input into the VBGM. 
                                             t = 1,
                                             Lmeas = Size,
                                             Lmax = MaxSizeTL,
                                             Kmax = Kmax))

#Calculating turnover 
datagr1 <- datagr1 |>
  mutate(Biom = a*(Size^b),
         Prod = ifelse(mortality == T, somagrowth,0)) #adjust so Biom is W and

return(datagr1)
}
