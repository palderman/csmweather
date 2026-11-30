calc_pressure <- function(elevation){
  # Eq 7 from Allen et al (1998) (i.e. FAO-56)
  # elevation in meters above mean sea level
  101.3*(293-0.0065*elevation/293)**5.26
}

psychrometric_constant <- function(pressure,
                                   lambda = 2.45,
                                   c_p = 1.103e-3,
                                   epsilon = 0.622){
  # Eq 8 from Allen et al (1998) (i.e. FAO-56)
  # pressure in units kPa
  # result in units kPa per degree C
  c_p*pressure/epsilon/lambda
}

psych_constant <- function(P){
  # P = pressure in units kPa
  # result in units kPa per degree C
  0.000665*P
}

saturation_vapor_pressure <- function(temperature){
  # Eq 11 from Allen et al (1998) (i.e. FAO-56)
  # temperature in C
  # result in kPa
  0.6108*exp(17.27*temperature/(temperature + 237.3))
}

slope_saturation_vapor_pressure <- function(temperature){
  # Eq 13 from Allen et al (1998) (i.e. FAO-56)
  # result in units kPa per degree C
  4098*saturation_vapor_pressure(temperature)/(temperature + 237.3)
}

slope_VPT <- function(T){
  # T = daily mean air temperature
  # result in units kPa per degree C
  2503*exp(17.27*T/(T+237.3))/(T+237.3)**2
}

sat_vap_pres <- function(T){
  # T = air temperature in C
  0.6108*exp(17.27*T/(T+237.3))
}

daily_saturation_vapor_pressure <- function(tmax, tmin){
  # tmax and tmin in C
  # result in kPa
  (saturation_vapor_pressure(tmax)+saturation_vapor_pressure(tmin))/2
}

daily_actual_vapor_pressure <- function(vprs, tdew, rhmax, rhmin, tmax, tmin){
  # vprs in kPa
  # tdew, tmax, tmin in C
  # rhmax, rhmin in percent
  if(!is.null(vprs)){
    vprs
  }else if(!is.null(tdew)){
    sat_var_pres(tdew)
  }else if(!is.null(rhmax) & !is.null(rhmin) &
           !is.null(tmax) & ! is.null(tmin)){
    (sat_vap_pres(tmin)*rhmax/100 + sat_vap_pres(tmax)*rhmin)/2
  }else if(!is.null(rhmax) & !is.null(tmin)){
    sat_vap_pres(tmin)*rhmax/100
  }else if(!is.null(rhmin) & !is.null(tmax)){
    sat_vap_pres(tmax)*rhmin
  }else if(!is.null(tmin)){
    sat_vap_pres(tmin-2)
  }else{
    stop("Cannot calculate actual vapor pressure with supplied arguments.")
  }
}

actual_vapor_pressure <- function(vprs, tdew, rhum, tavg, tmin){
  # vprs in kPa
  # tdew, tmax, tmin in C
  # rhmax, rhmin in percent
  if(!is.null(vprs)){
    vprs
  }else if(!is.null(tdew)){
    sat_var_pres(tdew)
  }else if(!is.null(rhum)){
    sat_vap_pres(tavg)*rhmax/100
  }else if(!is.null(tmin)){
    sat_vap_pres(tmin-2)
  }else{
    stop("Cannot calculate actual vapor pressure with supplied arguments.")
  }
}

net_shortwave <- function(srad, albedo = 0.23){
  (1-albedo)*srad
}

solar_declination <- function(doy){
  0.409*sin(2*pi*doy/365-1.39)
}

inverse_relative_distance <- function(doy){
  1 + 0.033*cos(2*pi*doy/365)
}

calc_omega_s <- function(latitude, doy){
  psi <- latitude*pi/180
  # Eq 24 from Allen et al (1998) (i.e. FAO-56)
  del <- solar_declination(doy)
  # Eq 25 from Allen et al (1998) (i.e. FAO-56)
  acos(-tan(psi)*tan(del))
}

daily_extraterrestrial_solar_radiation <- function(latitude, doy = 1:365){
  # G_sc = solar constant
  G_sc <- 0.0820
  psi <- latitude*pi/180
  # Eq 23 from Allen et al (1998) (i.e. FAO-56)
  d_r <- inverse_relative_distance(doy)
  # Eq 24 from Allen et al (1998) (i.e. FAO-56)
  del <- solar_declination(doy)
  # Eq 25 from Allen et al (1998) (i.e. FAO-56)
  omega_s <- acos(-tan(psi)*tan(del))
  # Eq 21 from Allen et al (1998) (i.e. FAO-56)
  24*60/pi*G_sc*d_r*(omega_s*sin(psi)*sin(del)+cos(psi)*cos(del)*sin(omega_s))
}

time_zone_longitude <- function(longitude){
  round(longitude / 15)*15
}

subdaily_extraterrestrial_solar_radiation <- function(latitude, longitude,
                                                      doy = rep(1:365, each = 24),
                                                      t = rep(1:24, 365),
                                                      t_l = 1){
  psi <- latitude*pi/180
  # Eq 24 from Allen et al (1998) (i.e. FAO-56)
  del <- solar_declination(doy)
  # Eq 25 from Allen et al (1998) (i.e. FAO-56)
  omega_s <- acos(-tan(psi)*tan(del))
  # Eq 32 from Allen et al (1998) (i.e. FAO-56)
  S_c <- 0.1645*sin(2*b) - 0.1255*cos(b) - 0.025*sin(b)
  # Eq 31 from Allen et al (1998) (i.e. FAO-56)
  L_z <- time_zone_longitude(longitude)
  omega <- pi/12*((t+2/30*(L_z - longitude) + S_c)-12)
  # t_l length of calculation period in hours
  # G_sc = solar constant
  G_sc <- 0.0820
  # Eq 23 from Allen et al (1998) (i.e. FAO-56)
  d_r <- inverse_relative_distance(doy)
  # Eq 24 from Allen et al (1998) (i.e. FAO-56)
  del <- solar_declination(doy)
  # Eq 33 from Allen et al (1998) (i.e. FAO-56)
  b <- 2*pi*(doy - 81)/364
  # Eq 29 from Allen et al (1998) (i.e. FAO-56)
  omega_1 <- omega - pi*t_l/24
  # Eq 30 from Allen et al (1998) (i.e. FAO-56)
  omega_2 <- omega + pi*t_l/24
  # Eq 28 from Allen et al (1998) (i.e. FAO-56)
  ifelse(
    # Return 0 if sun is below horizon:
    omega < -omega_s | omega > omega_s,
    0,
    12*60/pi*G_sc*d_r*((omega_2 - omega_1)*sin(psi)*sin(del)+cos(psi)*cos(del)*sin(omega_s)))
}

clear_sky_radiation <- function(Ra, a_s, b_s, elevation){
  # Eq 37 from Allen et al (1998) (i.e. FAO-56)
  if(missing(a_s) | missing(b_s)){
    if(missing(elevation)){
      stop("Either elevation or both a_s and b_s must be provided.")
    }else{
      (0.75 + elevation*2e-5)*Ra
    }
  }else{
    (a_s + b_s)*Ra
  }
}

calc_f_cd <- function(Rs, Rso){
  ratio <- Rs/Rso
  ratio <- ifelse(ratio < 0.3, 0.3, ratio)
  ratio <- ifelse(ratio > 1.0, 1.0, ratio)
  f_cd <- 1.35*ratio - 0.35
  f_cd <- ifelse(f_cd < 0.05, 0.05, f_cd)
  f_cd <- ifelse(f_cd > 1.0, 1.0, f_cd)
  f_cd
}

net_longwave_radiation <- function(srad, t_K, ea, latitude, elevation, doy,
                                   interval=1, sigma = 4.901e-9*interval){
  # interval is time interval in days; e.g. hourly would be interval = 1/24
  Ra <- daily_extraterrestrial_solar_radiation(latitude, doy)
  Rso <- clear_sky_radiation(Ra, elevation = elevation)
  f_cd <- calc_f_cd(srad, Rso)
  # from ASCE (2006) Eq. 17
  sigma*f_cd*(0.34 - 0.14*sqrt(e_a))*T_K**4
}


daily_net_longwave_radiation <- function(srad, tmax_K, tmin_K, ea,
                                         latitude, elevation, doy,
                                         interval=1, sigma = 4.901e-9*interval){
  # interval is time interval in days; e.g. hourly would be interval = 1/24
  (net_longwave_radiation(srad, tmax_K, ea, latitude, elevation, doy) +
    net_longwave_radiation(srad, tmin_K, ea, latitude, elevation, doy))/2
}

daily_parameters <- function(crop){
  if(crop == "S"){
    Cn <- 900
    Cd <- 0.34
  }else{
    Cn <- 1600
    Cd <- 0.38
  }
  list(Cn = Cn, Cd = Cd)
}

hourly_parameters <- function(crop, Rn){
  daytime <- Rn > 0
  Cn <- vector(mode = "numeric", length = length(Rn))
  Cd <- vector(mode = "numeric", length = length(Rn))
  if(crop == "S"){
    Cn[] <- 37
    Cd[daytime] <- 0.24
    Cd[!daytime] <- 0.96
  }else{
    Cn[] <- 66
    Cd[daytime] <- 0.25
    Cd[!daytime] <- 1.7
  }
  list(Cn = Cn, Cd = Cd)
}

reference_evapotranspiration <- function(date, srad, tmax, tmin, wind,
                                         latitude, longitude, elevation, wndht,
                                         vprs = NULL, tdew = NULL,
                                         rhmax = NULL, rhmin = NULL, rhum = NULL,
                                         time_step = "daily", crop = "S"){

  stopifnot(crop %in% c("S", "T"))
  stopifnot(time_step %in% c("daily", "hourly"))

  # Set to correct units
  doy <- date |> format("%j") |> as.numeric()
  elev <- units::set_units(elevation, "m") |> units::drop_units()
  tmax_K <- units::set_units(tmax, "Celsius") |>
    units::set_units("Kelvin") |>
    units::drop_units()
  tmax <- units::set_units(tmax, "Celsius") |> units::drop_units()
  tmin_K <- units::set_units(tmin, "Celsius") |>
    units::set_units("Kelvin") |>
    units::drop_units()
  tmin <- units::set_units(tmin, "Celsius") |> units::drop_units()
  wind <- units::set_units(wind, "m/s") |> units::drop_units()
  if(!is.null(vprs)) vprs <- units::set_units(vprs, "kPa") |> units::drop_units()
  if(!is.null(tdew)) tdew <- units::set_units(tdew, "Celsius") |> units::drop_units()
  if(!is.null(rhmin)) rhmin <- units::set_units(rhmin, "percent") |> units::drop_units()
  if(!is.null(rhmax)) rhmax <- units::set_units(rhmax, "percent") |> units::drop_units()

  # Calculate inputs
  tavg <- (tmax + tmin)/2
  tavg_K <- (tmax_K + tmin_K)/2
  Patm <- calc_pressure(elev)
  gamma <- psychrometric_constant(Patm)
  Delta <- slope_saturation_vapor_pressure(tavg)
  if(time_step == "daily"){
    e_s <- daily_saturation_vapor_pressure(tmax = tmax, tmin = tmin)
    e_a <- daily_actual_vapor_pressure(vprs, tdew, rhmax, rhmin, tmax, tmin)
  }else{
    e_s <- saturation_vapor_pressure(tavg)
    e_a <- actual_vapor_pressure(vprs, tdew, rhum, tavg, tmin)
  }
  Rns <- net_shortwave(srad)
  if(time_step == "daily"){
    Rnl <- daily_net_longwave_radiation(srad, tmax_K, tmin_K, e_a, elev)
    Ra <- daily_extraterrestrial_solar_radiation(doy = doy, latitude = latitude)
  }else{
    Ra <- NA_real_
  }
  if(time_step == "daily"){
  }else{
    Rnl <- NA_real_
  }
  Rn <- Rns - Rnl
  u2 <- wth_2m_wind(wind, wndht)

  # Set reference crop parameters
  if(time_step == "daily"){
    prm <- daily_parameters(crop)
  }else{
    prm <- hourly_parameters(crop, Rn)
  }

  # Calculate reference evapotranspiration
  (0.408*Delta*(Rn-G) + gamma*prm[["Cn"]]/(tavg+273)*u2*(e_s - e_a))/
    (Delta + gamma*(1 + prm[["Cd"]]*u2))
}

