! Keep legacy CHARACTER*80 labels inside Fortran. R only needs numeric outputs.

subroutine r_ab03(mag, rupdist, lny, sigma, spect, period, iflag, ftype, depth, sc, sd, se)
  implicit none
  character(len=80) :: attenname
  real :: mag, rupdist, lny, sigma, spect, period, ftype, depth, sc, sd, se
  integer :: iflag
  call ab03(mag, rupdist, lny, sigma, spect, attenname, period, iflag, ftype, depth, sc, sd, se)
end subroutine r_ab03

subroutine r_s04_chao2017(mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, vs30_class, &
    period2, iflag, sourcetype, phi, tau, msasflag)
  implicit none
  character(len=80) :: attenname
  real :: mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, period2, sourcetype, phi, tau
  integer :: vs30_class, iflag, msasflag
  call s04_chao2017(mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, vs30_class, attenname, &
    period2, iflag, sourcetype, phi, tau, msasflag)
end subroutine r_s04_chao2017

subroutine r_s04_chao2018(mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, vs30_class, &
    period2, iflag, sourcetype, phi, tau, msasflag)
  implicit none
  character(len=80) :: attenname
  real :: mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, period2, sourcetype, phi, tau
  integer :: vs30_class, iflag, msasflag
  call s04_chao2018(mag, dist, ftype, lny, sigma, spect, vs, ztor, z10, vs30_class, attenname, &
    period2, iflag, sourcetype, phi, tau, msasflag)
end subroutine r_s04_chao2018

subroutine r_gregor06cas(mag, rupdist, lny, sigma, spect, vs30, period, iflag)
  implicit none
  character(len=80) :: attenname
  real :: mag, rupdist, lny, sigma, spect, vs30, period
  integer :: iflag
  call gregor06cas(mag, rupdist, lny, sigma, spect, attenname, vs30, period, iflag)
end subroutine r_gregor06cas

subroutine r_loh96(mag, rupdist, lny, sigma, period)
  implicit none
  character(len=80) :: attenname
  real :: mag, rupdist, lny, sigma, period
  call loh96(mag, rupdist, lny, sigma, attenname, period)
end subroutine r_loh96

subroutine r_youngs97_rock(mag, rupdist, lny, sigma, period, spect, ftype, depth, iflag)
  implicit none
  character(len=80) :: attenname
  real :: mag, rupdist, lny, sigma, period, spect, ftype, depth
  integer :: iflag
  call youngs97_rock(mag, rupdist, lny, sigma, attenname, period, spect, ftype, depth, iflag)
end subroutine r_youngs97_rock

subroutine r_youngs97_soil(mag, rupdist, lny, sigma, period, spect, ftype, depth, iflag)
  implicit none
  character(len=80) :: attenname
  real :: mag, rupdist, lny, sigma, period, spect, ftype, depth
  integer :: iflag
  call youngs97_soil(mag, rupdist, lny, sigma, attenname, period, spect, ftype, depth, iflag)
end subroutine r_youngs97_soil

subroutine r_zhaoetal2006(m, dist, ftype, lny, sigma, sclass, spect, period1, iflag, &
    sourcetype, hypo, phi, tau)
  implicit none
  character(len=80) :: attenname
  real :: m, dist, ftype, lny, sigma, sclass, spect, period1, sourcetype, hypo, phi, tau
  integer :: iflag
  call zhaoetal2006(m, dist, ftype, lny, sigma, sclass, spect, attenname, period1, iflag, &
    sourcetype, hypo, phi, tau)
end subroutine r_zhaoetal2006

subroutine r_zhaoetal2016_cru(m, dist, ftype, lny, sigma, sclass, spect, period1, iflag, &
    sourcetype, depth, phit, taut)
  implicit none
  character(len=80) :: attenname
  real :: m, dist, ftype, lny, sigma, sclass, spect, period1, sourcetype, depth, phit, taut
  integer :: iflag
  call zhaoetal2016_cru(m, dist, ftype, lny, sigma, sclass, spect, attenname, period1, iflag, &
    sourcetype, depth, phit, taut)
end subroutine r_zhaoetal2016_cru

subroutine r_zhaoetal2016_int(m, dist, ftype, lny, sigma, sclass, spect, period1, iflag, &
    sourcetype, depth, phit, taut)
  implicit none
  character(len=80) :: attenname
  real :: m, dist, ftype, lny, sigma, sclass, spect, period1, sourcetype, depth, phit, taut
  integer :: iflag
  call zhaoetal2016_int(m, dist, ftype, lny, sigma, sclass, spect, attenname, period1, iflag, &
    sourcetype, depth, phit, taut)
end subroutine r_zhaoetal2016_int

subroutine r_zhaoetal2016_slab(m, dist, ftype, lny, sigma, sclass, spect, period1, iflag, &
    sourcetype, depth, phit, taut)
  implicit none
  character(len=80) :: attenname
  real :: m, dist, ftype, lny, sigma, sclass, spect, period1, sourcetype, depth, phit, taut
  integer :: iflag
  call zhaoetal2016_slab(m, dist, ftype, lny, sigma, sclass, spect, attenname, period1, iflag, &
    sourcetype, depth, phit, taut)
end subroutine r_zhaoetal2016_slab
