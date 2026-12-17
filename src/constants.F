  MODULE constants

  implicit none

  public

    real :: g,rd,rv,cp,cpinv,cv,cpv,cvv,rcp,                                 &
            cpdcv,rovcp,rddcp,rddcv,rddrv,cvdrd,cpdrd,eps,reps,repsm1,       &
            cpt,cvt,pnum,xlv,lathv,xls,lvdcp,condc,cpl,cpi,lv1,lv2,ls1,ls2,  &
            rhow,c_e1,c_e2,c_s,rcs,earth_radius,govtwo,p00,rp00
    double precision :: rhow_dp,cp_dp,cpl_dp,mw,surften,ru,lv1_dp,lv2_dp, &
                        kappa_s,rho_solute

    type :: pi_chamber_options
      real :: surface_pressure = 83230.0  ! Pa
      real :: particle_gravity = -2.3122  ! m/s^2, vertical acceleration
      real :: vapor_sink = 6.2e-6         ! kg/kg/s
      double precision :: source_rate = 0.01d0  ! cm^-3 min^-1
      double precision :: aerosol_dry_radius = 0.0d0  ! m, zero selects benchmark initialization
      double precision :: aerosol_kappa = 0.0d0
      double precision :: aerosol_rh = 0.0d0
    end type pi_chamber_options
    type(pi_chamber_options) :: pi_chamber

    !$acc declare create (ru,mw,surften,rhow,rhow_dp,kappa_s,rho_solute, &
    !$acc                 lv1,lv1_dp,lv2,lv2_dp,cpl,cpl_dp,cp,cp_dp,eps, &
    !$acc                 p00,rp00)

      !----------------

      integer,parameter :: i8 = selected_int_kind(12)

      ! Population labels stored as exact real values in pdata: assign/copy,
      ! never average.  A/B identify testcase-configured dry components.
      ! Mixed records incorporation of both components, even if a small
      ! component mass fraction subsequently rounds to zero.
      real, parameter :: pop_unset = 0.0  ! Uninitialized/invalid
      real, parameter :: pop_a     = 1.0  ! Pure component A
      real, parameter :: pop_b     = 2.0  ! Pure component B
      real, parameter :: pop_mixed = 3.0  ! Components A and B

      real, parameter ::  pi     = 3.1415926535897932384626433
      real, parameter ::  th0r   = 300.0
      real, parameter ::  to     = 273.15
      real, parameter ::  p00_default = 1.0e5    ! p00 is set in set_constants
      real, parameter ::  piddeg = pi/180.0
      real, parameter ::  degdpi = 180.0/pi
      real, parameter ::  clwsat = 1.e-6
      real, parameter ::  karman = 0.40
      real, parameter ::  rkarman = 1.0/karman
      real, parameter ::  omega  = 2.0*pi/86400.0

      !----------------
      ! Implicit vertical diffusion.  For vialpha:
      !      0.0 = explicit forward-in-time (unstable if K dt / (dz^2) > 0.5)
      !      0.5 = implicit centered-in-time (Crank-Nicholson)
      !      1.0 = implicit backward-in-time (implicit Euler)
      real, parameter ::  vialpha = 1.0

      ! DO NOT CHANGE VIBETA:
      real, parameter ::  vibeta = 1.0 - vialpha

      !----------------

      ! open bc phase velocity:
      real, parameter ::  cstar = 30.0

      ! open bc max velocity:
      real, parameter ::  csmax = 350.0

      !----------------

      ! parameters for LES subgrid turbulence:
      real, parameter ::  c_m  = 0.10
      real, parameter ::  c_l  = 0.8165
      real, parameter ::  ri_c = 0.25


      !----------------
      ! stuff for weno / advection:
      real, parameter :: epsilon = 1.0e-18
      !----------------


      integer, parameter :: nrkmax = 3

      real, parameter :: grads_undef  =  -999999.9

      integer, parameter :: undefined_index = -100

      real, parameter :: pdata_buffer = 0.20      ! additional storage space for pdata from
                                                  ! each MPI rank to account for the droplet
                                                  ! communication between MPI ranks;
                                                  ! this is a percent of
                                                  ! "nparcelsMax" value
      integer :: padding                          ! The actual number of words used for 
                                                  ! padding the "pdata" array
      real, parameter :: write_frac_droplet = 1.0 ! fraction of total active droplets
                                                  ! to be written out to a binary file

      real, parameter :: neg_huge = -1.0e30       ! define a large negative number

      integer, parameter :: num_nn = 8,  &        ! Number of nearest neighbor
                            inorth = 1,  &        ! north neighbor index 
                            isouth = 2,  &        ! south neighbor index 
                             iwest = 3,  &        ! west neighbor index 
                             ieast = 4,  &        ! east neighbor index 
                               inw = 5,  &        ! northwest neighbor index 
                               ine = 6,  &        ! northeast neighbor index 
                               isw = 7,  &        ! southwest neighbor index 
                               ise = 8            ! southeast neighbor index 

  CONTAINS

    !ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      subroutine set_constants( testcase, pi_config )
      implicit none

      integer, intent(in) :: testcase,pi_config

      p00 = p00_default
      if( testcase.eq.17 ) p00 = 101700.0
      rp00 = 1.0/p00


      !--------------------
      !  For test cases:

      IF( testcase.eq.4 )THEN

        !  nonprecipitating stratocumulus (Stevens et al, 2005, MWR)
        g      = 9.81
        rd     = 287.0
        cp     = 1015.0
        cp_dp  = 1015.0d0
        cpv    = 1870.0
        xlv    = 2.47e6
        xls    = 2834000.0
        earth_radius  =  6370000.0

      ELSEIF( testcase.eq.5 )THEN

        !  drizzling stratocumulus (Ackerman et al, 2009, MWR)
        g      = 9.81
        rd     = 287.0
        cp     = 1004.0
        cp_dp  = 1004.0d0
        cpv    = 1870.0
        xlv    = 2.50e6
        xls    = 2834000.0
        earth_radius  =  6370000.0

      ELSEIF( testcase.eq.16)THEN

	! Pi chamber DNS
        g      = 0.545
        pi_chamber = pi_chamber_options()
        if( pi_config.eq.1 )then
          g = 9.81
          pi_chamber%surface_pressure = p00
          pi_chamber%particle_gravity = -sqrt(9.81*g)
          pi_chamber%vapor_sink = 0.0
          pi_chamber%source_rate = 0.1d0
          pi_chamber%aerosol_dry_radius = 35.0d-9  ! 70 nm dry diameter
          pi_chamber%aerosol_kappa = 1.28d0
          pi_chamber%aerosol_rh = 0.95d0
        endif
        rd     = 287.04
        cp     = 1005.7
        cp_dp  = 1005.7d0
        cpv    = 1870.0
        xlv    = 2501000.0
        xls    = 2834000.0
        earth_radius  =  6370000.0
      ELSE

        !  RCEMIP
!!!        g      = 9.79764
!!!        rd     = 287.04
!!!        cp     = 1004.64
!!!        cpv    = 1846.0
!!!        xlv    = 2501000.0
!!!        xls    = 2834700.0
!!!        earth_radius  =  6371000.0

        !  cm1 defaults:
        g      = 9.81
        rd     = 287.04
        cp     = 1005.7
        cp_dp  = 1005.7d0
        cpv    = 1870.0
        xlv    = 2501000.0
        xls    = 2834000.0
        earth_radius  =  6370000.0

      ENDIF

      !--------------------

      govtwo = 0.5*g
      rv     = 461.5
      cpinv  = 1.0/cp
      cv     = cp-rd
      cvv    = cpv-rv
      rcp    = 1.0/cp
      cpdcv  = cp/cv
      rovcp  = rd/cp
      rddcp  = rd/cp
      rddcv  = rd/cv
      rddrv  = rd/rv
      cvdrd  = cv/rd
      cpdrd  = cp/rd
      eps    = rd/rv
      reps   = rv/rd
      repsm1 = rv/rd-1.0
      cpt    = (cpv/cp)-1.0
      cvt    = (cvv/cv)-1.0
      pnum   = (cp*rv)-(cpv*rd)
      lathv  = xlv
      lvdcp  = xlv/cp
      condc  = xlv*xlv/(rv*cp)
      cpl    = 4190.0
      cpl_dp = 4190.0d0
      cpi    = 2106.0
      lv1    = xlv+(cpl-cpv)*to
      lv2    = cpl-cpv
    ! kludge !
      lv1_dp = 3134708.0d0
      lv2_dp = 2320.0d0
    ! kludge !
      ls1    = xls+(cpi-cpv)*to
      ls2    = cpi-cpv
      rhow   = 1.0e3
      rhow_dp = 1.0d3
      mw     = 0.018015d0  !kg/mol, molecular weight water
      surften= 7.28d-2   !Droplet surface tension
      ru     = 8.3144d0    !J/mol-K Universal gas constant
      ! Equivalent to old ion=2.0d0, os=1.0d0, ms=0.05844d0 kg/mol
      ! with rho_solute=2000 kg/m^3 and rhow=1000 kg/m^3:
      ! kappa_s = ion*os*mw*rho_solute/(ms*rhow).
      kappa_s = 1.233059548254620d0
      rho_solute   = 2000.0d0    !Solute (NaCl) density [kg/m^3]



      IF( testcase.eq.4 .or. testcase.eq.5 )THEN
        lv1 = xlv
        lv2 = 0.0
      ENDIF


      !DATA FOR LAGRANGIAN DROPLETS


      ! DO NOT CHANGE THESE:
      c_e1 = c_m * c_l * c_l * ( 1.0 / ri_c - 1.0 )
      c_e2 = max( 0.0 , c_m * pi * pi - c_e1 )
      c_s = ( c_m * c_m * c_m / ( c_e1 + c_e2 ) )**0.25   ! Smagorinsky constant
      rcs = 1.0/c_s

      !$acc update device (ru,mw,surften,rhow,rhow_dp,kappa_s,rho_solute, &
      !$acc                lv1,lv1_dp,lv2,lv2_dp,cpl,cpl_dp,cp,cp_dp,eps, &
      !$acc                p00,rp00)

      end subroutine set_constants

    !ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

  END MODULE constants
