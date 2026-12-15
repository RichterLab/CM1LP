  MODULE droplet_module

  implicit none

  private
  public :: droplet_driver,droplet_injection_driver,compute_droplet_substeps, &
            droplet_coalescence_driver,project_droplet_qc_effc, &
            droplet_diag,initialize_droplet_histograms, &
            report_droplet_solver_diagnostics, &
            init_drop_traj,write_drop_traj,close_drop_traj,write_drop_snapshot_nc, &
            drop_traj_elapse_tol, &
            check_droplet_ownership,particle_seed,ngidx, &
            kohler_equil_radius,lognormal_droplet,bomex_lognormal_droplet, &
            bomex_logspaced_droplet,pi_chamber_aerosol, &
            ssgf_nbin,drop_inject_bin_owed,drop_inject_sample_count, &
            aerosol_kappa_background

  !These are quantities which are needed in the droplet_diag output, so must be public
  real :: num100,num1000
  integer :: drop_solver_fallback_substep = 0
  integer :: drop_solver_failure_substep = 0
  integer :: drop_dry_floor_hits_substep = 0
  integer, parameter :: nbins = 130  !Bins for the droplet histograms
  integer, parameter :: n_solver_fail_reasons = 6
  integer, parameter :: solver_fail_initial = 1
  integer, parameter :: solver_fail_trial = 2
  integer, parameter :: solver_fail_thermo = 3
  integer, parameter :: solver_fail_matrix = 4
  integer, parameter :: solver_fail_nonfinite = 5
  integer, parameter :: solver_fail_iterations = 6
  integer :: drop_solver_fallback_reason(n_solver_fail_reasons) = 0
  integer :: drop_solver_failure_reason(n_solver_fail_reasons) = 0
  double precision :: drop_solver_iteration_sums(3) = 0.0d0
  real,dimension(nbins) :: bins_restime  !Bins for droplet residence time
  real,dimension(nbins+1) :: bins_restime_edge  !Bin edges for droplet residence time
  real,dimension(nbins,nbins) :: hist_restime  !Droplet residence time joint pdf (with size)
  real,dimension(nbins) :: bins_radius,hist_radius,hist_dry_radius, &
                           hist_radius10,hist_fallrad,hist_injected, &
                           hist_dry_injected  !Histograms for droplet radius
  double precision,dimension(nbins) :: ssgf_injected  !Injected size distribution normalized as a flux
  double precision,dimension(nbins) :: dN_dlogr_injected  !Injected flux normalized by log-radius bin width
  double precision,dimension(nbins) :: ssgf_dry_injected  !Injected dry-radius distribution normalized as a flux
  double precision,dimension(nbins) :: dN_dlogr_dry_injected  !Injected dry-radius flux normalized by log-radius bin width
  double precision,dimension(nbins) :: hist_solver_failure_dry_radius = 0.0d0
  real,dimension(nbins+1) :: bins_radius_edge  !Bin edges for droplet radius
  real :: restime_min,restime_max,restime_min10,restime_max10,dhres !Bin parameters for droplet residence time
  real :: dhrad,rmin,rmax,rmin10,rmax10  !Bin parameters for droplet size

  double precision :: u10_ssgf 
  double precision :: hist_injected_elapsed = 0.0d0
  double precision :: num_destroyed,num_injected,mass_destroyed,mass_injected !Cumulative particle counts between droplet_diag calls
  double precision :: eng_destroyed,eng_injected,m1_destroyed,m2_destroyed,m1_injected,m2_injected   !Same but for droplet internal energy and momentum
  double precision :: mass_reentry,eng_reentry,m1_reentry,m2_reentry
  double precision :: mass_evap,mass_dpten
  ! Pair rows: AA, AB, BB, A-mixed, B-mixed, mixed-mixed.
  ! Columns: sampled attempts, successful pairs, represented collisions.
  double precision :: coal_by_pair(6,3) = 0.0d0
  character(len=2), parameter :: coal_pair_names(6) = &
       (/ 'aa', 'ab', 'bb', 'am', 'bm', 'mm' /)
  character(len=19), parameter :: coal_count_names(3) = &
       (/ 'coal_pair_attempts ', 'coal_pair_successes', 'coal_collision_mult' /)
  double precision :: coal_pair_attempts,coal_pair_successes,coal_collision_mult
  double precision :: coal_palpha_sum,coal_palpha_mean,coal_palpha_max,coal_gamtil_max

  ! Optional instantaneous diagnostics, total/A/B/mixed; host output buffers.
  double precision, parameter :: pop_diag_missing = 9.969209968386869d36
  double precision :: pop_diag_domain(4,7)
  double precision, allocatable :: pop_diag_profile(:,:,:)
  character(len=6), parameter :: pop_diag_suffix(4) = &
       (/ '_total', '_a    ', '_b    ', '_mixed' /)
  character(len=24), parameter :: pop_diag_names(7) = [character(len=24) :: &
       'dry_mass','component_a_mass','component_b_mass','ncoll_mean', &
       'ncoll_max','collided_fraction','fracb_drymass_mean']
  character(len=100), parameter :: pop_diag_descriptions(7) = [character(len=100) :: &
       'Dry solute mass including multiplicity', &
       'Component A dry mass including material in mixed droplets', &
       'Component B dry mass including material in mixed droplets', &
       'Multiplicity-weighted mean ancestral collisions per physical droplet', &
       'Maximum ancestral collisions per physical droplet', &
       'Fraction of physical droplets with ancestral collisions greater than zero', &
       'Component B dry mass divided by total dry mass']

  ! Full optional A/B/mixed diagnostic families. Interval accumulators
  ! stay rank-local until output; snapshots and reductions live on the host.
  double precision :: pop_events(3,18),pop_hist_events(nbins,3,4)
  double precision :: pop_restime(nbins,nbins,3)
  double precision :: pop_snapshot_domain(3,17),pop_hist_output(nbins,3,16)
  double precision, allocatable :: pop_snapshot_profile(:,:,:)
  double precision, allocatable :: pop_feedback(:,:,:,:,:)
  !$acc declare create(pop_events,pop_hist_events,pop_restime,pop_feedback)
  character(len=32), parameter :: pop_domain_names(17) = [character(len=32) :: &
       'tnumpart', &
       'tnummult', &
       'tnumaerosol', &
       'tnumdrop', &
       'tmasspart', &
       'radavg', &
       'radsqr', &
       'Tpavg', &
       'Tpsqr', &
       'Tfavg', &
       'qfavg', &
       'prsavg', &
       'rhoavg', &
       'radmin', &
       'radmax', &
       'Tpmin', &
       'Tpmax']
  character(len=24), parameter :: pop_domain_units(17) = [character(len=24) :: &
       'No units', &
       'No units', &
       'No units', &
       'No units', &
       'kg', &
       'm', &
       'm^2', &
       'K', &
       'K^2', &
       'K', &
       'kg/kg', &
       'Pa', &
       'kg/m^3', &
       'm', &
       'm', &
       'K', &
       'K']
  character(len=160), parameter :: pop_domain_desc(17) = [character(len=160) :: &
       'Total number of computational droplets in domain', &
       'Total number of droplets in domain (including multiplicity)', &
       'Total number of unactivated aerosols in domain (including multiplicity)', &
       'Total number of activated droplets in domain (including multiplicity)', &
       'Total mass of liquid water in droplets (including multiplicity)', &
       'Multiplicity-weighted average droplet radius', &
       'Multiplicity-weighted average squared droplet radius', &
       'Multiplicity-weighted average droplet temperature', &
       'Multiplicity-weighted average squared droplet temperature', &
       'Multiplicity-weighted average air temperature seen by droplets', &
       'Multiplicity-weighted average water vapor mixing ratio seen by droplets', &
       'Multiplicity-weighted average air pressure seen by droplets', &
       'Multiplicity-weighted average air density seen by droplets', &
       'Minimum droplet radius for all droplets', &
       'Maximum droplet radius for all droplets', &
       'Minimum droplet temperature for all droplets', &
       'Maximum droplet temperature for all droplets']
  character(len=32), parameter :: pop_profile_names(30) = [character(len=32) :: &
       'numconc', &
       'sd_numconc', &
       'massconc', &
       'vp1mean', &
       'vp2mean', &
       'vp3mean', &
       'uf1mean', &
       'uf2mean', &
       'uf3mean', &
       'usgsmean', &
       'vsgsmean', &
       'wsgsmean', &
       'sigm_smean', &
       'vp1msqr', &
       'vp2msqr', &
       'vp3msqr', &
       'Tf', &
       'qf', &
       'Tpmean', &
       'Tpmsqr', &
       'radmean', &
       'radmsqr', &
       'qfsat', &
       'qstarmean', &
       'm1src', &
       'm2src', &
       'm3src', &
       'Tpsrc', &
       'qvsrc', &
       'rhovsrc']
  character(len=24), parameter :: pop_profile_units(30) = [character(len=24) :: &
       '#/m^3', &
       '#/m^3', &
       'kg m-3', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm/s', &
       'm^2/s^2', &
       'm^2/s^2', &
       'm^2/s^2', &
       'm^2/s^2', &
       'K', &
       'kg/kg', &
       'K', &
       'K^2', &
       'm', &
       'm^2', &
       'kg/kg', &
       'kg/kg', &
       'm/s^2', &
       'm/s^2', &
       'm/s^2', &
       'K/s', &
       '(kg/kg)/s', &
       '(kg/m^3)/s']
  character(len=160), parameter :: pop_profile_desc(30) = [character(len=160) :: &
       'Horizontally averaged number concentration of droplets (including multiplicity)', &
       'Horizontally averaged number concentration of superdroplets', &
       'Horizontally averaged mass concentration of droplets (including multiplicity)', &
       'Multiplicity-weighted droplet u-velocity', &
       'Multiplicity-weighted droplet v-velocity', &
       'Multiplicity-weighted droplet w-velocity', &
       'Multiplicity-weighted air u-velocity seen by droplets', &
       'Multiplicity-weighted air v-velocity seen by droplets', &
       'Multiplicity-weighted air w-velocity seen by droplets', &
       'Multiplicity-weighted droplet SGS u-velocity', &
       'Multiplicity-weighted droplet SGS v-velocity', &
       'Multiplicity-weighted droplet SGS w-velocity', &
       'Multiplicity-weighted droplet SGS velocity variance sigm_s', &
       'Multiplicity-weighted squared droplet u-velocity <up^2>', &
       'Multiplicity-weighted squared droplet v-velocity <vp^2>', &
       'Multiplicity-weighted squared droplet w-velocity <wp^2>', &
       'Multiplicity-weighted air temperature at droplet locations', &
       'Multiplicity-weighted water vapor mixing ratio at droplet locations', &
       'Multiplicity-weighted droplet temperature', &
       'Multiplicity-weighted squared droplet temperature <Tp^2>', &
       'Multiplicity-weighted droplet radius', &
       'Multiplicity-weighted squared droplet radius <rp^2>', &
       'Multiplicity-weighted ambient saturation mixing ratio at droplet locations', &
       'Multiplicity-weighted saturation mixing ratio on droplet surfaces', &
       'Droplet-induced tendency term for the u-velocity', &
       'Droplet-induced tendency term for the v-velocity', &
       'Droplet-induced tendency term for the w-velocity', &
       'Droplet-induced tendency term for the potential temperature', &
       'Droplet-induced tendency term for the water vapor mixing ratio', &
       'Droplet-induced tendency term for the water vapor density']
  character(len=32), parameter :: pop_event_names(18) = [character(len=32) :: &
       'num_destroyed', &
       'mass_destroyed', &
       'eng_destroyed', &
       'm1_destroyed', &
       'm2_destroyed', &
       'mass_reentry', &
       'eng_reentry', &
       'm1_reentry', &
       'm2_reentry', &
       'mass_evap', &
       'num100', &
       'num1000', &
       'num_injected', &
       'mass_injected', &
       'eng_injected', &
       'm1_injected', &
       'm2_injected', &
       'mass_dpten']
  character(len=24), parameter :: pop_event_units(18) = [character(len=24) :: &
       '#', &
       'kg', &
       'J', &
       'kg-m/s', &
       'kg-m/s', &
       'kg', &
       'J', &
       'kg m s-1', &
       'kg m s-1', &
       'kg', &
       'No units', &
       'No units', &
       '#', &
       'kg', &
       'J', &
       'kg-m/s', &
       'kg-m/s', &
       'kg']
  character(len=160), parameter :: pop_event_desc(18) = [character(len=160) :: &
       'Number of droplets that fell out since last entry', &
       'Mass droplets that fell out since last entry', &
       'Total internal energy in droplets that fell out since last entry', &
       'Total x-momentum in droplets that fell out since last entry', &
       'Total y-momentum in droplets that fell out since last entry', &
       'Net change in re-entrant droplet mass since last entry', &
       'Net change in re-entrant droplet energy since last entry', &
       'Net change in re-entrant droplet x-momentum since last entry', &
       'Net change in re-entrant droplet y-momentum since last entry', &
       'Total change in mass due to evaporation since last entry', &
       'Number of superdroplets which required solver fallback since last dropdiag', &
       'Number of superdroplets with failed fallback solves since last dropdiag', &
       'Number of droplets injected since last entry', &
       'Total mass of droplets injected since last entry', &
       'Total internal energy of droplets injected since last entry', &
       'Total x-momentum of droplets injected since last entry', &
       'Total y-momentum of droplets injected since last entry', &
       'Total change in vapor source due to evaporation since last entry']
  character(len=32), parameter :: pop_hist_names(16) = [character(len=32) :: &
       'hist_radius', &
       'hist_dry_radius', &
       'hist_radius10', &
       'tnumpart_r', &
       'dN_dr', &
       'dN_dlogr', &
       'dN_dr_dry', &
       'dN_dlogr_dry', &
       'hist_fallrad', &
       'hist_injected', &
       'hist_dry_injected', &
       'hist_solver_failure_dry_radius', &
       'SSGF_injected', &
       'SSGF_dry_injected', &
       'dN_dlogr_injected', &
       'dN_dlogr_dry_injected']
  character(len=24), parameter :: pop_hist_units(16) = [character(len=24) :: &
       '#', &
       '#', &
       '#', &
       '#', &
       'cm^-3 um^-1', &
       'cm^-3', &
       'cm^-3 um^-1', &
       'cm^-3', &
       '#', &
       '#', &
       '#', &
       '# of superdroplets', &
       'm^-2 s^-1 um^-1', &
       'm^-2 s^-1 um^-1', &
       'm^-2 s^-1', &
       'm^-2 s^-1']
  character(len=160), parameter :: pop_hist_desc(16) = [character(len=160) :: &
       'total count for each bin', &
       'total count for each dry-radius bin from solute mass', &
       'total count for each bin only for those under 10m', &
       'Superdroplet count as a function of radius, binned by bins_radius', &
       'droplet number concentration per wet-radius interval', &
       'droplet number concentration per log10 wet-radius interval', &
       'aerosol number concentration per dry-radius interval', &
       'aerosol number concentration per log10 dry-radius interval', &
       'total radius count of droplet which fell out over the past statfrq time', &
       'radius histogram of droplets injected over the past statfrq time', &
       'dry-radius histogram of droplets injected over the past statfrq time', &
       'failed superdroplet solves by dry-radius bin since the previous dropdiag record', &
       'injected droplet size distribution normalized by area, time, and radius-bin width', &
       'injected dry-radius distribution normalized by area, time, and radius-bin width', &
       'injected droplet size distribution normalized by area, time, and log10 radius-bin width', &
       'injected dry-radius distribution normalized by area, time, and log10 radius-bin width']

  real, allocatable, dimension(:) :: sfs_fs_profile

  integer :: particle_seed

  integer :: ngidx  !Each MPI rank will keep a "global" particle index counter which increases for every new particle created on this rank

  real, parameter :: drop_traj_elapse_tol = 1.0e-6
#ifdef NETCDF
  character(len=*), parameter :: traj_filename = 'cm1out_trajectories.nc'
  integer, parameter :: traj_chunk = 65536, traj_num_fields = 15
  character(len=24), parameter :: traj_fields(traj_num_fields) = [character(len=24) :: &
    'x','y','z','vpx','vpy','vpz','radius','particle_temperature','solute_mass', &
    'multiplicity','air_temperature','air_qv','population','fraction_b','ancestral_collisions']
  character(len=10), parameter :: traj_units(traj_num_fields) = [character(len=10) :: &
    'm','m','m','m s-1','m s-1','m s-1','m','K','kg','1','K','kg kg-1','1','1','1']
  integer :: traj_ncid = -1, traj_count = 0, traj_obs_count = 0
  integer :: traj_time_var, traj_index_var, traj_id_var, traj_particle_var, traj_rank_var
  integer :: traj_complete_var
  integer :: traj_field_vars(traj_num_fields)
  double precision :: traj_last_time = -huge(0.0d0)
  integer(selected_int_kind(12)), allocatable :: traj_keys(:)
  integer, allocatable :: traj_rows(:)
#endif

  double precision :: bomex_bin_weight(nbins) = 0.0d0
  double precision :: bomex_total_weight = 0.0d0
  logical :: bomex_bins_initialized = .false.

  ! Testcase 17 weighted-background particles must retain their dry mass and
  ! multiplicity after fallout.  These rank-local buffers bridge the particle
  ! compaction in droplet_driver and the reinjection at the end of the substeps.
  real, allocatable :: background_reinject_ms(:)
  real, allocatable :: background_reinject_mult(:)
  integer :: background_reinject_count = 0

  ! If we already know that a parcel stays on the same process 
  !    in the previous time step and it is still here, we start 
  !    the location search from the previous index and limit 
  !    the search range using the parameter below;
  ! This assumes that a parcel does not move too far and does
  !    not move between processes within this subroutine?
  integer, parameter :: location_offset = 16

  !For testing: set this parameter to ".false." to make droplet injection deterministic (not random)
  logical, parameter :: random_droplets = .true.
  real, parameter :: aerosol_kappa_background = 0.6
  real, parameter :: aerosol_kappa_monahan = 1.2
  real, parameter :: monahan_aerosol_mult = 3.0e6
  double precision, parameter :: aerosols_inject_start_time = 1800.0d0
  double precision, parameter :: aerosols_inject_end_time = 12600.0d0
  double precision, parameter :: aerosols_reinject_end_time = 12600.0d0
  integer, parameter :: ssgf_nbin = 100
  integer, parameter :: source_bins_sea_spray = 1
  integer, parameter :: source_bins_monahan = 2
  double precision :: ssgf_binsdata(ssgf_nbin) = 0.0d0
  double precision :: ssgf_binsdata10(ssgf_nbin) = 0.0d0
  double precision :: ssgf_binsdata_edge(ssgf_nbin+1) = 0.0d0
  double precision :: ssgf_binsdata10_edge(ssgf_nbin+1) = 0.0d0
  logical :: ssgf_bins_initialized = .false.
  integer :: ssgf_bins_source = 0
  double precision :: drop_inject_bin_owed(ssgf_nbin) = 0.0d0
  logical :: drop_inject_zero_warned = .false.
  integer :: drop_inject_sample_count = 0

  integer, parameter :: hall_nr = 15
  integer, parameter :: hall_nq = 21
  double precision, dimension(hall_nr), save :: hall_r0 = (/ &
       6.0d0,  8.0d0, 10.0d0, 15.0d0, 20.0d0, &
      25.0d0, 30.0d0, 40.0d0, 50.0d0, 60.0d0, &
      70.0d0,100.0d0,150.0d0,200.0d0,300.0d0 /)
  double precision, dimension(hall_nq), save :: hall_rat = (/ &
      0.0d0, 0.05d0, 0.10d0, 0.15d0, 0.20d0, &
      0.25d0,0.30d0, 0.35d0, 0.40d0, 0.45d0, &
      0.50d0,0.55d0, 0.60d0, 0.65d0, 0.70d0, &
      0.75d0,0.80d0, 0.85d0, 0.90d0, 0.95d0, 1.0d0 /)
  double precision, dimension(hall_nr,hall_nq), save :: hall_ecoll = reshape((/ &
      0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.001d0, &
      0.001d0,0.001d0,0.001d0,0.001d0,0.001d0,0.003d0,0.003d0,0.003d0,0.004d0,0.005d0, &
      0.005d0,0.005d0,0.010d0,0.100d0,0.050d0,0.200d0,0.500d0,0.770d0,0.870d0,0.970d0, &
      0.007d0,0.007d0,0.007d0,0.008d0,0.009d0,0.010d0,0.010d0,0.070d0,0.400d0,0.430d0, &
      0.580d0,0.790d0,0.930d0,0.960d0,1.000d0,0.009d0,0.009d0,0.009d0,0.012d0,0.015d0, &
      0.010d0,0.020d0,0.280d0,0.600d0,0.640d0,0.750d0,0.910d0,0.970d0,0.980d0,1.000d0, &
      0.014d0,0.014d0,0.014d0,0.015d0,0.016d0,0.030d0,0.060d0,0.500d0,0.700d0,0.770d0, &
      0.840d0,0.950d0,0.970d0,1.000d0,1.000d0,0.017d0,0.017d0,0.017d0,0.020d0,0.022d0, &
      0.060d0,0.100d0,0.620d0,0.780d0,0.840d0,0.880d0,0.950d0,1.000d0,1.000d0,1.000d0, &
      0.030d0,0.030d0,0.024d0,0.022d0,0.032d0,0.062d0,0.200d0,0.680d0,0.830d0,0.870d0, &
      0.900d0,0.950d0,1.000d0,1.000d0,1.000d0,0.025d0,0.025d0,0.025d0,0.036d0,0.043d0, &
      0.130d0,0.270d0,0.740d0,0.860d0,0.890d0,0.920d0,1.000d0,1.000d0,1.000d0,1.000d0, &
      0.027d0,0.027d0,0.027d0,0.040d0,0.052d0,0.200d0,0.400d0,0.780d0,0.880d0,0.900d0, &
      0.940d0,1.000d0,1.000d0,1.000d0,1.000d0,0.030d0,0.030d0,0.030d0,0.047d0,0.064d0, &
      0.250d0,0.500d0,0.800d0,0.900d0,0.910d0,0.950d0,1.000d0,1.000d0,1.000d0,1.000d0, &
      0.040d0,0.040d0,0.033d0,0.037d0,0.068d0,0.240d0,0.550d0,0.800d0,0.900d0,0.910d0, &
      0.950d0,1.000d0,1.000d0,1.000d0,1.000d0,0.035d0,0.035d0,0.035d0,0.055d0,0.079d0, &
      0.290d0,0.580d0,0.800d0,0.900d0,0.910d0,0.950d0,1.000d0,1.000d0,1.000d0,1.000d0, &
      0.037d0,0.037d0,0.037d0,0.062d0,0.082d0,0.290d0,0.590d0,0.780d0,0.900d0,0.910d0, &
      0.950d0,1.000d0,1.000d0,1.000d0,1.000d0,0.037d0,0.037d0,0.037d0,0.060d0,0.080d0, &
      0.290d0,0.580d0,0.770d0,0.890d0,0.910d0,0.950d0,1.000d0,1.000d0,1.000d0,1.000d0, &
      0.037d0,0.037d0,0.037d0,0.041d0,0.075d0,0.250d0,0.540d0,0.760d0,0.880d0,0.920d0, &
      0.950d0,1.000d0,1.000d0,1.000d0,1.000d0,0.037d0,0.037d0,0.037d0,0.052d0,0.067d0, &
      0.250d0,0.510d0,0.770d0,0.880d0,0.930d0,0.970d0,1.000d0,1.000d0,1.000d0,1.000d0, &
      0.037d0,0.037d0,0.037d0,0.047d0,0.057d0,0.250d0,0.490d0,0.770d0,0.890d0,0.950d0, &
      1.000d0,1.000d0,1.000d0,1.000d0,1.000d0,0.036d0,0.036d0,0.036d0,0.042d0,0.048d0, &
      0.230d0,0.470d0,0.780d0,0.920d0,1.000d0,1.020d0,1.020d0,1.020d0,1.020d0,1.020d0, &
      0.040d0,0.040d0,0.035d0,0.033d0,0.040d0,0.112d0,0.450d0,0.790d0,1.010d0,1.030d0, &
      1.040d0,1.040d0,1.040d0,1.040d0,1.040d0,0.033d0,0.033d0,0.033d0,0.033d0,0.033d0, &
      0.119d0,0.470d0,0.950d0,1.300d0,1.700d0,2.300d0,2.300d0,2.300d0,2.300d0,2.300d0, &
      0.027d0,0.027d0,0.027d0,0.027d0,0.027d0,0.125d0,0.520d0,1.400d0,2.300d0,3.000d0, &
      4.000d0,4.000d0,4.000d0,4.000d0,4.000d0 /), (/ hall_nr,hall_nq /))

  !$acc declare create (hist_restime,hist_radius,hist_dry_radius,hist_radius10, &
  !$acc                 hist_fallrad,hist_injected,hist_dry_injected, &
  !$acc                 restime_min,restime_max, &
  !$acc                 restime_min10,restime_max10,dhres,dhrad, &
  !$acc                 rmin,rmax,rmin10,rmax10,num_destroyed,mass_evap,mass_dpten, &
  !$acc                 num_injected,mass_destroyed,mass_injected, &
  !$acc                 mass_reentry,eng_reentry,m1_reentry,m2_reentry, &
  !$acc                 eng_destroyed,eng_injected,m1_destroyed,m2_destroyed,m1_injected,m2_injected, &
  !$acc                 coal_pair_attempts,coal_pair_successes,coal_collision_mult, &
  !$acc                 coal_palpha_sum,coal_palpha_mean,coal_palpha_max,coal_gamtil_max, &
  !$acc                 num100,num1000,ngidx,drop_solver_fallback_substep, &
  !$acc                 drop_solver_failure_substep,drop_dry_floor_hits_substep, &
  !$acc                 drop_solver_fallback_reason, &
  !$acc                 drop_solver_failure_reason,hist_solver_failure_dry_radius, &
  !$acc                 drop_solver_iteration_sums,background_reinject_count)
  !$acc declare copyin(hall_r0,hall_rat,hall_ecoll)

  public :: finish_population_feedback

  CONTAINS

      subroutine droplet_driver (dt,dbldt,mtime,xh,uh,ruh,xf,yh,vh, &
                                 rvh,yf,zh,mh,rmh,zf,mf,zs,sigma, &
                                 sigmaf,znt,rho,ua,va,wa,s10,khh,khv, &
                                 tkea,dissten,pdata, &
                                 th_in,qa,th0,pi0,ppa,prs,ta,pw1,pw2, &
                                 pe1,pe2,ps1,ps2,pn1,pn2,nw1,nw2,ne1, &
                                 ne2,sw1,sw2,se1,se2,reqs_p,sw31,sw32, &
                                 se31,se32,ss31,ss32,sn31,sn32,n3w1, &
                                 n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2, &
                                 reqs_s,dpten,pdata_locind,nstep,num_fallout_out, &
                                 solver_fallback_out,solver_failure_out)

      use input, only : ib,ie,jb,je,kb,ke,ibl,iel,jbl,jel,numq,ni,nj, &
          nk,nkp1,imp,jmp,kmp,rmp,cmp,kmt,npvals,npvars,cgs1,cgs2,cgs3, &
          cgt1,cgt2,cgt3,bbc,tbc,imove,zt,rzt,umove,vmove,nqv, &
          ibc,iec,jbc,jec,kbc,kec,ibt,iet,jbt,jet,kbt,ket, &
          terrain_flag,nx,ny,axisymm,nodex,nodey,myi,myj,viscosity, &
          prx,pry,prz,prsig,pract,prvpx,prvpy,prvpz,prtp,prrp,prmult, &
          prms,prkap,przs,pru,prv,prw,prt,prqv,prprs,prrho,prtime, &
          prpidx,prprocidx,prpop, &
          timestats,time_droplet,mytime,ierr,maxx, &
          maxy,maxz,ierr,mynw,mysw,myne,myse,mynorth,mysouth,myeast, &
          mywest,myid,nparcelsLocal,nparcelsLocalActive, &
          time_phys_H2D,time_phys_D2H,time_dropC1,time_dropC2,time_dropC3, &
          time_dropC4,ngxy,dx,dy,dz,testcase,drop_sgs_opt,drop_stability_diag, &
          psd_sampling_opt,drop_pop_diag
      use constants
      use comm_module
      use comm_droplet_module
      use parcel_module
#ifdef MPI
      use mpi
#endif
      use MersenneTwister_mod
#ifdef _OPENACC
      use cutensorex
#endif

      implicit none

!-----------------------------------------------------------------------
!  This subroutine updates the parcel locations
!-----------------------------------------------------------------------

      real, intent(in) :: dt
      integer, intent(in) :: nstep
      integer, intent(out) :: num_fallout_out
      integer, intent(out) :: solver_fallback_out,solver_failure_out
      double precision, intent(in) :: dbldt
      double precision, intent(in) :: mtime
      real, intent(in), dimension(ib:ie) :: xh,uh,ruh
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je) :: yh,vh,rvh
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: zh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: mh,rmh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf,mf
      real, intent(in), dimension(ib:ie,jb:je) :: zs
      real, intent(in), dimension(kb:ke) :: sigma
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(in), dimension(ib:ie,jb:je) :: znt
      real, intent(in), dimension(ibl:iel,jbl:jel) :: s10
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: rho,prs,ta
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: pi0,th0,th_in,ppa
      double precision, intent(inout), dimension(ib:ie,jb:je,kb:ke,5) :: dpten
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke,numq) :: qa
      real, intent(inout), dimension(ib:ie+1,jb:je,kb:ke) :: ua
      real, intent(inout), dimension(ib:ie,jb:je+1,kb:ke) :: va
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke+1) :: wa
      real, intent(in), dimension(ibc:iec,jbc:jec,kbc:kec) :: khh,khv
      real, intent(in), dimension(ibt:iet,jbt:jet,kbt:ket) :: tkea
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: dissten
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata

      real, intent(inout), dimension(jmp,kmp) :: pw1,pw2,pe1,pe2
      real, intent(inout), dimension(imp,kmp) :: ps1,ps2,pn1,pn2
      real, intent(inout), dimension(kmt) :: nw1,nw2,ne1,ne2,sw1,sw2,se1,se2
      integer, intent(inout), dimension(rmp) :: reqs_p

      real, intent(inout), dimension(cmp,jmp,kmp)   :: sw31,sw32,se31,se32
      real, intent(inout), dimension(imp,cmp,kmp)   :: ss31,ss32,sn31,sn32
      real, intent(inout), dimension(cmp,cmp,kmt+1) :: n3w1,n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2
      integer, intent(inout), dimension(rmp) :: reqs_s
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind    ! x/y/z location index of each parcel

      !Need to compute the true temperature
!!!      real, dimension(ib:ie,jb:je,kb:ke) :: ta   ! GHB: now passed from solve3

      integer :: n,np,i,j,k,iflag,jflag,kflag
      integer :: pidx,procidx
      integer(i8) :: seed_base
      integer :: ix,iy,iz
      integer, dimension(2) :: numvec
      real :: x3d,y3d,z3d
      integer :: nrkp
      real :: dt2,uu1,vv1,ww1
      real :: sig3d,th_tmp,rand
      real :: dvpdt1,dvpdt2,dvpdt3,drpdt,dtpdt,dmpdt, &
              rp0,taup0,rhop0,x3d0,y3d0,z3d0,sig3d0

      real :: Nup,salinity,part_grav1,part_grav2,part_grav3
      real :: xv,yv,zv,dV,wtx,wty,wtz,wtt
      real :: esl

      double precision :: foot

      real :: uval,vval,wval,qval,prsval,tval,rhoval,rhval
      real :: khhval,khvval,dkhvdzval
      real :: sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval,epssgsval,lsgsval,fsval
      real :: dlogsig_abs,dlogsig_max,dlogsig_mean
      real :: sigdot
      real :: fs_sgs(kb:ke+1)
      double precision :: dlogsig_sum

      logical, parameter :: debug = .false.

      type(randomNumberSequence) :: randomNumbers

      integer :: num_fallout,num_fallout_reinject,idx   !droplets which fell out of domain
      integer :: population_slot
      integer :: background_reinject_slot
      integer :: dlogsig_valid,dlogsig_count
      integer :: dlogsig_gt05,dlogsig_gt1,dlogsig_gt2,dlogsig_gt5
      integer :: numDepart
      integer :: numDepartN, numDepartS, numDepartE, numDepartW, &
                 numDepartSW,numDepartSE,numDepartNE,numDepartNW
      integer, dimension(:), allocatable :: holes_fallout_ind  !their location index in pdata prior to removal

#ifdef MPI 
      integer, dimension(:), allocatable :: holes_ind      ! location index in "pdata" that can add a new droplet
      integer, dimension(:), allocatable :: Depart_ind     ! Index location in "pdata" of a point that is departing
      integer :: Depart(num_nn)                            ! Number of droplets that will enter each nearest 
                                                           ! neighbor at different directions
      integer :: Arrive(num_nn)                            ! Number of droplets that will enter the current
                                                           ! MPI region from each nearest neighbor
      integer :: ptrDepart(num_nn)                         ! Points to the begining of Depart_ind for various departure buffers
      integer :: ptrArrive(num_nn)                         ! Points to the begining of holes_ind for various arrival buffers
      integer, dimension(nparcelsLocal) :: pdata_neighbor  ! array to store the new MPI region info for all the droplets
#endif
      integer :: neighbor                                  ! indicate which MPI region a droplet stays after this time step 

      integer :: numHoles                                  ! total number of empty holes in pdata 
      integer :: numBackfill                               ! total number of droplets to backfill into "pdata" array holes
      integer :: numDepartAlloc,numHolesAlloc,numBackfillAlloc

      integer, dimension(:), allocatable :: backfill_ind   ! indicies of valid droplets to backfill into 
                                                           ! holes  in "pdata" array created by droplet 
                                                           ! fall-out or departure
#ifdef _OPENACC
      ! arrays used by count_prefix operator
      integer :: Cindx(nparcelsLocal)
      integer :: numHolesMask
      integer :: cidxMin,cidxMax,hidxMin,hidxMax
#endif
      logical :: msk(nparcelsLocal)

      logical, parameter :: verbose=.false.
      integer :: errcode,current_rank
      integer(i8) :: nactive_new
      integer :: badActive, firstBad, lastBad
      integer :: badCompact, firstBadCompact, lastBadCompact
      integer :: numArrive_dbg, badArrive, firstBadArrive, lastBadArrive, indx
      integer :: badBackfillSearch, firstBadBackfill, lastBadBackfill, badThis
      integer :: badDepart, firstBadDepart, lastBadDepart
      integer :: badArriveHole, firstBadArriveHole, lastBadArriveHole
      integer :: badArriveN,badArriveS,badArriveW,badArriveE
      integer :: badArriveNW,badArriveNE,badArriveSW,badArriveSE
      integer :: arrN0,arrN1,arrS0,arrS1,arrW0,arrW1,arrE0,arrE1
      integer :: arrNW0,arrNW1,arrNE0,arrNE1,arrSW0,arrSW1,arrSE0,arrSE1
      ! 1) To match the initial and restart runs for total droplet number,
      !    use the following form to calculate the seed value so that it is 
      !    deterministic but varies between different MPI ranks and time steps
      ! 2) Otherwise, use David's original form with date and time to achieve
      !    more randomness but unmatched results between initial and restart runs

      particle_seed = int(mtime) * 1000 + myid
      call new_RandomNumberSequence(randomNumbers, particle_seed)

      if( drop_pop_diag.eq.1 ) call prepare_population_feedback()
      num_fallout = 0  !Reset the number of droplets that have fallen out of physical domain
      num_fallout_reinject = 0
      if (testcase.eq.17 .and. psd_sampling_opt.eq.1 .and. &
          .not.allocated(background_reinject_ms)) then
         allocate(background_reinject_ms(nparcelsLocal))
         allocate(background_reinject_mult(nparcelsLocal))
         background_reinject_count = 0
         !$acc enter data create(background_reinject_ms,background_reinject_mult)
         !$acc update device(background_reinject_count)
      end if
      errcode     = 0  ! Number of errors that occurred in the index search 
      solver_fallback_out = 0
      solver_failure_out = 0
      if (drop_stability_diag.ge.2) then
         drop_solver_fallback_substep = 0
         drop_solver_failure_substep = 0
         !$acc update device(drop_solver_fallback_substep,drop_solver_failure_substep)
      endif
      if (drop_stability_diag.ge.3) then
         drop_solver_fallback_reason = 0
         drop_solver_failure_reason = 0
         drop_solver_iteration_sums = 0.0d0
         drop_dry_floor_hits_substep = 0
         !$acc update device(drop_solver_fallback_reason,drop_solver_failure_reason, &
         !$acc               drop_solver_iteration_sums,drop_dry_floor_hits_substep)
      endif
      numDepartN  = 0
      numDepartS  = 0
      numDepartE  = 0
      numDepartW  = 0
      numDepartNW = 0
      numDepartNE = 0
      numDepartSW = 0
      numDepartSE = 0

!----------------------------------------------------------------------
!  apply bottom/top boundary conditions:
!  [Note:  for u,v the array index (i,j,0) means the surface, ie z=0]
!     (for the parcel subroutines only!)

#ifdef MPI
      !$acc data create(pdata_neighbor,msk,fs_sgs)

      !$acc parallel loop gang vector default(present)
      do np = 1, nparcelsLocalActive
         pdata_neighbor(np) = undefined_index
      end do
      !$acc end parallel
#else
      !$acc data copyin (randomNumbers,randomNumbers%state) create(fs_sgs)
#endif

    IF(bbc.eq.1)THEN
      ! free slip ... extrapolate:
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je
         do i=ib,ie+1
            ua(i,j,0) = cgs1*ua(i,j,1)+cgs2*ua(i,j,2)+cgs3*ua(i,j,3)
         end do
      end do
      !$acc end parallel
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je+1
         do i=ib,ie
            va(i,j,0) = cgs1*va(i,j,1)+cgs2*va(i,j,2)+cgs3*va(i,j,3)
         end do
      end do
      !$acc end parallel
    ELSEIF(bbc.eq.2)THEN
      ! no slip:
      if( imove.eq.1 )then
        !$acc parallel loop gang vector collapse(2) default(present)
        do j=jb,je
           do i=ib,ie+1
              ua(i,j,0) = 0.0 - umove
           end do
        end do
        !$acc end parallel
        !$acc parallel loop gang vector collapse(2) default(present)
        do j=jb,je+1
           do i=ib,ie
              va(i,j,0) = 0.0 - vmove
           end do
        end do
        !$acc end parallel
      else
        !$acc parallel loop gang vector collapse(2) default(present)
        do j=jb,je
           do i=ib,ie+1
              ua(i,j,0) = 0.0
           end do
        end do
        !$acc end parallel
        !$acc parallel loop gang vector collapse(2) default(present)
        do j=jb,je+1
           do i=ib,ie
              va(i,j,0) = 0.0
           end do
        end do
        !$acc end parallel
      endif
    ELSEIF(bbc.eq.3)THEN
      ! u,v near sfc are determined below using log-layer equations
    ENDIF

!----------

    IF(tbc.eq.1)THEN
      ! free slip ... extrapolate:
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je
         do i=ib,ie+1
            ua(i,j,nk+1) = cgt1*ua(i,j,nk)+cgt2*ua(i,j,nk-1)+cgt3*ua(i,j,nk-2)
         end do
      end do
      !$acc end parallel
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je+1
         do i=ib,ie
            va(i,j,nk+1) = cgt1*va(i,j,nk)+cgt2*va(i,j,nk-1)+cgt3*va(i,j,nk-2)
         end do
      end do
      !$acc end parallel
    ELSEIF(tbc.eq.2)THEN
      ! no slip:
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je
         do i=ib,ie+1
            ua(i,j,nk+1) = 0.0
         end do
      end do
      !$acc end parallel
      !$acc parallel loop gang vector collapse(2) default(present)
      do j=jb,je+1
         do i=ib,ie
            va(i,j,nk+1) = 0.0
         end do
      end do
      !$acc end parallel
    ENDIF

!----------

    !$acc parallel loop gang vector collapse(2) default(present)
    do j=jb,je
       do i=ib,ie
          wa(i,j,nk+1) = 0.0
       end do
    end do
    !$acc end parallel

    if (drop_sgs_opt.eq.2) then
       call compute_sfs_fs_profile(ua,va,wa,tkea,fs_sgs)
    else
       do k=kb,ke+1
          fs_sgs(k) = 0.0
       enddo
       if (allocated(sfs_fs_profile)) sfs_fs_profile = 0.0
    endif
    !$acc update device(fs_sgs)

  !Compute temperature for interpolation

  !$acc parallel default(present) private(i,j,k)
  !$acc loop gang vector collapse(3)
  do k=kb,ke
    do j=jb,je
    do i=ib,ie

      !th_tmp = (th0(i,j,k)+th_in(i,j,k))
      !ta(i,j,k) = th_tmp*(pi0(i,j,k)+ppa(i,j,k))
      ta(i,j,k) = (th0(i,j,k)+th_in(i,j,k))*(pi0(i,j,k)+ppa(i,j,k))

    enddo
    enddo
  enddo
  !$acc end parallel

  ! GHB 210714:
    call prepcorners3( ta,sw31,sw32,se31,se32,ss31,ss32,sn31,sn32,  &
                          n3w1,n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2,reqs_s,1)
    call prepcorners3(rho,sw31,sw32,se31,se32,ss31,ss32,sn31,sn32,  &
                          n3w1,n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2,reqs_s,1)
    call prepcorners3(prs,sw31,sw32,se31,se32,ss31,ss32,sn31,sn32,  &
                          n3w1,n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2,reqs_s,1)
    call prepcorners3(qa(ib,jb,kb,nqv),sw31,sw32,se31,se32,ss31,ss32,sn31,sn32,  &
                          n3w1,n3w2,n3e1,n3e2,s3w1,s3w2,s3e1,s3e2,reqs_s,1)

!----------------------------------------------------------------------
!  Loop through all parcels:  if you have it, update it's properties

    dt2 = dt/2.0
    part_grav1 = 0.0
    part_grav2 = 0.0
    part_grav3 = -9.81

    !For Pi chamber, this is often scaled to some other value
    if (testcase.eq.16) then
       part_grav3 = pi_chamber%particle_gravity
    end if


    dlogsig_sum = 0.0d0
    dlogsig_max = 0.0
    dlogsig_count = 0
    dlogsig_gt05 = 0
    dlogsig_gt1 = 0
    dlogsig_gt2 = 0
    dlogsig_gt5 = 0

    current_rank = myid
    !JMD WARNING: Loop does not yet match CPU version.
    !$acc parallel default(present) firstprivate(current_rank)
    !$acc loop gang vector private(dlogsig_abs,dlogsig_valid,background_reinject_slot,population_slot) &
    !$acc reduction(+:num_fallout,num_fallout_reinject) reduction(max:errcode) &
    !$acc reduction(+:dlogsig_sum,dlogsig_count,dlogsig_gt05,dlogsig_gt1,dlogsig_gt2,dlogsig_gt5) &
    !$acc reduction(max:dlogsig_max) &
    !$acc reduction(+:numDepartN,numDepartS,numDepartE,numDepartW) &
    !$acc reduction(+:numDepartNW,numDepartSW,numDepartNE,numDepartSE) &
    !$acc reduction(+:num_destroyed,mass_destroyed,mass_evap,mass_dpten,eng_destroyed,m1_destroyed,m2_destroyed,mass_reentry,eng_reentry,m1_reentry,m2_reentry)
    nploop:  &
    DO np=1,nparcelsLocalActive
      if (pdata(np,prrp).le.0.0 .or. pdata(np,prmult).le.0.0 .or. &
          pdata(np,pract).lt.0.0) then
        errcode = max(errcode,54323)
      endif


      x3d = pdata(np,prx)
      y3d = pdata(np,pry)
      if( .not. terrain_flag )then
        z3d = pdata(np,prz)
      else
        sig3d = pdata(np,prsig)
      endif

      iflag = undefined_index
      jflag = undefined_index
      kflag = 0

      IF(nx.eq.1)THEN
        iflag = 1
      ELSE
        ! cm1r19:
        call find_horizontal_location_index (pdata_locind(np,1), x3d, ib, ie+1, xf, ni+1, iflag) 
      ENDIF
  
      IF(axisymm.eq.1.or.ny.eq.1)THEN
        jflag = 1
      ELSE
        ! cm1r19:
        call find_horizontal_location_index (pdata_locind(np,2), y3d, jb, je+1, yf, nj+1, jflag)  
      ENDIF

#ifdef MPI
! JS: comment out this conflict check for the new MPI interface;
!     otherwise there will be a droplet leak

      ! check for conflict:
!    IF( (iflag.ge.1.and.iflag.le.ni) .and.   &
!        (jflag.ge.1.and.jflag.le.nj) )THEN
!      IF( iflag.eq.ni .and. pdata(np,prx).eq.xf(iflag+1) .and. nodex.gt.1 .and.  myi.ne.nodex ) iflag = -1
!      IF( jflag.eq.nj .and. pdata(np,pry).eq.yf(jflag+1) .and. nodey.gt.1 .and.  myj.ne.nodey ) jflag = -1
!    ENDIF
#endif

      kflag = 1
      if( .not. terrain_flag )then
        !JS-KLUDGE: Somehow I have to use the zf_tmp variable 
        !           for the find_vertical* subroutine,
        !           otherwise the GPU code breaks for nparcels > ~2000
!        !$acc loop seq
!        do k = kb, ke+1
!           zf_tmp(k) = zf(iflag,jflag,k)
!        end do
         do while( z3d.gt.zf(iflag,jflag,kflag+1) )
            kflag = kflag+1
         enddo
         pdata_locind(np,3) = kflag
!         call find_vertical_location_index (pdata_locind(np,3), z3d, kb, ke+1, zf_tmp, kflag, .TRUE.)
      else
         call find_vertical_location_index (pdata_locind(np,3), sig3d, kb, ke+1, sigmaf, kflag, .TRUE.)
      endif

      dvpdt1 = pdata(np,prvpx)
      dvpdt2 = pdata(np,prvpy)
      dvpdt3 = pdata(np,prvpz)
      dtpdt  = pdata(np,prtp)
      drpdt  = pdata(np,prrp)
      dmpdt  = rhow*4.0/3.0*pi*pdata(np,prrp)**3
      
      !Store its old position before getting updated:
      x3d0   = x3d
      y3d0   = y3d
      z3d0   = z3d 
      sig3d0 = sig3d

      call interpolate_to_parcel(np,iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                 uval,vval,wval,tval,qval,rhoval,prsval, &
                                 xh,xf,yh,yf,zh,zf,zs,znt,sigma,sigmaf, &
                                 ua,va,wa,ta,qa,rho,prs,sigdot)

      khhval = 0.0
      khvval = 0.0
      dkhvdzval = 0.0
      sigsgsval = 0.0
      dsgsdxval = 0.0
      dsgsdyval = 0.0
      dsgsdzval = 0.0
      epssgsval = 0.0
      lsgsval = 0.0
      fsval = 0.0
      if (drop_sgs_opt.eq.1) then
        call interpolate_sfs_position_fields(iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                             khhval,khvval,dkhvdzval, &
                                             xh,yh,zf,sigmaf,khh,khv)
      endif
      if (drop_sgs_opt.eq.2) then
        call interpolate_sfs_velocity_fields(iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                             sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval, &
                                             epssgsval,lsgsval,fsval, &
                                             xh,yh,zf,sigmaf,tkea,dissten,fs_sgs)
      endif

      ! NVHPC 23.1 cannot lower TRANSFER inside acc routine seq.
      pidx = transfer(pdata(np,prpidx),0)
      procidx = transfer(pdata(np,prprocidx),0)
      seed_base = mod(abs(int(pidx,i8))*1000003_i8,2147483647_i8)
      seed_base = mod(seed_base + abs(int(procidx,i8))*9176_i8,2147483647_i8)

      call BE_integration (dt,dbldt,nstep,mtime,np,pidx,procidx,current_rank,seed_base,pdata,pdata_locind,xf,yf,zf, &
                           iflag,jflag, &
                           x3d,y3d,z3d,sig3d,uval,vval,wval,qval, &
                           khhval,khvval,dkhvdzval, &
                           sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval, &
                           epssgsval,lsgsval,fsval, &
                           rhoval,prsval,tval,Nup,rhop0,taup0,rp0, &
                           part_grav1,part_grav2,part_grav3,debug, &
                           dlogsig_abs,dlogsig_valid,neighbor,num_fallout,errcode)
      ! FATIMA: B is pure sulfate; mixed salt/sulfate is not reinjected.
      if (testcase.eq.17 .and. pdata(np,pract).lt.0.0 .and. &
          pdata(np,prpop).eq.pop_b) then
         num_fallout_reinject = num_fallout_reinject + 1
         if (psd_sampling_opt.eq.1) then
            !$acc atomic capture
            background_reinject_slot = background_reinject_count
            background_reinject_count = background_reinject_count + 1
            !$acc end atomic
            if (background_reinject_slot.lt.nparcelsLocal) then
               background_reinject_ms(background_reinject_slot+1) = pdata(np,prms)
               background_reinject_mult(background_reinject_slot+1) = pdata(np,prmult)
            else
               errcode = max(errcode,54327)
            end if
         end if
      end if
      if (dlogsig_valid.eq.1) then
         dlogsig_sum = dlogsig_sum + dble(dlogsig_abs)
         dlogsig_max = max(dlogsig_max,dlogsig_abs)
         dlogsig_count = dlogsig_count + 1
         if (dlogsig_abs.gt.0.5) dlogsig_gt05 = dlogsig_gt05 + 1
         if (dlogsig_abs.gt.1.0) dlogsig_gt1 = dlogsig_gt1 + 1
         if (dlogsig_abs.gt.2.0) dlogsig_gt2 = dlogsig_gt2 + 1
         if (dlogsig_abs.gt.5.0) dlogsig_gt5 = dlogsig_gt5 + 1
      endif

#ifdef MPI
      if(neighbor .eq. mynorth) then 
         pdata_neighbor(np) = inorth
         numDepartN=numDepartN+1
      else if(neighbor .eq. mysouth) then 
         pdata_neighbor(np) = isouth
         numDepartS=numDepartS+1
      else if(neighbor .eq. mywest) then 
         pdata_neighbor(np) = iwest
         numDepartW=numDepartW+1
      else if(neighbor .eq. myeast) then 
         pdata_neighbor(np) = ieast
         numDepartE=numDepartE+1
      else if(neighbor .eq. mynw) then 
         pdata_neighbor(np) = inw
         numDepartNW=numDepartNW+1
      else if(neighbor .eq. myne) then 
         pdata_neighbor(np) = ine
         numDepartNE=numDepartNE+1
      else if(neighbor .eq. mysw) then 
         pdata_neighbor(np) = isw
         numDepartSW=numDepartSW+1
      else if(neighbor .eq. myse) then 
         pdata_neighbor(np) = ise
         numDepartSE=numDepartSE+1
      endif
#endif

!-----------------------------------------------------
!  Now perform the two-way coupling based on the changes in droplet momentum,
!  temp, and size
!-----------------------------------------------------

      !Recall that the "old" values are stored in the "d/dt" variables
      dvpdt1 = (pdata(np,prvpx)-dvpdt1)/dt   !Remember to deal with gravity later!
      dvpdt2 = (pdata(np,prvpy)-dvpdt2)/dt
      dvpdt3 = (pdata(np,prvpz)-dvpdt3)/dt
      drpdt  = (pdata(np,prrp)-drpdt)/dt
      dtpdt  = (pdata(np,prtp)-dtpdt)/dt
      dmpdt  = (rhow*4.0/3.0*pi*pdata(np,prrp)**3-dmpdt)/dt

      mass_evap = mass_evap + dmpdt*dt*pdata(np,prmult)
            call population_event(pdata(np,prpop),10, &
                 dble(dmpdt*dt*pdata(np,prmult)))


      !Project the feedback onto the grid, using ORIGINAL location
      call project_feedback(iflag,jflag,kflag,x3d0,y3d0,z3d0,sig3d0, &
                            rhop0,taup0,rp0,tval,dpten, &
                            xh,xf,yh,yf,zh,zf,sigma,sigmaf, &
                            sigdot,dvpdt1,dvpdt2,dvpdt3,drpdt,dtpdt,dmpdt, &
                            rhoval,part_grav1,part_grav2,part_grav3,pdata,np)
      if( drop_pop_diag.eq.1 )then
        population_slot = population_index(pdata(np,prpop))
        if( population_slot.ge.1 )then
      call project_feedback(iflag,jflag,kflag,x3d0,y3d0,z3d0,sig3d0, &
                            rhop0,taup0,rp0,tval,pop_feedback(:,:,:,:,population_slot), &
                            xh,xf,yh,yf,zh,zf,sigma,sigmaf, &
                            sigdot,dvpdt1,dvpdt2,dvpdt3,drpdt,dtpdt,dmpdt, &
                            rhoval,part_grav1,part_grav2,part_grav3,pdata,np)
        endif
      endif


    END DO nploop
    !$acc end parallel
    !$acc wait
    if (drop_sgs_opt.eq.2) then
#ifdef MPI
       call mpi_allreduce(mpi_in_place,dlogsig_sum,1,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_max,1,mpi_real,mpi_max,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_count,1,mpi_integer,mpi_sum,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_gt05,1,mpi_integer,mpi_sum,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_gt1,1,mpi_integer,mpi_sum,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_gt2,1,mpi_integer,mpi_sum,mpi_comm_world,ierr)
       call mpi_allreduce(mpi_in_place,dlogsig_gt5,1,mpi_integer,mpi_sum,mpi_comm_world,ierr)
#endif
       if (dlogsig_count.gt.0) then
          dlogsig_mean = real(dlogsig_sum/dble(dlogsig_count))
       else
          dlogsig_mean = 0.0
       endif
    endif
    if (errcode .gt. 0) then 
       stop 'FATAL error occurred in the index search BE_integration'
    end if


    if( drop_pop_diag.eq.1 ) call population_feedback_mass(dt,rho,ruh,rvh,rmh)

    !$acc parallel default(present) private(i,j,k) reduction(+:foot,mass_dpten)
    !$acc loop gang reduction(+:mass_dpten)
    do k=1,nk
      foot = 0.0d0
      !$acc loop vector collapse(2) reduction(+:foot)
      do j=1,nj
      do i=1,ni
        foot=foot + rho(i,j,k)*dpten(i,j,k,2)*ruh(i)*rvh(j)*rmh(i,j,k)*dt*(dx*dy*dz)
      enddo
      enddo
      mass_dpten=mass_dpten+foot
    enddo
    !$acc end parallel


    !$acc parallel default(present)
    !$acc loop gang vector collapse(3) private(population_slot)
    do k=kb,ke
       do j=jb,je
          do i=ib,ie
             dpten(i,j,k,1) = dpten(i,j,k,1)*pi0(i,j,k)
             if( drop_pop_diag.eq.1 )then
               !$acc loop seq
               do population_slot=1,3
                 pop_feedback(i,j,k,1,population_slot) = pop_feedback(i,j,k,1,population_slot)*pi0(i,j,k)
               enddo
             endif
          end do
       end do
    end do
    !$acc end parallel   
    if(timestats.ge.1) time_droplet=time_droplet+mytime()

    Depart(inorth) = numDepartN
    Depart(isouth) = numDepartS
    Depart(ieast)  = numDepartE
    Depart(iwest)  = numDepartW
    Depart(inw)    = numDepartNW
    Depart(ine)    = numDepartNE
    Depart(isw)    = numDepartSW
    Depart(ise)    = numDepartSE

    numDepart=SUM(Depart)
    numDepartAlloc = max(1,numDepart)
    allocate(Depart_ind(numDepartAlloc))
    !$acc enter data create(Depart_ind)

    numHoles = numDepart + num_fallout + (nparcelsLocal-nparcelsLocalActive)
    numHolesAlloc = max(1,numHoles)

!----------------------------------------------------------------------
!  communicate data  (for MPI runs)
!  note Step 1 is also needed for a non-MPI run

     ! JS: send/receive the droplet information through MPI;
     !     all the calculations below are done on CPU

     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
     ! Step 1: Allocate and assign the "hole" index array and initialize it !
     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

     allocate(holes_ind(numHolesAlloc))
     !$acc enter data create(holes_ind)

     !$acc parallel loop gang vector default(present) 
     do np=1,nparcelsLocal
       msk(np) = (pdata_locind(np,1) .eq. undefined_index) .and. &
                 (pdata_locind(np,2) .eq. undefined_index)
     enddo

#ifdef _OPENACC
     numHolesMask = 0
     !$acc parallel loop gang vector default(present) reduction(+:numHolesMask)
     do np=1,nparcelsLocal
       if(msk(np)) numHolesMask = numHolesMask + 1
     enddo
     !$acc end parallel

     if(numHolesMask .ne. numHoles) then
       stop 'DROPLET HOLE MISMATCH'
     endif

     !$acc data create(Cindx)

     !$acc parallel loop gang vector default(present)
     do np = 1, numHoles
       holes_ind(np) = undefined_index
     end do
     !$acc end parallel

     ! Use a CUDA-based function count_prefix determins which array
     ! elements satisfy a particular condition.  For example consider
     ! locind = [1 2 3 4 undefined 5 6 7 undefined 8]
     ! C = COUNT_PREFIX(mask = (locind .eq. undefined), EXCLUSIVE=.true.)
     ! would generate the array 
     ! C = [0 0 0 0 0 1 1 1 1 2]
     !$acc wait
     Cindx = count_prefix(mask=msk,exclusive=.true.)
     !$acc wait

     cidxMin = huge(1)
     cidxMax = -huge(1)
     hidxMin = huge(1)
     hidxMax = -huge(1)

     !$acc parallel loop gang vector default(present) &
     !$acc reduction(min:cidxMin,hidxMin) reduction(max:cidxMax,hidxMax)
     do np=1,nparcelsLocal
       cidxMin = min(cidxMin,Cindx(np))
       cidxMax = max(cidxMax,Cindx(np))
       if (np.lt.nparcelsLocal) then
         if(Cindx(np) .ne. Cindx(np+1)) then
           hidxMin = min(hidxMin,Cindx(np)+1)
           hidxMax = max(hidxMax,Cindx(np)+1)
         endif
       elseif (msk(np)) then
         hidxMin = min(hidxMin,Cindx(np)+1)
         hidxMax = max(hidxMax,Cindx(np)+1)
       endif
     enddo
     !$acc end parallel

     if(cidxMin.lt.0 .or. cidxMax.gt.numHoles .or. &
        hidxMin.lt.1 .or. hidxMax.gt.numHoles) then
       stop 'DROPLET CINDX BAD'
     endif

     ! collect the location of the special values into a smaller array
     !$acc parallel loop gang vector present(Cindx(1:nparcelsLocal),holes_ind(1:numHolesAlloc))
     do np = 1, nparcelsLocal-1
        if ( Cindx(np) .ne. Cindx(np+1) ) then 
           holes_ind(Cindx(np)+1) = np
        end if
     end do
     !$acc end parallel

     ! Special treatment for the last value in the array
     !$acc serial present(msk(1:nparcelsLocal),Cindx(1:nparcelsLocal),holes_ind(1:numHolesAlloc))
     if(msk(nparcelsLocal)) then
       holes_ind(Cindx(nparcelsLocal)+1) = nparcelsLocal
     endif
     !$acc end serial

     !$acc end data

#else
     !CPU based calculations 
     do np = 1, numHoles
       holes_ind(np) = undefined_index
     end do

     i=0
     do np = 1, nparcelsLocal
       if (msk(np)) then 
          i = i + 1
          holes_ind(i) = np
       end if
     end do
     !$acc update device(holes_ind)
#endif

     if(timestats.ge.1) time_dropC1=time_dropC1+mytime()

     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
     ! Step 2: Setup the indirect addresses for the droplets that are departing !
     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

     ! On the CPU, assign pointers (ptrDepart) into indirect address 
     ! array (Depart_ind) for deprting droplets
     call setupIndexPointers(Depart,ptrDepart)

     ! On the CPU, assign the indirect address array (Depart_ind)
     ! for departing droplets
     call setupDepartDroplet(Depart_ind,ptrDepart,Depart,pdata_neighbor)

     if(timestats.ge.1) time_dropC2=time_dropC2+mytime()

#ifdef MPI
    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
    ! Step 3: Exchange the number of droplets that will enter/leave !
    !         the current MPI region with its nearest neighbor      !
    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

    ! On the CPU determine the number of arriving droplet
    call comm_droplet_number(numHoles,Depart,Arrive)
    !$acc wait


    ! On the CPU assigns pointers (ptrArrive) into indirect address 
    ! array (holes_ind) for arriving droplets
    call setupIndexPointers(Arrive,ptrArrive)

    nactive_new = nparcelsLocalActive + sum(Arrive) - sum(Depart) - num_fallout
    numArrive_dbg = sum(Arrive)

    ! Only holes inside the new active prefix need donor backfill.
    ! Holes above nactive_new become inactive tail slots.
    numBackfill = 0
#ifdef _OPENACC
    !$acc parallel loop gang vector default(present) reduction(+:numBackfill)
#endif
    do n = numArrive_dbg + 1, numHoles
      if (int(holes_ind(n),i8) .le. nactive_new) then
        numBackfill = numBackfill + 1
      endif
    enddo
#ifdef _OPENACC
    !$acc end parallel
#endif
    !$acc wait

    if (nactive_new .lt. 0_i8 .or. &
        nactive_new .gt. int(nparcelsLocal,i8) .or. &
        int(numBackfill,i8) .gt. nparcelsLocalActive) then
      stop 'DROPLET BAD BACKFILL COUNTS'
    endif

    numBackfillAlloc = max(1,numBackfill)
     ! Determine which droplets to relocated from the end of 
     ! the "pdata" array to the remaining holes
     allocate(backfill_ind(numBackfillAlloc))
     !$acc enter data create(backfill_ind)
     badBackfillSearch = 0
     if (numBackfill .gt. 0) then 
       !$acc parallel num_gangs(1) num_workers(1) default(present)
       np = nparcelsLocalActive
       i=0
       do while (i.lt. numBackfill)
         do while (np.gt.0)
           if (int(np,i8).gt.nactive_new .and. .not.msk(np)) exit
           np=np-1
         enddo
         i=i+1
         if (np.gt.0) then
           backfill_ind(i) = np
           np=np-1
         else
           backfill_ind(i) = nparcelsLocalActive+1
         endif
       enddo
       !$acc end parallel
       if(verbose) then
          !$acc update host(backfill_ind)
          print *,'backfill_ind: ',backfill_ind(1:numBackfill)
       endif
     end if

     if (numBackfill .gt. 0) then
       badBackfillSearch = 0
       firstBadBackfill = numBackfill + 1
       lastBadBackfill = 0
       !$acc parallel loop gang vector default(present) private(k) &
       !$acc reduction(+:badBackfillSearch) &
       !$acc reduction(min:firstBadBackfill) reduction(max:lastBadBackfill)
       do n=1,numBackfill
         k = backfill_ind(n)
         if (k .lt. 1 .or. k .gt. nparcelsLocalActive .or. &
             int(k,i8) .le. nactive_new) then
           badBackfillSearch = badBackfillSearch + 1
           firstBadBackfill = min(firstBadBackfill,n)
           lastBadBackfill = max(lastBadBackfill,n)
         endif
       enddo
       !$acc end parallel
     endif

     !$acc wait

     if (badBackfillSearch .gt. 0) then
       !$acc update host(backfill_ind)
       print *,'DROPLET BACKFILL SEARCH EXHAUSTED DETAIL myid=',myid, &
               ' nstep=',nstep
       print *,' active_old=',nparcelsLocalActive,' active_new=', &
               nactive_new,' depart=',sum(Depart),' fallout=',num_fallout
       print *,' arrive=',sum(Arrive),' backfill=',numBackfill, &
               ' bad_donors=',badBackfillSearch
       print *,' first_bad_backfill=',firstBadBackfill, &
               ' last_bad_backfill=',lastBadBackfill
       if (firstBadBackfill.ge.1 .and. firstBadBackfill.le.numBackfill) then
         print *,' first_bad_donor=',backfill_ind(firstBadBackfill)
       endif
       call flush(6)
       stop 'DROPLET BACKFILL SEARCH EXHAUSTED'
     endif

    if(verbose) then 
      write(*,'(f10.3,a6,i4,a8,8i6)') mtime, ' myid: ', myid, ' Depart: ', Depart
      write(*,'(f10.3,a6,i4,a8,8i6)') mtime, ' myid: ', myid, ' Arrive: ', Arrive
      call flush(6)
    endif

    if(timestats.ge.1) time_dropC3=time_dropC3+mytime()

    badArriveHole = 0
    firstBadArriveHole = numArrive_dbg + 1
    lastBadArriveHole = 0
    if (numArrive_dbg.gt.0) then
      !$acc parallel loop gang vector default(present) private(indx,badThis) &
      !$acc reduction(+:badArriveHole) &
      !$acc reduction(min:firstBadArriveHole) reduction(max:lastBadArriveHole)
      do n=1,numArrive_dbg
        indx = holes_ind(n)
        badThis = 0
        if (indx .lt. 1 .or. indx .gt. nparcelsLocal) then
          badThis = 1
        else
          if (.not.msk(indx)) then
            badThis = 1
          endif
          if (n.gt.1) then
            if (holes_ind(n) .le. holes_ind(n-1)) then
              badThis = 1
            endif
          endif
        endif

        if (badThis.ne.0) then
          badArriveHole = badArriveHole + 1
          firstBadArriveHole = min(firstBadArriveHole,n)
          lastBadArriveHole = max(lastBadArriveHole,n)
        endif
      enddo
      !$acc end parallel
    endif

    if (badArriveHole.gt.0) then
      !$acc update host(holes_ind)
      print *,'DROPLET BAD ARRIVAL HOLE BEFORE COMM DETAIL myid=', &
              myid,' nstep=',nstep
      print *,' active_old=',nparcelsLocalActive,' active_new=', &
              nactive_new,' depart=',numDepart,' fallout=',num_fallout
      print *,' arrive=',numArrive_dbg,' backfill=',numBackfill, &
              ' bad_holes=',badArriveHole
      print *,' first_bad_arrival_hole=',firstBadArriveHole, &
              ' last_bad_arrival_hole=',lastBadArriveHole
      if (firstBadArriveHole.ge.1 .and. &
          firstBadArriveHole.le.numArrive_dbg) then
        print *,' first_bad_hole_index=',holes_ind(firstBadArriveHole)
      endif
      print *,' Depart=',Depart
      print *,' Arrive=',Arrive
      call flush(6)
      stop 'DROPLET BAD ARRIVAL HOLE BEFORE COMM'
    endif

    badDepart = 0
    firstBadDepart = numDepart + 1
    lastBadDepart = 0
    if (numDepart.gt.0) then
      !$acc parallel loop gang vector default(present) private(indx,badThis) &
      !$acc reduction(+:badDepart) &
      !$acc reduction(min:firstBadDepart) reduction(max:lastBadDepart)
      do n=1,numDepart
        indx = Depart_ind(n)
        badThis = 0
        if (indx .lt. 1 .or. indx .gt. nparcelsLocalActive) then
          badThis = 1
        else
          if (pdata(indx,prrp) .le. 0.0 .or. &
              pdata(indx,prmult) .le. 0.0 .or. &
              pdata(indx,pract) .lt. 0.0) then
            badThis = 1
          endif
        endif

        if (badThis.ne.0) then
          badDepart = badDepart + 1
          firstBadDepart = min(firstBadDepart,n)
          lastBadDepart = max(lastBadDepart,n)
        endif
      enddo
      !$acc end parallel
    endif

    if (badDepart.gt.0) then
      !$acc update host(Depart_ind)
      print *,'DROPLET BAD DEPARTURE BEFORE COMM DETAIL myid=', &
              myid,' nstep=',nstep
      print *,' active_old=',nparcelsLocalActive,' active_new=', &
              nactive_new,' depart=',numDepart,' fallout=',num_fallout
      print *,' arrive=',numArrive_dbg,' backfill=',numBackfill, &
              ' bad_depart=',badDepart
      print *,' first_bad_depart_slot=',firstBadDepart, &
              ' last_bad_depart_slot=',lastBadDepart
      if (firstBadDepart.ge.1 .and. firstBadDepart.le.numDepart) then
        print *,' first_bad_depart_index=',Depart_ind(firstBadDepart)
      endif
      print *,' Depart=',Depart
      print *,' Arrive=',Arrive
      call flush(6)
      stop 'DROPLET BAD DEPARTURE BEFORE COMM'
    endif

    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
    ! Step 4: Exchange the detailed information of the droplets that will  !
    !         enter/leave the current MPI region with its nearest neighbor !
    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
    ! Most of the indirect address arrays are calculated on the CPU.
    ! So copy them to the GPU

    ! On the GPU, move droplets between different MPI ranks.
    call comm_droplet_value(holes_ind,Depart_ind, Depart,Arrive, &
                            ptrDepart,ptrArrive, pdata)
    !$acc wait

    numArrive_dbg = sum(Arrive)
    nactive_new = nparcelsLocalActive + sum(Arrive) - sum(Depart) - num_fallout

    badArrive = 0
    badArriveN = 0
    badArriveS = 0
    badArriveW = 0
    badArriveE = 0
    badArriveNW = 0
    badArriveNE = 0
    badArriveSW = 0
    badArriveSE = 0
    firstBadArrive = numArrive_dbg + 1
    lastBadArrive = 0
    arrN0  = ptrArrive(inorth)
    arrN1  = arrN0  + Arrive(inorth)
    arrS0  = ptrArrive(isouth)
    arrS1  = arrS0  + Arrive(isouth)
    arrW0  = ptrArrive(iwest)
    arrW1  = arrW0  + Arrive(iwest)
    arrE0  = ptrArrive(ieast)
    arrE1  = arrE0  + Arrive(ieast)
    arrNW0 = ptrArrive(inw)
    arrNW1 = arrNW0 + Arrive(inw)
    arrNE0 = ptrArrive(ine)
    arrNE1 = arrNE0 + Arrive(ine)
    arrSW0 = ptrArrive(isw)
    arrSW1 = arrSW0 + Arrive(isw)
    arrSE0 = ptrArrive(ise)
    arrSE1 = arrSE0 + Arrive(ise)

    if (numArrive_dbg.gt.0) then
      !$acc parallel loop gang vector default(present) private(indx,badThis) &
      !$acc reduction(+:badArrive,badArriveN,badArriveS,badArriveW,badArriveE) &
      !$acc reduction(+:badArriveNW,badArriveNE,badArriveSW,badArriveSE) &
      !$acc reduction(min:firstBadArrive) reduction(max:lastBadArrive)
      do n=1,numArrive_dbg
        indx = holes_ind(n)
        badThis = 0

        if (indx .lt. 1 .or. indx .gt. nparcelsLocal) then
          badThis = 1
        else
          if (pdata(indx,prrp) .le. 0.0 .or. &
              pdata(indx,prmult) .le. 0.0 .or. &
              pdata(indx,pract) .lt. 0.0) then
            badThis = 1
          endif
        endif

        if (badThis .ne. 0) then
          badArrive = badArrive + 1
          firstBadArrive = min(firstBadArrive,n)
          lastBadArrive = max(lastBadArrive,n)
          if (n .ge. arrN0  .and. n .lt. arrN1)  badArriveN  = badArriveN  + 1
          if (n .ge. arrS0  .and. n .lt. arrS1)  badArriveS  = badArriveS  + 1
          if (n .ge. arrW0  .and. n .lt. arrW1)  badArriveW  = badArriveW  + 1
          if (n .ge. arrE0  .and. n .lt. arrE1)  badArriveE  = badArriveE  + 1
          if (n .ge. arrNW0 .and. n .lt. arrNW1) badArriveNW = badArriveNW + 1
          if (n .ge. arrNE0 .and. n .lt. arrNE1) badArriveNE = badArriveNE + 1
          if (n .ge. arrSW0 .and. n .lt. arrSW1) badArriveSW = badArriveSW + 1
          if (n .ge. arrSE0 .and. n .lt. arrSE1) badArriveSE = badArriveSE + 1
        endif
      enddo
      !$acc end parallel
    endif

    if (badArrive.gt.0) then
      !$acc update host(holes_ind)
      print *,'DROPLET BAD ARRIVAL AFTER COMM DETAIL myid=', &
              myid,' nstep=',nstep
      print *,' active_old=',nparcelsLocalActive,' active_new=', &
              nactive_new,' depart=',numDepart,' fallout=',num_fallout
      print *,' arrive=',numArrive_dbg,' backfill=',numBackfill, &
              ' bad_arrive=',badArrive
      print *,' bad_dirs N S W E NW NE SW SE=',badArriveN,badArriveS, &
              badArriveW,badArriveE,badArriveNW,badArriveNE, &
              badArriveSW,badArriveSE
      print *,' first_bad_arrive_slot=',firstBadArrive, &
              ' last_bad_arrive_slot=',lastBadArrive
      if (firstBadArrive.ge.1 .and. firstBadArrive.le.numArrive_dbg) then
        print *,' first_bad_arrive_hole=',holes_ind(firstBadArrive)
      endif
      print *,' Depart=',Depart
      print *,' Arrive=',Arrive
      call flush(6)
      stop 'DROPLET BAD ARRIVAL AFTER COMM'
    endif

    badCompact = 0
    firstBadCompact = numBackfill + 1
    lastBadCompact = 0

    if (numBackfill.gt.0) then
      !$acc parallel loop gang vector default(present) private(indx,k,badThis) &
      !$acc reduction(+:badCompact) &
      !$acc reduction(min:firstBadCompact) reduction(max:lastBadCompact)
      do n=1,numBackfill
        indx = holes_ind(numArrive_dbg+n)
        k = backfill_ind(n)
        badThis = 0

        if (indx .lt. 1 .or. indx .gt. nparcelsLocal) then
          badThis = 1
        elseif (int(indx,i8) .gt. nactive_new) then
          badThis = 1
        endif

        if (k .lt. 1 .or. k .gt. nparcelsLocalActive .or. &
            int(k,i8) .le. nactive_new) then
          badThis = 1
        else
          if (pdata(k,prrp) .le. 0.0 .or. &
              pdata(k,prmult) .le. 0.0 .or. &
              pdata(k,pract) .lt. 0.0) then
            badThis = 1
          endif
        endif

        if (badThis .ne. 0) then
          badCompact = badCompact + 1
          firstBadCompact = min(firstBadCompact,n)
          lastBadCompact = max(lastBadCompact,n)
        endif
      enddo
      !$acc end parallel
    end if

    if (badCompact.gt.0) then
      !$acc update host(holes_ind,backfill_ind)
      print *,'DROPLET BAD COMPACT INDEX DETAIL myid=',myid, &
              ' nstep=',nstep
      print *,' active_old=',nparcelsLocalActive,' active_new=', &
              nactive_new,' depart=',numDepart,' fallout=',num_fallout
      print *,' arrive=',numArrive_dbg,' backfill=',numBackfill, &
              ' bad_compact=',badCompact
      print *,' first_bad_compact=',firstBadCompact, &
              ' last_bad_compact=',lastBadCompact
      if (firstBadCompact.ge.1 .and. firstBadCompact.le.numBackfill) then
        print *,' first_bad_hole=',holes_ind(numArrive_dbg+firstBadCompact), &
                ' first_bad_donor=',backfill_ind(firstBadCompact)
      endif
      print *,' Depart=',Depart
      print *,' Arrive=',Arrive
      call flush(6)
      stop 'DROPLET BAD COMPACT INDEX'
    endif

    ! On the GPU, compress the new "pdata" to make sure that all the active
    !     droplets are contiguous (no "holes" between "pdata" slots)
    call makeContiguous(Depart,Arrive,num_fallout,numBackfill, &
                         holes_ind,backfill_ind,pdata,pdata_locind)
    !$acc wait

    nactive_new = nparcelsLocalActive + sum(Arrive) - sum(Depart) - num_fallout

    badActive = 0
    firstBad = nparcelsLocal + 1
    lastBad = 0

    !$acc parallel loop gang vector default(present) &
    !$acc reduction(+:badActive) reduction(min:firstBad) reduction(max:lastBad)
    do np=1,nactive_new
      if (pdata(np,prrp).le.0.0 .or. pdata(np,prmult).le.0.0 .or. &
          pdata(np,pract).lt.0.0) then
        badActive = badActive + 1
        firstBad = min(firstBad,np)
        lastBad = max(lastBad,np)
      endif
    enddo
    !$acc end parallel

    if (badActive.gt.0) then
      stop 'DROPLET BAD AFTER COMPACT'
    endif

    nparcelsLocalActive = nactive_new


    if(timestats.ge.1) time_dropC4=time_dropC4+mytime()

    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
    ! Step 5: Update the count of new active droplets with contiguous memory !
    !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

#else

!----------------------------------------------------------------------
!  remove the "holes" due to droplets which fell out: collapse pdata and adjust nparcelsLocalActive
!  num_fallout already contains the number which have fallen out

   !Now transfer these to the end of the pdata list
   !Simply move the last particle in the list, pdata(nparcelsLocalActive,:), to a hole and update nparcelsLocalActive

   ! JS: need to gpu-enable the following code section for a non-MPI run
   do np=numHoles,1,-1
      if (holes_ind(np) .eq. nparcelsLocalActive) then
         nparcelsLocalActive = nparcelsLocalActive-1  !If the dead particle is at end, simply reduce nparcelsLocalActive
      else
         pdata(holes_ind(np),:) = pdata(nparcelsLocalActive,:)
         pdata_locind(holes_ind(np),:) = pdata_locind(nparcelsLocalActive,:)
         pdata_neighbor(holes_ind(np)) = pdata_neighbor(nparcelsLocalActive)
         nparcelsLocalActive = nparcelslocalActive-1
      end if
      ! reset all the information for this "dead" droplet
      pdata_locind(nparcelsLocalActive+1,:) = undefined_index
      pdata(nparcelsLocalActive+1,:) = neg_huge
      pdata_neighbor(nparcelsLocalActive+1) = undefined_index
   end do

    if(timestats.ge.1) time_droplet=time_droplet+mytime()

#endif
!$acc end data ! (pdata_neighbr,msk)

    ! free up the memory for temporary variables

     !$acc exit data delete(holes_ind)
     deallocate(holes_ind)

     if(allocated(Depart_ind)) then 
        !$acc exit data delete(Depart_ind)
        deallocate(Depart_ind)
     endif

     if(allocated(backfill_ind)) then 
        !$acc exit data delete(backfill_ind)
        deallocate(backfill_ind)
     endif

!----------------------------------------------------------------------
!  get height ASL:

    if ( terrain_flag ) then
#ifdef _OPENACC
       print *,'WARNING: entering code that has not been ported to OpenACC'
#endif
       call getparcelzs(xh,uh,ruh,xf,yh,vh,rvh,yf,zs,pdata)
       DO np=1,nparcelsLocalActive
         ! get z from sigma:
         ! (see Section 3 of "The governing equations for CM1", 
         !  http://www2.mmm.ucar.edu/people/bryan/cm1/cm1_equations.pdf)
         pdata(np,prz) = pdata(np,przs) + pdata(np,prsig)*((zt-pdata(np,przs))*rzt)
       ENDDO
    endif

    if(timestats.ge.1) time_droplet=time_droplet+mytime()

    if (testcase.eq.17) then
       num_fallout_out = num_fallout_reinject
    else
       num_fallout_out = num_fallout
    end if

    if (drop_stability_diag.ge.2) then
       !$acc update self(drop_solver_fallback_substep,drop_solver_failure_substep)
       solver_fallback_out = drop_solver_fallback_substep
       solver_failure_out = drop_solver_failure_substep
    endif
    if (drop_stability_diag.ge.3) then
       !$acc update self(drop_solver_fallback_reason,drop_solver_failure_reason, &
       !$acc             drop_solver_iteration_sums,drop_dry_floor_hits_substep)
    endif

   end subroutine droplet_driver

!----------------------------------------------------------------------

   subroutine report_droplet_solver_diagnostics(nstep,isub,nsub)

      use input, only : drop_stability_diag,myid,ierr
#ifdef MPI
      use mpi
#endif
      implicit none

      integer, intent(in) :: nstep,isub,nsub
      integer :: fallback_reason_global(n_solver_fail_reasons)
      integer :: failure_reason_global(n_solver_fail_reasons)
      integer :: integer_diag_local(2*n_solver_fail_reasons+1)
      integer :: integer_diag_global(2*n_solver_fail_reasons+1)
      double precision :: iteration_sums_global(3)
      integer :: fallback_total,failure_total
      double precision :: gn_iter_mean,lv_iter_mean,failed_lv_iter_mean

      if (drop_stability_diag.lt.3) return

#ifdef MPI
      integer_diag_local(1:n_solver_fail_reasons) = &
         drop_solver_fallback_reason
      integer_diag_local(n_solver_fail_reasons+1:2*n_solver_fail_reasons) = &
         drop_solver_failure_reason
      integer_diag_local(2*n_solver_fail_reasons+1) = &
         drop_dry_floor_hits_substep
      call MPI_ALLREDUCE(integer_diag_local,integer_diag_global, &
                         2*n_solver_fail_reasons+1,MPI_INTEGER,MPI_SUM, &
                         MPI_COMM_WORLD,ierr)
      fallback_reason_global = integer_diag_global(1:n_solver_fail_reasons)
      failure_reason_global = &
         integer_diag_global(n_solver_fail_reasons+1:2*n_solver_fail_reasons)
      call MPI_ALLREDUCE(drop_solver_iteration_sums,iteration_sums_global,3, &
                         MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,ierr)
#else
      fallback_reason_global = drop_solver_fallback_reason
      failure_reason_global = drop_solver_failure_reason
      iteration_sums_global = drop_solver_iteration_sums
      integer_diag_global(2*n_solver_fail_reasons+1) = &
         drop_dry_floor_hits_substep
#endif

      fallback_total = sum(fallback_reason_global)
      failure_total = sum(failure_reason_global)
      gn_iter_mean = iteration_sums_global(1)/dble(max(1,fallback_total))
      lv_iter_mean = iteration_sums_global(2)/dble(max(1,fallback_total))
      failed_lv_iter_mean = iteration_sums_global(3)/dble(max(1,failure_total))

      if (myid.eq.0 .and. (fallback_total.gt.0 .or. &
          integer_diag_global(2*n_solver_fail_reasons+1).gt.0)) then
         write(*,*) 'DROP_SOLVER_REASONS step=',nstep,' sub=',isub,'/',nsub, &
                    ' fallback_initial=',fallback_reason_global(solver_fail_initial), &
                    ' fallback_trial=',fallback_reason_global(solver_fail_trial), &
                    ' fallback_thermo=',fallback_reason_global(solver_fail_thermo), &
                    ' fallback_matrix=',fallback_reason_global(solver_fail_matrix), &
                    ' fallback_nonfinite=',fallback_reason_global(solver_fail_nonfinite), &
                    ' fallback_iterations=',fallback_reason_global(solver_fail_iterations), &
                    ' failure_initial=',failure_reason_global(solver_fail_initial), &
                    ' failure_trial=',failure_reason_global(solver_fail_trial), &
                    ' failure_thermo=',failure_reason_global(solver_fail_thermo), &
                    ' failure_matrix=',failure_reason_global(solver_fail_matrix), &
                    ' failure_nonfinite=',failure_reason_global(solver_fail_nonfinite), &
                    ' failure_iterations=',failure_reason_global(solver_fail_iterations)
         write(*,*) 'DROP_SOLVER_ITERS step=',nstep,' sub=',isub,'/',nsub, &
                    ' fallback_gn_total=',iteration_sums_global(1), &
                    ' fallback_gn_mean=',gn_iter_mean, &
                    ' fallback_lm_total=',iteration_sums_global(2), &
                    ' fallback_lm_mean=',lv_iter_mean, &
                    ' failed_lm_total=',iteration_sums_global(3), &
                    ' failed_lm_mean=',failed_lv_iter_mean, &
                    ' dry_floor_hits=',integer_diag_global(2*n_solver_fail_reasons+1)
      endif

   end subroutine report_droplet_solver_diagnostics

!----------------------------------------------------------------------

   subroutine compute_droplet_substeps(nstep,mtime,dt,xf,yf,zf,sigmaf,pdata, &
                                      pdata_locind,num_dropsub,cq4pi)

      use input, only : ib,ie,jb,je,kb,ke,ni,nj,nk,npvals,nparcelsLocal, &
          nparcelsLocalActive,nx,ny,axisymm,terrain_flag,viscosity,sc_num, &
          prx,pry,prz,prsig,prrp,prmult,tauc_mult_factor, &
          drop_stability_diag,myid,ierr
      use constants
#ifdef MPI
      use mpi
#endif
      implicit none

      integer, intent(in) :: nstep
      double precision, intent(in) :: mtime
      real, intent(in) :: dt
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind
      integer, intent(out) :: num_dropsub
      real, intent(out) :: cq4pi

      integer :: i,j,k,np,iflag,jflag,kflag,lim_index_local
      integer :: lim_i_local,lim_j_local,lim_k_local,lim_rank
      integer :: lim_i,lim_j,lim_k,lim_nsd
      real :: x3d,y3d,z3d,sig3d,dV,diffv,tauc_selected
      real :: tauc_pi,tauc_4pi,dt_dropsub_diag
      real :: drop_radnc_local,drop_radnc_global
      real :: maxloc_send(2),maxloc_recv(2)
      double precision :: lim_sum_mult,lim_sum_xir,lim_max_xir
      double precision :: lim_max_mult,lim_rmin,lim_rmax,lim_mean_r
      real, dimension(ib:ie,jb:je,kb:ke) :: drop_radnc

      num_dropsub = 1
      cq4pi = 0.0

      if( dt.le.0.0 ) return

      !$acc data create(drop_radnc)

      !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k)
      do k=1,nk
      do j=1,nj
      do i=1,ni
        drop_radnc(i,j,k) = 0.0
      enddo
      enddo
      enddo

      !$acc parallel loop gang vector default(present) &
      !$acc private(np,iflag,jflag,kflag,x3d,y3d,z3d,sig3d,dV)
      do np=1,nparcelsLocalActive
        x3d = pdata(np,prx)
        y3d = pdata(np,pry)
        if( .not. terrain_flag )then
          z3d = pdata(np,prz)
        else
          sig3d = pdata(np,prsig)
        endif

        iflag = undefined_index
        jflag = undefined_index
        kflag = undefined_index

        IF(nx.eq.1)THEN
          iflag = 1
        ELSE
          call find_horizontal_location_index (pdata_locind(np,1), x3d, ib, ie+1, xf, ni+1, iflag)
        ENDIF

        IF(axisymm.eq.1.or.ny.eq.1)THEN
          jflag = 1
        ELSE
          call find_horizontal_location_index (pdata_locind(np,2), y3d, jb, je+1, yf, nj+1, jflag)
        ENDIF

        if( iflag.ge.1 .and. iflag.le.ni .and. jflag.ge.1 .and. jflag.le.nj )then
          kflag = 1
          if( .not. terrain_flag )then
            if( z3d.ge.zf(iflag,jflag,kb) .and. z3d.le.zf(iflag,jflag,ke+1) )then
              do while( z3d.gt.zf(iflag,jflag,kflag+1) )
                kflag = kflag+1
              enddo
              pdata_locind(np,3) = kflag
            else
              kflag = undefined_index
            endif
          else
            if( sig3d.ge.sigmaf(kb) .and. sig3d.le.sigmaf(ke+1) )then
              call find_vertical_location_index (pdata_locind(np,3), sig3d, kb, ke+1, sigmaf, kflag, .TRUE.)
            else
              kflag = undefined_index
            endif
          endif

          if( kflag.ge.1 .and. kflag.le.nk )then
            dV = (xf(iflag+1)-xf(iflag))*(yf(jflag+1)-yf(jflag)) &
               *(zf(iflag,jflag,kflag+1)-zf(iflag,jflag,kflag))
            if( dV.gt.0.0 )then
              !$acc atomic update
              drop_radnc(iflag,jflag,kflag) = drop_radnc(iflag,jflag,kflag) &
                + pdata(np,prrp)*pdata(np,prmult)/dV
            endif
          endif
        endif
      enddo

      ! avg_rad*Nc = sum(mult*radius)/dV, so the largest value gives the
      ! shortest local cloud relaxation time.
      drop_radnc_local = 0.0
      !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k) &
      !$acc reduction(max:drop_radnc_local)
      do k=1,nk
      do j=1,nj
      do i=1,ni
        drop_radnc_local = max(drop_radnc_local,drop_radnc(i,j,k))
      enddo
      enddo
      enddo

      lim_index_local = huge(lim_index_local)
      if (drop_stability_diag.ge.1 .and. drop_radnc_local.gt.0.0) then
        !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k) &
        !$acc reduction(min:lim_index_local)
        do k=1,nk
        do j=1,nj
        do i=1,ni
          if (drop_radnc(i,j,k).ge.drop_radnc_local*(1.0-1.0e-6)) then
            lim_index_local = min(lim_index_local, &
                                  i+(j-1)*ni+(k-1)*ni*nj)
          endif
        enddo
        enddo
        enddo
      endif

      !$acc end data

#ifdef MPI
      call MPI_ALLREDUCE(drop_radnc_local,drop_radnc_global,1,MPI_REAL, &
                         MPI_MAX,MPI_COMM_WORLD,ierr)
#else
      drop_radnc_global = drop_radnc_local
#endif

      diffv = viscosity/max(sc_num,1.0e-12)
      tauc_pi = -1.0
      tauc_4pi = -1.0
      tauc_selected = -1.0
      dt_dropsub_diag = dt
      if( drop_radnc_global.gt.0.0 .and. diffv.gt.0.0 )then
        tauc_pi = 1.0/(pi*diffv*drop_radnc_global)
        tauc_4pi = 0.25*tauc_pi
        ! The implemented droplet growth law gives a vapor relaxation rate
        ! of 4*pi*Dv*sum(mult*radius)/V in the Sh=2 limit.
        tauc_selected = tauc_mult_factor*tauc_4pi
        if( tauc_selected.gt.0.0 .and. dt.gt.tauc_selected )then
          num_dropsub = max(1,ceiling(dt/tauc_selected))
        endif
        dt_dropsub_diag = dt/real(num_dropsub)
        cq4pi = dt_dropsub_diag/tauc_4pi
      endif

      if (drop_stability_diag.ge.1) then
        lim_i_local = 0
        lim_j_local = 0
        lim_k_local = 0
        if (lim_index_local.lt.huge(lim_index_local)) then
          lim_i_local = mod(lim_index_local-1,ni)+1
          lim_j_local = mod((lim_index_local-1)/ni,nj)+1
          lim_k_local = (lim_index_local-1)/(ni*nj)+1
        endif

#ifdef MPI
        maxloc_send(1) = drop_radnc_local
        maxloc_send(2) = real(myid)
        call MPI_ALLREDUCE(maxloc_send,maxloc_recv,1,MPI_2REAL,MPI_MAXLOC, &
                           MPI_COMM_WORLD,ierr)
        lim_rank = nint(maxloc_recv(2))
#else
        lim_rank = myid
#endif

        lim_i = lim_i_local
        lim_j = lim_j_local
        lim_k = lim_k_local
#ifdef MPI
        call MPI_BCAST(lim_i,1,MPI_INTEGER,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_j,1,MPI_INTEGER,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_k,1,MPI_INTEGER,lim_rank,MPI_COMM_WORLD,ierr)
#endif

        lim_nsd = 0
        lim_sum_mult = 0.0d0
        lim_sum_xir = 0.0d0
        lim_max_xir = 0.0d0
        lim_max_mult = 0.0d0
        lim_rmin = huge(lim_rmin)
        lim_rmax = 0.0d0
        if (myid.eq.lim_rank .and. lim_i.gt.0) then
          !$acc parallel loop gang vector default(present) private(np) &
          !$acc reduction(+:lim_nsd,lim_sum_mult,lim_sum_xir) &
          !$acc reduction(max:lim_max_xir,lim_max_mult,lim_rmax) &
          !$acc reduction(min:lim_rmin)
          do np=1,nparcelsLocalActive
            if (pdata_locind(np,1).eq.lim_i .and. &
                pdata_locind(np,2).eq.lim_j .and. &
                pdata_locind(np,3).eq.lim_k) then
              lim_nsd = lim_nsd + 1
              lim_sum_mult = lim_sum_mult+dble(pdata(np,prmult))
              lim_sum_xir = lim_sum_xir+dble(pdata(np,prmult))* &
                                           dble(pdata(np,prrp))
              lim_max_xir = max(lim_max_xir,dble(pdata(np,prmult))* &
                                             dble(pdata(np,prrp)))
              lim_max_mult = max(lim_max_mult,dble(pdata(np,prmult)))
              lim_rmin = min(lim_rmin,dble(pdata(np,prrp)))
              lim_rmax = max(lim_rmax,dble(pdata(np,prrp)))
            endif
          enddo
        endif
#ifdef MPI
        call MPI_BCAST(lim_nsd,1,MPI_INTEGER,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_sum_mult,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_sum_xir,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_max_xir,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_max_mult,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_rmin,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
        call MPI_BCAST(lim_rmax,1,MPI_DOUBLE_PRECISION,lim_rank,MPI_COMM_WORLD,ierr)
#endif
        if (lim_sum_mult.gt.0.0d0) then
          lim_mean_r = lim_sum_xir/lim_sum_mult
        else
          lim_mean_r = 0.0d0
          lim_rmin = 0.0d0
        endif

        if (myid.eq.0) then
          write(*,*) 'DROP_SUBSTEP step=',nstep,' time=',mtime,' dt=',dt, &
                     ' Smax=',drop_radnc_global,' rank=',lim_rank, &
                     ' i=',lim_i,' j=',lim_j,' k=',lim_k,' Dv=',diffv, &
                     ' tauc_pi=',tauc_pi,' tauc_4pi=',tauc_4pi, &
                     ' factor=',tauc_mult_factor, &
                     ' tauc_selected=',tauc_selected,' nsub=',num_dropsub, &
                     ' dtsub=',dt_dropsub_diag,' Cq4pi=',cq4pi, &
                     ' nsd_cell=',lim_nsd,' sum_mult=',lim_sum_mult, &
                     ' mean_r=',lim_mean_r,' min_r=',lim_rmin, &
                     ' max_r=',lim_rmax,' max_mult=',lim_max_mult, &
                     ' max_xi_r=',lim_max_xir
        endif
      endif

   end subroutine compute_droplet_substeps

!----------------------------------------------------------------------

   double precision function hall_effic_um(r1_um,r2_um)
      !$acc routine seq
      implicit none

      double precision, intent(in) :: r1_um,r2_um

      integer :: k,kk,ir,iq
      double precision :: drop_ratio,p,q,rbig_um,rsmall_um,ek,ec

      rbig_um = max(r1_um,r2_um)
      rsmall_um = min(r1_um,r2_um)

      if( rbig_um.le.0.0d0 )then
        hall_effic_um = 0.0d0
        return
      endif

      drop_ratio = min(1.0d0,max(0.0d0,rsmall_um/rbig_um))

      ir = 1
      if( rbig_um.gt.hall_r0(hall_nr) )then
        ir = hall_nr + 1
      else
        do k=2,hall_nr
          if( rbig_um.le.hall_r0(k) .and. rbig_um.ge.hall_r0(k-1) )then
            ir = k
            exit
          endif
        enddo
      endif

      iq = 2
      do kk=2,hall_nq
        if( drop_ratio.le.hall_rat(kk) )then
          iq = kk
          exit
        endif
      enddo

      q = (drop_ratio-hall_rat(iq-1))/(hall_rat(iq)-hall_rat(iq-1))

      if( ir.lt.hall_nr+1 )then
        if( ir.ge.2 )then
          p = (rbig_um-hall_r0(ir-1))/(hall_r0(ir)-hall_r0(ir-1))
          ec = (1.0d0-p)*(1.0d0-q)*hall_ecoll(ir-1,iq-1) &
             + p*(1.0d0-q)*hall_ecoll(ir,iq-1) &
             + q*(1.0d0-p)*hall_ecoll(ir-1,iq) &
             + p*q*hall_ecoll(ir,iq)
        else
          ec = (1.0d0-q)*hall_ecoll(1,iq-1) + q*hall_ecoll(1,iq)
        endif
      else
        ek = (1.0d0-q)*hall_ecoll(hall_nr,iq-1) + q*hall_ecoll(hall_nr,iq)
        ec = min(ek,1.0d0)
      endif

      hall_effic_um = max(0.0d0,ec)

   end function hall_effic_um

!----------------------------------------------------------------------

   subroutine droplet_coalescence_driver(dt,nstep,xf,yf,zf,sigmaf,pdata,pdata_locind)

      use input, only : ib,ie,jb,je,kb,ke,ni,nj,nk,npvals,nparcelsLocal, &
          nparcelsLocalActive,nx,ny,axisymm,terrain_flag, &
          prx,pry,prz,prsig,prrp,prmult,prms,prkap,prpop,prfracb,prncoll,prvpx,prvpy,prvpz, &
          prusgs,prvsgs,prwsgs,coal_enabled,coal_kernel, &
          coal_Ndx,coal_Ndy,coal_Ndz,myid
      use constants, only : undefined_index,i8,pi,pop_a,pop_b,pop_mixed
      implicit none

      real, intent(in) :: dt
      integer, intent(in) :: nstep
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind

      double precision, parameter :: coal_conservation_tol = 1.0d-4
      double precision, parameter :: coal_conservation_floor = 1.0d-30
      double precision, parameter :: coal_golovin_b = 1.5d3
      real, parameter :: coal_real_huge = huge(1.0)
      integer(i8), parameter :: rng_im = 2147483647_i8
      integer(i8), parameter :: rng_ia = 48271_i8

      integer :: nactive,nci,ncj,nck,ncoal_cells
      integer :: np,c,iflag,jflag,kflag,ci,cj,ck,cell,slot
      integer :: first,last,j_idx,k_idx,pair_class
      double precision :: pair_counts_step(6,3),new_ncoll
      double precision :: ancestors_before,ancestors_after,ancestors_err
      real :: ncoll_j,ncoll_k
      integer :: ns_cell,npairs,pair,pos1,pos2,perm_a,perm_b
      integer :: ii,jj,kk,ilo,ihi,jlo,jhi,klo,khi
      integer :: gcd_a,gcd_b,gcd_tmp
      integer :: bad_cell_id,bad_pack_cursor,bad_pack_particles,packed_count
      integer :: bad_cell_volume,bad_pair,bad_kernel,bad_state
      integer, dimension(:), allocatable :: cell_id,cell_count,cell_start
      integer, dimension(:), allocatable :: cell_cursor,cell_particles
      real, dimension(:), allocatable :: cell_volume
      integer(i8) :: seed
      real :: pop_j,pop_k,new_pop,fracb_j,fracb_k
      double precision :: new_fracb,component_b_before,component_b_after,component_b_err
      real :: xi_j,xi_k
      real :: r_j,r_k,ms_j,ms_k,kap_j,kap_k
      real :: x3d,y3d,z3d,sig3d,vol_tmp
      double precision :: p_alpha,phi,frac_p,gm_real,gamma_cap
      double precision :: remaining_j,gam_til
      double precision :: new_rad,new_ms,new_kap,new_mult_j,new_mult_k
      double precision :: veldiff,kernel,cell_dv,pair_factor
      double precision :: pvol_j,pvol_k,effic,rbig_um,rsmall_um
      double precision :: coal_pair_attempts_step,coal_pair_successes_step
      double precision :: coal_collision_mult_step,coal_palpha_sum_step
      double precision :: coal_palpha_max_step,coal_gamtil_max_step
      double precision :: mult_before,mult_after,mult_loss
      double precision :: water_before,water_after,solute_before,solute_after
      double precision :: kappa_before,kappa_after
      double precision :: mult_err,water_err,solute_err,kappa_err

      if( .not. coal_enabled ) return
      if( dt.le.0.0 ) return
      if( nparcelsLocalActive.le.1 ) return

      nactive = nparcelsLocalActive
      nci = max(1,(ni+coal_Ndx-1)/coal_Ndx)
      ncj = max(1,(nj+coal_Ndy-1)/coal_Ndy)
      nck = max(1,(nk+coal_Ndz-1)/coal_Ndz)
      ncoal_cells = nci*ncj*nck

      if( ncoal_cells.lt.1 )then
        stop 'DROPLET COALESCENCE BAD PROTOTYPE STATE'
      endif
      if( coal_kernel.lt.0 .or. coal_kernel.gt.4 )then
        stop 'DROPLET COALESCENCE BAD KERNEL'
      endif

      allocate(cell_id(nactive),cell_count(ncoal_cells), &
               cell_start(ncoal_cells+1),cell_cursor(ncoal_cells), &
               cell_particles(nactive),cell_volume(ncoal_cells))

      !$acc data create(cell_id,cell_count,cell_start,cell_cursor,cell_particles,cell_volume) &
      !$acc      present(pdata,pdata_locind)

      !$acc parallel loop gang vector default(present)
      do np=1,nactive
        cell_id(np) = 0
        cell_particles(np) = 0
      enddo
      !$acc end parallel

      !$acc parallel loop gang vector default(present)
      do c=1,ncoal_cells
        cell_count(c) = 0
        cell_cursor(c) = 0
        cell_volume(c) = 0.0
      enddo
      !$acc end parallel

      bad_cell_volume = 0
      !$acc parallel loop gang vector default(present) &
      !$acc private(ci,cj,ck,ii,jj,kk,ilo,ihi,jlo,jhi,klo,khi,vol_tmp) &
      !$acc reduction(+:bad_cell_volume)
      do c=1,ncoal_cells
        ck = (c-1)/(nci*ncj) + 1
        cj = ((c-1) - nci*ncj*(ck-1))/nci + 1
        ci = c - nci*(cj-1) - nci*ncj*(ck-1)

        ilo = (ci-1)*coal_Ndx + 1
        ihi = min(ni,ci*coal_Ndx)
        jlo = (cj-1)*coal_Ndy + 1
        jhi = min(nj,cj*coal_Ndy)
        klo = (ck-1)*coal_Ndz + 1
        khi = min(nk,ck*coal_Ndz)

        vol_tmp = 0.0
        do kk=klo,khi
        do jj=jlo,jhi
        do ii=ilo,ihi
          vol_tmp = vol_tmp + (xf(ii+1)-xf(ii))*(yf(jj+1)-yf(jj)) &
            *(zf(ii,jj,kk+1)-zf(ii,jj,kk))
        enddo
        enddo
        enddo
        cell_volume(c) = vol_tmp
        if( vol_tmp.le.0.0 )then
          bad_cell_volume = bad_cell_volume + 1
        endif
      enddo
      !$acc end parallel

      if( bad_cell_volume.gt.0 )then
        stop 'DROPLET COALESCENCE BAD CELL VOLUME'
      endif

      bad_cell_id = 0
      !$acc parallel loop gang vector default(present) &
      !$acc private(iflag,jflag,kflag,ci,cj,ck,cell,x3d,y3d,z3d,sig3d) &
      !$acc reduction(+:bad_cell_id)
      do np=1,nactive
        x3d = pdata(np,prx)
        y3d = pdata(np,pry)
        if( .not. terrain_flag )then
          z3d = pdata(np,prz)
        else
          sig3d = pdata(np,prsig)
        endif

        iflag = undefined_index
        jflag = undefined_index
        kflag = undefined_index

        IF(nx.eq.1)THEN
          iflag = 1
          pdata_locind(np,1) = iflag
        ELSE
          call find_horizontal_location_index (pdata_locind(np,1), x3d, ib, ie+1, xf, ni+1, iflag)
        ENDIF

        IF(axisymm.eq.1.or.ny.eq.1)THEN
          jflag = 1
          pdata_locind(np,2) = jflag
        ELSE
          call find_horizontal_location_index (pdata_locind(np,2), y3d, jb, je+1, yf, nj+1, jflag)
        ENDIF

        if( iflag.ge.1 .and. iflag.le.ni .and. jflag.ge.1 .and. jflag.le.nj )then
          kflag = 1
          if( .not. terrain_flag )then
            if( z3d.ge.zf(iflag,jflag,kb) .and. z3d.le.zf(iflag,jflag,ke+1) )then
              do while( z3d.gt.zf(iflag,jflag,kflag+1) )
                kflag = kflag+1
              enddo
              pdata_locind(np,3) = kflag
            else
              kflag = undefined_index
            endif
          else
            if( sig3d.ge.sigmaf(kb) .and. sig3d.le.sigmaf(ke+1) )then
              call find_vertical_location_index (pdata_locind(np,3), sig3d, kb, ke+1, sigmaf, kflag, .TRUE.)
            else
              kflag = undefined_index
            endif
          endif

          if( kflag.ge.1 .and. kflag.le.nk )then
            ci = (iflag-1)/coal_Ndx + 1
            cj = (jflag-1)/coal_Ndy + 1
            ck = (kflag-1)/coal_Ndz + 1
            cell = ci + nci*(cj-1) + nci*ncj*(ck-1)
            cell_id(np) = cell
            !$acc atomic update
            cell_count(cell) = cell_count(cell) + 1
          else
            bad_cell_id = bad_cell_id + 1
          endif
        else
          bad_cell_id = bad_cell_id + 1
        endif
      enddo
      !$acc end parallel

      if( bad_cell_id.gt.0 )then
        stop 'DROPLET COALESCENCE BAD CELL ID'
      endif

      !$acc serial present(cell_count,cell_start,cell_cursor)
      packed_count = 1
      do c=1,ncoal_cells
        cell_start(c) = packed_count
        cell_cursor(c) = packed_count
        packed_count = packed_count + cell_count(c)
      enddo
      cell_start(ncoal_cells+1) = packed_count
      !$acc end serial

      !$acc parallel loop gang vector default(present) private(cell,slot)
      do np=1,nactive
        cell = cell_id(np)
        !$acc atomic capture
        slot = cell_cursor(cell)
        cell_cursor(cell) = cell_cursor(cell) + 1
        !$acc end atomic
        cell_particles(slot) = np
      enddo
      !$acc end parallel

      bad_pack_cursor = 0
      !$acc parallel loop gang vector default(present) reduction(+:bad_pack_cursor)
      do c=1,ncoal_cells
        if( cell_cursor(c).ne.cell_start(c+1) )then
          bad_pack_cursor = bad_pack_cursor + 1
        endif
      enddo
      !$acc end parallel

      bad_pack_particles = 0
      !$acc parallel loop gang vector default(present) reduction(+:bad_pack_particles)
      do np=1,nactive
        if( cell_particles(np).lt.1 .or. cell_particles(np).gt.nactive )then
          bad_pack_particles = bad_pack_particles + 1
        endif
      enddo
      !$acc end parallel

      if( bad_pack_cursor.gt.0 .or. bad_pack_particles.gt.0 )then
        stop 'DROPLET COALESCENCE BAD PACKED LIST'
      endif

      mult_before = 0.0d0
      water_before = 0.0d0
      solute_before = 0.0d0
      kappa_before = 0.0d0
      component_b_before = 0.0d0
      ancestors_before = 0.0d0
      !$acc parallel loop gang vector default(present) &
      !$acc reduction(+:mult_before,water_before,solute_before,kappa_before,component_b_before,ancestors_before)
      do np=1,nactive
        mult_before = mult_before + dble(pdata(np,prmult))
        water_before = water_before + dble(pdata(np,prmult)) &
          *dble(pdata(np,prrp))**3
        solute_before = solute_before + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))
        kappa_before = kappa_before + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))*dble(pdata(np,prkap))
        component_b_before = component_b_before + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))*dble(pdata(np,prfracb))
        ! C+1 counts original ancestor droplets and is conserved.
        ancestors_before = ancestors_before + dble(pdata(np,prmult)) &
          *(dble(pdata(np,prncoll)) + 1.0d0)
      enddo
      !$acc end parallel

      pair_counts_step = 0.0d0
      bad_pair = 0
      bad_kernel = 0
      mult_loss = 0.0d0
      coal_pair_attempts_step = 0.0d0
      coal_pair_successes_step = 0.0d0
      coal_collision_mult_step = 0.0d0
      coal_palpha_sum_step = 0.0d0
      coal_palpha_max_step = 0.0d0
      coal_gamtil_max_step = 0.0d0
      !$acc parallel loop gang default(present) copy(pair_counts_step) &
      !$acc private(first,last,ns_cell,npairs,pair,pos1,pos2,perm_a,perm_b) &
      !$acc private(gcd_a,gcd_b,gcd_tmp,seed,j_idx,k_idx,xi_j,xi_k,remaining_j,gam_til,p_alpha) &
      !$acc private(phi,frac_p,gm_real,gamma_cap,veldiff,kernel,cell_dv,pair_factor,pvol_j,pvol_k) &
      !$acc private(effic,rbig_um,rsmall_um) &
      !$acc private(pop_j,pop_k,new_pop,fracb_j,fracb_k,new_fracb) &
      !$acc private(pair_class,ncoll_j,ncoll_k,new_ncoll) &
      !$acc private(r_j,r_k,ms_j,ms_k,kap_j,kap_k,new_rad,new_ms,new_kap,new_mult_j,new_mult_k) &
      !$acc reduction(+:bad_pair,bad_kernel) reduction(+:mult_loss) &
      !$acc reduction(+:coal_pair_attempts_step,coal_pair_successes_step,coal_collision_mult_step,coal_palpha_sum_step) &
      !$acc reduction(max:coal_palpha_max_step,coal_gamtil_max_step)
      do c=1,ncoal_cells
        first = cell_start(c)
        last = cell_start(c+1)-1
        ns_cell = last - first + 1
        npairs = ns_cell/2
        if( npairs.gt.0 )then
          seed = mod(104729_i8 + abs(int(nstep,i8))*1000003_i8, rng_im)
          seed = mod(seed + abs(int(myid,i8))*9176_i8, rng_im)
          seed = mod(seed + int(c,i8)*48271_i8, rng_im)
          seed = mod(seed + int(ns_cell,i8)*69621_i8, rng_im)
          if( seed.le.0_i8 ) seed = 1_i8

          seed = mod(rng_ia*seed, rng_im)
          if( seed.le.0_i8 ) seed = seed + rng_im - 1_i8
          perm_b = int(mod(seed,int(ns_cell,i8)))

          seed = mod(rng_ia*seed, rng_im)
          if( seed.le.0_i8 ) seed = seed + rng_im - 1_i8
          perm_a = int(mod(seed,int(ns_cell,i8))) + 1

          ! Affine permutation gives random non-overlapping pairs without
          ! storing a shuffled particle list.
          do
            gcd_a = perm_a
            gcd_b = ns_cell
            do while( gcd_b.ne.0 )
              gcd_tmp = mod(gcd_a,gcd_b)
              gcd_a = gcd_b
              gcd_b = gcd_tmp
            enddo
            if( gcd_a.eq.1 ) exit
            perm_a = perm_a + 1
            if( perm_a.gt.ns_cell ) perm_a = 1
          enddo

          do pair=0,npairs-1
            pos1 = first + int(mod(int(perm_a,i8)*(2_i8*int(pair,i8)) &
              + int(perm_b,i8),int(ns_cell,i8)))
            pos2 = first + int(mod(int(perm_a,i8)*(2_i8*int(pair,i8)+1_i8) &
              + int(perm_b,i8),int(ns_cell,i8)))
            j_idx = cell_particles(pos1)
            k_idx = cell_particles(pos2)

            if( pdata(j_idx,prmult).lt.pdata(k_idx,prmult) )then
              j_idx = cell_particles(pos2)
              k_idx = cell_particles(pos1)
            endif

            xi_j = pdata(j_idx,prmult)
            xi_k = pdata(k_idx,prmult)
            r_j = pdata(j_idx,prrp)
            r_k = pdata(k_idx,prrp)
            ms_j = pdata(j_idx,prms)
            ms_k = pdata(k_idx,prms)
            kap_j = pdata(j_idx,prkap)
            kap_k = pdata(k_idx,prkap)
            pop_j = pdata(j_idx,prpop)
            pop_k = pdata(k_idx,prpop)
            fracb_j = pdata(j_idx,prfracb)
            fracb_k = pdata(k_idx,prfracb)
            ncoll_j = pdata(j_idx,prncoll)
            ncoll_k = pdata(k_idx,prncoll)
            ! Classify the unordered pair before modifying either particle.
            pair_class = 6
            if( pop_j.eq.pop_a .and. pop_k.eq.pop_a )then
              pair_class = 1
            elseif( (pop_j.eq.pop_a .and. pop_k.eq.pop_b) .or. &
                    (pop_j.eq.pop_b .and. pop_k.eq.pop_a) )then
              pair_class = 2
            elseif( pop_j.eq.pop_b .and. pop_k.eq.pop_b )then
              pair_class = 3
            elseif( pop_j.eq.pop_a .or. pop_k.eq.pop_a )then
              pair_class = 4
            elseif( pop_j.eq.pop_b .or. pop_k.eq.pop_b )then
              pair_class = 5
            endif
            !$acc atomic update
            pair_counts_step(pair_class,1) = pair_counts_step(pair_class,1) + 1.0d0
            coal_pair_attempts_step = coal_pair_attempts_step + 1.0d0

            if( xi_j.ne.xi_j .or. xi_k.ne.xi_k .or. &
                r_j.ne.r_j .or. r_k.ne.r_k .or. &
                ms_j.ne.ms_j .or. ms_k.ne.ms_k .or. &
                kap_j.ne.kap_j .or. kap_k.ne.kap_k .or. &
                fracb_j.ne.fracb_j .or. fracb_k.ne.fracb_k .or. &
                ncoll_j.ne.ncoll_j .or. ncoll_k.ne.ncoll_k .or. &
                ncoll_j.lt.0.0 .or. ncoll_k.lt.0.0 .or. &
                abs(dble(ncoll_j)).gt.dble(coal_real_huge) .or. &
                abs(dble(ncoll_k)).gt.dble(coal_real_huge) .or. &
                fracb_j.lt.0.0 .or. fracb_j.gt.1.0 .or. &
                fracb_k.lt.0.0 .or. fracb_k.gt.1.0 .or. &
                ms_j.lt.0.0 .or. ms_k.lt.0.0 .or. &
                (pop_j.ne.pop_a .and. pop_j.ne.pop_b .and. pop_j.ne.pop_mixed) .or. &
                (pop_k.ne.pop_a .and. pop_k.ne.pop_b .and. pop_k.ne.pop_mixed) .or. &
                abs(dble(xi_j)).gt.huge(1.0d0) .or. &
                abs(dble(xi_k)).gt.huge(1.0d0) .or. &
                abs(dble(r_j)).gt.huge(1.0d0) .or. &
                abs(dble(r_k)).gt.huge(1.0d0) .or. &
                xi_j.le.0.0 .or. xi_k.le.0.0 .or. r_j.le.0.0 .or. r_k.le.0.0 )then
              bad_pair = bad_pair + 1
            else
              cell_dv = dble(cell_volume(c))
              if( coal_kernel.eq.0 )then
                pvol_j = (4.0d0/3.0d0)*dble(pi)*dble(r_j)**3
                pvol_k = (4.0d0/3.0d0)*dble(pi)*dble(r_k)**3
                kernel = coal_golovin_b*(pvol_j + pvol_k)
              elseif( coal_kernel.eq.1 )then
                veldiff = sqrt( dble(pdata(j_idx,prvpx)-pdata(k_idx,prvpx))**2 &
                  + dble(pdata(j_idx,prvpy)-pdata(k_idx,prvpy))**2 &
                  + dble(pdata(j_idx,prvpz)-pdata(k_idx,prvpz))**2 )
                kernel = dble(pi)*(dble(r_j)+dble(r_k))**2*veldiff
              elseif( coal_kernel.eq.2 )then
                veldiff = sqrt( dble(pdata(j_idx,prvpx)-pdata(k_idx,prvpx))**2 &
                  + dble(pdata(j_idx,prvpy)-pdata(k_idx,prvpy))**2 &
                  + dble(pdata(j_idx,prvpz)-pdata(k_idx,prvpz))**2 )
                rbig_um = 1.0d6*max(dble(r_j),dble(r_k))
                rsmall_um = 1.0d6*min(dble(r_j),dble(r_k))
                if( rbig_um.le.50.0d0 )then
                  effic = 4.5d-4*rbig_um**2 &
                    *(1.0d0 - 3.0d0/(max(3.0d0,rsmall_um)+1.0d-2))
                else
                  effic = 1.0d0
                endif
                effic = min(1.0d0,max(0.0d0,effic))
                kernel = dble(pi)*effic*(dble(r_j)+dble(r_k))**2*veldiff
              elseif( coal_kernel.eq.3 )then
                veldiff = sqrt( dble(pdata(j_idx,prvpx)-pdata(k_idx,prvpx))**2 &
                  + dble(pdata(j_idx,prvpy)-pdata(k_idx,prvpy))**2 &
                  + dble(pdata(j_idx,prvpz)-pdata(k_idx,prvpz))**2 )
                effic = hall_effic_um(1.0d6*dble(r_j),1.0d6*dble(r_k))
                kernel = dble(pi)*effic*(dble(r_j)+dble(r_k))**2*veldiff
              elseif( coal_kernel.eq.4 )then
                veldiff = sqrt( dble(pdata(j_idx,prvpx)+pdata(j_idx,prusgs) &
                  - pdata(k_idx,prvpx)-pdata(k_idx,prusgs))**2 &
                  + dble(pdata(j_idx,prvpy)+pdata(j_idx,prvsgs) &
                  - pdata(k_idx,prvpy)-pdata(k_idx,prvsgs))**2 &
                  + dble(pdata(j_idx,prvpz)+pdata(j_idx,prwsgs) &
                  - pdata(k_idx,prvpz)-pdata(k_idx,prwsgs))**2 )
                effic = hall_effic_um(1.0d6*dble(r_j),1.0d6*dble(r_k))
                kernel = dble(pi)*effic*(dble(r_j)+dble(r_k))**2*veldiff
              else
                kernel = 0.0d0
              endif
              pair_factor = (dble(ns_cell)*(dble(ns_cell)-1.0d0)/2.0d0) &
                /dble(npairs)
              p_alpha = max(0.0d0,kernel*dble(dt)/cell_dv*dble(xi_j)*pair_factor)

              if( kernel.ne.kernel .or. p_alpha.ne.p_alpha .or. &
                  abs(kernel).gt.huge(1.0d0) .or. &
                  abs(p_alpha).gt.huge(1.0d0) .or. &
                  cell_dv.le.0.0d0 .or. kernel.lt.0.0d0 )then
                bad_kernel = bad_kernel + 1
              else
                coal_palpha_sum_step = coal_palpha_sum_step + p_alpha
                coal_palpha_max_step = max(coal_palpha_max_step,p_alpha)

                seed = mod(rng_ia*seed, rng_im)
                if( seed.le.0_i8 ) seed = seed + rng_im - 1_i8
                phi = dble(seed)/dble(rng_im)
                gm_real = aint(p_alpha)
                frac_p = p_alpha - gm_real
                if( phi.lt.frac_p )then
                  gm_real = gm_real + 1.0d0
                endif
                gamma_cap = aint(dble(xi_j)/dble(xi_k))

                if( gm_real.ne.gm_real .or. gamma_cap.ne.gamma_cap .or. &
                    abs(gm_real).gt.huge(1.0d0) .or. &
                    abs(gamma_cap).gt.huge(1.0d0) .or. &
                    min(gm_real,gamma_cap).gt.dble(coal_real_huge) )then
                  bad_kernel = bad_kernel + 1
                else
                  if( gm_real.gt.0.0d0 .and. gamma_cap.gt.0.0d0 )then
                    gam_til = min(gm_real,gamma_cap)
                    remaining_j = dble(xi_j) - gam_til*dble(xi_k)
                    mult_loss = mult_loss + gam_til*dble(xi_k)
                    coal_pair_successes_step = coal_pair_successes_step + 1.0d0
                    coal_collision_mult_step = coal_collision_mult_step + gam_til*dble(xi_k)
                    !$acc atomic update
                    pair_counts_step(pair_class,2) = pair_counts_step(pair_class,2) + 1.0d0
                    !$acc atomic update
                    pair_counts_step(pair_class,3) = pair_counts_step(pair_class,3) + gam_til*dble(xi_k)
                    coal_gamtil_max_step = max(coal_gamtil_max_step,gam_til)
                    ! Includes all parent histories plus gamma new collisions.
                    ! Stored per physical droplet, not weighted by multiplicity.
                    new_ncoll = dble(ncoll_k) + gam_til*(dble(ncoll_j) + 1.0d0)
                    new_rad = (gam_til*dble(r_j)**3 + dble(r_k)**3)**(1.0d0/3.0d0)
                    new_ms = gam_til*dble(ms_j) + dble(ms_k)
                    ! Class is provenance, not an averaged physical value.
                    ! Mixed remains mixed even if a trace fraction rounds away.
                    new_pop = pop_mixed
                    if( pop_j.eq.pop_k ) new_pop = pop_j
                    if( new_ms.gt.0.0d0 )then
                      ! Same dry-mass/event-count weighting as kappa below.
                      new_fracb = (gam_til*dble(ms_j)*dble(fracb_j) &
                        + dble(ms_k)*dble(fracb_k))/new_ms
                      new_kap = (gam_til*dble(ms_j)*dble(kap_j) &
                        + dble(ms_k)*dble(kap_k))/new_ms
                    else
                      ! No dry mass: fraction is undefined; use a bounded
                      ! convention matching the existing kappa fallback.
                      new_fracb = 0.5d0*(dble(fracb_j) + dble(fracb_k))
                      new_kap = 0.5d0*(dble(kap_j) + dble(kap_k))
                    endif

                    if( new_rad.ne.new_rad .or. new_ms.ne.new_ms .or. &
                        new_kap.ne.new_kap .or. new_fracb.ne.new_fracb .or. &
                        new_ncoll.ne.new_ncoll .or. new_ncoll.gt.dble(coal_real_huge) .or. &
                        new_fracb.lt.0.0d0 .or. new_fracb.gt.1.0d0 .or. &
                        abs(new_rad).gt.dble(coal_real_huge) .or. &
                        abs(new_ms).gt.dble(coal_real_huge) .or. &
                        abs(new_kap).gt.dble(coal_real_huge) .or. &
                        new_rad.le.0.0d0 )then
                      bad_kernel = bad_kernel + 1
                    else
                      if( remaining_j.gt.0.0d0 )then
                        pdata(j_idx,prmult) = remaining_j
                        pdata(k_idx,prrp) = new_rad
                        pdata(k_idx,prms) = new_ms
                        pdata(k_idx,prkap) = new_kap
                        pdata(k_idx,prpop) = new_pop
                        pdata(k_idx,prfracb) = new_fracb
                        pdata(k_idx,prncoll) = new_ncoll
                      else
                        new_mult_j = 0.5d0*dble(xi_k)
                        new_mult_k = dble(xi_k) - new_mult_j
                        pdata(j_idx,prmult) = new_mult_j
                        pdata(k_idx,prmult) = new_mult_k
                        pdata(j_idx,prrp) = new_rad
                        pdata(k_idx,prrp) = new_rad
                        pdata(j_idx,prms) = new_ms
                        pdata(k_idx,prms) = new_ms
                        pdata(j_idx,prkap) = new_kap
                        pdata(j_idx,prpop) = new_pop
                        pdata(j_idx,prfracb) = new_fracb
                        pdata(j_idx,prncoll) = new_ncoll
                        pdata(k_idx,prkap) = new_kap
                        pdata(k_idx,prpop) = new_pop
                        pdata(k_idx,prfracb) = new_fracb
                        pdata(k_idx,prncoll) = new_ncoll
                      endif
                    endif
                  endif
                endif
              endif
            endif
          enddo
        endif
      enddo
      !$acc end parallel

      ! Each sampled pair belongs to exactly one category.
      if( abs(sum(pair_counts_step(:,1))-coal_pair_attempts_step).gt. &
          1.0d-10*max(1.0d0,coal_pair_attempts_step) .or. &
          abs(sum(pair_counts_step(:,2))-coal_pair_successes_step).gt. &
          1.0d-10*max(1.0d0,coal_pair_successes_step) .or. &
          abs(sum(pair_counts_step(:,3))-coal_collision_mult_step).gt. &
          1.0d-10*max(1.0d0,coal_collision_mult_step) )then
        stop 'DROPLET COALESCENCE PAIR CATEGORY TOTAL MISMATCH'
      endif
      coal_by_pair = coal_by_pair + pair_counts_step
      coal_pair_attempts = coal_pair_attempts + coal_pair_attempts_step
      coal_pair_successes = coal_pair_successes + coal_pair_successes_step
      coal_collision_mult = coal_collision_mult + coal_collision_mult_step
      coal_palpha_sum = coal_palpha_sum + coal_palpha_sum_step
      coal_palpha_max = max(coal_palpha_max,coal_palpha_max_step)
      coal_gamtil_max = max(coal_gamtil_max,coal_gamtil_max_step)

      if( bad_pair.gt.0 )then
        print *,'DROPLET COALESCENCE BAD PAIR STATE DETAIL myid=',myid, &
                ' nstep=',nstep,' bad_pair=',bad_pair
        call flush(6)
        stop 'DROPLET COALESCENCE BAD PAIR STATE'
      endif

      if( bad_kernel.gt.0 )then
        print *,'DROPLET COALESCENCE BAD KERNEL STATE DETAIL myid=',myid, &
                ' nstep=',nstep,' bad_kernel=',bad_kernel
        call flush(6)
        stop 'DROPLET COALESCENCE BAD KERNEL STATE'
      endif

      bad_state = 0
      !$acc parallel loop gang vector default(present) reduction(+:bad_state)
      do np=1,nactive
        if( pdata(np,prmult).ne.pdata(np,prmult) .or. &
            pdata(np,prrp).ne.pdata(np,prrp) .or. &
            pdata(np,prms).ne.pdata(np,prms) .or. &
            pdata(np,prkap).ne.pdata(np,prkap) .or. &
            pdata(np,prncoll).ne.pdata(np,prncoll) .or. &
            pdata(np,prncoll).lt.0.0 .or. &
            abs(dble(pdata(np,prncoll))).gt.dble(coal_real_huge) .or. &
            pdata(np,prfracb).ne.pdata(np,prfracb) .or. &
            pdata(np,prfracb).lt.0.0 .or. pdata(np,prfracb).gt.1.0 .or. &
            (pdata(np,prpop).ne.pop_a .and. pdata(np,prpop).ne.pop_b .and. &
             pdata(np,prpop).ne.pop_mixed) .or. &
            abs(dble(pdata(np,prmult))).gt.huge(1.0d0) .or. &
            abs(dble(pdata(np,prrp))).gt.huge(1.0d0) .or. &
            abs(dble(pdata(np,prms))).gt.huge(1.0d0) .or. &
            abs(dble(pdata(np,prkap))).gt.huge(1.0d0) .or. &
            pdata(np,prmult).le.0.0 .or. pdata(np,prrp).le.0.0 )then
          bad_state = bad_state + 1
        endif
      enddo
      !$acc end parallel

      if( bad_state.gt.0 )then
        print *,'DROPLET COALESCENCE BAD OUTPUT STATE DETAIL myid=',myid, &
                ' nstep=',nstep,' bad_state=',bad_state
        call flush(6)
        stop 'DROPLET COALESCENCE BAD OUTPUT STATE'
      endif

      mult_after = 0.0d0
      water_after = 0.0d0
      solute_after = 0.0d0
      kappa_after = 0.0d0
      component_b_after = 0.0d0
      ancestors_after = 0.0d0
      !$acc parallel loop gang vector default(present) &
      !$acc reduction(+:mult_after,water_after,solute_after,kappa_after,component_b_after,ancestors_after)
      do np=1,nactive
        mult_after = mult_after + dble(pdata(np,prmult))
        water_after = water_after + dble(pdata(np,prmult)) &
          *dble(pdata(np,prrp))**3
        solute_after = solute_after + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))
        kappa_after = kappa_after + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))*dble(pdata(np,prkap))
        component_b_after = component_b_after + dble(pdata(np,prmult)) &
          *dble(pdata(np,prms))*dble(pdata(np,prfracb))
        ! C+1 counts original ancestor droplets and is conserved.
        ancestors_after = ancestors_after + dble(pdata(np,prmult)) &
          *(dble(pdata(np,prncoll)) + 1.0d0)
      enddo
      !$acc end parallel

      mult_err = abs((mult_before-mult_after)-mult_loss) &
        /max(abs(mult_before),coal_conservation_floor)
      water_err = abs(water_after-water_before) &
        /max(abs(water_before),coal_conservation_floor)
      solute_err = abs(solute_after-solute_before) &
        /max(abs(solute_before),coal_conservation_floor)
      kappa_err = abs(kappa_after-kappa_before) &
        /max(abs(kappa_before),coal_conservation_floor)

      ancestors_err = abs(ancestors_after-ancestors_before) &
        /max(abs(ancestors_before),coal_conservation_floor)
      if( ancestors_err.gt.coal_conservation_tol )then
        stop 'DROPLET COALESCENCE ANCESTRY CONSERVATION FAILED'
      endif
      component_b_err = abs(component_b_after-component_b_before) &
        /max(abs(component_b_before),coal_conservation_floor)
      if( component_b_err.gt.coal_conservation_tol )then
        print *, 'COALESCENCE COMPONENT B MASS: rank,step,before,after=', &
                 myid,nstep,component_b_before,component_b_after
        stop 'DROPLET COALESCENCE COMPONENT B CONSERVATION FAILED'
      endif

      if( mult_err.gt.coal_conservation_tol .or. &
          water_err.gt.coal_conservation_tol .or. &
          solute_err.gt.coal_conservation_tol .or. &
          kappa_err.gt.coal_conservation_tol )then
        stop 'DROPLET COALESCENCE CONSERVATION CHECK FAILED'
      endif

      !$acc end data

      deallocate(cell_id,cell_count,cell_start,cell_cursor,cell_particles,cell_volume)

   end subroutine droplet_coalescence_driver


   subroutine project_droplet_qc_effc(xf,yf,zf,sigmaf,rho,pdata,pdata_locind,q3d,qa,effc)

      use input, only : ib,ie,jb,je,kb,ke,ibr,ier,jbr,jer,kbr,ker, &
          numq,ni,nj,nk,npvals,nparcelsLocal, &
          nparcelsLocalActive,nx,ny,axisymm,terrain_flag,nqc, &
          prx,pry,prz,prsig,prrp,prmult
      use constants
      implicit none

      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: rho
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke,numq) :: q3d,qa
      real, intent(inout), dimension(ibr:ier,jbr:jer,kbr:ker) :: effc

      integer :: i,j,k,np,iflag,jflag,kflag
      real :: x3d,y3d,z3d,sig3d,dV,watermass
      real, dimension(ib:ie,jb:je,kb:ke) :: sum_r2,sum_r3

      if( nqc.lt.1 ) return

      !$acc data create(sum_r2,sum_r3)

      !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k)
      do k=kbr,ker
      do j=jbr,jer
      do i=ibr,ier
        effc(i,j,k) = 10.0e-6
      enddo
      enddo
      enddo

      !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k)
      do k=1,nk
      do j=1,nj
      do i=1,ni
        q3d(i,j,k,nqc) = 0.0
        sum_r2(i,j,k) = 0.0
        sum_r3(i,j,k) = 0.0
      enddo
      enddo
      enddo

      !$acc parallel loop gang vector default(present) &
      !$acc private(np,iflag,jflag,kflag,x3d,y3d,z3d,sig3d,dV,watermass)
      do np=1,nparcelsLocalActive
        x3d = pdata(np,prx)
        y3d = pdata(np,pry)
        if( .not. terrain_flag )then
          z3d = pdata(np,prz)
        else
          sig3d = pdata(np,prsig)
        endif

        iflag = undefined_index
        jflag = undefined_index
        kflag = undefined_index

        IF(nx.eq.1)THEN
          iflag = 1
        ELSE
          call find_horizontal_location_index (pdata_locind(np,1), x3d, ib, ie+1, xf, ni+1, iflag)
        ENDIF

        IF(axisymm.eq.1.or.ny.eq.1)THEN
          jflag = 1
        ELSE
          call find_horizontal_location_index (pdata_locind(np,2), y3d, jb, je+1, yf, nj+1, jflag)
        ENDIF

        if( iflag.ge.1 .and. iflag.le.ni .and. jflag.ge.1 .and. jflag.le.nj )then
          kflag = 1
          if( .not. terrain_flag )then
            if( z3d.ge.zf(iflag,jflag,kb) .and. z3d.le.zf(iflag,jflag,ke+1) )then
              do while( z3d.gt.zf(iflag,jflag,kflag+1) )
                kflag = kflag+1
              enddo
              pdata_locind(np,3) = kflag
            else
              kflag = undefined_index
            endif
          else
            if( sig3d.ge.sigmaf(kb) .and. sig3d.le.sigmaf(ke+1) )then
              call find_vertical_location_index (pdata_locind(np,3), sig3d, kb, ke+1, sigmaf, kflag, .TRUE.)
            else
              kflag = undefined_index
            endif
          endif

          if( kflag.ge.1 .and. kflag.le.nk )then
            dV = (xf(iflag+1)-xf(iflag))*(yf(jflag+1)-yf(jflag)) &
               *(zf(iflag,jflag,kflag+1)-zf(iflag,jflag,kflag))
            watermass = rhow*4.0/3.0*pi*pdata(np,prrp)**3
            !$acc atomic update
            q3d(iflag,jflag,kflag,nqc) = q3d(iflag,jflag,kflag,nqc) &
              + watermass*pdata(np,prmult)/(rho(iflag,jflag,kflag)*dV)
            !$acc atomic update
            sum_r2(iflag,jflag,kflag) = sum_r2(iflag,jflag,kflag) &
              + pdata(np,prmult)*pdata(np,prrp)**2
            !$acc atomic update
            sum_r3(iflag,jflag,kflag) = sum_r3(iflag,jflag,kflag) &
              + pdata(np,prmult)*pdata(np,prrp)**3
          endif
        endif
      enddo

      !$acc parallel loop gang vector collapse(3) default(present) private(i,j,k)
      do k=1,nk
      do j=1,nj
      do i=1,ni
        qa(i,j,k,nqc) = q3d(i,j,k,nqc)
        if( sum_r2(i,j,k).gt.0.0 )then
          effc(i,j,k) = max(2.5e-6,min(sum_r3(i,j,k)/sum_r2(i,j,k),50.0e-6))
        endif
      enddo
      enddo
      enddo

      !$acc end data

   end subroutine project_droplet_qc_effc

!----------------------------------------------------------------------

   subroutine droplet_injection_driver(dt,mtime,xh,xf,yh,yf,zh,zf,zs,znt, &
                                       sigma,sigmaf,rho,ua,va,wa,ta,qa,prs, &
                                       s10,pdata,pdata_locind,num_fallout)

      use input, only : ib,ie,jb,je,kb,ke,ibl,iel,jbl,jel,numq,ni,nj, &
          nk,npvals,axisymm,terrain_flag,nx,ny,nparcelsLocal, &
          nparcelsLocalActive,prx,pry,prz,prsig,pru,prv,prw, &
          prusgs,prvsgs,prwsgs, &
          prt,prqv,prprs,prrho,prrp,prtp,prms,prkap, &
          drop_inject_elapse,drop_inject_time, &
          testcase,myid,timestats,time_droplet_inject,mytime,ierr,psd_sampling_opt
      use constants
      use cm1libs, only : eslf
#ifdef MPI
      use mpi
#endif
      implicit none

      real, intent(in) :: dt
      double precision, intent(in) :: mtime
      real, intent(in), dimension(ib:ie) :: xh
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je) :: yh
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: zh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(ib:ie,jb:je) :: zs,znt
      real, intent(in), dimension(kb:ke) :: sigma
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: rho,ta,prs
      real, intent(inout), dimension(ib:ie+1,jb:je,kb:ke) :: ua
      real, intent(inout), dimension(ib:ie,jb:je+1,kb:ke) :: va
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke+1) :: wa
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke,numq) :: qa
      real, intent(in), dimension(ibl:iel,jbl:jel) :: s10
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind
      integer, intent(in) :: num_fallout

      integer :: i,j,np,iflag,jflag,kflag
      integer :: doinject,my_reintro,scheduled_inject,nparcels_before_inject
      real :: x3d,y3d,z3d,sig3d
      integer(i8) :: np_tmp,total_fallout,total_request
      integer(i8) :: bin_request(ssgf_nbin),bin_inserted(ssgf_nbin)
      real :: uval,vval,wval,qval,prsval,tval,rhoval,sigdot
      real :: radmin,radmax,Tpmin,Tpmax
      real :: qfmin,qfmax,Tfmin,Tfmax
      real :: prsmin,prsmax,rhomin,rhomax
      real :: dTmin,dTmax
      real :: smin,smax,RHmin,RHmax
      real :: usgsmin,usgsmax,vsgsmin,vsgsmax,wsgsmin,wsgsmax
      real :: sval,RHval,dTval
      real :: minvals(12),maxvals(12)
      real, parameter :: drop_inject_elapse_tol = 1.0e-6
      double precision :: source_dt,source_time0,source_time1
      double precision :: source_start_time,source_end_time
      double precision :: bin_source_rate(ssgf_nbin)

      !----------------------------------------------------------------------
      ! Final thing: Inject droplets which will be active on the next call of droplet_driver
      ! Requires inputting the current 10-meter wind speed
      u10_ssgf = 0.0
      !$acc update host(s10)
      do j=1,nj
        do i=1,ni
          u10_ssgf = u10_ssgf + s10(i,j)
        enddo
      enddo

#ifdef MPI
      call mpi_allreduce(mpi_in_place,u10_ssgf,1,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
#endif
      u10_ssgf = u10_ssgf/dble(nx*ny)


      doinject = 0
      scheduled_inject = 0
      my_reintro = 0
      total_fallout = 0_i8
      total_request = 0_i8
      bin_request(:) = 0_i8
      bin_inserted(:) = 0_i8
      bin_source_rate(:) = 0.0d0
      source_time0 = mtime
      source_time1 = mtime + dble(dt)
      source_dt = 0.0d0
      source_start_time = 0.0d0
      source_end_time = 1.0d30
      ! Track the actual adaptive-timestep interval represented by hist_injected.
      hist_injected_elapsed = hist_injected_elapsed + dble(dt)

      ! Testcases 15, 16, and 17 have time-based sources.  Accumulate their
      ! continuous source over the actual timestep first; only later decide
      ! whether accumulated source should be materialized as particles.
      if (testcase.eq.15 .or. testcase.eq.16 .or. testcase.eq.17) then
         ! A zero injection interval would make the schedule ambiguous, so
         ! treat it as an explicit "off" state and warn only once.
         if (abs(drop_inject_elapse) .le. drop_inject_elapse_tol) then
            if (myid.eq.0 .and. .not. drop_inject_zero_warned) then
               write(*,*) 'WARNING drop_inject_elapse is near zero; disabling scheduled source injection'
            end if
            drop_inject_zero_warned = .true.
         else
            if (testcase.eq.17) then
               source_start_time = aerosols_inject_start_time
               source_end_time = aerosols_inject_end_time
            else
               source_start_time = dble(drop_inject_time)
               source_end_time = 1.0d30
            end if

            ! Only the portion of this timestep inside the source window
            ! contributes source.  This keeps adaptive dt cases tied to
            ! elapsed physical time instead of the materialization interval.
            source_dt = max(0.0d0,min(source_time1,source_end_time) &
                                  - max(source_time0,source_start_time))
            if (source_dt .gt. 0.0d0) then
               call droplet_scheduled_bin_source(testcase,bin_source_rate)
               do i=1,ssgf_nbin
                  drop_inject_bin_owed(i) = drop_inject_bin_owed(i) + bin_source_rate(i)*source_dt
               end do

               ! Negative drop_inject_elapse means materialize every timestep.
               ! Positive values materialize only when this timestep crosses
               ! a scheduled interval boundary measured from the source start time.
               if (drop_inject_elapse .lt. -drop_inject_elapse_tol) then
                  scheduled_inject = 1
               elseif (drop_inject_elapse .gt. drop_inject_elapse_tol) then
                  ! If this is the first timestep with active source, allow
                  ! immediate materialization rather than waiting one interval.
                  if (source_time0 .le. source_start_time) then
                     scheduled_inject = 1
                  elseif (floor((source_time0-source_start_time)/dble(drop_inject_elapse)) .ne. &
                          floor((source_time1-source_start_time)/dble(drop_inject_elapse))) then
                     scheduled_inject = 1
                  elseif (source_time0.lt.source_end_time .and. source_time1.ge.source_end_time) then
                     scheduled_inject = 1
                  end if
               end if
            end if
         end if
      end if
      doinject = scheduled_inject

      ! Testcase 17 fallout reinjection is event-driven and independent of
      ! the scheduled source accumulator.  Its fallout count has already been
      ! filtered to pure sulfate (population B) in droplet_driver.
      if (testcase.eq.17 .and. source_time0.lt.aerosols_reinject_end_time) then
         total_fallout = int(num_fallout,i8)
#ifdef MPI
         call mpi_allreduce(mpi_in_place,total_fallout,1,mpi_integer8,mpi_sum,mpi_comm_world,ierr)
#endif
      end if

      if (testcase.eq.17 .and. total_fallout.gt.0_i8) then
         doinject = 1
      end if

      if (doinject .eq. 1) then
        nparcels_before_inject = nparcelsLocalActive

        ! Convert accumulated fractional source into integer bin requests at
        ! materialization time.  Bin requests are sampled from the owed source
        ! distribution to avoid imposing an artificial per-bin plateau.
        if (scheduled_inject.eq.1 .and. &
            (testcase.eq.15 .or. testcase.eq.16 .or. testcase.eq.17)) then
          call droplet_bin_request(drop_inject_bin_owed,bin_request,total_request)
        end if

        ! Fallout reinjection is intentionally kept separate from the scheduled
        ! source accumulator because its source is the per-rank fallout count.
        ! Do it before Monahan source injection so background-aerosol
        ! replacement has priority if particle capacity is tight.
        if (testcase.eq.17 .and. total_fallout.gt.0_i8) then
          call droplet_fallout_reinjection(pdata,xf,yf,num_fallout,mtime,my_reintro)
        end if

        ! Testcase 15 interprets the bin requests as a sea-spray size
        ! distribution.  Testcase 16 currently uses the same bin accumulator
        ! but materializes monodisperse PI chamber droplets.
        if (testcase.eq.15 .and. total_request.gt.0_i8) then  !Hurricane boundary layer spray LES case
          call droplet_injection(pdata,xf,yf,bin_request,mtime,my_reintro,bin_inserted)
        end if

        if (testcase.eq.16 .and. total_request.gt.0_i8) then  !Pi chamber
          call droplet_injection_pi(pdata,xf,yf,bin_request,mtime,my_reintro,bin_inserted)
        end if

        if (testcase.eq.17 .and. total_request.gt.0_i8) then
          call droplet_injection_monahan(pdata,xf,yf,bin_request,mtime,my_reintro,bin_inserted)
        end if

        ! Subtract only what was actually inserted.  The sampled request can
        ! slightly overdraw individual bins, so keep signed residuals and let
        ! later source accumulation repay that bin-level debt.
        ! If capacity checks reject the injection, bin_inserted remains zero.
        if (scheduled_inject.eq.1 .and. &
            (testcase.eq.15 .or. testcase.eq.16 .or. testcase.eq.17)) then
          do i=1,ssgf_nbin
             drop_inject_bin_owed(i) = drop_inject_bin_owed(i)-dble(bin_inserted(i))
          end do
        end if

        !$acc wait

        !This loop isn't strictly necessary, but populate the interpolated values to the newly injected particles
        !Doesn't affect solution at all! Since interpolation happens at start of droplet_driver
        !But makes sure that the interpolated mean quantities in droplet_diag are meaningful
        !$acc parallel loop gang vector default(present)
        do np=nparcels_before_inject+1,nparcelsLocalActive
          pdata_locind(np,1) = undefined_index
          pdata_locind(np,2) = undefined_index
          pdata_locind(np,3) = undefined_index
          x3d = pdata(np,prx)
          y3d = pdata(np,pry)
          if( .not. terrain_flag )then
            z3d = pdata(np,prz)
          else
            sig3d = pdata(np,prsig)
          endif
          iflag = undefined_index
          jflag = undefined_index
          kflag = 0
          IF(nx.eq.1)THEN
            iflag = 1
          ELSE
            ! cm1r19:
            call find_horizontal_location_index (pdata_locind(np,1), x3d, ib, ie+1, xf, ni+1, iflag)
          ENDIF
          IF(axisymm.eq.1.or.ny.eq.1)THEN
            jflag = 1
          ELSE
            ! cm1r19:
            call find_horizontal_location_index (pdata_locind(np,2), y3d, jb, je+1, yf, nj+1, jflag)
          ENDIF
          kflag = 1
          if( .not. terrain_flag )then
            do while( z3d.gt.zf(iflag,jflag,kflag+1) )
              kflag = kflag+1
            enddo
            pdata_locind(np,3) = kflag
          else
            call find_vertical_location_index (pdata_locind(np,3), sig3d, kb, ke+1, sigmaf, kflag, .TRUE.)
          endif
          call interpolate_to_parcel(np,iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                     uval,vval,wval,tval,qval,rhoval,prsval, &
                                     xh,xf,yh,yf,zh,zf,zs,znt,sigma,sigmaf, &
                                     ua,va,wa,ta,qa,rho,prs,sigdot)
          !Now set to actual interpolated values
          pdata(np,pru) = uval
          pdata(np,prv) = vval
          pdata(np,prw) = wval
          pdata(np,prt) = tval
          pdata(np,prqv) = qval
          pdata(np,prprs) = prsval
          pdata(np,prrho) = rhoval
        enddo
        !$acc wait
      end if    !doinject

      np_tmp = int(nparcelsLocalActive,i8)
      radmin = huge(1.0)
      radmax = -huge(1.0)
      Tpmin = huge(1.0)
      Tpmax = -huge(1.0)
      qfmin = huge(1.0)
      qfmax = -huge(1.0)
      Tfmin = huge(1.0)
      Tfmax = -huge(1.0)
      dTmin = huge(1.0)
      dTmax = -huge(1.0)
      prsmin = huge(1.0)
      prsmax = -huge(1.0)
      rhomin = huge(1.0)
      rhomax = -huge(1.0)
      smin = huge(1.0)
      smax = -huge(1.0)
      RHmin = huge(1.0)
      RHmax = -huge(1.0)
      usgsmin = huge(1.0)
      usgsmax = -huge(1.0)
      vsgsmin = huge(1.0)
      vsgsmax = -huge(1.0)
      wsgsmin = huge(1.0)
      wsgsmax = -huge(1.0)

      !$acc parallel loop gang vector default(present) &
      !$acc          private(sval,RHval,dTval) &
      !$acc          reduction(min:radmin,Tpmin,qfmin,Tfmin,dTmin,prsmin,rhomin,smin,RHmin,usgsmin,vsgsmin,wsgsmin) &
      !$acc          reduction(max:radmax,Tpmax,qfmax,Tfmax,dTmax,prsmax,rhomax,smax,RHmax,usgsmax,vsgsmax,wsgsmax)
      do np=1,nparcelsLocalActive
         sval = pdata(np,prkap)*pdata(np,prms)*rhow/real(rho_solute)
         RHval = pdata(np,prqv)*pdata(np,prrho)*ru*pdata(np,prt) / &
                 (mw*eslf(pdata(np,prprs),pdata(np,prt)))
         dTval = pdata(np,prt)-pdata(np,prtp)
         radmin = min(radmin,pdata(np,prrp))
         radmax = max(radmax,pdata(np,prrp))
         Tpmin = min(Tpmin,pdata(np,prtp))
         Tpmax = max(Tpmax,pdata(np,prtp))
         qfmin = min(qfmin,pdata(np,prqv))
         qfmax = max(qfmax,pdata(np,prqv))
         Tfmin = min(Tfmin,pdata(np,prt))
         Tfmax = max(Tfmax,pdata(np,prt))
         dTmin = min(dTmin,dTval)
         dTmax = max(dTmax,dTval)
         prsmin = min(prsmin,pdata(np,prprs))
         prsmax = max(prsmax,pdata(np,prprs))
         rhomin = min(rhomin,pdata(np,prrho))
         rhomax = max(rhomax,pdata(np,prrho))
         smin = min(smin,sval)
         smax = max(smax,sval)
         RHmin = min(RHmin,RHval)
         RHmax = max(RHmax,RHval)
         usgsmin = min(usgsmin,pdata(np,prusgs))
         usgsmax = max(usgsmax,pdata(np,prusgs))
         vsgsmin = min(vsgsmin,pdata(np,prvsgs))
         vsgsmax = max(vsgsmax,pdata(np,prvsgs))
         wsgsmin = min(wsgsmin,pdata(np,prwsgs))
         wsgsmax = max(wsgsmax,pdata(np,prwsgs))
      end do
      !$acc end parallel
      !$acc wait

#ifdef MPI
      call mpi_allreduce(mpi_in_place,np_tmp,1,mpi_integer8,mpi_sum,mpi_comm_world,ierr)
      minvals = (/ radmin,Tpmin,qfmin,Tfmin,dTmin,prsmin,rhomin,smin,RHmin, &
                   usgsmin,vsgsmin,wsgsmin /)
      maxvals = (/ radmax,Tpmax,qfmax,Tfmax,dTmax,prsmax,rhomax,smax,RHmax, &
                   usgsmax,vsgsmax,wsgsmax /)
      call mpi_allreduce(mpi_in_place,minvals,12,mpi_real,mpi_min,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,maxvals,12,mpi_real,mpi_max,mpi_comm_world,ierr)
      radmin = minvals(1)
      Tpmin = minvals(2)
      qfmin = minvals(3)
      Tfmin = minvals(4)
      dTmin = minvals(5)
      prsmin = minvals(6)
      rhomin = minvals(7)
      smin = minvals(8)
      RHmin = minvals(9)
      usgsmin = minvals(10)
      vsgsmin = minvals(11)
      wsgsmin = minvals(12)
      radmax = maxvals(1)
      Tpmax = maxvals(2)
      qfmax = maxvals(3)
      Tfmax = maxvals(4)
      dTmax = maxvals(5)
      prsmax = maxvals(6)
      rhomax = maxvals(7)
      smax = maxvals(8)
      RHmax = maxvals(9)
      usgsmax = maxvals(10)
      vsgsmax = maxvals(11)
      wsgsmax = maxvals(12)
#endif
      if (np_tmp.le.0_i8) then
         radmin = 0.0
         radmax = 0.0
         Tpmin = 0.0
         Tpmax = 0.0
         qfmin = 0.0
         qfmax = 0.0
         Tfmin = 0.0
         Tfmax = 0.0
         dTmin = 0.0
         dTmax = 0.0
         prsmin = 0.0
         prsmax = 0.0
         rhomin = 0.0
         rhomax = 0.0
         smin = 0.0
         smax = 0.0
         RHmin = 0.0
         RHmax = 0.0
         usgsmin = 0.0
         usgsmax = 0.0
         vsgsmin = 0.0
         vsgsmax = 0.0
         wsgsmin = 0.0
         wsgsmax = 0.0
      end if

      if (myid==0) then
         !write(*,'(a8,3i)')  'DHR1:',myid,np_tmp,nparcelsLocalActive
         write(*,'(a18,i18,24(a,1pe15.6))') 'Total particles:',np_tmp, &
                                            ' rmin=',radmin,' rmax=',radmax, &
                                            ' Tpmin=',Tpmin,' Tpmax=',Tpmax, &
                                            ' qfmin=',qfmin,' qfmax=',qfmax, &
                                            ' Tfmin=',Tfmin,' Tfmax=',Tfmax, &
                                            ' dTmin=',dTmin,' dTmax=',dTmax, &
                                            ' prsmin=',prsmin,' prsmax=',prsmax, &
                                            ' rhomin=',rhomin,' rhomax=',rhomax, &
                                            ' smin=',smin,' smax=',smax, &
                                            ' RHmin=',RHmin,' RHmax=',RHmax, &
                                            ' usgsmin=',usgsmin,' usgsmax=',usgsmax, &
                                            ' vsgsmin=',vsgsmin,' vsgsmax=',vsgsmax, &
                                            ' wsgsmin=',wsgsmin,' wsgsmax=',wsgsmax
      end if

      ! The holding buffer spans the droplet substeps but never spans a main
      ! timestep.  After the testcase-17 cutoff, fallout is recorded during
      ! the substeps and discarded here because reinjection is disabled.
      if (testcase.eq.17 .and. psd_sampling_opt.eq.1) then
         background_reinject_count = 0
         !$acc update device(background_reinject_count)
      end if

      if(timestats.ge.1) time_droplet_inject=time_droplet_inject+mytime()

   end subroutine droplet_injection_driver

!----------------------------------------------------------------------

   subroutine BE_integration(dt,dbldt,nstep,mtime,np,pidx,procidx,current_rank,seed_base,pdata,pdata_locind,xf,yf,zf, &
                             iflag,jflag, &
                             x3d,y3d,z3d,sig3d,uval,vval,wval,qval, &
                             khhval,khvval,dkhvdzval, &
                             sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval, &
                             epssgsval,lsgsval,fsval, &
                             rhoval,prsval,tval,Nup,rhop0,taup0,rp0, &
                             part_grav1,part_grav2,part_grav3,debug, &
                             dlogsig_abs,dlogsig_valid,neighbor,num_fallout,errcode)

      !$acc routine seq

      use input, only : ib,ie,jb,je,kb,ke,numq,npvals,nx,ny,viscosity, &
          pr_num,sc_num,axisymm,terrain_flag,maxz,minx,maxx,miny,maxy, &
          prvpx,prvpy,prvpz,prusgs,prvsgs,prwsgs,prsigsgs, &
          prrp,prrp0,prms,prkap,prtp,prpop,prx,pry,prsig, &
          prz,pru,prv, &
          prw,prt,prqv,prprs,prrho,pract,prtime,prmult,ni,nj,mywest, &
          mysw,mynw,myeast,myse,myne,mysouth,mynorth,nparcelsLocal, &
          dx,dy,pi_sp,pi_dp,ngxy,nbc,sbc,ebc,wbc,tsk0,drop_evap,drop_sgs_opt, &
          drop_stability_diag
      use constants , only : rhow,rhow_dp,rho_solute,undefined_index,cpl,cpl_dp,cp_dp,i8
      use comm_module
      use parcel_module
      use mpi

      implicit none

      double precision, intent(in) :: dbldt,mtime
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      integer, intent(in) :: nstep,np,pidx,procidx,current_rank,iflag,jflag
      integer(i8), intent(in) :: seed_base
      logical, intent(in) :: debug
      real, intent(inout) :: x3d,y3d,z3d,sig3d
      real, intent(out) :: dlogsig_abs
      real, intent(in) :: uval,vval,wval,qval,rhoval,prsval,tval
      real, intent(in) :: khhval,khvval,dkhvdzval
      real, intent(in) :: sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval
      real, intent(in) :: epssgsval,lsgsval,fsval
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind
      real, intent(out) :: Nup
      real, intent(inout) :: rhop0,taup0,rp0
      real, intent(in) :: dt,part_grav1,part_grav2,part_grav3
      integer, intent(out) :: neighbor  ! indicate which MPI region a droplet 
                                        ! stays after this time step 
      integer, intent(out) :: dlogsig_valid
      integer, intent(inout) :: num_fallout
      integer, intent(inout) :: errcode

      real :: dt2
      real :: xrhs1,xrhs2,xrhs3,vrhs1,vrhs2,vrhs3
      real :: vtmp1,vtmp2,vtmp3
      real :: k1xp1,k1xp2,k1xp3,k1vp1,k1vp2,k1vp3
      real :: tprhs,tptmp
      real :: k1tp,k2tp,k1rp,k2rp
      real :: rprhs,rptmp
      real :: Rep,Shp,diffnorm
      real :: tp0
      real :: sig1
      real :: top,bot,restime10_tmp,rad10_tmp
      real :: north,south,east,west
      real :: dzbot,dztop,zbuf_bot,zbuf_top
      integer :: i,j,k,ibin,ibin_res
      double precision :: taup,volp,rhop,tmp_coeff
      double precision :: taup_scale,dt_nondim
      double precision :: guess
      double precision :: rt_zeros(2),rt_start(2)
      double precision :: dry_radius,dry_ratio
      double precision :: dry_radius_fail,dry_rad10_fail
      logical :: is_local
      integer :: mflag,flag,gn_reason,gn_iterations,lv_iterations
      integer :: fail_dry_bin

      dlogsig_abs = 0.0
      dlogsig_valid = 0
      mflag = 0
      flag = 0
      gn_reason = 0
      gn_iterations = 0
      lv_iterations = 0
      dry_radius = 0.0d0
      dry_ratio = 0.0d0

      !Store interpolated quantities for the sake of statistics
      pdata(np,pru) = uval
      pdata(np,prv) = vval
      pdata(np,prw) = wval
  
      pdata(np,prt) = tval
      pdata(np,prqv) = qval
      pdata(np,prprs) = prsval
      pdata(np,prrho) = rhoval


!-----------------------------------------------------
!  Update droplet position, velocity, etc.
!-----------------------------------------------------

      xrhs1 = pdata(np,prvpx)
      xrhs2 = pdata(np,prvpy)
      xrhs3 = pdata(np,prvpz)
      volp  = (4.0d0/3.0d0)*pi_dp*dble(pdata(np,prrp))**3
      rhop  = (dble(pdata(np,prms))+volp*rhow_dp)/volp  !Density including the solute mass
      taup  = rhop*(2.0d0*dble(pdata(np,prrp)))**2/(18.0d0*dble(rhoval)*dble(viscosity))

      !Original, for calculating changes in momentum, mass, and energy
      rhop0 = rhop
      taup0 = taup
      rp0   = pdata(np,prrp)
      tp0   = pdata(np,prtp)
!!!      volp0 = 4.0/3.0*pi_sp*rp0**3    ! not used


      diffnorm = sqrt( (uval-pdata(np,prvpx))**2+ &
                       (vval-pdata(np,prvpy))**2+ &
                       (wval-pdata(np,prvpz))**2)

      Rep = 2.0*pdata(np,prrp)*diffnorm/viscosity
      Nup = 2.0 + 0.6*sqrt(Rep)*pr_num**(1.0/3.0)
      Shp = 2.0 + 0.6*sqrt(Rep)*sc_num**(1.0/3.0)

      vrhs1 = (1.0d0/taup)*(uval - pdata(np,prvpx)) + part_grav1
      vrhs2 = (1.0d0/taup)*(vval - pdata(np,prvpy)) + part_grav2
      vrhs3 = (1.0d0/taup)*(wval - pdata(np,prvpz)) + part_grav3

      !Position and velocity are straightforward:

      x3d = pdata(np,prx) + dt*pdata(np,prvpx)
      y3d = pdata(np,pry) + dt*pdata(np,prvpy)
      z3d = pdata(np,prz) + dt*pdata(np,prvpz)

      if (drop_sgs_opt.eq.1) then
        call sfs_position_update(dt,nstep,mtime,np,seed_base,pdata, &
                                 x3d,y3d,z3d,khhval,khvval,dkhvdzval)
      endif
      if (drop_sgs_opt.eq.2) then
        call sfs_velocity_update(dt,nstep,mtime,np,seed_base,pdata, &
                                 x3d,y3d,z3d,sigsgsval, &
                                 dsgsdxval,dsgsdyval,dsgsdzval, &
                                 epssgsval,lsgsval,fsval,dlogsig_abs,dlogsig_valid)
      endif

      if (x3d.ne.x3d .or. y3d.ne.y3d .or. z3d.ne.z3d) then
        errcode = max(errcode,54321)
      endif

      pdata(np,prvpx) = (pdata(np,prvpx) + uval*(dbldt/taup) + dbldt*part_grav1)/(1.0d0 + dbldt/taup)
      pdata(np,prvpy) = (pdata(np,prvpy) + vval*(dbldt/taup) + dbldt*part_grav2)/(1.0d0 + dbldt/taup)
      pdata(np,prvpz) = (pdata(np,prvpz) + wval*(dbldt/taup) + dbldt*part_grav3)/(1.0d0 + dbldt/taup)

      if (pdata(np,prvpx).ne.pdata(np,prvpx) .or. &
          pdata(np,prvpy).ne.pdata(np,prvpy) .or. &
          pdata(np,prvpz).ne.pdata(np,prvpz)) then
        errcode = max(errcode,54322)
      endif

      !Nonlinear solver for the radius and temperature:
      !Only do this if the droplet evaporation is turned on
      if (drop_evap.eq.1) then

      !Nondimensionalize parameters before the solver using 1-micron water droplet as ref
      taup_scale = rhow_dp*(1.0d-6)**2/(18.0d0*dble(rhoval)*dble(viscosity))

      dt_nondim = dbldt/taup_scale

      guess = 0.0d0

      !Gives initial guess into nonlinear solver
      !mflag = 0, has equilibrium radius; mflag = 1, no equilibrium (uses itself as initial guess)
      call rad_solver2(guess,mflag,prsval,rhoval,tval,qval, &
                       pdata(np,prtp),pdata(np,prms),pdata(np,prkap), &
                       pdata(np,prrp),np)

      if (pdata(np,prms).gt.0.0) then
         dry_radius = (3.0d0*dble(pdata(np,prms))/ &
              (4.0d0*pi_dp*rho_solute))**(1.0d0/3.0d0)
      else
         dry_radius = 0.0d0
      endif
      dry_ratio = dry_radius/dble(pdata(np,prrp))

      !Nondimensionalize the guesses
      if (mflag.eq.0) then
         rt_start(1) = max(guess/dble(pdata(np,prrp)),dry_ratio)
         rt_start(2) = dble(tval)/dble(pdata(np,prtp))
      else
         rt_start(1) = max(1.0d0,dry_ratio)
         rt_start(2) = 1.0
      end if

      !Start using the standard Gauss-Newton algorithm
      call gauss_newton_2d(dble(diffnorm),dt_nondim,taup_scale, &
                           rt_start,rt_zeros,flag,dble(prsval), &
                           dble(rhoval),dble(tval),dble(qval), &
                           dble(pdata(np,prtp)),dble(pdata(np,prms)), &
                           dble(pdata(np,prkap)),dble(pdata(np,prrp)), &
                           dry_ratio,np, &
                           gn_iterations)

      !If Gauss-Newton failed, flag identifies the reason; try Levenberg-Marquardt.
      if (flag.ne.0) then
         gn_reason = flag
         num100 = num100+1.0
            call population_event(pdata(np,prpop),11, &
                 dble(1.0))
         if (drop_stability_diag.ge.2) then
            !$acc atomic update
            drop_solver_fallback_substep = drop_solver_fallback_substep + 1
         endif
         if (drop_stability_diag.ge.3) then
            !$acc atomic update
            drop_solver_fallback_reason(gn_reason) = &
               drop_solver_fallback_reason(gn_reason) + 1
            !$acc atomic update
            drop_solver_iteration_sums(1) = &
               drop_solver_iteration_sums(1) + dble(gn_iterations)
         endif
         call LV_solver(dble(diffnorm),dt_nondim,taup_scale,rt_start, &
                        rt_zeros,flag,dble(prsval),dble(rhoval), &
                        dble(tval),dble(qval),dble(pdata(np,prtp)), &
                        dble(pdata(np,prms)),dble(pdata(np,prkap)), &
                        dble(pdata(np,prrp)),dry_ratio,np,lv_iterations)
         if (drop_stability_diag.ge.3) then
            !$acc atomic update
            drop_solver_iteration_sums(2) = &
               drop_solver_iteration_sums(2) + dble(lv_iterations)
         endif
      end if

      !In rare cases both nonlinear solvers fail to converge
      if (flag.ne.0)  then

       num1000 = num1000+1.0
            call population_event(pdata(np,prpop),12, &
                 dble(1.0))
       if (drop_stability_diag.ge.2) then
          !$acc atomic update
          drop_solver_failure_substep = drop_solver_failure_substep + 1
       endif
       if (drop_stability_diag.ge.3) then
          !$acc atomic update
          drop_solver_failure_reason(flag) = &
             drop_solver_failure_reason(flag) + 1
          !$acc atomic update
          drop_solver_iteration_sums(3) = &
             drop_solver_iteration_sums(3) + dble(lv_iterations)

          if (pdata(np,prms).gt.0.0) then
             dry_radius_fail = (3.0d0*dble(pdata(np,prms))/ &
                  (4.0d0*pi_dp*rho_solute))**(1.0d0/3.0d0)
             dry_rad10_fail = log10(dry_radius_fail)
          else
             dry_rad10_fail = dble(rmin10)-0.5d0*dble(dhrad)
          endif
          if (dry_rad10_fail.gt.dble(rmax10)+0.5d0*dble(dhrad)) then
             fail_dry_bin = nbins
          elseif (dry_rad10_fail.lt.dble(rmin10)-0.5d0*dble(dhrad)) then
             fail_dry_bin = 1
          else
             fail_dry_bin = floor((dry_rad10_fail- &
                  (dble(rmin10)-0.5d0*dble(dhrad)))/dble(dhrad))+1
          endif
          !$acc atomic update
          hist_solver_failure_dry_radius(fail_dry_bin) = &
             hist_solver_failure_dry_radius(fail_dry_bin) + 1.0d0
            call population_hist_event(pdata(np,prpop),4,fail_dry_bin,dble(1.0d0))
       endif

       !If this happens keep radius unchanged and temp equal to surrounding
       rt_zeros(1) = 1.0
       rt_zeros(2) = tval/pdata(np,prtp)

      end if

      !The implicit radius equation enforces this bound.  Retain a final
      !roundoff guard before converting the normalized solution back to meters.
      rt_zeros(1) = max(rt_zeros(1),dry_ratio)
      if (drop_stability_diag.ge.3 .and. dry_radius.gt.0.0d0 .and. &
          rt_zeros(1).le.dry_ratio*(1.0d0+1.0d-10)) then
         !$acc atomic update
         drop_dry_floor_hits_substep = drop_dry_floor_hits_substep + 1
      endif

      !Now redimsionalize
      pdata(np,prrp) = rt_zeros(1)*pdata(np,prrp)
      pdata(np,prtp) = rt_zeros(2)*pdata(np,prtp)

      else !If droplet evaporation is turned off, leave radius unchanged and update temperature via BE

      tmp_coeff = Nup/3.0/pr_num*(rhop/rhow_dp)*(cp_dp/cpl_dp)/taup
      pdata(np,prtp) = (pdata(np,prtp) + tmp_coeff*dbldt*tval)/(1+dbldt*tmp_coeff)


      end if !drop_evap

      if (drop_stability_diag.ge.3 .and. &
          abs(tval-pdata(np,prtp)).gt.10.0) then
         print *, 'DROP_DT_DETAIL step=',nstep,' mtime=',mtime, &
                  ' rank=',current_rank,' np=',np,' procidx=',procidx,' pidx=',pidx, &
                  ' x=',pdata(np,prx),' y=',pdata(np,pry),' z=',pdata(np,prz), &
                  ' dT=',tval-pdata(np,prtp),' Tf=',tval, &
                  ' Tp=',pdata(np,prtp),' Tp_old=',tp0, &
                  ' r=',pdata(np,prrp),' r_old=',rp0,' r_dry=',dry_radius, &
                  ' dry_ratio=',dry_ratio,' age=',pdata(np,prtime), &
                  ' active=',pdata(np,pract), &
                  ' qv=',qval,' prs=',prsval,' rho=',rhoval, &
                  ' ms=',pdata(np,prms),' kappa=',pdata(np,prkap), &
                  ' mult=',pdata(np,prmult),' mflag=',mflag,' solver_flag=',flag, &
                  ' gn_reason=',gn_reason,' gn_iters=',gn_iterations, &
                  ' lm_iters=',lv_iterations
      endif

      !Update the droplet timer
      pdata(np,prtime) = pdata(np,prtime) + dt

      !Finally, take care of particle BCs

      !Wall BCs:
      dzbot = max(zf(iflag,jflag,kb+1)-zf(iflag,jflag,kb),1.0e-6)
      dztop = max(zf(iflag,jflag,ke+1)-zf(iflag,jflag,ke),1.0e-6)
      ! Radius can be smaller than single-precision spacing; keep particles off exact wall/full levels.
      zbuf_bot = max(pdata(np,prrp),1.0e-6*dzbot)
      zbuf_top = max(pdata(np,prrp),1.0e-6*dztop)
      top = maxz-zbuf_top
      bot = zbuf_bot
      east = maxx-pdata(np,prrp)
      west = minx+pdata(np,prrp)
      north = maxy-pdata(np,prrp)
      south = miny+pdata(np,prrp)


      !Temporary no-flux vertical boundary option:
      !if (z3d.gt.top) then
      !  z3d = top - (z3d-top)
      !  pdata_locind(np,3) = undefined_index
      !endif
      !if (z3d.lt.bot) then
      !  z3d = bot + (bot-z3d)
      !  pdata_locind(np,3) = undefined_index
      !endif
      !z3d = min(max(z3d,bot),top)

      !The different cases that kill a particle:
      if (z3d.gt.top .or. z3d.lt.bot) then
         !Temporary: don't advance position to avoid MPI rank confusion
         x3d = pdata(np,prx)
         y3d = pdata(np,pry)
         z3d = pdata(np,prz)
         pdata(np,pract) = -1.0  !Signal this as no longer alive
      end if

      if (x3d.gt.east .and. ebc.eq.4) then
         !Temporary: don't advance position to avoid MPI rank confusion
         x3d = pdata(np,prx)
         y3d = pdata(np,pry)
         pdata(np,pract) = -1.0  !Signal this as no longer alive
      end if

      if (x3d.lt.west .and. wbc.eq.4) then
         !Temporary: don't advance position to avoid MPI rank confusion
         x3d = pdata(np,prx)
         y3d = pdata(np,pry)
         pdata(np,pract) = -1.0  !Signal this as no longer alive
      end if

      if (y3d.gt.north .and. nbc.eq.4) then
         !Temporary: don't advance position to avoid MPI rank confusion
         x3d = pdata(np,prx)
         y3d = pdata(np,pry)
         pdata(np,pract) = -1.0  !Signal this as no longer alive
      end if

      if (y3d.lt.south .and. sbc.eq.4) then
         !Temporary: don't advance position to avoid MPI rank confusion
         x3d = pdata(np,prx)
         y3d = pdata(np,pry)
         pdata(np,pract) = -1.0  !Signal this as no longer alive
      end if


      !Collect statistics on all of those that have died
      if (pdata(np,pract).lt.0.0) then

            num_fallout = num_fallout + 1

            !Collect some statistics on those falling out:

            num_destroyed = num_destroyed + pdata(np,prmult)
            call population_event(pdata(np,prpop),1, &
                 dble(pdata(np,prmult)))

            mass_destroyed = mass_destroyed + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)
            call population_event(pdata(np,prpop),2, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)))

            eng_destroyed = eng_destroyed + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)
            call population_event(pdata(np,prpop),3, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)))

            m1_destroyed = m1_destroyed + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)
            call population_event(pdata(np,prpop),4, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)))
 
            m2_destroyed = m2_destroyed + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)
            call population_event(pdata(np,prpop),5, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)))
 
            !Reentry is initial minus final
            mass_reentry = mass_reentry + ( (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp0)**3)*pdata(np,prmult) - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult) )
            call population_event(pdata(np,prpop),6, &
                 dble(( (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp0)**3)*pdata(np,prmult) - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult) )))

            eng_reentry = eng_reentry + ( (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp0)**3)*pdata(np,prmult)*cpl*tsk0 -(pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp) ) 
            call population_event(pdata(np,prpop),7, &
                 dble(( (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp0)**3)*pdata(np,prmult)*cpl*tsk0 -(pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp) )))

            m1_reentry = m1_reentry + ( 0 - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx) )
            call population_event(pdata(np,prpop),8, &
                 dble(( 0 - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx) )))
 
            m2_reentry = m2_reentry + ( 0 - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy) )
            call population_event(pdata(np,prpop),9, &
                 dble(( 0 - (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy) )))
 
            !Log this dead particle into the relevant histograms
            !First residence time
            restime10_tmp = log10(pdata(np,prtime))

            if (restime10_tmp .gt. restime_max10 + 0.5*dhres) then
               ibin_res = nbins
            elseif (restime10_tmp .lt. restime_min10 - 0.5*dhres) then
               ibin_res = 1
            else
               ibin_res = floor((restime10_tmp-(restime_min10-0.5*dhres))/dhres)+1
            end if

            !The the droplet size at fallout
            rad10_tmp = log10(pdata(np,prrp))
        
            if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               ibin = nbins
            elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               ibin = 1
            else
               ibin = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if

            !$acc atomic update
            hist_restime(ibin_res,ibin) = hist_restime(ibin_res,ibin) + pdata(np,prmult)
            call population_residence_event(pdata(np,prpop),ibin_res,ibin,dble(pdata(np,prmult)))

            !$acc atomic update
            hist_fallrad(ibin) = hist_fallrad(ibin) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),1,ibin,dble(pdata(np,prmult)))


            !If it was killed, set parameters to undefined so it gets removed from list later
            neighbor = undefined_index
            pdata_locind(np,1) = undefined_index
            pdata_locind(np,2) = undefined_index
            pdata_locind(np,3) = undefined_index
      else

         !If it was not killed, look for neighbors and prepare for transfer

#ifdef MPI
         ! determine which new MPI region this droplet 
         ! enters or stays for the next time step
 
         call check_droplet_ownership(x3d,y3d,xf,yf,is_local, &
                                   neighbor,errcode)
         !Returns neighbor = undefined_index when it stays put
         !Otherwise neighbor = some integer when is moving

         !Found a meaningful neighbor: should NOT happen when particle is dying
         if ( neighbor .ne. undefined_index ) then
            pdata_locind(np,1) = undefined_index
            pdata_locind(np,2) = undefined_index
            pdata_locind(np,3) = undefined_index
         end if
#endif

         !Periodic boundaries in x and y
         !Should only get here if ebc,wbc,nbc,sbc .ne. 4 
         !since these would have been marked dead above if they exceeded maxx,minx,maxy,miny
         if ( x3d .lt. minx) then
            x3d = x3d + ( maxx - minx )
            pdata_locind(np,1) = undefined_index
         end if
         if ( x3d .gt. maxx) then
            x3d = x3d - ( maxx - minx )
            pdata_locind(np,1) = undefined_index
         end if

         if ( y3d .gt. maxy .and. axisymm .ne. 1 .and. ny .ne. 1) then
            y3d = y3d - ( maxy - miny )
            pdata_locind(np,2) = undefined_index
         end if
         if ( y3d .lt. miny .and. axisymm .ne. 1 .and. ny .ne. 1) then
            y3d = y3d + ( maxy - miny )
            pdata_locind(np,2) = undefined_index
         end if
   
         pdata(np,prx) = x3d
         pdata(np,pry) = y3d
         if ( .not. terrain_flag )then
            pdata(np,prz) = z3d
         else
            pdata(np,prsig) = sig3d
         end if

      end if


      if ( pdata_locind(np,1) .eq. undefined_index .or. &
           pdata_locind(np,2) .eq. undefined_index ) then
           pdata_locind(np,3) = undefined_index
      end if

      end subroutine BE_integration

      subroutine compute_sfs_fs_profile(ua,va,wa,tkea,fs_sgs)

      use input, only : ib,ie,jb,je,kb,ke,ibt,iet,jbt,jet,kbt,ket, &
                        ni,nj,nk,nx,ny,ierr
#ifdef MPI
      use mpi
#endif
      implicit none

      real, intent(in), dimension(ib:ie+1,jb:je,kb:ke) :: ua
      real, intent(in), dimension(ib:ie,jb:je+1,kb:ke) :: va
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: wa
      real, intent(in), dimension(ibt:iet,jbt:jet,kbt:ket) :: tkea
      real, intent(out), dimension(kb:ke+1) :: fs_sgs

      integer :: i,j,k
      double precision :: denom,er_w,ngrid
      double precision, dimension(1:nk) :: uavg,vavg,uvar,vvar
      double precision, dimension(1:nk+1) :: wavg,wvar,esavg

      ngrid = dble(nx*ny)

      do k=1,nk
         uavg(k) = 0.0d0
         vavg(k) = 0.0d0
         uvar(k) = 0.0d0
         vvar(k) = 0.0d0
      enddo
      do k=1,nk+1
         wavg(k) = 0.0d0
         wvar(k) = 0.0d0
         esavg(k) = 0.0d0
         fs_sgs(k) = 0.0
      enddo

      do k=1,nk
         do j=1,nj
            do i=1,ni
               uavg(k) = uavg(k) + dble(ua(i,j,k))
               vavg(k) = vavg(k) + dble(va(i,j,k))
            enddo
         enddo
      enddo
      do k=1,nk+1
         do j=1,nj
            do i=1,ni
               wavg(k) = wavg(k) + dble(wa(i,j,k))
               esavg(k) = esavg(k) + dble(max(tkea(i,j,k),0.0))
            enddo
         enddo
      enddo

#ifdef MPI
      call mpi_allreduce(mpi_in_place,uavg,nk,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,vavg,nk,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,wavg,nk+1,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,esavg,nk+1,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
#endif

      do k=1,nk
         uavg(k) = uavg(k)/ngrid
         vavg(k) = vavg(k)/ngrid
      enddo
      do k=1,nk+1
         wavg(k) = wavg(k)/ngrid
         esavg(k) = esavg(k)/ngrid
      enddo

      do k=1,nk
         do j=1,nj
            do i=1,ni
               uvar(k) = uvar(k) + (dble(ua(i,j,k))-uavg(k))**2
               vvar(k) = vvar(k) + (dble(va(i,j,k))-vavg(k))**2
            enddo
         enddo
      enddo
      do k=1,nk+1
         do j=1,nj
            do i=1,ni
               wvar(k) = wvar(k) + (dble(wa(i,j,k))-wavg(k))**2
            enddo
         enddo
      enddo

#ifdef MPI
      call mpi_allreduce(mpi_in_place,uvar,nk,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,vvar,nk,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
      call mpi_allreduce(mpi_in_place,wvar,nk+1,mpi_double_precision,mpi_sum,mpi_comm_world,ierr)
#endif

      do k=1,nk
         uvar(k) = uvar(k)/ngrid
         vvar(k) = vvar(k)/ngrid
      enddo
      do k=1,nk+1
         wvar(k) = wvar(k)/ngrid
      enddo

      ! Form the horizontally averaged SGS turbulence fraction on w levels.
      ! The u/v resolved variances are averaged from adjacent scalar levels.
      do k=2,nk
         er_w = 0.25d0*(uvar(k-1)+uvar(k)) + 0.25d0*(vvar(k-1)+vvar(k)) &
              + 0.5d0*wvar(k)
         denom = esavg(k) + er_w
         if (denom.gt.0.0d0) fs_sgs(k) = real(max(0.0d0,min(1.0d0,esavg(k)/denom)))
      enddo
      fs_sgs(1) = 0.0
      fs_sgs(nk+1) = 0.0

      if (.not.allocated(sfs_fs_profile)) allocate(sfs_fs_profile(1:nk+1))
      do k=1,nk+1
         sfs_fs_profile(k) = fs_sgs(k)
      enddo

      end subroutine compute_sfs_fs_profile

      subroutine interpolate_sfs_position_fields(iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                                 khhval,khvval,dkhvdzval, &
                                                 xh,yh,zf,sigmaf,khh,khv)
      !$acc routine seq
      use input, only : ib,ie,jb,je,kb,ke,ibc,iec,jbc,jec,kbc,kec, &
                        ni,nj,nkp1,terrain_flag
      use parcel_module
      implicit none

      integer, intent(in) :: iflag,jflag,kflag
      real, intent(in) :: x3d,y3d,z3d,sig3d
      real, intent(out) :: khhval,khvval,dkhvdzval
      real, intent(in), dimension(ib:ie) :: xh
      real, intent(in), dimension(jb:je) :: yh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(in), dimension(ibc:iec,jbc:jec,kbc:kec) :: khh,khv

      integer :: i,j,k
      real :: rx,ry,rz,w1,w2,w3,w4,w5,w6,w7,w8
      real :: wxy1,wxy2,wxy3,wxy4,khv_bot,khv_top,dzloc

      i = iflag
      j = jflag
      k = kflag

      if( x3d.lt.xh(i) )then
        i = i-1
      endif
      if( y3d.lt.yh(j) )then
        j = j-1
      endif

      ! CM1 locates kh at w points: scalar x/y, full-level z/sigma.
      rx = ( x3d-xh(i) )/( xh(i+1)-xh(i) )
      ry = ( y3d-yh(j) )/( yh(j+1)-yh(j) )
      if( .not. terrain_flag )then
        rz = ( z3d-zf(iflag,jflag,k) )/( zf(iflag,jflag,k+1)-zf(iflag,jflag,k) )
      else
        rz = ( sig3d-sigmaf(k) )/( sigmaf(k+1)-sigmaf(k) )
      endif

      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      khhval = tri_interp(ni,nj,nkp1,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,khh)
      khvval = tri_interp(ni,nj,nkp1,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,khv)

      wxy1 = (1.0-rx)*(1.0-ry)
      wxy2 = rx*(1.0-ry)
      wxy3 = (1.0-rx)*ry
      wxy4 = rx*ry
      khv_bot = khv(i  ,j  ,k  )*wxy1 + khv(i+1,j  ,k  )*wxy2 &
              + khv(i  ,j+1,k  )*wxy3 + khv(i+1,j+1,k  )*wxy4
      khv_top = khv(i  ,j  ,k+1)*wxy1 + khv(i+1,j  ,k+1)*wxy2 &
              + khv(i  ,j+1,k+1)*wxy3 + khv(i+1,j+1,k+1)*wxy4
      dzloc = max(zf(iflag,jflag,k+1)-zf(iflag,jflag,k),1.0e-6)
      dkhvdzval = (khv_top-khv_bot)/dzloc

      end subroutine interpolate_sfs_position_fields

      subroutine interpolate_sfs_velocity_fields(iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                                 sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval, &
                                                 epssgsval,lsgsval,fsval, &
                                                 xh,yh,zf,sigmaf,tkea,dissten,fs_sgs)
      !$acc routine seq
      use input, only : ib,ie,jb,je,kb,ke,ibt,iet,jbt,jet,kbt,ket,terrain_flag
      implicit none

      integer, intent(in) :: iflag,jflag,kflag
      real, intent(in) :: x3d,y3d,z3d,sig3d
      real, intent(out) :: sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval
      real, intent(out) :: epssgsval,lsgsval,fsval
      real, intent(in), dimension(ib:ie) :: xh
      real, intent(in), dimension(jb:je) :: yh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf,dissten
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(in), dimension(ibt:iet,jbt:jet,kbt:ket) :: tkea
      real, intent(in), dimension(kb:ke+1) :: fs_sgs

      integer :: i,j,k
      real :: rx,ry,rz,dxloc,dyloc,dzloc
      real :: w1,w2,w3,w4,w5,w6,w7,w8
      real :: s1,s2,s3,s4,s5,s6,s7,s8

      i = iflag
      j = jflag
      k = kflag

      if( x3d.lt.xh(i) )then
        i = i-1
      endif
      if( y3d.lt.yh(j) )then
        j = j-1
      endif

      ! CM1 locates tke and dissipation at w points: scalar x/y, full-level z/sigma.
      dxloc = max(xh(i+1)-xh(i),1.0e-6)
      dyloc = max(yh(j+1)-yh(j),1.0e-6)
      dzloc = max(zf(iflag,jflag,k+1)-zf(iflag,jflag,k),1.0e-6)
      rx = ( x3d-xh(i) )/dxloc
      ry = ( y3d-yh(j) )/dyloc
      if( .not. terrain_flag )then
        rz = ( z3d-zf(iflag,jflag,k) )/dzloc
      else
        rz = ( sig3d-sigmaf(k) )/( sigmaf(k+1)-sigmaf(k) )
      endif

      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      s1 = (2.0/3.0)*max(tkea(i  ,j  ,k  ),0.0)
      s2 = (2.0/3.0)*max(tkea(i+1,j  ,k  ),0.0)
      s3 = (2.0/3.0)*max(tkea(i  ,j+1,k  ),0.0)
      s4 = (2.0/3.0)*max(tkea(i  ,j  ,k+1),0.0)
      s5 = (2.0/3.0)*max(tkea(i+1,j  ,k+1),0.0)
      s6 = (2.0/3.0)*max(tkea(i  ,j+1,k+1),0.0)
      s7 = (2.0/3.0)*max(tkea(i+1,j+1,k  ),0.0)
      s8 = (2.0/3.0)*max(tkea(i+1,j+1,k+1),0.0)

      sigsgsval = s1*w1 + s2*w2 + s3*w3 + s4*w4 + s5*w5 + s6*w6 + s7*w7 + s8*w8
      ! These are derivatives of the local trilinear sigsgs interpolant,
      ! evaluated at the particle position, not interpolated gradient fields.
      dsgsdxval = ((1.0-ry)*(1.0-rz)*(s2-s1) + (1.0-ry)*rz*(s5-s4) &
                 + ry*(1.0-rz)*(s7-s3) + ry*rz*(s8-s6))/dxloc
      dsgsdyval = ((1.0-rx)*(1.0-rz)*(s3-s1) + (1.0-rx)*rz*(s6-s4) &
                 + rx*(1.0-rz)*(s7-s2) + rx*rz*(s8-s5))/dyloc
      dsgsdzval = ((1.0-rx)*(1.0-ry)*(s4-s1) + rx*(1.0-ry)*(s5-s2) &
                 + (1.0-rx)*ry*(s6-s3) + rx*ry*(s8-s7))/dzloc

      epssgsval = dissten(i  ,j  ,k  )*w1 + dissten(i+1,j  ,k  )*w2 &
                + dissten(i  ,j+1,k  )*w3 + dissten(i  ,j  ,k+1)*w4 &
                + dissten(i+1,j  ,k+1)*w5 + dissten(i  ,j+1,k+1)*w6 &
                + dissten(i+1,j+1,k  )*w7 + dissten(i+1,j+1,k+1)*w8
      epssgsval = max(epssgsval,0.0)
      lsgsval = (2.25*dxloc*dyloc*dzloc)**(1.0/3.0)
      fsval = (1.0-rz)*fs_sgs(k) + rz*fs_sgs(k+1)
      fsval = max(0.0,min(1.0,fsval))

      end subroutine interpolate_sfs_velocity_fields

      subroutine sfs_position_update(dt,nstep,mtime,np,seed_base,pdata, &
                                     x3d,y3d,z3d,khhval,khvval,dkhvdzval)
      !$acc routine seq
      use input, only : nparcelsLocal,npvals,nx,ny,axisymm
      use constants, only : i8,pi
      implicit none

      real, intent(in) :: dt,khhval,khvval,dkhvdzval
      double precision, intent(in) :: mtime
      integer, intent(in) :: nstep,np
      integer(i8), intent(in) :: seed_base
      real, intent(inout) :: x3d,y3d,z3d
      real, intent(in), dimension(nparcelsLocal,npvals) :: pdata

      integer(i8) :: seed,state
      integer(i8), parameter :: im = 2147483647_i8
      real :: khh_eff,khv_eff
      real :: normx,normy,normz
      double precision :: u1,u2,fac,theta

      ! Deterministic per-particle seed: particle ID, creator rank, step, and time.
      seed = mod(1_i8 + seed_base,im)
      seed = mod(seed + abs(int(nstep,i8))*1013_i8,im)
      seed = mod(seed + abs(int(1000.0d0*mtime+0.5d0,i8))*37_i8,im)
      if( seed.le.0_i8 ) seed = 1_i8
      state = seed

      ! Box-Muller transform: two uniform draws give x/y standard normals.
      u1 = max(sfs_uniform(state),1.0d-12)
      u2 = sfs_uniform(state)
      fac = sqrt(-2.0d0*log(u1))
      theta = 2.0d0*dble(pi)*u2
      normx = real(fac*cos(theta))
      normy = real(fac*sin(theta))

      ! A second Box-Muller pair supplies the vertical standard normal.
      u1 = max(sfs_uniform(state),1.0d-12)
      u2 = sfs_uniform(state)
      fac = sqrt(-2.0d0*log(u1))
      theta = 2.0d0*dble(pi)*u2
      normz = real(fac*cos(theta))

      khh_eff = max(khhval,0.0)
      khv_eff = max(khvval,0.0)

      if( nx.gt.1 .and. axisymm.ne.1 )then
        x3d = x3d + normx*sqrt(2.0*khh_eff*dt)
      endif
      if( ny.gt.1 .and. axisymm.ne.1 )then
        y3d = y3d + normy*sqrt(2.0*khh_eff*dt)
      endif
      z3d = z3d + normz*sqrt(2.0*khv_eff*dt) + dkhvdzval*dt

      end subroutine sfs_position_update

      subroutine sfs_velocity_update(dt,nstep,mtime,np,seed_base,pdata, &
                                     x3d,y3d,z3d,sigsgsval, &
                                     dsgsdxval,dsgsdyval,dsgsdzval, &
                                     epssgsval,lsgsval,fsval,dlogsig_abs,dlogsig_valid)
      !$acc routine seq
      use input, only : nparcelsLocal,npvals,nx,ny,axisymm, &
                        prusgs,prvsgs,prwsgs,prsigsgs
      use constants, only : i8,pi
      implicit none

      real, intent(in) :: dt,sigsgsval,dsgsdxval,dsgsdyval,dsgsdzval
      real, intent(in) :: epssgsval,lsgsval,fsval
      double precision, intent(in) :: mtime
      integer, intent(in) :: nstep,np
      integer(i8), intent(in) :: seed_base
      integer, intent(out) :: dlogsig_valid
      real, intent(inout) :: x3d,y3d,z3d
      real, intent(out) :: dlogsig_abs
      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata

      integer(i8) :: seed,state
      integer(i8), parameter :: im = 2147483647_i8
      real, parameter :: c0 = 6.0
      real :: sig_eff,sig_prev,eps_eff,l_eff,fs_eff,noise_amp
      real :: normx,normy,normz
      real :: us_old,vs_old,ws_old
      real :: a1,a2,a3,dsig_frac
      double precision :: u1,u2,fac,theta

      dlogsig_abs = 0.0
      dlogsig_valid = 0

      if( dt.le.0.0 ) return

      if( sigsgsval.le.0.0 )then
        pdata(np,prusgs) = 0.0
        pdata(np,prvsgs) = 0.0
        pdata(np,prwsgs) = 0.0
        pdata(np,prsigsgs) = 0.0
        return
      endif

      sig_eff = max(abs(sigsgsval),1.0e-4)
      sig_prev = pdata(np,prsigsgs)
      if( sig_prev.le.0.0 )then
        sig_prev = sig_eff
      else
        sig_prev = max(abs(sig_prev),1.0e-4)
      endif

      l_eff = max(lsgsval,1.0e-6)
      fs_eff = max(0.0,min(1.0,fsval))
      eps_eff = epssgsval
      if( eps_eff.le.0.0 )then
        eps_eff = (0.93/l_eff)*(1.5*sig_eff)**1.5
      endif
      if( eps_eff.le.0.0 )then
        pdata(np,prusgs) = 0.0
        pdata(np,prvsgs) = 0.0
        pdata(np,prwsgs) = 0.0
        pdata(np,prsigsgs) = sig_eff
        return
      endif

      ! Deterministic per-particle seed, offset from the position SGS sequence.
      seed = mod(104729_i8 + seed_base,im)
      seed = mod(seed + abs(int(nstep,i8))*1013_i8,im)
      seed = mod(seed + abs(int(1000.0d0*mtime+0.5d0,i8))*37_i8,im)
      if( seed.le.0_i8 ) seed = 1_i8
      state = seed

      ! Box-Muller transform: two uniform draws give x/y standard normals.
      u1 = max(sfs_uniform(state),1.0d-12)
      u2 = sfs_uniform(state)
      fac = sqrt(-2.0d0*log(u1))
      theta = 2.0d0*dble(pi)*u2
      normx = real(fac*cos(theta))
      normy = real(fac*sin(theta))

      ! A second Box-Muller pair supplies the vertical standard normal.
      u1 = max(sfs_uniform(state),1.0d-12)
      u2 = sfs_uniform(state)
      fac = sqrt(-2.0d0*log(u1))
      theta = 2.0d0*dble(pi)*u2
      normz = real(fac*cos(theta))

      noise_amp = sqrt(max(fs_eff*c0*eps_eff*dt,0.0))
      dsig_frac = log(sig_eff/sig_prev)
      dlogsig_abs = abs(dsig_frac)
      dlogsig_valid = 1

      ! Advance all deterministic SFS velocity terms with the same Euler step.
      ! dlogsig_abs remains a diagnostic for the sigm_s time-change term.
      us_old = pdata(np,prusgs)
      a1 = -0.5*fs_eff*c0*eps_eff*us_old/sig_eff
      a2 = 0.5*fs_eff*us_old*dsig_frac/dt
      a3 = 0.5*fs_eff*dsgsdxval
      pdata(np,prusgs) = us_old + (a1+a2+a3)*dt + noise_amp*normx

      vs_old = pdata(np,prvsgs)
      a1 = -0.5*fs_eff*c0*eps_eff*vs_old/sig_eff
      a2 = 0.5*fs_eff*vs_old*dsig_frac/dt
      a3 = 0.5*fs_eff*dsgsdyval
      pdata(np,prvsgs) = vs_old + (a1+a2+a3)*dt + noise_amp*normy

      ws_old = pdata(np,prwsgs)
      a1 = -0.5*fs_eff*c0*eps_eff*ws_old/sig_eff
      a2 = 0.5*fs_eff*ws_old*dsig_frac/dt
      a3 = 0.5*fs_eff*dsgsdzval
      pdata(np,prwsgs) = ws_old + (a1+a2+a3)*dt + noise_amp*normz

      if( nx.gt.1 .and. axisymm.ne.1 )then
        x3d = x3d + pdata(np,prusgs)*dt
      else
        pdata(np,prusgs) = 0.0
      endif
      if( ny.gt.1 .and. axisymm.ne.1 )then
        y3d = y3d + pdata(np,prvsgs)*dt
      else
        pdata(np,prvsgs) = 0.0
      endif
      z3d = z3d + pdata(np,prwsgs)*dt

      pdata(np,prsigsgs) = sig_eff

      end subroutine sfs_velocity_update

      double precision function sfs_uniform(state)
      !$acc routine seq
      use constants, only : i8
      implicit none

      ! Local scalar RNG avoids shared Mersenne Twister state inside the per-particle OpenACC path.
      integer(i8), intent(inout) :: state
      integer(i8), parameter :: im = 2147483647_i8
      integer(i8), parameter :: ia = 48271_i8

      state = mod(ia*state,im)
      if( state.le.0_i8 ) state = state + im - 1_i8
      sfs_uniform = dble(state)/dble(im)

      end function sfs_uniform

      subroutine interpolate_to_parcel(np,iflag,jflag,kflag,x3d,y3d,z3d,sig3d,uval,vval,wval,tval,qval,rhoval,prsval,xh,xf,yh,yf,zh,zf,zs,znt,sigma,sigmaf,ua,va,wa,ta,qa,rho,prs,sigdot)
      !$acc routine seq
      use input, only : ib,ie,jb,je,kb,ke,numq,nparcelsLocal,nx,ny, &
                        axisymm,terrain_flag,ni,nj,nip1,nk,nkp1, &
                        zt,rzt,imoist,nqv,bbc,imove,umove,vmove
      use constants
      use parcel_module
      implicit none

      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(ib:ie) :: xh
      real, intent(in), dimension(jb:je) :: yh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: zh
      real, intent(in), dimension(ib:ie,jb:je) :: zs
      real, intent(in), dimension(kb:ke) :: sigma
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      real, intent(inout), dimension(ib:ie+1,jb:je,kb:ke) :: ua
      real, intent(inout), dimension(ib:ie,jb:je+1,kb:ke) :: va
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke+1) :: wa
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke,numq) :: qa
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: ta
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: rho,prs
      real, intent(in), dimension(ib:ie,jb:je) :: znt

      integer, intent(in) :: np
      integer, intent(in) :: iflag,jflag,kflag
      real, intent(inout) :: x3d,y3d,z3d,sig3d,uval,vval,wval,tval,qval,rhoval,prsval,sigdot
      real :: rx,ry,rz,w1,w2,w3,w4,w5,w6,w7,w8,wsum
      real :: rxu,ryv,rzw,rxs,rys,rzs
      real :: zsp,rznt,z0,var
      integer :: i,j,k


!----------------------------------------------------------------------
!  Data on u points

        i=iflag
        j=jflag
        k=kflag

        if( y3d.lt.yh(j) )then
          j=j-1
        endif
        if( .not. terrain_flag )then
          if( z3d.lt.zh(iflag,jflag,k) )then
            k=k-1
          endif
          rz = ( z3d-zh(iflag,jflag,k) )/( zh(iflag,jflag,k+1)-zh(iflag,jflag,k) )
        else
          if( sig3d.lt.sigma(k) )then
            k=k-1
          endif
          rz = ( sig3d-sigma(k) )/( sigma(k+1)-sigma(k) )
        endif

        rx = ( x3d-xf(i) )/( xf(i+1)-xf(i) )
        ry = ( y3d-yh(j) )/( yh(j+1)-yh(j) )

        ! saveit:
        rxu = rx
        rys = ry
        rzs = rz


        !w1 = calcW1(rx,ry,rz)
        !w2 = calcW2(rx,ry,rz)
        !w3 = calcW3(rx,ry,rz)
        !w4 = calcW4(rx,ry,rz)
        !w5 = calcW5(rx,ry,rz)
        !w6 = calcW6(rx,ry,rz)
        !w7 = calcW7(rx,ry,rz)
        !w8 = calcW8(rx,ry,rz)

        w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
        w2 = rx*(1.0-ry)*(1.0-rz)
        w3 = (1.0-rx)*ry*(1.0-rz)
        w4 = (1.0-rx)*(1.0-ry)*rz
        w5 = rx*(1.0-ry)*rz
        w6 = (1.0-rx)*ry*rz
        w7 = rx*ry*(1.0-rz)
        w8 = rx*ry*rz

        uval = tri_interp(nip1,nj,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,ua)
        ! uval = ua(i  ,j  ,k  )*w1 &
        !      + ua(i+1,j  ,k  )*w2 &
        !      + ua(i  ,j+1,k  )*w3 &
        !      + ua(i  ,j  ,k+1)*w4 &
        !      + ua(i+1,j  ,k+1)*w5 &
        !      + ua(i  ,j+1,k+1)*w6 &
        !      + ua(i+1,j+1,k  )*w7 &
        !      + ua(i+1,j+1,k+1)*w8

!----------------------------------------------------------------------
!  Data on v points

        !print *,'parcel: data on v-points'
        i=iflag
        j=jflag
        k=kflag

        if( x3d.lt.xh(i) )then
          i=i-1
        endif
        if( .not. terrain_flag )then
          if( z3d.lt.zh(iflag,jflag,k) )then
            k=k-1
          endif
        else
          if( sig3d.lt.sigma(k) )then
            k=k-1
          endif
        endif

        rx = ( x3d-xh(i) )/( xh(i+1)-xh(i) )
        ry = ( y3d-yf(j) )/( yf(j+1)-yf(j) )
        rz = rzs

        ! saveit:
        rxs = rx
        ryv = ry

        !w1 = calcW1(rx,ry,rz)
        !w2 = calcW2(rx,ry,rz)
        !w3 = calcW3(rx,ry,rz)
        !w4 = calcW4(rx,ry,rz)
        !w5 = calcW5(rx,ry,rz)
        !w6 = calcW6(rx,ry,rz)
        !w7 = calcW7(rx,ry,rz)
        !!w8 = calcW8(rx,ry,rz)
        w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
        w2 = rx*(1.0-ry)*(1.0-rz)
        w3 = (1.0-rx)*ry*(1.0-rz)
        w4 = (1.0-rx)*(1.0-ry)*rz
        w5 = rx*(1.0-ry)*rz
        w6 = (1.0-rx)*ry*rz
        w7 = rx*ry*(1.0-rz)
        w8 = rx*ry*rz
        vval = tri_interp(ni,nj+1,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,va)
        ! vval = va(i  ,j  ,k  )*w1 &
        !      + va(i+1,j  ,k  )*w2 &
        !      + va(i  ,j+1,k  )*w3 &
        !      + va(i  ,j  ,k+1)*w4 &
        !      + va(i+1,j  ,k+1)*w5 &
        !      + va(i  ,j+1,k+1)*w6 &
        !      + va(i+1,j+1,k  )*w7 &
        !      + va(i+1,j+1,k+1)*w8


!----------------------------------------------------------------------
!  Data on w points

        i=iflag
        j=jflag
        k=kflag

        if( x3d.lt.xh(i) )then
          i=i-1
        endif
        if( y3d.lt.yh(j) )then
          j=j-1
        endif

        rx = rxs
        ry = rys
        if( .not. terrain_flag )then
          rz = ( z3d-zf(iflag,jflag,k) )/( zf(iflag,jflag,k+1)-zf(iflag,jflag,k) )
        else
          rz = ( sig3d-sigmaf(k) )/( sigmaf(k+1)-sigmaf(k) )
        endif

        ! saveit:
        rzw = rz

        !w1 = calcW1(rx,ry,rz)
        !w2 = calcW2(rx,ry,rz)
        !w3 = calcW3(rx,ry,rz)
        !w4 = calcW4(rx,ry,rz)
        !w5 = calcW5(rx,ry,rz)
        !w6 = calcW6(rx,ry,rz)
        !w7 = calcW7(rx,ry,rz)
        !w8 = calcW8(rx,ry,rz)
        w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
        w2 = rx*(1.0-ry)*(1.0-rz)
        w3 = (1.0-rx)*ry*(1.0-rz)
        w4 = (1.0-rx)*(1.0-ry)*rz
        w5 = rx*(1.0-ry)*rz
        w6 = (1.0-rx)*ry*rz
        w7 = rx*ry*(1.0-rz)
        w8 = rx*ry*rz
        wval = tri_interp(ni,nj,nkp1,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,wa)
        ! wval = wa(i  ,j  ,k  )*w1 &
        !      + wa(i+1,j  ,k  )*w2 &
        !      + wa(i  ,j+1,k  )*w3 &
        !      + wa(i  ,j  ,k+1)*w4 &
        !      + wa(i+1,j  ,k+1)*w5 &
        !      + wa(i  ,j+1,k+1)*w6 &
        !      + wa(i+1,j+1,k  )*w7 &
        !      + wa(i+1,j+1,k+1)*w8

        if( terrain_flag )then
          sigdot = tri_interp(ni,nj,nkp1,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,wa)
          ! sigdot = wa(i  ,j  ,k  )*w1 &
          !    + wa(i+1,j  ,k  )*w2 &
          !    + wa(i  ,j+1,k  )*w3 &
          !    + wa(i  ,j  ,k+1)*w4 &
          !    + wa(i+1,j  ,k+1)*w5 &
          !    + wa(i  ,j+1,k+1)*w6 &
          !    + wa(i+1,j+1,k  )*w7 &
          !    + wa(i+1,j+1,k+1)*w8
          zsp = get2d(i,j,x3d,y3d,xh,xf,yh,yf, 0, 0, 0, 0,zs)
          z3d = zsp + sig3d*((zt-zsp)*rzt)
        endif


!----------------------------------------------------------------------
!  Data on scalar points

        i=iflag
        j=jflag
        k=kflag

        if( x3d.lt.xh(i) )then
          i=i-1
        endif
        if( y3d.lt.yh(j) )then
          j=j-1
        endif
        if( .not. terrain_flag )then
          if( z3d.lt.zh(iflag,jflag,k) )then
            k=k-1
          endif
        else
          if( z3d.lt.sigma(k) )then
            k=k-1
          endif
        endif


        rx = rxs
        ry = rys
        rz = rzs

        !w1 = calcW1(rx,ry,rz)
        !w2 = calcW2(rx,ry,rz)
        !w3 = calcW3(rx,ry,rz)
        !w4 = calcW4(rx,ry,rz)
        !w5 = calcW5(rx,ry,rz)
        !w6 = calcW6(rx,ry,rz)
        !w7 = calcW7(rx,ry,rz)
        !w8 = calcW8(rx,ry,rz)
        w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
        w2 = rx*(1.0-ry)*(1.0-rz)
        w3 = (1.0-rx)*ry*(1.0-rz)
        w4 = (1.0-rx)*(1.0-ry)*rz
        w5 = rx*(1.0-ry)*rz
        w6 = (1.0-rx)*ry*rz
        w7 = rx*ry*(1.0-rz)
        w8 = rx*ry*rz

      if(imoist.eq.1)then
        !!print *,'parcel: before qval'
        qval = tri_interp(ni,nj,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,qa(ib,jb,kb,nqv))
        ! qval = qa(i  ,j  ,k  ,nqv)*w1 &
        !      + qa(i+1,j  ,k  ,nqv)*w2 &
        !      + qa(i  ,j+1,k  ,nqv)*w3 &
        !      + qa(i  ,j  ,k+1,nqv)*w4 &
        !      + qa(i+1,j  ,k+1,nqv)*w5 &
        !      + qa(i  ,j+1,k+1,nqv)*w6 &
        !      + qa(i+1,j+1,k  ,nqv)*w7 &
        !      + qa(i+1,j+1,k+1,nqv)*w8
      endif
      !if(np==100) then 
      !  print *,'parcel: ngxy,ngz: ',ngxy,ngz
      !  print *,'parcel: before tval: ',i,j,k
      !endif
      tval   = tri_interp(ni,nj,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,ta)
      ! tval   = ta(i  ,j  ,k  )*w1 &
      !        + ta(i+1,j  ,k  )*w2 &
      !        + ta(i  ,j+1,k  )*w3 &
      !        + ta(i  ,j  ,k+1)*w4 &
      !        + ta(i+1,j  ,k+1)*w5 &
      !        + ta(i  ,j+1,k+1)*w6 &
      !        + ta(i+1,j+1,k  )*w7 &
      !        + ta(i+1,j+1,k+1)*w8
      rhoval = tri_interp(ni,nj,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,rho)
      ! rhoval = rho(i  ,j  ,k  )*w1 &
      !        + rho(i+1,j  ,k  )*w2 &
      !        + rho(i  ,j+1,k  )*w3 &
      !        + rho(i  ,j  ,k+1)*w4 &
      !        + rho(i+1,j  ,k+1)*w5 &
      !        + rho(i  ,j+1,k+1)*w6 &
      !        + rho(i+1,j+1,k  )*w7 &
      !        + rho(i+1,j+1,k+1)*w8
      prsval = tri_interp(ni,nj,nk,i,j,k,w1,w2,w3,w4,w5,w6,w7,w8,prs)
      ! prsval = prs(i  ,j  ,k  )*w1 &
      !        + prs(i+1,j  ,k  )*w2 &
      !        + prs(i  ,j+1,k  )*w3 &
      !        + prs(i  ,j  ,k+1)*w4 &
      !        + prs(i+1,j  ,k+1)*w5 &
      !        + prs(i  ,j+1,k+1)*w6 &
      !        + prs(i+1,j+1,k  )*w7 &
      !        + prs(i+1,j+1,k+1)*w8


!----------------------------------------------------------------------
!  uv for parcels below lowest model level:

      IF( bbc.eq.3 )THEN
        ! semi-slip lower boundary condition:
        if( z3d.lt.zh(1,1,1) )then
          ! re-calculate velocities if parcel is below lowest model level:
          !------
          ! u at lowest model level:
          i=iflag
          j=jflag
          if( y3d.lt.yh(j) )then
            j=j-1
          endif
          uval = get2d(i,j,x3d,y3d,xh,xf,yh,yf, 1, 0, 1, 0,ua(ib,jb,1))
          !------
          ! v at lowest model level:
          i=iflag
          j=jflag
          if( x3d.lt.xh(i) )then
            i=i-1
          endif
          vval = get2d(i,j,x3d,y3d,xh,xf,yh,yf, 0, 1, 0, 1,va(ib,jb,1))
          !------
          ! z0:
          i=iflag
          j=jflag
          if( x3d.lt.xh(i) )then
            i=i-1
          endif
          if( y3d.lt.yh(j) )then
            j=j-1
          endif
          z0 = get2d(i,j,x3d,y3d,xh,xf,yh,yf, 0, 0, 0, 0,znt)
          !------
          ! get u,v from (neutral) log-layer equation:
          rznt = 1.0/z0
          var = alog((z3d+z0)*rznt)/alog((zh(1,1,1)+z0)*rznt)
          if( imove.eq.1 )then
            uval = (uval+umove)*var - umove
            vval = (vval+vmove)*var - vmove
          else
            uval = uval*var
            vval = vval*var
          endif
        endif
      ENDIF


      end subroutine interpolate_to_parcel

      subroutine project_feedback(iflag,jflag,kflag,x3d,y3d,z3d,sig3d, &
                                  rhop0,taup0,rp0,tval, &
                                  dpten,xh,xf,yh,yf,zh,zf,sigma,  &
                                  sigmaf,sigdot,dvpdt1,dvpdt2,dvpdt3,  &
                                  drpdt,dtpdt,dmpdt,rhoval,part_grav1, &
                                  part_grav2,part_grav3,pdata,np)
      !$acc routine seq
      use input, only : ib,ie,jb,je,kb,ke,numq,nparcelsLocal,nx,ny, &
                        axisymm,terrain_flag,ni,nj,nip1,nk,nkp1, &
                        zt,rzt,imoist,nqv,bbc,imove,umove,vmove, &
                        npvals,nparcelsLocal,prrp,prms,prmult, &
                        pract,prt,viscosity,nparcelsLocalActive
      use constants
      use parcel_module
      implicit none

      real, intent(in) :: dvpdt1,dvpdt2,dvpdt3,drpdt,dtpdt,dmpdt
      real, intent(in), dimension(nparcelsLocal,npvals) :: pdata
      real, intent(in) :: part_grav1,part_grav2,part_grav3

      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(ib:ie) :: xh
      real, intent(in), dimension(jb:je) :: yh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: zh
      real, intent(in), dimension(kb:ke) :: sigma
      real, intent(in), dimension(kb:ke+1) :: sigmaf
      double precision, intent(inout), dimension(ib:ie,jb:je,kb:ke,5) :: dpten

      integer, intent(in) :: np
      integer, intent(in) :: iflag,jflag,kflag
      real, intent(in) :: x3d,y3d,z3d,sig3d,rhop0,taup0,rp0,tval,rhoval
      real :: rx,ry,rz,w1,w2,w3,w4,w5,w6,w7,w8,wsum
      real :: rxu,ryv,rzw,rxs,rys,rzs
      real :: zsp,rznt,z0,var,lhv
      real :: partmass,dV,volp,sigdot,tmpval
      integer :: i,j,k,dum

!----------------------------------------------------------------------
!  Project to u points

      i=iflag
      j=jflag
      k=kflag

      if( y3d.lt.yh(j) )then
        j=j-1
      endif
      if( .not. terrain_flag )then
        if( z3d.lt.zh(iflag,jflag,k) )then
          k=k-1
        endif
        rz = ( z3d-zh(iflag,jflag,k) )/( zh(iflag,jflag,k+1)-zh(iflag,jflag,k) )
      else
        if( sig3d.lt.sigma(k) )then
          k=k-1
        endif
        rz = ( sig3d-sigma(k) )/( sigma(k+1)-sigma(k) )
      endif

      rx = ( x3d-xf(i) )/( xf(i+1)-xf(i) )
      ry = ( y3d-yh(j) )/( yh(j+1)-yh(j) )

      ! saveit:
      rxu = rx
      rys = ry
      rzs = rz


      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      if (.not. terrain_flag) then
         dV = (xf(i+1)-xf(i))*(yh(j+1)-yh(j))*(zh(iflag,jflag,k+1)-zh(iflag,jflag,k))
      else
         dV = (xf(i+1)-xf(i))*(yh(j+1)-yh(j))*(sigma(k+1)-sigma(k))
      end if
      
      volp = (4.0/3.0)*pi*pdata(np,prrp)**3
      partmass = pdata(np,prms) + VolP*rhow

      !$acc atomic update
      dpten(i,j,k,3)       = dpten(i,j,k,3)       - partmass/rhoval*(dvpdt1-part_grav1)*w1/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k,3)     = dpten(i+1,j,k,3)     - partmass/rhoval*(dvpdt1-part_grav1)*w2/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k,3)     = dpten(i,j+1,k,3)     - partmass/rhoval*(dvpdt1-part_grav1)*w3/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j,k+1,3)     = dpten(i,j,k+1,3)     - partmass/rhoval*(dvpdt1-part_grav1)*w4/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k+1,3)   = dpten(i+1,j,k+1,3)   - partmass/rhoval*(dvpdt1-part_grav1)*w5/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k+1,3)   = dpten(i,j+1,k+1,3)   - partmass/rhoval*(dvpdt1-part_grav1)*w6/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k,3)   = dpten(i+1,j+1,k,3)   - partmass/rhoval*(dvpdt1-part_grav1)*w7/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k+1,3) = dpten(i+1,j+1,k+1,3) - partmass/rhoval*(dvpdt1-part_grav1)*w8/dV*pdata(np,prmult)

      !What interpolation is doing, for reference
      ! uval = ua(i  ,j  ,k  )*w1 &
      !      + ua(i+1,j  ,k  )*w2 &
      !      + ua(i  ,j+1,k  )*w3 &
      !      + ua(i  ,j  ,k+1)*w4 &
      !      + ua(i+1,j  ,k+1)*w5 &
      !      + ua(i  ,j+1,k+1)*w6 &
      !      + ua(i+1,j+1,k  )*w7 &
      !      + ua(i+1,j+1,k+1)*w8

!----------------------------------------------------------------------
!  Project to v points

      !print *,'parcel: data on v-points'
      i=iflag
      j=jflag
      k=kflag

      if( x3d.lt.xh(i) )then
        i=i-1
      endif
      if( .not. terrain_flag )then
        if( z3d.lt.zh(iflag,jflag,k) )then
          k=k-1
        endif
      else
        if( sig3d.lt.sigma(k) )then
          k=k-1
        endif
      endif

      rx = ( x3d-xh(i) )/( xh(i+1)-xh(i) )
      ry = ( y3d-yf(j) )/( yf(j+1)-yf(j) )
      rz = rzs

      ! saveit:
      rxs = rx
      ryv = ry

      if (.not. terrain_flag) then
         dV = (xh(i+1)-xh(i))*(yf(j+1)-yf(j))*(zh(iflag,jflag,k+1)-zh(iflag,jflag,k))
      else
         dV = (xh(i+1)-xh(i))*(yf(j+1)-yf(j))*(sigma(k+1)-sigma(k))
      end if

      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      !$acc atomic update
      dpten(i,j,k,4)       = dpten(i,j,k,4)       - partmass/rhoval*(dvpdt2-part_grav2)*w1/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k,4)     = dpten(i+1,j,k,4)     - partmass/rhoval*(dvpdt2-part_grav2)*w2/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k,4)     = dpten(i,j+1,k,4)     - partmass/rhoval*(dvpdt2-part_grav2)*w3/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j,k+1,4)     = dpten(i,j,k+1,4)     - partmass/rhoval*(dvpdt2-part_grav2)*w4/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k+1,4)   = dpten(i+1,j,k+1,4)   - partmass/rhoval*(dvpdt2-part_grav2)*w5/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k+1,4)   = dpten(i,j+1,k+1,4)   - partmass/rhoval*(dvpdt2-part_grav2)*w6/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k,4)   = dpten(i+1,j+1,k,4)   - partmass/rhoval*(dvpdt2-part_grav2)*w7/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k+1,4) = dpten(i+1,j+1,k+1,4) - partmass/rhoval*(dvpdt2-part_grav2)*w8/dV*pdata(np,prmult)

      ! vval = va(i  ,j  ,k  )*w1 &
      !      + va(i+1,j  ,k  )*w2 &
      !      + va(i  ,j+1,k  )*w3 &
      !      + va(i  ,j  ,k+1)*w4 &
      !      + va(i+1,j  ,k+1)*w5 &
      !      + va(i  ,j+1,k+1)*w6 &
      !      + va(i+1,j+1,k  )*w7 &
      !      + va(i+1,j+1,k+1)*w8

!----------------------------------------------------------------------
!  Project to w points

      i=iflag
      j=jflag
      k=kflag

      if( x3d.lt.xh(i) )then
        i=i-1
      endif
      if( y3d.lt.yh(j) )then
        j=j-1
      endif

      rx = rxs
      ry = rys
      if( .not. terrain_flag )then
        rz = ( z3d-zf(iflag,jflag,k) )/( zf(iflag,jflag,k+1)-zf(iflag,jflag,k) )
      else
        rz = ( sig3d-sigmaf(k) )/( sigmaf(k+1)-sigmaf(k) )
      endif

      ! saveit:
      rzw = rz

      if (.not. terrain_flag) then
         dV = (xh(i+1)-xh(i))*(yh(j+1)-yh(j))*(zf(iflag,jflag,k+1)-zf(iflag,jflag,k))
      else
         dV = (xh(i+1)-xh(i))*(yh(j+1)-yh(j))*(sigmaf(k+1)-sigmaf(k))
      end if

      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      !$acc atomic update
      dpten(i,j,k,5)       = dpten(i,j,k,5)       - partmass/rhoval*(dvpdt3-part_grav3)*w1/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k,5)     = dpten(i+1,j,k,5)     - partmass/rhoval*(dvpdt3-part_grav3)*w2/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k,5)     = dpten(i,j+1,k,5)     - partmass/rhoval*(dvpdt3-part_grav3)*w3/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j,k+1,5)     = dpten(i,j,k+1,5)     - partmass/rhoval*(dvpdt3-part_grav3)*w4/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j,k+1,5)   = dpten(i+1,j,k+1,5)   - partmass/rhoval*(dvpdt3-part_grav3)*w5/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i,j+1,k+1,5)   = dpten(i,j+1,k+1,5)   - partmass/rhoval*(dvpdt3-part_grav3)*w6/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k,5)   = dpten(i+1,j+1,k,5)   - partmass/rhoval*(dvpdt3-part_grav3)*w7/dV*pdata(np,prmult)
      !$acc atomic update
      dpten(i+1,j+1,k+1,5) = dpten(i+1,j+1,k+1,5) - partmass/rhoval*(dvpdt3-part_grav3)*w8/dV*pdata(np,prmult)

      ! wval = wa(i  ,j  ,k  )*w1 &
      !      + wa(i+1,j  ,k  )*w2 &
      !      + wa(i  ,j+1,k  )*w3 &
      !      + wa(i  ,j  ,k+1)*w4 &
      !      + wa(i+1,j  ,k+1)*w5 &
      !      + wa(i  ,j+1,k+1)*w6 &
      !      + wa(i+1,j+1,k  )*w7 &
      !      + wa(i+1,j+1,k+1)*w8

!----------------------------------------------------------------------
!  Project to scalar points

      i=iflag
      j=jflag
      k=kflag

      if( x3d.lt.xh(i) )then
        i=i-1
      endif
      if( y3d.lt.yh(j) )then
        j=j-1
      endif
      if( .not. terrain_flag )then
        if( z3d.lt.zh(iflag,jflag,k) )then
          k=k-1
        endif
      else
        if( z3d.lt.sigma(k) )then
          k=k-1
        endif
      endif


      rx = rxs
      ry = rys
      rz = rzs

      if (.not. terrain_flag) then
         dV = (xh(i+1)-xh(i))*(yh(j+1)-yh(j))*(zh(iflag,jflag,k+1)-zh(iflag,jflag,k))
      else
         dV = (xh(i+1)-xh(i))*(yh(j+1)-yh(j))*(sigma(k+1)-sigma(k))
      end if

      w1 = (1.0-rx)*(1.0-ry)*(1.0-rz)
      w2 = rx*(1.0-ry)*(1.0-rz)
      w3 = (1.0-rx)*ry*(1.0-rz)
      w4 = (1.0-rx)*(1.0-ry)*rz
      w5 = rx*(1.0-ry)*rz
      w6 = (1.0-rx)*ry*rz
      w7 = rx*ry*(1.0-rz)
      w8 = rx*ry*rz

      if(imoist.eq.1)then
        !$acc atomic update
        dpten(i,j,k,2)       = dpten(i,j,k,2)       - dmpdt/rhoval/dV*w1*pdata(np,prmult)
        !$acc atomic update
        dpten(i+1,j,k,2)     = dpten(i+1,j,k,2)     - dmpdt/rhoval/dV*w2*pdata(np,prmult)
        !$acc atomic update
        dpten(i,j+1,k,2)     = dpten(i,j+1,k,2)     - dmpdt/rhoval/dV*w3*pdata(np,prmult)
        !$acc atomic update
        dpten(i,j,k+1,2)     = dpten(i,j,k+1,2)     - dmpdt/rhoval/dV*w4*pdata(np,prmult)
        !$acc atomic update
        dpten(i+1,j,k+1,2)   = dpten(i+1,j,k+1,2)   - dmpdt/rhoval/dV*w5*pdata(np,prmult)
        !$acc atomic update
        dpten(i,j+1,k+1,2)   = dpten(i,j+1,k+1,2)   - dmpdt/rhoval/dV*w6*pdata(np,prmult)
        !$acc atomic update
        dpten(i+1,j+1,k,2)   = dpten(i+1,j+1,k,2)   - dmpdt/rhoval/dV*w7*pdata(np,prmult)
        !$acc atomic update
        dpten(i+1,j+1,k+1,2) = dpten(i+1,j+1,k+1,2) - dmpdt/rhoval/dV*w8*pdata(np,prmult)

        ! qval = qa(i  ,j  ,k  ,nqv)*w1 &
        !      + qa(i+1,j  ,k  ,nqv)*w2 &
        !      + qa(i  ,j+1,k  ,nqv)*w3 &
        !      + qa(i  ,j  ,k+1,nqv)*w4 &
        !      + qa(i+1,j  ,k+1,nqv)*w5 &
        !      + qa(i  ,j+1,k+1,nqv)*w6 &
        !      + qa(i+1,j+1,k  ,nqv)*w7 &
        !      + qa(i+1,j+1,k+1,nqv)*w8
      endif

      lhv=lv1-lv2*pdata(np,prt)

      !$acc atomic update
      dpten(i,j,k,1)       = dpten(i,j,k,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w1/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i+1,j,k,1)     = dpten(i+1,j,k,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w2/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i,j+1,k,1)     = dpten(i,j+1,k,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w3/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i,j,k+1,1)     = dpten(i,j,k+1,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w4/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i+1,j,k+1,1)   = dpten(i+1,j,k+1,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w5/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i,j+1,k+1,1)   = dpten(i,j+1,k+1,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w6/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i+1,j+1,k,1)   = dpten(i+1,j+1,k,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w7/dV*pdata(np,prmult)

      !$acc atomic update
      dpten(i+1,j+1,k+1,1) = dpten(i+1,j+1,k+1,1) - (dtpdt - 3*lhv/cpl/rp0*drpdt)*6.0*(rhow/rhop0)*(cpl/cp)*taup0*pi*rp0*viscosity*w8/dV*pdata(np,prmult)

      ! tval   = ta(i  ,j  ,k  )*w1 &
      !        + ta(i+1,j  ,k  )*w2 &
      !        + ta(i  ,j+1,k  )*w3 &
      !        + ta(i  ,j  ,k+1)*w4 &
      !        + ta(i+1,j  ,k+1)*w5 &
      !        + ta(i  ,j+1,k+1)*w6 &
      !        + ta(i+1,j+1,k  )*w7 &
      !        + ta(i+1,j+1,k+1)*w8

      end subroutine project_feedback

      integer function population_index(pop) result(p)
      !$acc routine seq
      use constants, only : pop_a,pop_b,pop_mixed
      implicit none
      real, intent(in) :: pop
      p = 0
      if( pop.eq.pop_a ) p = 1
      if( pop.eq.pop_b ) p = 2
      if( pop.eq.pop_mixed ) p = 3
      end function population_index

      subroutine population_event(pop,event,value)
      !$acc routine seq
      use input, only : drop_pop_diag
      implicit none
      real, intent(in) :: pop
      integer, intent(in) :: event
      double precision, intent(in) :: value
      integer :: p
      if( drop_pop_diag.ne.1 ) return
      p = population_index(pop)
      if( p.eq.0 ) return
      !$acc atomic update
      pop_events(p,event) = pop_events(p,event)+value
      end subroutine population_event

      subroutine population_hist_event(pop,event,bin,value)
      !$acc routine seq
      use input, only : drop_pop_diag
      implicit none
      real, intent(in) :: pop
      integer, intent(in) :: event,bin
      double precision, intent(in) :: value
      integer :: p
      if( drop_pop_diag.ne.1 ) return
      p = population_index(pop)
      if( p.eq.0 ) return
      !$acc atomic update
      pop_hist_events(bin,p,event) = pop_hist_events(bin,p,event)+value
      end subroutine population_hist_event

      subroutine population_residence_event(pop,agebin,rbin,value)
      !$acc routine seq
      use input, only : drop_pop_diag
      implicit none
      real, intent(in) :: pop
      integer, intent(in) :: agebin,rbin
      double precision, intent(in) :: value
      integer :: p
      if( drop_pop_diag.ne.1 ) return
      p = population_index(pop)
      if( p.eq.0 ) return
      !$acc atomic update
      pop_restime(agebin,rbin,p) = pop_restime(agebin,rbin,p)+value
      end subroutine population_residence_event

      subroutine reset_population_events()
      use input, only : drop_pop_diag
      implicit none
      if( drop_pop_diag.ne.1 ) return
      pop_events = 0.0d0
      pop_hist_events = 0.0d0
      pop_restime = 0.0d0
      !$acc update device(pop_events,pop_hist_events,pop_restime)
      end subroutine reset_population_events

      subroutine reduce_population_events()
      use input, only : myid
#ifdef MPI
      use mpi
#endif
      implicit none
      integer :: ierr,p,b
      double precision :: area,dr,dlogr
      !$acc update host(pop_events,pop_hist_events,pop_restime)
#ifdef MPI
      call MPI_ALLREDUCE(MPI_IN_PLACE,pop_events,size(pop_events),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,ierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,pop_hist_events,size(pop_hist_events),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,ierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,pop_restime,size(pop_restime),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,ierr)
#endif
      if( myid.ne.0 ) return
      area = population_domain_area()
      pop_hist_output(:,:,9:12) = pop_hist_events
      pop_hist_output(:,:,13:16) = 0.0d0
      if( area.gt.0.0d0 .and. hist_injected_elapsed.gt.0.0d0 )then
        do p=1,3
        do b=1,nbins
          dlogr = dble(bins_radius_edge(b+1)-bins_radius_edge(b))
          dr = 10.0d0**dble(bins_radius(b))* &
               (10.0d0**(0.5d0*dlogr)-10.0d0**(-0.5d0*dlogr))*1.0d6
          if( dr.gt.0.0d0 .and. dlogr.gt.0.0d0 )then
            pop_hist_output(b,p,13:14) = pop_hist_events(b,p,2:3)/(area*hist_injected_elapsed*dr)
            pop_hist_output(b,p,15:16) = pop_hist_events(b,p,2:3)/(area*hist_injected_elapsed*dlogr)
          endif
        enddo
        enddo
      endif
      end subroutine reduce_population_events

      double precision function population_domain_area() result(area)
      use input, only : dx,dy,nx,ny,stretch_x,stretch_y,tot_x_len,tot_y_len
      implicit none
      double precision :: xlen,ylen
      xlen = dble(dx)*dble(nx)
      ylen = dble(dy)*dble(ny)
      if( stretch_x.ne.0 ) xlen = dble(tot_x_len)
      if( stretch_y.ne.0 ) ylen = dble(tot_y_len)
      area = xlen*ylen
      end function population_domain_area

      subroutine prepare_population_feedback()
      use input, only : ib,ie,jb,je,kb,ke
      implicit none
      integer :: i,j,k,c,p
      if( .not.allocated(pop_feedback) )then
        ! Module DECLARE CREATE allocates and attaches device storage here.
        allocate(pop_feedback(ib:ie,jb:je,kb:ke,5,3))
      endif
      !$acc parallel loop gang vector collapse(5) default(present)
      do p=1,3
      do c=1,5
      do k=kb,ke
      do j=jb,je
      do i=ib,ie
        pop_feedback(i,j,k,c,p) = 0.0d0
      enddo
      enddo
      enddo
      enddo
      enddo
      !$acc end parallel
      end subroutine prepare_population_feedback

      subroutine finish_population_feedback()
      use input, only : ib,jb,kb
      use comm_module
      use bc_module, only : bcs_tend_halo
      implicit none
      integer :: p
      if( .not.allocated(pop_feedback) ) return
      do p=1,3
#ifdef MPI
        call comm_1s_tend_halo(pop_feedback(ib,jb,kb,1,p))
        call comm_1s_tend_halo(pop_feedback(ib,jb,kb,2,p))
        call comm_1u_tend_halo(pop_feedback(ib,jb,kb,3,p))
        call comm_1v_tend_halo(pop_feedback(ib,jb,kb,4,p))
        call comm_1s_tend_halo(pop_feedback(ib,jb,kb,5,p))
#else
        call bcs_tend_halo(pop_feedback(ib,jb,kb,1,p))
        call bcs_tend_halo(pop_feedback(ib,jb,kb,2,p))
#endif
      enddo
      end subroutine finish_population_feedback

      subroutine population_feedback_mass(dt,rho,ruh,rvh,rmh)
      ! Mirrors mass_dpten before tendency halo exchange, including its
      ! metric weights and substep interval. Does not modify model tendencies.
      use input, only : ib,ie,jb,je,kb,ke,ni,nj,nk,dx,dy,dz
      implicit none
      real, intent(in) :: dt,rho(ib:ie,jb:je,kb:ke),ruh(ib:ie),rvh(jb:je),rmh(ib:ie,jb:je,kb:ke)
      integer :: i,j,k,p
      double precision :: value
      !$acc parallel loop gang vector collapse(4) default(present) private(value)
      do p=1,3
      do k=1,nk
      do j=1,nj
      do i=1,ni
        value = rho(i,j,k)*pop_feedback(i,j,k,2,p)*ruh(i)*rvh(j)*rmh(i,j,k)*dt*(dx*dy*dz)
        !$acc atomic update
        pop_events(p,18) = pop_events(p,18)+value
      enddo
      enddo
      enddo
      enddo
      !$acc end parallel
      end subroutine population_feedback_mass

#ifdef NETCDF
      subroutine define_population_extra_nc(ncid,timeid,zhid,binsid)
      use netcdf
      use writeout_nc_module, only : disp_err
      implicit none
      integer, intent(in) :: ncid,timeid,zhid,binsid
      integer :: p,m
      do p=1,3
        do m=1,17
          call define_population_variable(ncid,trim(pop_domain_names(m))//trim(pop_diag_suffix(p+1)), &
               pop_domain_units(m),pop_domain_desc(m),[timeid],p,'instantaneous')
        enddo
        do m=1,30
          call define_population_variable(ncid,trim(pop_profile_names(m))//trim(pop_diag_suffix(p+1)), &
               pop_profile_units(m),pop_profile_desc(m),[zhid,timeid],p,'instantaneous')
        enddo
        do m=1,18
          call define_population_variable(ncid,trim(pop_event_names(m))//trim(pop_diag_suffix(p+1)), &
               pop_event_units(m),pop_event_desc(m),[timeid],p,'since previous diagnostic record')
        enddo
        do m=1,16
          call define_population_variable(ncid,trim(pop_hist_names(m))//trim(pop_diag_suffix(p+1)), &
               pop_hist_units(m),pop_hist_desc(m),[binsid,timeid],p, &
               merge('instantaneous                   ','since previous diagnostic record',m.le.8))
        enddo
        call define_population_variable(ncid,'hist_restime'//trim(pop_diag_suffix(p+1)), &
             '#','Residence-time and radius histogram of fallout',[binsid,binsid,timeid],p, &
             'since previous diagnostic record')
      enddo
      end subroutine define_population_extra_nc

      subroutine define_population_variable(ncid,name,units,description,dims,p,temporal)
      use netcdf
      use writeout_nc_module, only : disp_err
      implicit none
      integer, intent(in) :: ncid,dims(:),p
      character(len=*), intent(in) :: name,units,description,temporal
      integer :: varid
      call disp_err(nf90_def_var(ncid,trim(name),nf90_double,dims,varid),.true.)
      call disp_err(nf90_put_att(ncid,varid,'_FillValue',pop_diag_missing),.true.)
      call disp_err(nf90_put_att(ncid,varid,'long_name',trim(description)),.true.)
      call disp_err(nf90_put_att(ncid,varid,'units',trim(units)),.true.)
      call disp_err(nf90_put_att(ncid,varid,'population',trim(pop_diag_suffix(p+1))),.true.)
      call disp_err(nf90_put_att(ncid,varid,'time_meaning',trim(temporal)),.true.)
      end subroutine define_population_variable

      subroutine write_population_extra_nc(ncid,time_index)
      use netcdf
      use writeout_nc_module, only : disp_err
      implicit none
      integer, intent(in) :: ncid,time_index
      integer :: p,m,varid
      do p=1,3
        do m=1,17
          call disp_err(nf90_inq_varid(ncid,trim(pop_domain_names(m))//trim(pop_diag_suffix(p+1)),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_snapshot_domain(p,m),[time_index]),.true.)
        enddo
        do m=1,30
          call disp_err(nf90_inq_varid(ncid,trim(pop_profile_names(m))//trim(pop_diag_suffix(p+1)),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_snapshot_profile(:,p,m),[1,time_index]),.true.)
        enddo
        do m=1,18
          call disp_err(nf90_inq_varid(ncid,trim(pop_event_names(m))//trim(pop_diag_suffix(p+1)),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_events(p,m),[time_index]),.true.)
        enddo
        do m=1,16
          call disp_err(nf90_inq_varid(ncid,trim(pop_hist_names(m))//trim(pop_diag_suffix(p+1)),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_hist_output(:,p,m),[1,time_index]),.true.)
        enddo
        call disp_err(nf90_inq_varid(ncid,'hist_restime'//trim(pop_diag_suffix(p+1)),varid),.true.)
        call disp_err(nf90_put_var(ncid,varid,pop_restime(:,:,p),[1,1,time_index]),.true.)
      enddo
      end subroutine write_population_extra_nc
#endif

      subroutine population_snapshot(pdata,zfaces,rho)
      ! Mirrors existing snapshot diagnostics. No height-radius arrays.
      use input
      use constants
      use cm1libs, only : eslf
#ifdef MPI
      use mpi
#endif
      implicit none
      real, intent(in) :: pdata(nparcelsLocal,npvals),zfaces(kb:ke+1)
      real, intent(in) :: rho(ib:ie,jb:je,kb:ke)
      double precision, allocatable :: moments(:,:,:)
      double precision :: domains(3,13),low(3,2),high(3,2),histograms(nbins,3,4)
      double precision :: dv(13),pv(24),weight,radius,mass,qstar_tmp
      double precision :: area,volume,domain_volume,dlogr,dr
      real :: lograd,logdry
      integer :: np,k,p,j,i,m,kflag,bin,drybin,mpierr
      allocate(moments(nk,3,30))
      domains=0.0d0
      moments=0.0d0
      histograms=0.0d0
      low=huge(1.0d0)
      high=-huge(1.0d0)
      !$acc parallel loop gang vector default(present) &
      !$acc copy(domains,moments,histograms,low,high) copyin(zfaces) &
      !$acc private(k,p,m,kflag,bin,drybin,dv,pv,weight,radius,mass,qstar_tmp,lograd,logdry)
      do np=1,nparcelsLocalActive
        p=population_index(pdata(np,prpop))
        if( p.eq.0 .or. pdata(np,pract).le.0.0 ) cycle
        if( pdata(np,prz).le.zfaces(kb) )then
          k=1
        elseif( pdata(np,prz).ge.zfaces(ke+1) )then
          k=nk
        else
          kflag=1
          k=undefined_index
          call find_vertical_location_index(k,pdata(np,prz),kb,ke+1,zfaces,kflag,.FALSE.)
          k=max(1,min(nk,k))
        endif
        weight=dble(pdata(np,prmult))
        radius=dble(pdata(np,prrp))
        mass=dble(rhow*4.0/3.0*pi*pdata(np,prrp)**3)
        dv(1)=1.0d0
        dv(2)=weight
        dv(3)=0.0d0
        dv(4)=0.0d0
        if( pdata(np,prrp).lt.crit_radius(pdata(np,prms),pdata(np,prkap),pdata(np,prt)) )then
          dv(3)=weight
        else
          dv(4)=weight
        endif
        dv(5)=mass*weight
        dv(6)=dble(pdata(np,prrp))*weight
        dv(7)=dble(pdata(np,prrp))**2*weight
        dv(8)=dble(pdata(np,prtp))*weight
        dv(9)=dble(pdata(np,prtp))**2*weight
        dv(10)=dble(pdata(np,prt))*weight
        dv(11)=dble(pdata(np,prqv))*weight
        dv(12)=dble(pdata(np,prprs))*weight
        dv(13)=dble(pdata(np,prrho))*weight
        pv(1)=weight
        pv(2)=1.0d0
        ! Existing profile mass includes dry solute as well as liquid.
        pv(3)=(mass+dble(pdata(np,prms)))*weight
        pv(4)=dble(pdata(np,prvpx))*weight
        pv(5)=dble(pdata(np,prvpy))*weight
        pv(6)=dble(pdata(np,prvpz))*weight
        pv(7)=dble(pdata(np,pru))*weight
        pv(8)=dble(pdata(np,prv))*weight
        pv(9)=dble(pdata(np,prw))*weight
        pv(10)=dble(pdata(np,prusgs))*weight
        pv(11)=dble(pdata(np,prvsgs))*weight
        pv(12)=dble(pdata(np,prwsgs))*weight
        pv(13)=dble(pdata(np,prsigsgs))*weight
        pv(14)=dble(pdata(np,prvpx))**2*weight
        pv(15)=dble(pdata(np,prvpy))**2*weight
        pv(16)=dble(pdata(np,prvpz))**2*weight
        pv(17)=dble(pdata(np,prt))*weight
        pv(18)=dble(pdata(np,prqv))*weight
        pv(19)=dble(pdata(np,prtp))*weight
        pv(20)=dble(pdata(np,prtp))**2*weight
        pv(21)=dble(pdata(np,prrp))*weight
        pv(22)=dble(pdata(np,prrp))**2*weight
        pv(23:24)=0.0d0
        if( pdata(np,prt).gt.200.0 )then
          call calc_qstar(qstar_tmp,pdata(np,prprs),pdata(np,prrho),pdata(np,prt), &
               pdata(np,prqv),pdata(np,prtp),pdata(np,prms),pdata(np,prkap),pdata(np,prrp))
          pv(23)=eslf(pdata(np,prprs),pdata(np,prt))* &
               (mw/(ru*pdata(np,prt)*pdata(np,prrho)))*weight
          pv(24)=qstar_tmp*weight
        endif
        !$acc loop seq
        do m=1,13
          !$acc atomic update
          domains(p,m)=domains(p,m)+dv(m)
        enddo
        !$acc loop seq
        do m=1,24
          !$acc atomic update
          moments(k,p,m)=moments(k,p,m)+pv(m)
        enddo
        !$acc atomic update
        low(p,1)=min(low(p,1),radius)
        !$acc atomic update
        high(p,1)=max(high(p,1),radius)
        !$acc atomic update
        low(p,2)=min(low(p,2),dble(pdata(np,prtp)))
        !$acc atomic update
        high(p,2)=max(high(p,2),dble(pdata(np,prtp)))
        ! Use the same single-precision binning arithmetic as existing histograms.
        lograd=log10(pdata(np,prrp))
        bin=max(1,min(nbins,floor((lograd-(rmin10-0.5*dhrad))/dhrad)+1))
        if( pdata(np,prms).gt.0.0 )then
          logdry=log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
        else
          logdry=rmin10-0.5*dhrad
        endif
        drybin=max(1,min(nbins,floor((logdry-(rmin10-0.5*dhrad))/dhrad)+1))
        !$acc atomic update
        histograms(bin,p,1)=histograms(bin,p,1)+weight
        !$acc atomic update
        histograms(drybin,p,2)=histograms(drybin,p,2)+weight
        if( pdata(np,prz).lt.10.0 )then
          !$acc atomic update
          histograms(bin,p,3)=histograms(bin,p,3)+weight
        endif
        !$acc atomic update
        histograms(bin,p,4)=histograms(bin,p,4)+1.0d0
      enddo
      !$acc end parallel

      ! Match the final substep's communicated grid tendencies, as the
      ! existing m?src/Tpsrc/qvsrc/rhovsrc profiles do.
      if( allocated(pop_feedback) )then
        !$acc parallel loop gang vector collapse(4) default(present) copy(moments)
        do p=1,3
        do k=1,nk
        do j=1,nj
        do i=1,ni
          !$acc atomic update
          moments(k,p,25)=moments(k,p,25)+pop_feedback(i,j,k,3,p)
          !$acc atomic update
          moments(k,p,26)=moments(k,p,26)+pop_feedback(i,j,k,4,p)
          !$acc atomic update
          moments(k,p,27)=moments(k,p,27)+pop_feedback(i,j,k,5,p)
          !$acc atomic update
          moments(k,p,28)=moments(k,p,28)+pop_feedback(i,j,k,1,p)
          !$acc atomic update
          moments(k,p,29)=moments(k,p,29)+pop_feedback(i,j,k,2,p)
          !$acc atomic update
          moments(k,p,30)=moments(k,p,30)+pop_feedback(i,j,k,2,p)*rho(i,j,k)
        enddo
        enddo
        enddo
        enddo
        !$acc end parallel
      endif
#ifdef MPI
      call MPI_ALLREDUCE(MPI_IN_PLACE,domains,size(domains),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,mpierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,moments,size(moments),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,mpierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,histograms,size(histograms),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,mpierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,low,size(low),MPI_DOUBLE_PRECISION,MPI_MIN,MPI_COMM_WORLD,mpierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,high,size(high),MPI_DOUBLE_PRECISION,MPI_MAX,MPI_COMM_WORLD,mpierr)
#endif
      if( myid.eq.0 )then
        if( .not.allocated(pop_snapshot_profile) ) allocate(pop_snapshot_profile(nk,3,30))
        pop_snapshot_domain=pop_diag_missing
        pop_snapshot_profile=pop_diag_missing
        pop_hist_output=0.0d0
        pop_hist_output(:,:,1:4)=histograms
        area=population_domain_area()
        domain_volume=area*dble(zfaces(ke+1)-zfaces(kb))
        do p=1,3
          pop_snapshot_domain(p,1:5)=domains(p,1:5)
          if( domains(p,2).gt.0.0d0 )then
            pop_snapshot_domain(p,6:13)=domains(p,6:13)/domains(p,2)
            pop_snapshot_domain(p,14)=low(p,1)
            pop_snapshot_domain(p,15)=high(p,1)
            pop_snapshot_domain(p,16)=low(p,2)
            pop_snapshot_domain(p,17)=high(p,2)
          endif
          do k=1,nk
            volume=area*dble(zfaces(k+1)-zfaces(k))
            pop_snapshot_profile(k,p,1:3)=moments(k,p,1:3)/volume
            if( moments(k,p,1).gt.0.0d0 )then
              pop_snapshot_profile(k,p,4:24)=moments(k,p,4:24)/moments(k,p,1)
              pop_snapshot_profile(k,p,22)=min(1.0d30,pop_snapshot_profile(k,p,22))
              pop_snapshot_profile(k,p,24)=min(1.0d30,pop_snapshot_profile(k,p,24))
            endif
            pop_snapshot_profile(k,p,25:30)=moments(k,p,25:30)/dble(nx*ny)
          enddo
          do bin=1,nbins
            dlogr=dble(bins_radius_edge(bin+1)-bins_radius_edge(bin))
            dr=(10.0d0**dble(bins_radius_edge(bin+1))-10.0d0**dble(bins_radius_edge(bin)))*1.0d6
            if( domain_volume.gt.0.0d0 .and. dr.gt.0.0d0 .and. dlogr.gt.0.0d0 )then
              pop_hist_output(bin,p,5)=histograms(bin,p,1)/(domain_volume*1.0d6*dr)
              pop_hist_output(bin,p,6)=histograms(bin,p,1)/(domain_volume*1.0d6*dlogr)
              pop_hist_output(bin,p,7)=histograms(bin,p,2)/(domain_volume*1.0d6*dr)
              pop_hist_output(bin,p,8)=histograms(bin,p,2)/(domain_volume*1.0d6*dlogr)
            endif
          enddo
        enddo
      endif
      deallocate(moments)
      end subroutine population_snapshot

      subroutine population_diagnostics(pdata,zfaces)
      ! Instantaneous dry-material and ancestry diagnostics.  Population
      ! slots are total/A/B/mixed.  Only small reductions leave the GPU.
      use input, only : nk,kb,ke,npvals,nparcelsLocal,nparcelsLocalActive, &
           prpop,prfracb,prncoll,prms,prmult,prz,pract, &
           dx,dy,nx,ny,stretch_x,stretch_y,tot_x_len,tot_y_len,myid
      use constants, only : pop_a,pop_b,pop_mixed,undefined_index
#ifdef MPI
      use mpi
#endif
      implicit none
      real, intent(in) :: pdata(nparcelsLocal,npvals),zfaces(kb:ke+1)
      ! Sums: physical count, dry mass, A mass, B mass, ancestry,
      ! physical count with ancestry.  Maxima are reduced separately.
      double precision, allocatable :: sums(:,:,:),maxima(:,:)
      double precision :: totals(4,6),allmax(4),xlen,ylen,volume
      double precision :: weight,drymass,fraction,ancestry,part_a,part_b
      integer :: np,k,p,kflag,bad_state,mpierr

      allocate(sums(nk,4,6),maxima(nk,4))
      sums = 0.0d0
      maxima = 0.0d0
      bad_state = 0
      !$acc parallel loop gang vector default(present) &
      !$acc copy(sums,maxima) copyin(zfaces) reduction(+:bad_state) &
      !$acc private(k,p,kflag,weight,drymass,fraction,ancestry,part_a,part_b)
      do np=1,nparcelsLocalActive
        if( pdata(np,pract).le.0.0 ) cycle
        p = 0
        if( pdata(np,prpop).eq.pop_a ) p = 2
        if( pdata(np,prpop).eq.pop_b ) p = 3
        if( pdata(np,prpop).eq.pop_mixed ) p = 4
        weight = dble(pdata(np,prmult))
        drymass = dble(pdata(np,prms))
        fraction = dble(pdata(np,prfracb))
        ancestry = dble(pdata(np,prncoll))
        if( p.eq.0 .or. .not.(weight.gt.0.0d0 .and. weight.le.huge(1.0)) .or. &
            .not.(drymass.ge.0.0d0 .and. drymass.le.huge(1.0)) .or. &
            .not.(fraction.ge.0.0d0 .and. fraction.le.1.0d0) .or. &
            .not.(ancestry.ge.0.0d0 .and. ancestry.le.huge(1.0)) )then
          bad_state = bad_state+1
          cycle
        endif
        if( pdata(np,prz).le.zfaces(kb) )then
          k = 1
        elseif( pdata(np,prz).ge.zfaces(ke+1) )then
          k = nk
        else
          kflag = 1
          k = undefined_index
          call find_vertical_location_index(k,pdata(np,prz),kb,ke+1,zfaces,kflag,.FALSE.)
          k = max(1,min(nk,k))
        endif
        drymass = weight*drymass
        part_b = drymass*fraction
        part_a = drymass*(1.0d0-fraction)
        !$acc atomic update
        sums(k,p,1) = sums(k,p,1)+weight
        !$acc atomic update
        sums(k,p,2) = sums(k,p,2)+drymass
        !$acc atomic update
        sums(k,p,3) = sums(k,p,3)+part_a
        !$acc atomic update
        sums(k,p,4) = sums(k,p,4)+part_b
        !$acc atomic update
        sums(k,p,5) = sums(k,p,5)+weight*ancestry
        if( ancestry.gt.0.0d0 )then
          !$acc atomic update
          sums(k,p,6) = sums(k,p,6)+weight
        endif
        !$acc atomic update
        maxima(k,p) = max(maxima(k,p),ancestry)
      enddo
      !$acc end parallel
#ifdef MPI
      call MPI_ALLREDUCE(MPI_IN_PLACE,bad_state,1,MPI_INTEGER,MPI_SUM,MPI_COMM_WORLD,mpierr)
#endif
      if( bad_state.gt.0 ) stop 'INVALID PARTICLE STATE IN POPULATION DIAGNOSTICS'
#ifdef MPI
      call MPI_ALLREDUCE(MPI_IN_PLACE,sums,size(sums),MPI_DOUBLE_PRECISION,MPI_SUM,MPI_COMM_WORLD,mpierr)
      call MPI_ALLREDUCE(MPI_IN_PLACE,maxima,size(maxima),MPI_DOUBLE_PRECISION,MPI_MAX,MPI_COMM_WORLD,mpierr)
#endif
      if( myid.eq.0 )then
        ! Form totals from raw sums, never by averaging population means.
        sums(:,1,:) = sums(:,2,:)+sums(:,3,:)+sums(:,4,:)
        maxima(:,1) = max(maxima(:,2),maxima(:,3),maxima(:,4))
        totals = sum(sums,dim=1)
        allmax = maxval(maxima,dim=1)
        if( allocated(pop_diag_profile) )then
          if( size(pop_diag_profile,1).ne.nk ) deallocate(pop_diag_profile)
        endif
        if( .not.allocated(pop_diag_profile) ) allocate(pop_diag_profile(nk,4,7))
        pop_diag_profile = pop_diag_missing
        pop_diag_domain = pop_diag_missing
        xlen = dble(dx)*dble(nx)
        ylen = dble(dy)*dble(ny)
        if( stretch_x.ne.0 ) xlen = dble(tot_x_len)
        if( stretch_y.ne.0 ) ylen = dble(tot_y_len)
        do p=1,4
          ! Domain masses are kg; profile masses are kg/m^3.
          pop_diag_domain(p,1:3) = totals(p,2:4)
          if( totals(p,1).gt.0.0d0 )then
            pop_diag_domain(p,4) = totals(p,5)/totals(p,1)
            pop_diag_domain(p,5) = allmax(p)
            pop_diag_domain(p,6) = totals(p,6)/totals(p,1)
          endif
          if( totals(p,2).gt.0.0d0 ) pop_diag_domain(p,7) = totals(p,4)/totals(p,2)
          do k=1,nk
            ! Same slab geometry as existing dropdiag concentration profiles.
            volume = xlen*ylen*dble(zfaces(k+1)-zfaces(k))
            if( volume.le.0.0d0 ) stop 'INVALID POPULATION DIAGNOSTIC SLAB VOLUME'
            pop_diag_profile(k,p,1:3) = sums(k,p,2:4)/volume
            if( sums(k,p,1).gt.0.0d0 )then
              pop_diag_profile(k,p,4) = sums(k,p,5)/sums(k,p,1)
              pop_diag_profile(k,p,5) = maxima(k,p)
              pop_diag_profile(k,p,6) = sums(k,p,6)/sums(k,p,1)
            endif
            if( sums(k,p,2).gt.0.0d0 ) &
              pop_diag_profile(k,p,7) = sums(k,p,4)/sums(k,p,2)
          enddo
        enddo
      endif
      deallocate(sums,maxima)
      end subroutine population_diagnostics

      subroutine droplet_diag(rtime,nrec,zh,zf,pdata,pdata_locind,dpten,wa,qa,th_in,th0,pi0,ppa,rho)

      use input
      use constants
      use cm1libs , only : eslf
#ifdef MPI
      use mpi
#endif
      implicit none

      integer, intent(inout) :: nrec
      real, intent(in) :: rtime
      double precision, intent(in), dimension(ib:ie,jb:je,kb:ke,5) :: dpten
      real, intent(in), dimension(nparcelsLocal,npvals) :: pdata
      integer, intent(inout), dimension(nparcelsLocal,3) :: pdata_locind    ! x/y/z location index of each parcel
      real, intent(in), dimension(ib:ie,jb:je,kb:ke) :: zh
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: zf
      real, intent(in), dimension(ib:ie,jb:je,kb:ke+1) :: wa
      real, intent(in), dimension(ib:ie,jb:je,kb:ke,numq) :: qa
      real, intent(inout), dimension(ib:ie,jb:je,kb:ke) :: pi0,th0,th_in,ppa,rho

      integer :: np,iz,i,j,k,ir
      integer :: kflag
      integer(i8) :: np_tmp_diag
      !real :: dumzh(kb:ke),dumzf(kb:ke+1),dzf,xl,yl
      real :: dumzh(1:nk),dumzf(kb:ke+1),dzf,xl,yl
      real :: Tpsrc_tmp,qvsrc_tmp,m1src_tmp,m2src_tmp,m3src_tmp,rhovsrc_tmp
      real :: kmoist_tmp,wk_tmp,qt,lhv,ta_tmp,winterp_tmp,mse_tmp

      real :: radavg,radsqr,radmin,radmax,Tpavg,Tpmin,Tpmax,Tpsqr, &
              Tfavg,qfavg,prsavg,rhoavg,tnummult,tnumdrop, &
              tnumaerosol,tnumpart,tmasspart

      real :: partnum(nk),multnum(nk),partmass(nk),numconc(nk),sd_numconc(nk),massconc(nk),vp1mean(nk),vp2mean(nk),vp3mean(nk),vp1msqr(nk),vp2msqr(nk),vp3msqr(nk),uf1mean(nk),uf2mean(nk),uf3mean(nk),Tpsrc(nk),qvsrc(nk),rhovsrc(nk),qf(nk),Tf(nk),radmean(nk),radmsqr(nk),Tpmean(nk),Tpmsqr(nk),qfsat(nk),m1src(nk),m2src(nk),m3src(nk),qstarmean(nk),kmoist(nk),mse(nk),wk(nk),wtmp(nk)
      real :: usgsmean(nk),vsgsmean(nk),wsgsmean(nk),sigm_smean(nk),fsmean(nk)
      double precision, dimension(nk) :: qstardp,radmsqrdp

      real :: partnumrz(nk,nbins),multnumrz(nk,nbins),vp3meanrz(nk,nbins)

      real :: tnumpart_r(nbins)
      double precision :: dN_dr(nbins),dN_dlogr(nbins), &
                          dN_dr_dry(nbins),dN_dlogr_dry(nbins)

      integer, parameter :: num0 = 41, num1 = 34   !Number of 0th and 1st order statistics in droplet_diag
      real :: rad10_tmp,dry_rad10_tmp
      double precision :: hist_injected_area,hist_injected_xlen,hist_injected_ylen, &
                          hist_injected_bin_width,hist_injected_log_bin_width
      double precision :: hist_domain_xlen,hist_domain_ylen,hist_domain_volume, &
                          hist_radius_bin_width_um,hist_radius_log_bin_width
      double precision :: qstar_tmp
      integer :: ibin,ibin_dry

#ifdef MPI
      double precision, dimension(num0) :: droplet_diag0     ! temporary array for MPI reduce operation for the 0th-order diagnostic except rtime
      double precision, dimension(nk,num1) :: droplet_diag1     ! temporary array for MPI reduce operation for the 0th-order diagnostic except rtime
#endif

      !Compute the various types of droplet statistics

      !!!!! update module variable first !!!!!

      !$acc update host (num_destroyed,mass_destroyed,mass_evap,mass_dpten,eng_destroyed,m1_destroyed,m2_destroyed, &
      !$acc              num_injected,mass_injected,eng_injected,m1_injected,m2_injected, &
      !$acc              mass_reentry,eng_reentry,m1_reentry,m2_reentry, &
      !$acc              num100,num1000)

      !$acc data create (dumzh,dumzf,partnum,multnum,partmass,numconc,massconc,Tpsrc,qvsrc,rhovsrc,qf, &
      !$acc              Tf,radmean,Tpmean,qfsat,vp1mean,vp2mean, &
      !$acc              vp3mean,vp1msqr,vp2msqr,vp3msqr,radmsqrdp, &
      !$acc              uf1mean,uf2mean,uf3mean, &
      !$acc              usgsmean,vsgsmean,wsgsmean,sigm_smean, &
      !$acc              Tpmsqr,m1src,m2src,m3src,qstardp,kmoist,mse,wk,wtmp, &
      !$acc              partnumrz,multnumrz,vp3meanrz,tnumpart_r) 

      !!!!!!! 0th order  !!!!!!!!

      np_tmp_diag = nparcelsLocalActive
      tnumpart = real(np_tmp_diag)
      tnumaerosol = 0.0
      tnumdrop = 0.0
      tnummult = 0.0
      tmasspart = 0.0
      radavg = 0.0
      radsqr = 0.0
      Tpavg = 0.0
      Tpsqr = 0.0
      Tfavg = 0.0
      qfavg = 0.0
      prsavg = 0.0
      rhoavg = 0.0
      radmin = 1000.0
      radmax = -1000.0
      Tpmin = 1000.0
      Tpmax = -1000.0

      !$acc parallel loop gang vector default(present) &
      !$acc          reduction(+:tnummult,tmasspart,tnumaerosol,tnumdrop,radavg,radsqr,Tpavg,Tpsqr,Tfavg,qfavg,prsavg,rhoavg) &
      !$acc          reduction(max:radmax,Tpmax) &
      !$acc          reduction(min:radmin,Tpmin)
      do np=1,nparcelsLocalActive
         ! Population totals and moments use the number of real droplets
         ! represented by each superdroplet.  Extrema remain unweighted.
         tnummult = tnummult + pdata(np,prmult)
         tmasspart = tmasspart + (rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
         if (pdata(np,prrp) .lt. crit_radius(pdata(np,prms),pdata(np,prkap),pdata(np,prt))) then
             tnumaerosol = tnumaerosol + pdata(np,prmult)
         else
             tnumdrop = tnumdrop + pdata(np,prmult)
         end if
         radavg = radavg + pdata(np,prrp)*pdata(np,prmult)
         radsqr = radsqr + pdata(np,prrp)**2*pdata(np,prmult)
         Tpavg = Tpavg + pdata(np,prtp)*pdata(np,prmult)
         Tpsqr = Tpsqr + pdata(np,prtp)**2*pdata(np,prmult)
         Tfavg = Tfavg + pdata(np,prt)*pdata(np,prmult)
         qfavg = qfavg + pdata(np,prqv)*pdata(np,prmult)
         prsavg = prsavg + pdata(np,prprs)*pdata(np,prmult)
         rhoavg = rhoavg + pdata(np,prrho)*pdata(np,prmult)

         radmin = min(radmin, pdata(np,prrp))
         radmax = max(radmax, pdata(np,prrp))
         Tpmin = min(Tpmin, pdata(np,prtp))
         Tpmax = max(Tpmax, pdata(np,prtp))
      end do
      !$acc end parallel
      !$acc wait

#ifdef MPI
      call mpi_allreduce(mpi_in_place,np_tmp_diag,1,mpi_integer8,mpi_sum,mpi_comm_world,ierr)
      ! Population-pair counts use the same interval and root as totals.
      call mpi_allreduce(mpi_in_place,coal_by_pair,18,mpi_double_precision, &
                         mpi_sum,mpi_comm_world,ierr)

      droplet_diag0(1) = dble(tnumpart)
      droplet_diag0(2) = tnummult
      droplet_diag0(3) = tnumaerosol
      droplet_diag0(4) = tnumdrop
      droplet_diag0(5) = radavg
      droplet_diag0(6) = Tpavg
      droplet_diag0(7) = Tfavg
      droplet_diag0(8) = qfavg
      droplet_diag0(9) = prsavg
      droplet_diag0(10) = rhoavg
      droplet_diag0(11) = num_destroyed
      droplet_diag0(12) = mass_destroyed
      droplet_diag0(13) = eng_destroyed
      droplet_diag0(14) = m1_destroyed
      droplet_diag0(15) = m2_destroyed
      droplet_diag0(16) = num_injected
      droplet_diag0(17) = mass_injected
      droplet_diag0(18) = eng_injected
      droplet_diag0(19) = m1_injected
      droplet_diag0(20) = m2_injected
      droplet_diag0(21) = num100
      droplet_diag0(22) = num1000
      droplet_diag0(23) = tmasspart
      droplet_diag0(24) = mass_evap
      droplet_diag0(25) = mass_dpten
      droplet_diag0(26) = mass_reentry
      droplet_diag0(27) = eng_reentry
      droplet_diag0(28) = m1_reentry
      droplet_diag0(29) = m2_reentry
      droplet_diag0(30) = coal_pair_attempts
      droplet_diag0(31) = coal_pair_successes
      droplet_diag0(32) = coal_collision_mult
      droplet_diag0(33) = coal_palpha_sum
      droplet_diag0(34) = radsqr
      droplet_diag0(35) = Tpsqr
      droplet_diag0(36) = radmin
      droplet_diag0(37) = Tpmin
      droplet_diag0(38) = radmax
      droplet_diag0(39) = Tpmax
      droplet_diag0(40) = coal_palpha_max
      droplet_diag0(41) = coal_gamtil_max

      ! The root rank will collect the diagnostic from different MPI ranks
      if ( myid == 0 ) then
         call mpi_reduce(MPI_IN_PLACE,droplet_diag0(1),num0-6,MPI_DOUBLE_PRECISION, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
      else
         call mpi_reduce(droplet_diag0(1),droplet_diag0(1),num0-6,MPI_DOUBLE_PRECISION, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
      end if
      if ( myid == 0 ) then
         call mpi_reduce(MPI_IN_PLACE,droplet_diag0(num0-5),2,MPI_DOUBLE_PRECISION, &
                         MPI_MIN,0,MPI_COMM_WORLD,ierr)
      else
         call mpi_reduce(droplet_diag0(num0-5),droplet_diag0(num0-5),2,MPI_DOUBLE_PRECISION, &
                         MPI_MIN,0,MPI_COMM_WORLD,ierr)
      end if
      if ( myid == 0 ) then
         call mpi_reduce(MPI_IN_PLACE,droplet_diag0(num0-3),4,MPI_DOUBLE_PRECISION, &
                         MPI_MAX,0,MPI_COMM_WORLD,ierr)
      else
         call mpi_reduce(droplet_diag0(num0-3),droplet_diag0(num0-3),4,MPI_DOUBLE_PRECISION, &
                         MPI_MAX,0,MPI_COMM_WORLD,ierr)
      end if
      if ( myid == 0 ) then 
         tnumpart = real(np_tmp_diag)
         tnummult = droplet_diag0(2)
         tnumaerosol = droplet_diag0(3)
         tnumdrop = droplet_diag0(4)
         radavg = droplet_diag0(5)
         Tpavg = droplet_diag0(6)
         Tfavg = droplet_diag0(7)
         qfavg = droplet_diag0(8)
         prsavg = droplet_diag0(9)
         rhoavg = droplet_diag0(10)
         num_destroyed = droplet_diag0(11)
         mass_destroyed = droplet_diag0(12)
         eng_destroyed = droplet_diag0(13)
         m1_destroyed = droplet_diag0(14)
         m2_destroyed = droplet_diag0(15)
         num_injected = droplet_diag0(16)
         mass_injected = droplet_diag0(17)
         eng_injected = droplet_diag0(18)
         m1_injected = droplet_diag0(19)
         m2_injected = droplet_diag0(20)
         num100 = droplet_diag0(21)
         num1000 = droplet_diag0(22)
         tmasspart = droplet_diag0(23)
         mass_evap = droplet_diag0(24)
         mass_dpten = droplet_diag0(25)
         mass_reentry = droplet_diag0(26)
         eng_reentry = droplet_diag0(27)
         m1_reentry = droplet_diag0(28)
         m2_reentry = droplet_diag0(29)
         coal_pair_attempts = droplet_diag0(30)
         coal_pair_successes = droplet_diag0(31)
         coal_collision_mult = droplet_diag0(32)
         coal_palpha_sum = droplet_diag0(33)
         radsqr = droplet_diag0(34)
         Tpsqr = droplet_diag0(35)
         radmin = droplet_diag0(36)
         Tpmin = droplet_diag0(37)
         radmax = droplet_diag0(38)
         Tpmax = droplet_diag0(39)
         coal_palpha_max = droplet_diag0(40)
         coal_gamtil_max = droplet_diag0(41)
#endif
         if (tnummult .gt. 0.0) then
            radavg = radavg/dble(tnummult)
            radsqr = radsqr/dble(tnummult)
            Tpavg = Tpavg/dble(tnummult)
            Tpsqr = Tpsqr/dble(tnummult)
            Tfavg = Tfavg/dble(tnummult)
            qfavg = qfavg/dble(tnummult)
            prsavg = prsavg/dble(tnummult)
            rhoavg = rhoavg/dble(tnummult)
         else 
            radavg = 0
            radsqr = 0
            Tpavg = 0
            Tpsqr = 0
            Tfavg = 0
            qfavg = 0
            prsavg = 0
            rhoavg = 0
         end if
#ifdef MPI
      end if
#endif

      coal_palpha_mean = 0.0d0
      if( coal_pair_attempts.gt.0.0d0 )then
         coal_palpha_mean = coal_palpha_sum/coal_pair_attempts
      endif

#ifdef MPI
      if( myid.eq.0 )then
#endif
      if( coal_pair_attempts.gt.0.0d0 )then
         write(*,*) 'DROPLET COALESCENCE DIAG: attempts=',coal_pair_attempts, &
                    ' successes=',coal_pair_successes, &
                    ' collision_mult=',coal_collision_mult
         write(*,*) 'DROPLET COALESCENCE DIAG: palpha_mean=',coal_palpha_mean, &
                    ' palpha_max=',coal_palpha_max, &
                    ' gamtil_max=',coal_gamtil_max
      endif
#ifdef MPI
      endif
#endif



      !!!!!!! 1st order  !!!!!!!!

      !$acc parallel loop gang vector default(present)
      do iz=1,nk
         dumzh(iz) = zh(1,1,iz)
      enddo
      !$acc end parallel

      !$acc parallel loop gang vector default(present)
      do iz=kb,ke+1
         dumzf(iz) = zf(1,1,iz)
      enddo
      !$acc end parallel

      !$acc parallel loop gang vector default(present)
      do k = 1, nk
         partnum(k) = 0.0
         multnum(k) = 0.0
         partmass(k) = 0.0
         numconc(k) = 0.0
         massconc(k) = 0.0
         vp1mean(k) = 0.0
         vp2mean(k) = 0.0
         vp3mean(k) = 0.0
         vp1msqr(k) = 0.0
         vp2msqr(k) = 0.0
         vp3msqr(k) = 0.0
         uf1mean(k) = 0.0
         uf2mean(k) = 0.0
         uf3mean(k) = 0.0
         usgsmean(k) = 0.0
         vsgsmean(k) = 0.0
         wsgsmean(k) = 0.0
         sigm_smean(k) = 0.0
         m1src(k) = 0.0
         m2src(k) = 0.0
         m3src(k) = 0.0
         Tpsrc(k) = 0.0
         qvsrc(k) = 0.0
         rhovsrc(k) = 0.0
         Tf(k) = 0.0
         qf(k) = 0.0
         Tpmean(k) = 0.0
         Tpmsqr(k) = 0.0
         radmean(k) = 0.0
         radmsqrdp(k) = 0.0
         qfsat(k) = 0.0
         qstardp(k) = 0.0d0
         kmoist(k) = 0.0
         mse(k) = 0.0
         wk(k) = 0.0
         wtmp(k) = 0.0
      end do
      !$acc end parallel

      !! Number concentration

      !$acc parallel loop gang vector default(present)
      do np=1,nparcelsLocalActive
         if (pdata(np,prz).le.dumzf(kb)) then
            k = 1
         elseif (pdata(np,prz).ge.dumzf(ke+1)) then
            k = nk
         else
            kflag = 1
            k = undefined_index
            call find_vertical_location_index (k,pdata(np,prz),kb,ke+1,dumzf(:),kflag,.FALSE.)
            k = max(1,min(nk,k))
         endif
         !$acc atomic update
         partnum(k) = partnum(k) + 1.0
         !$acc atomic update
         multnum(k) = multnum(k) + pdata(np,prmult)
         !$acc atomic update
         partmass(k) = partmass(k) + (pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
         ! These are physical-population moments, not superdroplet means.
         !$acc atomic update
         vp1mean(k) = vp1mean(k) + pdata(np,prvpx)*pdata(np,prmult)
         !$acc atomic update
         vp2mean(k) = vp2mean(k) + pdata(np,prvpy)*pdata(np,prmult)
         !$acc atomic update
         vp3mean(k) = vp3mean(k) + pdata(np,prvpz)*pdata(np,prmult)
         !$acc atomic update
         vp1msqr(k) = vp1msqr(k) + pdata(np,prvpx)**2*pdata(np,prmult)
         !$acc atomic update
         vp2msqr(k) = vp2msqr(k) + pdata(np,prvpy)**2*pdata(np,prmult)
         !$acc atomic update
         vp3msqr(k) = vp3msqr(k) + pdata(np,prvpz)**2*pdata(np,prmult)
         !$acc atomic update
         uf1mean(k) = uf1mean(k) + pdata(np,pru)*pdata(np,prmult)
         !$acc atomic update
         uf2mean(k) = uf2mean(k) + pdata(np,prv)*pdata(np,prmult)
         !$acc atomic update
         uf3mean(k) = uf3mean(k) + pdata(np,prw)*pdata(np,prmult)
         !$acc atomic update
         usgsmean(k) = usgsmean(k) + pdata(np,prusgs)*pdata(np,prmult)
         !$acc atomic update
         vsgsmean(k) = vsgsmean(k) + pdata(np,prvsgs)*pdata(np,prmult)
         !$acc atomic update
         wsgsmean(k) = wsgsmean(k) + pdata(np,prwsgs)*pdata(np,prmult)
         !$acc atomic update
         sigm_smean(k) = sigm_smean(k) + pdata(np,prsigsgs)*pdata(np,prmult)
         !$acc atomic update
         Tf(k) = Tf(k) + pdata(np,prt)*pdata(np,prmult)
         !$acc atomic update
         qf(k) = qf(k) + pdata(np,prqv)*pdata(np,prmult)
         !$acc atomic update
         Tpmean(k) = Tpmean(k) + pdata(np,prtp)*pdata(np,prmult)
         !$acc atomic update
         Tpmsqr(k) = Tpmsqr(k) + pdata(np,prtp)**2*pdata(np,prmult)
         !$acc atomic update
         radmean(k) = radmean(k) + pdata(np,prrp)*pdata(np,prmult)
         !$acc atomic update
         radmsqrdp(k) = radmsqrdp(k) + dble(pdata(np,prrp))**2* &
                        dble(pdata(np,prmult))

         if (pdata(np,prt) .gt. 200.0) then    ! Avoid this breaking if the temperature is unrealistic 
                                               ! (like at initialization; other times this is a problem, but let it break elsewhere)
            call calc_qstar(qstar_tmp,pdata(np,prprs),pdata(np,prrho), &
                            pdata(np,prt),pdata(np,prqv),pdata(np,prtp), &
                            pdata(np,prms),pdata(np,prkap),pdata(np,prrp))
            !$acc atomic update
            qstardp(k) = qstardp(k) + qstar_tmp*dble(pdata(np,prmult))
            !$acc atomic update
            qfsat(k) = qfsat(k) + eslf(pdata(np,prprs),pdata(np,prt))* &
                       (mw/(ru*pdata(np,prt)*pdata(np,prrho)))* &
                       pdata(np,prmult)
         else
            !$acc atomic write 
            qfsat(k) = 0.0
         end if
      end do
      !$acc end parallel

      !! Temperature source

      !$acc parallel default(present)
      !$acc loop gang
      do k=1,nk
         m1src_tmp = 0.0
         m2src_tmp = 0.0
         m3src_tmp = 0.0
         Tpsrc_tmp = 0.0
         qvsrc_tmp = 0.0
         rhovsrc_tmp = 0.0
         kmoist_tmp = 0.0
         mse_tmp = 0.0
         wk_tmp = 0.0
         winterp_tmp = 0.0
         !$acc loop vector collapse(2) reduction(+:Tpsrc_tmp,qvsrc_tmp,rhovsrc_tmp,m1src_tmp,m2src_tmp,m3src_tmp,kmoist_tmp,mse_tmp,wk_tmp,winterp_tmp)
         do j=1,nj
            do i=1,ni
               m1src_tmp = m1src_tmp + dpten(i,j,k,3)
               m2src_tmp = m2src_tmp + dpten(i,j,k,4)
               m3src_tmp = m3src_tmp + dpten(i,j,k,5)
               Tpsrc_tmp = Tpsrc_tmp + dpten(i,j,k,1)
               qvsrc_tmp = qvsrc_tmp + dpten(i,j,k,2)
               rhovsrc_tmp = rhovsrc_tmp + dpten(i,j,k,2)*rho(i,j,k)

               qt = qa(i,j,k,nqv)
               if( ptype.eq.7 .and. nqc.ge.1 ) qt = qt + qa(i,j,k,nqc)
               ta_tmp = (th0(i,j,k)+th_in(i,j,k))*(pi0(i,j,k)+ppa(i,j,k))
               lhv=lv1-lv2*ta_tmp
               kmoist_tmp = kmoist_tmp + ta_tmp*(cp + qt*cpl) + lhv*qa(i,j,k,nqv)
               mse_tmp = mse_tmp + ta_tmp*(cp + qt*cpl) + lhv*qa(i,j,k,nqv) + (1+qt)*g*dumzh(k)
               winterp_tmp = winterp_tmp + 0.5*(wa(i,j,k)+wa(i,j,k+1))
               wk_tmp = wk_tmp + (0.5*(wa(i,j,k)+wa(i,j,k+1)))*(ta_tmp*(cp + qt*cpl) + lhv*qa(i,j,k,nqv))
            end do
         end do
         m1src(k) = m1src_tmp/real(nx*ny)
         m2src(k) = m2src_tmp/real(nx*ny)
         m3src(k) = m3src_tmp/real(nx*ny)
         Tpsrc(k) = Tpsrc_tmp/real(nx*ny)
         qvsrc(k) = qvsrc_tmp/real(nx*ny)
         rhovsrc(k) = rhovsrc_tmp/real(nx*ny)
         kmoist(k) = kmoist_tmp/real(nx*ny)
         mse(k) = mse_tmp/real(nx*ny)
         wk(k) = wk_tmp/real(nx*ny)
         wtmp(k) = winterp_tmp/real(nx*ny)
      end do
      !$acc end parallel

      !Need these below for normalization
      if (stretch_x .eq. 0) then
         xl = dx*nx
      else
         xl = tot_x_len
      endif
      if (stretch_y .eq. 0) then
         yl = dy*ny
      else
         yl = tot_y_len
      endif

      !$acc update host (dumzf,dumzh,numconc,massconc,partnum,multnum,partmass,Tpsrc,qvsrc,rhovsrc,qf, &
      !$acc              Tf,radmean,Tpmean,qfsat,vp1mean,vp2mean, &
      !$acc              vp3mean,vp1msqr,vp2msqr,vp3msqr,radmsqrdp, &
      !$acc              uf1mean,uf2mean,uf3mean, &
      !$acc              usgsmean,vsgsmean,wsgsmean,sigm_smean, &
      !$acc              Tpmsqr,m1src,m2src,m3src,qstardp,kmoist,mse,wk,wtmp)

#ifdef MPI

      !Populate the reduction array:
      do iz=1,nk
         droplet_diag1(iz,1) = partnum(iz)
         droplet_diag1(iz,2) = vp1mean(iz)
         droplet_diag1(iz,3) = vp2mean(iz)
         droplet_diag1(iz,4) = vp3mean(iz)
         droplet_diag1(iz,5) = vp1msqr(iz)
         droplet_diag1(iz,6) = vp2msqr(iz)
         droplet_diag1(iz,7) = vp3msqr(iz)
         droplet_diag1(iz,8) = m1src(iz)
         droplet_diag1(iz,9) = m2src(iz)
         droplet_diag1(iz,10) = m3src(iz)
         droplet_diag1(iz,11) = Tpsrc(iz)
         droplet_diag1(iz,12) = qvsrc(iz)
         droplet_diag1(iz,13) = Tf(iz)
         droplet_diag1(iz,14) = qf(iz)
         droplet_diag1(iz,15) = Tpmean(iz)
         droplet_diag1(iz,16) = Tpmsqr(iz)
         droplet_diag1(iz,17) = radmean(iz)
         droplet_diag1(iz,18) = radmsqrdp(iz)
         droplet_diag1(iz,19) = qfsat(iz)
         droplet_diag1(iz,20) = qstardp(iz)
         droplet_diag1(iz,21) = partmass(iz)
         droplet_diag1(iz,22) = multnum(iz)
         droplet_diag1(iz,23) = uf1mean(iz)
         droplet_diag1(iz,24) = uf2mean(iz)
         droplet_diag1(iz,25) = uf3mean(iz)
         droplet_diag1(iz,26) = kmoist(iz)
         droplet_diag1(iz,27) = wk(iz)
         droplet_diag1(iz,28) = wtmp(iz)
         droplet_diag1(iz,29) = mse(iz)
         droplet_diag1(iz,30) = rhovsrc(iz)
         droplet_diag1(iz,31) = usgsmean(iz)
         droplet_diag1(iz,32) = vsgsmean(iz)
         droplet_diag1(iz,33) = wsgsmean(iz)
         droplet_diag1(iz,34) = sigm_smean(iz)
      end do

      ! The root rank will collect the diagnostic from different MPI ranks
      if ( myid == 0 ) then
         call mpi_reduce(MPI_IN_PLACE,droplet_diag1,nk*num1,MPI_DOUBLE_PRECISION, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
      else
         call mpi_reduce(droplet_diag1,droplet_diag1,nk*num1,MPI_DOUBLE_PRECISION, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
      end if


      if ( myid == 0 ) then 

         !Assign back to the arrays, now summed across MPI ranks
         do iz=1,nk
            partnum(iz) = droplet_diag1(iz,1)
            vp1mean(iz) = droplet_diag1(iz,2)
            vp2mean(iz) = droplet_diag1(iz,3)
            vp3mean(iz) = droplet_diag1(iz,4)
            vp1msqr(iz) = droplet_diag1(iz,5)
            vp2msqr(iz) = droplet_diag1(iz,6)
            vp3msqr(iz) = droplet_diag1(iz,7)
            m1src(iz) = droplet_diag1(iz,8)
            m2src(iz) = droplet_diag1(iz,9)
            m3src(iz) = droplet_diag1(iz,10)
            Tpsrc(iz) = droplet_diag1(iz,11)
            qvsrc(iz) = droplet_diag1(iz,12)
            Tf(iz) = droplet_diag1(iz,13)
            qf(iz) = droplet_diag1(iz,14)
            Tpmean(iz) = droplet_diag1(iz,15)
            Tpmsqr(iz) = droplet_diag1(iz,16)
            radmean(iz) = droplet_diag1(iz,17)
            radmsqrdp(iz) = droplet_diag1(iz,18)
            qfsat(iz) = droplet_diag1(iz,19)
            qstardp(iz) = droplet_diag1(iz,20)
            partmass(iz) = droplet_diag1(iz,21)
            multnum(iz) = droplet_diag1(iz,22)
            uf1mean(iz) = droplet_diag1(iz,23)
            uf2mean(iz) = droplet_diag1(iz,24)
            uf3mean(iz) = droplet_diag1(iz,25)
            kmoist(iz) = droplet_diag1(iz,26)
            wk(iz) = droplet_diag1(iz,27)
            wtmp(iz) = droplet_diag1(iz,28)
            mse(iz) = droplet_diag1(iz,29)
            rhovsrc(iz) = droplet_diag1(iz,30)
            usgsmean(iz) = droplet_diag1(iz,31)
            vsgsmean(iz) = droplet_diag1(iz,32)
            wsgsmean(iz) = droplet_diag1(iz,33)
            sigm_smean(iz) = droplet_diag1(iz,34)
         end do
 
#endif
         !These summed quantities need to be normalized
         !Either by the number of horizontal grid points or number of droplets (depends on quantity)
         do iz=1,nk
            dzf = dumzf(iz+1)-dumzf(iz)
            numconc(iz) = multnum(iz)/dzf/xl/yl
            sd_numconc(iz) = partnum(iz)/dzf/xl/yl
            massconc(iz) = partmass(iz)/dzf/xl/yl
            wk(iz) = wk(iz) - kmoist(iz)*wtmp(iz)  !So that it's fluctuations <w'k'>
            if (abs(multnum(iz)) .gt. 1.0e-10) then
               vp1mean(iz) = vp1mean(iz)/multnum(iz)
               vp2mean(iz) = vp2mean(iz)/multnum(iz)
               vp3mean(iz) = vp3mean(iz)/multnum(iz)
               vp1msqr(iz) = vp1msqr(iz)/multnum(iz)
               vp2msqr(iz) = vp2msqr(iz)/multnum(iz)
               vp3msqr(iz) = vp3msqr(iz)/multnum(iz)
               uf1mean(iz) = uf1mean(iz)/multnum(iz)
               uf2mean(iz) = uf2mean(iz)/multnum(iz)
               uf3mean(iz) = uf3mean(iz)/multnum(iz)
               usgsmean(iz) = usgsmean(iz)/multnum(iz)
               vsgsmean(iz) = vsgsmean(iz)/multnum(iz)
               wsgsmean(iz) = wsgsmean(iz)/multnum(iz)
               sigm_smean(iz) = sigm_smean(iz)/multnum(iz)
               Tf(iz) = Tf(iz)/multnum(iz)
               qf(iz) = qf(iz)/multnum(iz)
               Tpmean(iz) = Tpmean(iz)/multnum(iz)
               Tpmsqr(iz) = Tpmsqr(iz)/multnum(iz)
               radmean(iz) = radmean(iz)/multnum(iz)
               radmsqr(iz) = sngl( min( 1.0d30 , &
                    radmsqrdp(iz)/dble(multnum(iz)) ) )
               qfsat(iz) = qfsat(iz)/multnum(iz)
               ! GHB: i keep getting overflow errors here; so, just limit to a big number
               qstarmean(iz) = sngl( min( 1.0d30 , &
                    qstardp(iz)/dble(multnum(iz)) ) )
            else
               vp1mean(iz) = 0.0
               vp2mean(iz) = 0.0
               vp3mean(iz) = 0.0
               vp1msqr(iz) = 0.0
               vp2msqr(iz) = 0.0
               vp3msqr(iz) = 0.0
               uf1mean(iz) = 0.0
               uf2mean(iz) = 0.0
               uf3mean(iz) = 0.0
               usgsmean(iz) = 0.0
               vsgsmean(iz) = 0.0
               wsgsmean(iz) = 0.0
               sigm_smean(iz) = 0.0
               Tf(iz) = 0.0
               qf(iz) = 0.0
               Tpmean(iz) = 0.0
               Tpmsqr(iz) = 0.0
               radmean(iz) = 0.0
               radmsqr(iz) = 0.0
               qfsat(iz) = 0.0
               qstarmean(iz) = 0.0
            end if
         end do
#ifdef MPI
      end if
#endif

      !!!!!!! 2nd order  !!!!!!!!


      !$acc parallel loop gang vector collapse(2) default(present)
      do k = 1, nk
      do ir = 1,nbins
         partnumrz(k,ir) = 0.0
         multnumrz(k,ir) = 0.0
         vp3meanrz(k,ir) = 0.0
      end do
      end do
      !$acc end parallel

      !! Number concentration

      !$acc parallel loop gang vector default(present)
      do np=1,nparcelsLocalActive

         !First need its vertical location
         if (pdata(np,prz).le.dumzf(kb)) then
            k = 1
         elseif (pdata(np,prz).ge.dumzf(ke+1)) then
            k = nk
         else
            kflag = 1
            k = undefined_index
            call find_vertical_location_index (k,pdata(np,prz),kb,ke+1,dumzf(:),kflag,.FALSE.)
            k = max(1,min(nk,k))
         endif

         !Then need its radius location
         rad10_tmp = log10(pdata(np,prrp))
        
         !Figure out which bin it belongs to
         if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
            ibin = nbins
         elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
            ibin = 1
         else
            ibin = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
         end if

         !$acc atomic update
         partnumrz(k,ibin) = partnumrz(k,ibin) + 1.0

         !$acc atomic update
         multnumrz(k,ibin) = multnumrz(k,ibin) + pdata(np,prmult)

         !$acc atomic update
         vp3meanrz(k,ibin) = vp3meanrz(k,ibin) + &
                             pdata(np,prvpz)*pdata(np,prmult)

      end do


      !$acc update host (partnumrz,multnumrz,vp3meanrz)

#ifdef MPI
       !Sum up the histograms across MPI processes
       if (myid == 0) then
          call mpi_reduce(MPI_IN_PLACE,partnumrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,multnumrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,vp3meanrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
       else
          call mpi_reduce(partnumrz,partnumrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(multnumrz,multnumrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(vp3meanrz,vp3meanrz,nk*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
       end if

      if ( myid == 0 ) then 
#endif
         !These summed quantities need to be normalized
         !Either by the number of horizontal grid points or number of droplets (depends on quantity)
         do iz=1,nk
         do ir=1,nbins
            dzf = dumzf(iz+1)-dumzf(iz)
            if (abs(multnumrz(iz,ir)) .gt. 1.0e-10) then
               vp3meanrz(iz,ir) = vp3meanrz(iz,ir)/multnumrz(iz,ir)
            else
               vp3meanrz(iz,ir) = 0.0
            end if
            multnumrz(iz,ir) = multnumrz(iz,ir)/dzf/xl/yl
         end do
         end do
#ifdef MPI
      end if
#endif




      !!!!!!! HISTOGRAMS  !!!!!!!!

      ! One last type of droplet stat is the histogram

      hist_radius = 0.0
      hist_dry_radius = 0.0
      hist_radius10 = 0.0
      tnumpart_r = 0.0

      !$acc update device (hist_radius,hist_dry_radius,hist_radius10)

      !$acc parallel loop gang vector default(present)
      do np=1,nparcelsLocalActive

         rad10_tmp = log10(pdata(np,prrp))
        
         !Figure out which bin it belongs to
         if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
            ibin = nbins
         elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
            ibin = 1
         else
            ibin = (floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1)
         end if

         !Increment that bin by the multiplicity
         !(since that is how many droplets are said to have this size)
       
         !$acc atomic update
         hist_radius(ibin) = hist_radius(ibin) + pdata(np,prmult)

         if (pdata(np,prms) .gt. 0.0) then
            dry_rad10_tmp = log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
         else
            dry_rad10_tmp = rmin10 - 0.5*dhrad
         end if

         !Figure out which dry-radius bin it belongs to
         if (dry_rad10_tmp .gt. rmax10 + 0.5*dhrad) then
            ibin_dry = nbins
         elseif (dry_rad10_tmp .lt. rmin10 - 0.5*dhrad) then
            ibin_dry = 1
         else
            ibin_dry = (floor((dry_rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1)
         end if

         !$acc atomic update
         hist_dry_radius(ibin_dry) = hist_dry_radius(ibin_dry) + pdata(np,prmult)

         if (pdata(np,prz) .lt. 10.0) then
            !$acc atomic update
            hist_radius10(ibin) = hist_radius10(ibin) + pdata(np,prmult)
         end if

         !$acc atomic update
	 tnumpart_r(ibin) = tnumpart_r(ibin) + 1.0
     
      end do
      !$acc end parallel

      !$acc update host (hist_radius,hist_dry_radius,hist_radius10,hist_restime, &
      !$acc              hist_fallrad,hist_injected,hist_dry_injected, &
      !$acc              hist_solver_failure_dry_radius,tnumpart_r)

#ifdef MPI
       !Sum up the histograms across MPI processes
       if (myid == 0) then
          call mpi_reduce(MPI_IN_PLACE,hist_radius,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_dry_radius,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_radius10,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_restime,nbins*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_fallrad,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_injected,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_dry_injected,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,hist_solver_failure_dry_radius,nbins, &
                          MPI_DOUBLE_PRECISION,MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(MPI_IN_PLACE,tnumpart_r,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
       else
          call mpi_reduce(hist_radius,hist_radius,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_dry_radius,hist_dry_radius,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_radius10,hist_radius10,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_restime,hist_restime,nbins*nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_fallrad,hist_fallrad,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_injected,hist_injected,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_dry_injected,hist_dry_injected,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(hist_solver_failure_dry_radius, &
                          hist_solver_failure_dry_radius,nbins, &
                          MPI_DOUBLE_PRECISION,MPI_SUM,0,MPI_COMM_WORLD,ierr)
          call mpi_reduce(tnumpart_r,tnumpart_r,nbins,MPI_REAL, &
                         MPI_SUM,0,MPI_COMM_WORLD,ierr)
      end if
#endif

      dN_dr = 0.0d0
      dN_dlogr = 0.0d0
      dN_dr_dry = 0.0d0
      dN_dlogr_dry = 0.0d0
#ifdef MPI
      if (myid.eq.0) then
#endif
         if (stretch_x.eq.0) then
            hist_domain_xlen = dble(dx)*dble(nx)
         else
            hist_domain_xlen = dble(tot_x_len)
         end if
         if (stretch_y.eq.0) then
            hist_domain_ylen = dble(dy)*dble(ny)
         else
            hist_domain_ylen = dble(tot_y_len)
         end if
         hist_domain_volume = hist_domain_xlen*hist_domain_ylen* &
                              dble(dumzf(ke+1)-dumzf(kb))

         if (hist_domain_volume.gt.0.0d0) then
            do ir=1,nbins
               hist_radius_log_bin_width = &
                  dble(bins_radius_edge(ir+1)-bins_radius_edge(ir))
               hist_radius_bin_width_um = &
                  (10.0d0**dble(bins_radius_edge(ir+1)) - &
                   10.0d0**dble(bins_radius_edge(ir)))*1.0d6

               if (hist_radius_bin_width_um.gt.0.0d0) then
                  dN_dr(ir) = dble(hist_radius(ir))/ &
                     (hist_domain_volume*1.0d6*hist_radius_bin_width_um)
                  dN_dr_dry(ir) = dble(hist_dry_radius(ir))/ &
                     (hist_domain_volume*1.0d6*hist_radius_bin_width_um)
               end if
               if (hist_radius_log_bin_width.gt.0.0d0) then
                  dN_dlogr(ir) = dble(hist_radius(ir))/ &
                     (hist_domain_volume*1.0d6*hist_radius_log_bin_width)
                  dN_dlogr_dry(ir) = dble(hist_dry_radius(ir))/ &
                     (hist_domain_volume*1.0d6*hist_radius_log_bin_width)
               end if
            end do
         end if
#ifdef MPI
      end if
#endif

      ssgf_injected = 0.0
      dN_dlogr_injected = 0.0
      ssgf_dry_injected = 0.0
      dN_dlogr_dry_injected = 0.0
      if (stretch_x .eq. 0) then
         hist_injected_xlen = dble(dx)*dble(nx)
      else
         hist_injected_xlen = dble(tot_x_len)
      end if
      if (stretch_y .eq. 0) then
         hist_injected_ylen = dble(dy)*dble(ny)
      else
         hist_injected_ylen = dble(tot_y_len)
      end if
      hist_injected_area = hist_injected_xlen*hist_injected_ylen
      if (hist_injected_area .gt. 0.0d0 .and. hist_injected_elapsed .gt. 0.0d0) then
         do ir=1,nbins
            hist_injected_log_bin_width = dble(bins_radius_edge(ir+1)-bins_radius_edge(ir))
            if (hist_injected_log_bin_width .gt. 0.0d0) then
               dN_dlogr_injected(ir) = dble(hist_injected(ir))/ &
                  (hist_injected_area*hist_injected_elapsed*hist_injected_log_bin_width)
               dN_dlogr_dry_injected(ir) = dble(hist_dry_injected(ir))/ &
                  (hist_injected_area*hist_injected_elapsed*hist_injected_log_bin_width)
               hist_injected_bin_width = 10.0d0**dble(bins_radius(ir))* &
                  (10.0d0**(0.5d0*hist_injected_log_bin_width) - &
                   10.0d0**(-0.5d0*hist_injected_log_bin_width))*1.0d6
               if (hist_injected_bin_width .gt. 0.0d0) then
                  ssgf_injected(ir) = dN_dlogr_injected(ir)* &
                     hist_injected_log_bin_width/hist_injected_bin_width
                  ssgf_dry_injected(ir) = dN_dlogr_dry_injected(ir)* &
                     hist_injected_log_bin_width/hist_injected_bin_width
               end if
            end if
         end do
      end if

      ! Entire additional particle pass and communication are skipped when off.
      if( drop_pop_diag.eq.1 )then
        call population_diagnostics(pdata,dumzf)
        call population_snapshot(pdata,dumzf,rho)
        call reduce_population_events()
      endif

      fsmean = 0.0
      if (allocated(sfs_fs_profile)) then
         do iz=1,nk
            fsmean(iz) = 0.5*(sfs_fs_profile(iz)+sfs_fs_profile(iz+1))
         enddo
      endif

#ifdef NETCDF
      ! JS: this subroutine is not updated with the new MPI
      !     interface for the droplets yet
#ifdef MPI
      if ( myid == 0 ) then
#endif
      call writedropdiag_nc(nrec,nbins, &
           rtime,tnumpart,tnummult,tnumaerosol,tnumdrop,tmasspart,radavg,radsqr,radmin,radmax,Tpavg,Tpsqr,Tpmin,Tpmax,Tfavg,qfavg,prsavg,rhoavg, &
           dumzh,numconc,sd_numconc,massconc,vp1mean,vp2mean,vp3mean,uf1mean,uf2mean,uf3mean, &
           usgsmean,vsgsmean,wsgsmean,sigm_smean,fsmean, &
           vp1msqr,vp2msqr,vp3msqr,m1src,m2src,m3src,Tpsrc,qvsrc,rhovsrc,Tf,qf,Tpmean,Tpmsqr, &
           radmean,radmsqr,qfsat,qstarmean,kmoist,mse,wk,multnumrz,vp3meanrz,tnumpart_r, &
           dN_dr,dN_dlogr,dN_dr_dry,dN_dlogr_dry, &
           hist_solver_failure_dry_radius)
#ifdef MPI
      end if
#endif
#endif
      call reset_population_events()
      !Now that it's done, remember to zero out the cumulative stats:
      hist_restime = 0.0
      hist_fallrad = 0.0
      hist_injected = 0.0
      hist_dry_injected = 0.0
      hist_solver_failure_dry_radius = 0.0d0
      hist_injected_elapsed = 0.0d0
      num_destroyed = 0.0
      mass_destroyed = 0.0
      mass_evap = 0.0
      mass_dpten = 0.0
      mass_reentry = 0.0
      eng_reentry = 0.0
      m1_reentry = 0.0
      m2_reentry = 0.0
      eng_destroyed = 0.0
      m1_destroyed = 0.0
      m2_destroyed = 0.0
      num_injected = 0.0
      mass_injected = 0.0
      eng_injected = 0.0
      m1_injected = 0.0
      m2_injected = 0.0
      num100 = 0.0
      num1000 = 0.0
      coal_by_pair = 0.0d0
      coal_pair_attempts = 0.0d0
      coal_pair_successes = 0.0d0
      coal_collision_mult = 0.0d0
      coal_palpha_sum = 0.0d0
      coal_palpha_mean = 0.0d0
      coal_palpha_max = 0.0d0
      coal_gamtil_max = 0.0d0
      

      !$acc update device (hist_restime,hist_fallrad,hist_injected,hist_dry_injected, &
      !$acc                hist_solver_failure_dry_radius, &
      !$acc                num_destroyed, &
      !$acc                mass_destroyed,mass_evap,mass_dpten,num_injected,mass_injected, &
      !$acc                eng_destroyed,m1_destroyed,m2_destroyed,eng_injected, &
      !$acc                mass_reentry,eng_reentry,m1_reentry,m2_reentry, &
      !$acc                m1_injected,m2_injected, &
      !$acc                coal_pair_attempts,coal_pair_successes,coal_collision_mult, &
      !$acc                coal_palpha_sum,coal_palpha_mean,coal_palpha_max,coal_gamtil_max, &
      !$acc                num100,num1000)

      !$acc end data

      end subroutine droplet_diag

      subroutine write_drop_snapshot_nc(prec,mtime,pdata)
      ! One complete active-population snapshot per file.  MPI ranks send
      ! bounded column chunks; neither a global pdata copy nor a full-rank
      ! receive buffer is allocated.  Row order is rank/local-storage order,
      ! not identity: (creation_rank,particle_id) identifies a particle.
      ! Only fields maintained by the droplet path are selected for output.
      use input, only : nparcelsLocal,nparcelsLocalActive,npvals,myid,numprocs, &
          cm1version,prx,pry,prz,prvpx,prvpy,prvpz,prusgs,prvsgs,prwsgs, &
          prsigsgs,prrp,prrp0,prms,prkap,prtp,prmult,pract,prt,prqv, &
          prprs,prrho,prpidx,prprocidx,pru,prv,prw,prtime,prpop,prfracb, &
          prncoll,przs,prsig
      use constants, only : i8
#ifdef NETCDF
      use netcdf
      use writeout_nc_module, only : disp_err
#endif
#ifdef MPI
      use mpi
#endif
      implicit none
      integer, intent(in) :: prec
      double precision, intent(in) :: mtime
      real, intent(in) :: pdata(nparcelsLocal,npvals)
#ifdef NETCDF
      integer, parameter :: chunk_size = 65536, snapshot_tag = 28641
      integer :: ncid,particle_dim,time_var,real_type,rank,nranks,n,iv,j, &
                 first,nchunk,start_index,nerr,mpi_value_type
      integer :: varids(npvals)
      integer, allocatable :: idbuf(:)
      real, allocatable :: values(:)
      integer(i8), allocatable :: counts(:)
      integer(i8) :: total_count,offset,local_first
      logical :: identity_column
      character(len=80) :: filename
      character(len=40) :: names(npvals),units(npvals)
      character(len=160) :: descriptions(npvals)

      nranks = 1
#ifdef MPI
      nranks = numprocs
      call MPI_TYPE_MATCH_SIZE(MPI_TYPECLASS_REAL,storage_size(1.0)/8,mpi_value_type,nerr)
      if(nerr.ne.MPI_SUCCESS) call stopcm1
#endif
      allocate(counts(nranks))
      counts(1) = nparcelsLocalActive
#ifdef MPI
      call MPI_ALLGATHER(nparcelsLocalActive,1,MPI_INTEGER8,counts,1, &
                        MPI_INTEGER8,MPI_COMM_WORLD,nerr)
#endif
      total_count = sum(counts)
      ! The netCDF Fortran start/count interface here uses default integers.
      ! Reject unrepresentable dimensions instead of narrowing silently.
      if (total_count.gt.int(huge(start_index),i8) .or. &
          prec.lt.1 .or. prec.gt.999999) then
         if(myid.eq.0) print *, 'Invalid droplet snapshot count or sequence: ',total_count,prec
         call stopcm1
      endif
      ! Unselected columns remain unnamed and are neither defined nor sent.
      ! In particular, legacy parcel options may allocate columns that the
      ! droplet path never fills; those must not appear as physical data.
      names = ''
      call field(prx,'x','m','Particle x position in model coordinates')
      call field(pry,'y','m','Particle y position in model coordinates')
      call field(prz,'z','m','Particle height above sea level')
      call field(prvpx,'vpx','m s-1','Particle x velocity')
      call field(prvpy,'vpy','m s-1','Particle y velocity')
      call field(prvpz,'vpz','m s-1','Particle vertical velocity')
      call field(prusgs,'usgs','m s-1','Particle SGS x velocity')
      call field(prvsgs,'vsgs','m s-1','Particle SGS y velocity')
      call field(prwsgs,'wsgs','m s-1','Particle SGS vertical velocity')
      call field(prsigsgs,'sgs_variance','m2 s-2','Previous particle SGS velocity variance')
      call field(prrp,'radius','m','Current wet particle radius')
      call field(prrp0,'birth_radius','m','Particle wet radius at birth')
      call field(prms,'solute_mass','kg','Dry solute mass per physical particle')
      call field(prkap,'kappa','1','Particle hygroscopicity parameter')
      call field(prtp,'particle_temperature','K','Particle temperature')
      call field(prmult,'multiplicity','1','Number of physical particles represented')
      call field(pract,'active','1','Particle active flag')
      call field(prt,'air_temperature','K','Stored interpolated air temperature')
      call field(prqv,'air_qv','kg kg-1','Stored interpolated water vapor mixing ratio')
      call field(prprs,'air_pressure','Pa','Stored interpolated air pressure')
      call field(prrho,'air_density','kg m-3','Stored interpolated air density')
      call field(prpidx,'particle_id','1','Particle ID on its creation rank; pair with creation_rank')
      call field(prprocidx,'creation_rank','1','MPI rank that created the particle, not current owner')
      call field(pru,'air_u','m s-1','Stored interpolated air x velocity')
      call field(prv,'air_v','m s-1','Stored interpolated air y velocity')
      call field(prw,'air_w','m s-1','Stored interpolated air vertical velocity')
      call field(prtime,'age','s','Particle residence time since injection')
      call field(prpop,'population','1','Population label: 0 unset, 1 A, 2 B, 3 mixed')
      call field(prfracb,'fraction_b','1','Component B fraction of dry solute mass')
      call field(prncoll,'ancestral_collisions','1','Ancestral collisions per represented physical droplet')
      call field(przs,'surface_height','m','Terrain height at particle position')
      call field(prsig,'sigma','m','Particle terrain-following vertical coordinate')

      if(myid.eq.0) then
         write(filename,'("cm1out_dropdata_",i6.6,".nc")') prec
         print *, 'Writing ',trim(filename),' particles = ',total_count
         ! netCDF-4 permits large variables and an empty particle dimension.
         call disp_err(nf90_create(trim(filename),nf90_netcdf4,ncid),.true.)
         if(total_count.eq.0_i8) then
            call disp_err(nf90_def_dim(ncid,'particle',nf90_unlimited,particle_dim),.true.)
         else
            call disp_err(nf90_def_dim(ncid,'particle',int(total_count),particle_dim),.true.)
         endif
         call disp_err(nf90_def_var(ncid,'time',nf90_double,varid=time_var),.true.)
         call disp_err(nf90_put_att(ncid,time_var,'units','s'),.true.)
         call disp_err(nf90_put_att(ncid,time_var,'long_name','Simulation time since model start'),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'CM1_version',trim(cm1version)),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'snapshot_format_version',2),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'particle_count',int(total_count)),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'npvals',npvals),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'particle_field_count',count(names.ne.'')),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'particle_identity', &
              'Use the pair (creation_rank, particle_id); row order can change between snapshots'),.true.)
         call disp_err(nf90_put_att(ncid,nf90_global,'state_note', &
              'All active droplets; only fields maintained by the droplet path are included'),.true.)
         real_type = nf90_float
         if(precision(1.0).gt.6) real_type = nf90_double
         do iv=1,npvals
            if(names(iv).eq.'') cycle
            n = real_type
            if(iv.eq.prpidx.or.iv.eq.prprocidx) n = nf90_int
            call disp_err(nf90_def_var(ncid,trim(names(iv)),n,(/particle_dim/),varids(iv)),.true.)
            call disp_err(nf90_put_att(ncid,varids(iv),'units',trim(units(iv))),.true.)
            call disp_err(nf90_put_att(ncid,varids(iv),'long_name',trim(descriptions(iv))),.true.)
            call disp_err(nf90_put_att(ncid,varids(iv),'pdata_column',iv),.true.)
         enddo
         call disp_err(nf90_enddef(ncid),.true.)
         call disp_err(nf90_put_var(ncid,time_var,mtime),.true.)
      endif

      allocate(values(chunk_size),idbuf(chunk_size))
      !$acc update host(pdata)
      offset = 0_i8
      do rank=0,nranks-1
         local_first = 1_i8
         do while(local_first.le.counts(rank+1))
            nchunk = int(min(int(chunk_size,i8),counts(rank+1)-local_first+1_i8))
            first = int(local_first)
            start_index = int(offset+local_first)
            do iv=1,npvals
               if(names(iv).eq.'') cycle
               identity_column = iv.eq.prpidx.or.iv.eq.prprocidx
               if(myid.eq.rank) then
                  if(identity_column) then
                     do j=1,nchunk
                        idbuf(j) = transfer(pdata(first+j-1,iv),0)
                     enddo
                  else
                     values(1:nchunk) = pdata(first:first+nchunk-1,iv)
                  endif
               endif
#ifdef MPI
               if(rank.ne.0) then
                  if(myid.eq.rank) then
                     if(identity_column) then
                        call MPI_SEND(idbuf,nchunk,MPI_INTEGER,0,snapshot_tag,MPI_COMM_WORLD,nerr)
                     else
                        call MPI_SEND(values,nchunk,mpi_value_type,0,snapshot_tag,MPI_COMM_WORLD,nerr)
                     endif
                  elseif(myid.eq.0) then
                     if(identity_column) then
                        call MPI_RECV(idbuf,nchunk,MPI_INTEGER,rank,snapshot_tag, &
                                      MPI_COMM_WORLD,MPI_STATUS_IGNORE,nerr)
                     else
                        call MPI_RECV(values,nchunk,mpi_value_type,rank,snapshot_tag, &
                                      MPI_COMM_WORLD,MPI_STATUS_IGNORE,nerr)
                     endif
                  endif
               endif
#endif
               if(myid.eq.0) then
                  if(identity_column) then
                     call disp_err(nf90_put_var(ncid,varids(iv),idbuf(1:nchunk), &
                                   start=(/start_index/),count=(/nchunk/)),.true.)
                  else
                     call disp_err(nf90_put_var(ncid,varids(iv),values(1:nchunk), &
                                   start=(/start_index/),count=(/nchunk/)),.true.)
                  endif
               endif
            enddo
            local_first = local_first+int(nchunk,i8)
         enddo
         offset = offset+counts(rank+1)
      enddo
      if(myid.eq.0) call disp_err(nf90_close(ncid),.true.)
      deallocate(values,idbuf,counts)
#else
      if(myid.eq.0) print *, 'Droplet snapshots require a build with USE_NETCDF=true'
      call stopcm1
#endif

#ifdef NETCDF
      contains

      subroutine field(column,name,unit,description)
      integer, intent(in) :: column
      character(len=*), intent(in) :: name,unit,description
      if(column.lt.1.or.column.gt.npvals) return
      names(column) = name
      units(column) = unit
      descriptions(column) = description
      end subroutine field

#endif
      end subroutine write_drop_snapshot_nc


      subroutine init_drop_traj(mtime,restarted,restored_particles,pdata)
      use input, only : myid,numprocs,cm1version,drop_traj_stride,drop_traj_start,drop_traj_end, &
                        nparcelsLocal,nparcelsLocalActive,npvals,prpidx,prprocidx
      use constants, only : i8
#ifdef NETCDF
      use netcdf
      use writeout_nc_module, only : disp_err
#ifdef MPI
      use mpi
#endif
#endif
      implicit none

      double precision, intent(in) :: mtime
      logical, intent(in) :: restarted,restored_particles
      real, intent(in) :: pdata(nparcelsLocal,npvals)
#ifdef NETCDF
      integer :: obs_dim,trajectory_dim,i,real_type,first,nchunk,slot,version,complete_obs_count
      integer :: last_ids(numprocs),file_ids(numprocs),unrestored
      integer :: ids(2,traj_chunk)
      integer(i8) :: np,key
      integer :: pid,rank
      logical :: exists,append
#ifdef MPI
      integer :: ierr
#endif
#endif

      if( drop_traj_stride.lt.1 )then
         if( myid.eq.0 ) print *, 'ERROR: drop_traj_stride must be at least 1'
         call stopcm1
      endif
      if( drop_traj_end.ge.0.0 .and. drop_traj_end.lt.drop_traj_start )then
         if( myid.eq.0 ) print *, 'ERROR: drop_traj_end precedes drop_traj_start'
         call stopcm1
      endif
#ifdef NETCDF
      file_ids = -1
      if( myid.eq.0 )then
         inquire(file=traj_filename,exist=exists)
         append = restarted .and. exists
         if( append )then
            call disp_err(nf90_open(traj_filename,nf90_write,traj_ncid),.true.)
            call disp_err(nf90_get_att(traj_ncid,nf90_global,'trajectory_format_version',version),.true.)
            if( version.ne.1 )then
               print *, 'Unsupported trajectory format in ',traj_filename
               call stopcm1
            endif
            call disp_err(nf90_inq_dimid(traj_ncid,'obs',obs_dim),.true.)
            call disp_err(nf90_inq_dimid(traj_ncid,'trajectory',trajectory_dim),.true.)
            call disp_err(nf90_inquire_dimension(traj_ncid,obs_dim,len=traj_obs_count),.true.)
            call disp_err(nf90_inquire_dimension(traj_ncid,trajectory_dim,len=traj_count),.true.)
            call disp_err(nf90_inq_varid(traj_ncid,'complete_observation_count',traj_complete_var),.true.)
            call disp_err(nf90_get_var(traj_ncid,traj_complete_var,complete_obs_count),.true.)
            if( complete_obs_count.ne.traj_obs_count .or. traj_count.gt.traj_obs_count )then
               print *, 'Incomplete trajectory output in ',traj_filename,'. Move it aside before restarting.'
               call stopcm1
            endif
            call disp_err(nf90_inq_varid(traj_ncid,'time',traj_time_var),.true.)
            call disp_err(nf90_inq_varid(traj_ncid,'trajectory_index',traj_index_var),.true.)
            call disp_err(nf90_inq_varid(traj_ncid,'trajectory_id',traj_id_var),.true.)
            call disp_err(nf90_inq_varid(traj_ncid,'particle_id',traj_particle_var),.true.)
            call disp_err(nf90_inq_varid(traj_ncid,'creation_rank',traj_rank_var),.true.)
            do i=1,traj_num_fields
               call disp_err(nf90_inq_varid(traj_ncid,trim(traj_fields(i)),traj_field_vars(i)),.true.)
            enddo
            if( traj_obs_count.gt.0 )then
               call disp_err(nf90_get_var(traj_ncid,traj_time_var,traj_last_time,start=(/traj_obs_count/)),.true.)
               if( traj_last_time.gt.mtime )then
                  print *, traj_filename,' extends past the restart time. Move it aside before restarting.'
                  call stopcm1
               endif
            endif

            call reserve_trajectory_rows(traj_count)
            do first=1,traj_count,traj_chunk
               nchunk = min(traj_chunk,traj_count-first+1)
               call disp_err(nf90_get_var(traj_ncid,traj_particle_var,ids(1,1:nchunk),start=(/first/)),.true.)
               call disp_err(nf90_get_var(traj_ncid,traj_rank_var,ids(2,1:nchunk),start=(/first/)),.true.)
               do i=1,nchunk
                  pid = ids(1,i)
                  rank = ids(2,i)
                  key = trajectory_key(pid,rank)
                  slot = trajectory_slot(key,traj_keys,traj_rows)
                  if( traj_rows(slot).ne.0 )then
                     print *, 'Duplicate trajectory identity in ',traj_filename
                     call stopcm1
                  endif
                  traj_keys(slot) = key
                  traj_rows(slot) = first+i-1
                  if( rank.lt.numprocs ) file_ids(rank+1) = max(file_ids(rank+1),pid)
               enddo
            enddo
         else
            call disp_err(nf90_create(traj_filename,nf90_netcdf4,traj_ncid),.true.)
            call disp_err(nf90_def_dim(traj_ncid,'obs',nf90_unlimited,obs_dim),.true.)
            call disp_err(nf90_def_dim(traj_ncid,'trajectory',nf90_unlimited,trajectory_dim),.true.)
            call disp_err(nf90_def_var(traj_ncid,'complete_observation_count',nf90_int,varid=traj_complete_var),.true.)
            call disp_err(nf90_def_var(traj_ncid,'time',nf90_double,(/obs_dim/),traj_time_var),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_time_var,'units','s'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_time_var,'long_name','Simulation time since model start'),.true.)
            call disp_err(nf90_def_var(traj_ncid,'trajectory_index',nf90_int,(/obs_dim/),traj_index_var),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_index_var,'instance_dimension','trajectory'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_index_var,'long_name','Zero-based index into trajectory'),.true.)
            call disp_err(nf90_def_var(traj_ncid,'trajectory_id',nf90_int,(/trajectory_dim/),traj_id_var),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_id_var,'cf_role','trajectory_id'),.true.)
            call disp_err(nf90_def_var(traj_ncid,'particle_id',nf90_int,(/trajectory_dim/),traj_particle_var),.true.)
            call disp_err(nf90_def_var(traj_ncid,'creation_rank',nf90_int,(/trajectory_dim/),traj_rank_var),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_particle_var,'long_name','Particle ID on its creation rank'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_rank_var,'long_name','MPI rank that created the particle'),.true.)
            call disp_err(nf90_put_att(traj_ncid,nf90_global,'CM1_version',trim(cm1version)),.true.)
            call disp_err(nf90_put_att(traj_ncid,nf90_global,'trajectory_format_version',1),.true.)
            call disp_err(nf90_put_att(traj_ncid,nf90_global,'featureType','trajectory'),.true.)
            call disp_err(nf90_put_att(traj_ncid,nf90_global,'state_note', &
                 'Sampled active superdroplets before the main timestep particle update'),.true.)
            real_type = nf90_float
            if( precision(1.0).gt.6 ) real_type = nf90_double
            do i=1,traj_num_fields
               call disp_err(nf90_def_var(traj_ncid,trim(traj_fields(i)),real_type,(/obs_dim/),traj_field_vars(i)),.true.)
               call disp_err(nf90_put_att(traj_ncid,traj_field_vars(i),'units',trim(traj_units(i))),.true.)
               if( i.gt.3 ) &
                  call disp_err(nf90_put_att(traj_ncid,traj_field_vars(i),'coordinates','time x y z'),.true.)
            enddo
            call disp_err(nf90_put_att(traj_ncid,traj_field_vars(3),'positive','up'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_field_vars(7),'long_name','Wet particle radius'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_field_vars(9),'long_name','Dry solute mass per particle'),.true.)
            call disp_err(nf90_put_att(traj_ncid,traj_field_vars(10),'long_name','Physical particles represented'),.true.)
            call disp_err(nf90_enddef(traj_ncid),.true.)
            call disp_err(nf90_put_var(traj_ncid,traj_complete_var,0),.true.)
            call disp_err(nf90_sync(traj_ncid),.true.)
         endif
      endif

      if( restarted )then
         ! Avoid reusing an identity found in the file or held by any live
         ! particle, including particles now owned by another rank.
         last_ids = -1
         do np=1,nparcelsLocalActive
            rank = transfer(pdata(np,prprocidx),0)
            pid = transfer(pdata(np,prpidx),0)
            if( rank.ge.0 .and. rank.lt.numprocs ) last_ids(rank+1) = max(last_ids(rank+1),pid)
         enddo
         unrestored = merge(1,0,.not.restored_particles .and. nparcelsLocalActive.gt.0)
#ifdef MPI
         call MPI_ALLREDUCE(MPI_IN_PLACE,last_ids,numprocs,MPI_INTEGER,MPI_MAX,MPI_COMM_WORLD,ierr)
         call MPI_ALLREDUCE(MPI_IN_PLACE,unrestored,1,MPI_INTEGER,MPI_MAX,MPI_COMM_WORLD,ierr)
         call MPI_BCAST(file_ids,numprocs,MPI_INTEGER,0,MPI_COMM_WORLD,ierr)
         call MPI_BCAST(traj_last_time,1,MPI_DOUBLE_PRECISION,0,MPI_COMM_WORLD,ierr)
#endif
         if( unrestored.ne.0 .and. any(file_ids.ge.0) )then
            if( myid.eq.0 ) print *, 'Cannot append trajectories when active particles were initialized anew on restart.'
            call stopcm1
         endif
         pid = max(last_ids(myid+1),file_ids(myid+1))
         if( pid.eq.huge(pid) )then
            print *, 'Particle IDs exhausted on rank ',myid
            call stopcm1
         endif
         ngidx = max(ngidx,pid+1)
      endif
#else
      if( myid.eq.0 ) print *, 'Droplet trajectories require a build with USE_NETCDF=true and netCDF-4'
      call stopcm1
#endif
      end subroutine init_drop_traj

      subroutine write_drop_traj(mtime,pdata)
      use input, only : myid,numprocs,nparcelsLocal,npvals,nparcelsLocalActive,prpidx,prprocidx, &
                        prx,pry,prz,prvpx,prvpy,prvpz,prrp,prtp,prms,prmult,prt,prqv,prpop,prfracb,prncoll, &
                        drop_traj_stride,drop_traj_start,drop_traj_end
#ifdef NETCDF
      use constants, only : i8
      use netcdf, only : nf90_put_var,nf90_sync
      use writeout_nc_module, only : disp_err
#ifdef MPI
      use mpi
#endif
#endif
      implicit none

      double precision, intent(in) :: mtime
      real, intent(in) :: pdata(nparcelsLocal,npvals)
#ifdef NETCDF
      real, allocatable :: values(:,:)
      integer, allocatable :: ids(:,:)
      integer :: nselected,pcount,pidx,procidx,idx,alloc_status,first,nchunk
      integer(i8) :: np,offset
      integer :: counts(numprocs)
#ifdef MPI
      integer, parameter :: trajectory_tag = 28642
      integer :: rank,ierr,mpi_value_type
      real, allocatable :: recv_values(:,:)
      integer, allocatable :: recv_ids(:,:)
#endif

      if( real(mtime).lt.drop_traj_start .or. &
          (drop_traj_end.ge.0.0 .and. real(mtime).gt.drop_traj_end) ) return
      if( mtime.le.traj_last_time ) return

      nselected = 0
      !$acc data copy(nselected)
      !$acc parallel loop gang vector default(present) &
      !$acc reduction(+:nselected) private(pidx,procidx)
      do np=1,nparcelsLocalActive
         pidx = transfer(pdata(np,prpidx),0)
         procidx = transfer(pdata(np,prprocidx),0)
         if( trajectory_is_selected(pidx,procidx,drop_traj_stride) ) nselected = nselected+1
      enddo
      !$acc end parallel loop
      !$acc end data

      if( nselected.gt.0 )then
         allocate(ids(2,nselected),values(traj_num_fields,nselected),stat=alloc_status)
         if( alloc_status.ne.0 )then
            print *, 'ERROR: trajectory buffer allocation failed on rank ',myid,' for ',nselected,' particles'
            call stopcm1
         endif
         pcount = 0
         !$acc data create(ids,values) copy(pcount)
         !$acc parallel loop gang vector default(present) private(idx,pidx,procidx)
         do np=1,nparcelsLocalActive
            pidx = transfer(pdata(np,prpidx),0)
            procidx = transfer(pdata(np,prprocidx),0)
            if( trajectory_is_selected(pidx,procidx,drop_traj_stride) )then
               !$acc atomic capture
               pcount = pcount+1
               idx = pcount
               !$acc end atomic

               ids(1,idx) = pidx
               ids(2,idx) = procidx
               values( 1,idx) = pdata(np,prx)
               values( 2,idx) = pdata(np,pry)
               values( 3,idx) = pdata(np,prz)
               values( 4,idx) = pdata(np,prvpx)
               values( 5,idx) = pdata(np,prvpy)
               values( 6,idx) = pdata(np,prvpz)
               values( 7,idx) = pdata(np,prrp)
               values( 8,idx) = pdata(np,prtp)
               values( 9,idx) = pdata(np,prms)
               values(10,idx) = pdata(np,prmult)
               values(11,idx) = pdata(np,prt)
               values(12,idx) = pdata(np,prqv)
               values(13,idx) = pdata(np,prpop)
               values(14,idx) = pdata(np,prfracb)
               values(15,idx) = pdata(np,prncoll)
            endif
         enddo
         !$acc end parallel loop
         !$acc update host(ids,values)
         !$acc end data
         if( pcount.ne.nselected )then
            print *, 'ERROR: trajectory count mismatch on rank ',myid,': counted ',nselected,' but packed ',pcount
            call stopcm1
         endif
      endif

#ifdef MPI
      call MPI_GATHER(nselected,1,MPI_INTEGER,counts,1,MPI_INTEGER,0,MPI_COMM_WORLD,ierr)
      call MPI_TYPE_MATCH_SIZE(MPI_TYPECLASS_REAL,storage_size(1.0)/8,mpi_value_type,ierr)
      if( ierr.ne.MPI_SUCCESS ) call stopcm1
#else
      counts(1) = nselected
#endif
      if( myid.eq.0 )then
         if( sum(int(counts,i8)).gt.int(huge(traj_obs_count),i8)-traj_obs_count )then
            print *, 'Too many records for netCDF Fortran indices in ',traj_filename
            call stopcm1
         endif
         do offset=1_i8,int(nselected,i8),int(traj_chunk,i8)
            first = int(offset)
            nchunk = min(traj_chunk,nselected-first+1)
            call append_trajectory_batch(mtime,nchunk,ids(:,first:first+(nchunk-1)),values(:,first:first+(nchunk-1)))
         enddo
#ifdef MPI
         if( maxval(counts(2:)).gt.0 )then
            allocate(recv_ids(2,traj_chunk),recv_values(traj_num_fields,traj_chunk))
            do rank=1,numprocs-1
               do offset=1_i8,int(counts(rank+1),i8),int(traj_chunk,i8)
                  first = int(offset)
                  nchunk = min(traj_chunk,counts(rank+1)-first+1)
                  call MPI_RECV(recv_ids,2*nchunk,MPI_INTEGER,rank,trajectory_tag,MPI_COMM_WORLD,MPI_STATUS_IGNORE,ierr)
                  call MPI_RECV(recv_values,traj_num_fields*nchunk,mpi_value_type,rank,trajectory_tag, &
                                MPI_COMM_WORLD,MPI_STATUS_IGNORE,ierr)
                  call append_trajectory_batch(mtime,nchunk,recv_ids(:,1:nchunk),recv_values(:,1:nchunk))
               enddo
            enddo
         endif
#endif
         if( any(counts.gt.0) )then
            call disp_err(nf90_put_var(traj_ncid,traj_complete_var,traj_obs_count),.true.)
            call disp_err(nf90_sync(traj_ncid),.true.)
         endif
#ifdef MPI
      else
         do offset=1_i8,int(nselected,i8),int(traj_chunk,i8)
            first = int(offset)
            nchunk = min(traj_chunk,nselected-first+1)
            call MPI_SEND(ids(:,first:first+(nchunk-1)),2*nchunk,MPI_INTEGER,0,trajectory_tag,MPI_COMM_WORLD,ierr)
            call MPI_SEND(values(:,first:first+(nchunk-1)),traj_num_fields*nchunk,mpi_value_type,0,trajectory_tag, &
                          MPI_COMM_WORLD,ierr)
         enddo
#endif
      endif
      traj_last_time = mtime
#endif
      end subroutine write_drop_traj

      subroutine close_drop_traj()
#ifdef NETCDF
      use netcdf, only : nf90_close
      use writeout_nc_module, only : disp_err
#endif
      implicit none

#ifdef NETCDF
      if( traj_ncid.ge.0 )then
         call disp_err(nf90_close(traj_ncid),.true.)
         traj_ncid = -1
      endif
      if( allocated(traj_rows) ) deallocate(traj_rows,traj_keys)
#endif
      end subroutine close_drop_traj

#ifdef NETCDF
      subroutine append_trajectory_batch(mtime,n,ids,values)
      use constants, only : i8
      use netcdf, only : nf90_put_var
      use writeout_nc_module, only : disp_err
      implicit none

      double precision, intent(in) :: mtime
      integer, intent(in) :: n,ids(2,n)
      real, intent(in) :: values(traj_num_fields,n)
      integer :: i,slot,old_count,new_count,first
      integer :: indices(n),new_ids(2,n),new_rows(n)
      integer(i8) :: key

      old_count = traj_count
      call reserve_trajectory_rows(traj_count+n)
      do i=1,n
         key = trajectory_key(ids(1,i),ids(2,i))
         slot = trajectory_slot(key,traj_keys,traj_rows)
         if( traj_rows(slot).eq.0 )then
            traj_count = traj_count+1
            traj_keys(slot) = key
            traj_rows(slot) = traj_count
            new_ids(:,traj_count-old_count) = ids(:,i)
            new_rows(traj_count-old_count) = traj_count
         endif
         indices(i) = traj_rows(slot)-1
      enddo

      new_count = traj_count-old_count
      if( new_count.gt.0 )then
         first = old_count+1
         call disp_err(nf90_put_var(traj_ncid,traj_id_var,new_rows(1:new_count),start=(/first/)),.true.)
         call disp_err(nf90_put_var(traj_ncid,traj_particle_var,new_ids(1,1:new_count),start=(/first/)),.true.)
         call disp_err(nf90_put_var(traj_ncid,traj_rank_var,new_ids(2,1:new_count),start=(/first/)),.true.)
      endif

      first = traj_obs_count+1
      call disp_err(nf90_put_var(traj_ncid,traj_index_var,indices,start=(/first/)),.true.)
      do i=1,traj_num_fields
         call disp_err(nf90_put_var(traj_ncid,traj_field_vars(i),values(i,:),start=(/first/)),.true.)
      enddo
      call disp_err(nf90_put_var(traj_ncid,traj_time_var,spread(mtime,1,n),start=(/first/)),.true.)
      traj_obs_count = traj_obs_count+n
      end subroutine append_trajectory_batch

      subroutine reserve_trajectory_rows(required)
      use constants, only : i8
      implicit none

      integer, intent(in) :: required
      integer(i8), allocatable :: new_keys(:)
      integer, allocatable :: new_rows(:)
      integer :: capacity,i,slot,alloc_status

      capacity = 1024
      if( allocated(traj_rows) )then
         capacity = size(traj_rows)
         if( required.le.capacity/2 ) return
      endif
      do while( required.gt.capacity/2 )
         if( capacity.gt.huge(capacity)/2 )then
            print *, 'Too many distinct particle trajectories in ',traj_filename
            call stopcm1
         endif
         capacity = 2*capacity
      enddo
      allocate(new_keys(capacity),new_rows(capacity),stat=alloc_status)
      if( alloc_status.ne.0 )then
         print *, 'Cannot allocate trajectory lookup for ',required,' particles'
         call stopcm1
      endif
      new_rows = 0
      if( allocated(traj_rows) )then
         do i=1,size(traj_rows)
            if( traj_rows(i).eq.0 ) cycle
            slot = trajectory_slot(traj_keys(i),new_keys,new_rows)
            new_keys(slot) = traj_keys(i)
            new_rows(slot) = traj_rows(i)
         enddo
      endif
      call move_alloc(new_keys,traj_keys)
      call move_alloc(new_rows,traj_rows)
      end subroutine reserve_trajectory_rows

      function trajectory_key(pid,rank) result(key)
      use constants, only : i8
      implicit none

      integer, intent(in) :: pid,rank
      integer(i8) :: key

      if( pid.lt.0 .or. rank.lt.0 )then
         print *, 'Invalid trajectory identity: particle_id=',pid,' creation_rank=',rank
         call stopcm1
      endif
      key = ior(ishft(int(rank,i8),32),int(pid,i8))
      end function trajectory_key

      integer function trajectory_slot(key,keys,rows) result(slot)
      use constants, only : i8
      implicit none

      integer(i8), intent(in) :: key,keys(:)
      integer, intent(in) :: rows(:)
      integer(i8) :: hash

      hash = ieor(modulo(key,4294967296_i8)*1000003_i8,ishft(key,-32)*347011_i8)
      hash = ieor(hash,ishft(hash,-23))
      slot = int(modulo(hash,int(size(rows),i8)))+1
      do while( rows(slot).ne.0 )
         if( keys(slot).eq.key ) exit
         slot = 1+mod(slot,size(rows))
      enddo
      end function trajectory_slot
#endif

      logical function trajectory_is_selected(pidx,procidx,stride) result(selected)
      !$acc routine seq
      use constants, only : i8
      implicit none

      integer, intent(in) :: pidx,procidx,stride
      integer(i8), parameter :: hash_modulus = 2147483647_i8
      integer(i8) :: trajectory_hash

      selected = .false.
      if( stride.lt.1 ) return

      ! Both coefficients are odd so common power-of-two strides also mix
      ! the permanent particle index and its originating MPI rank.
      ! The hash input is positive, so MOD gives the same remainder as
      ! MODULO without NVFORTRAN's host-only 64-bit MODULO routine.
      trajectory_hash = mod((abs(int(pidx,i8))+1_i8)*1000003_i8 + &
                            (abs(int(procidx,i8))+1_i8)*91771_i8, &
                            hash_modulus)
      selected = mod(int(trajectory_hash),stride).eq.0

      end function trajectory_is_selected

      subroutine find_horizontal_location_index (loc_ind, loc, lb, ub, dsize, end_ind, ind)
      !$acc routine seq

      use constants, only : undefined_index

      implicit none

      integer,                      intent(inout) :: loc_ind    ! x/y location index of a parcel
      real,                         intent(in)    :: loc        ! current x/y location of a parcel
      integer,                      intent(in)    :: lb, ub     ! lower and upper bounds of dsize
      real, dimension(lb:ub),       intent(in)    :: dsize      ! range of x/y dimension
      integer,                      intent(in)    :: end_ind    ! end index of x/y dimension
      integer,                      intent(inout) :: ind        ! return the x/y location index closest to 
                                                                ! the current parcel location
      ! local variable
      integer :: i
      ! Sanity check:
      ! - If input x/y location is outside the x/y range, return directly
      if ( loc .lt. dsize(lb) .or. loc .gt. dsize(end_ind) ) return

      if ( loc_ind .ne. undefined_index ) then
         i = min (end_ind, loc_ind + location_offset)
         do while( ind .lt. 0 .and. i .gt. loc_ind - location_offset - 1 )
            i = i - 1
            if ( loc .ge. dsize(i) .and. loc .le. dsize(i+1) ) then
               ind = i
               loc_ind = ind
            end if
         end do
         ! Sanity check: 
         ! - If a parcel moves too far and outside search range, 
         !      this scheme would fail;
         ! - Switch back to the original linear search scheme 
         if ( ind .lt. 0 ) then
            i = end_ind
            do while( ind .lt. 0 .and. i .gt. 1 )
               i = i - 1
               if ( loc .ge. dsize(i) .and. loc .le. dsize(i+1) ) then
                  ind = i
                  loc_ind = ind
               end if
            end do
         end if
      else ! Always search from the end when:
           !    - it is the first time step
           !    - a parcel enters a new or different MPI process
         i = end_ind
         do while( ind .lt. 0 .and. i .gt. 1 )
            i = i - 1
            if ( loc .ge. dsize(i) .and. loc .le. dsize(i+1) ) then
               ind = i
               loc_ind = ind
            end if
         end do
      end if

      end subroutine find_horizontal_location_index

      subroutine find_vertical_location_index (loc_ind, loc, lb, ub, dsize, ind, is_ge)
      !$acc routine seq

      use constants, only : undefined_index 

      implicit none

      integer,                      intent(inout) :: loc_ind    ! z location index of a parcel
      real,                         intent(in)    :: loc        ! current z location of a parcel
      integer,                      intent(in)    :: lb, ub     ! lower and upper bounds of dsize
      real, dimension(lb:ub),       intent(in)    :: dsize      ! range of z dimension
      integer,                      intent(inout) :: ind        ! return the z location index closest
                                                                ! to the current parcel location
      logical,                      intent(in)    :: is_ge      ! TRUE if use "ge"; FALSE if use "gt"

      ! Local variable
      integer :: i
      ! Sanity check:
      ! - If input z location is outside the z range, return directly

      if ( loc .lt. dsize(lb) .or. loc .gt. dsize(ub) ) return

      if ( loc_ind .ne. undefined_index ) then 
         i = max (ind, loc_ind - location_offset - 1)
         ! Sanity check: 
         ! - If a parcel falls too low and outside search range,
         !      this scheme would fail;
         ! - Reset the lower bound in this case
         if ( loc .lt. dsize(i) ) then
            i = ind
         end if
         if ( is_ge ) then
            do while( loc .ge. dsize(i+1) )
               i = i + 1
            end do
         else
            do while( loc .gt. dsize(i+1) )
               i = i + 1
            end do
         end if
         ind = i
      else ! Always search from the end when:
           !    - it is the first time step
           !    - a parcel enters a new or different MPI process
         if ( is_ge ) then
            do while ( loc .ge. dsize(ind+1) )
               ind = ind + 1
            end do
         else
            do while ( loc .gt. dsize(ind+1) )
               ind = ind + 1
            end do
         end if
      end if
      loc_ind = ind 

      end subroutine find_vertical_location_index

      subroutine rad_solver2(guess,mflag,prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius,np)
      !$acc routine seq
      use input , only : pi_dp
      use constants , only : mw,ru,rho_solute
      use cm1libs , only : deslf
      implicit none

      double precision, intent(out) :: guess
      integer, intent(out) :: mflag
      real, intent(in) :: prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius
      integer, intent(in) :: np
      double precision :: dry_radius3, esa, rhval

      mflag = 0
      esa = deslf(dble(prsval),dble(tval))  !Saturation vapor pressure at droplet temperature

      rhval = (ru*tval*rhoval*qval)/(mw*esa)

      !Calculate the equilibrium radius based on "rhval"
      !Solve the cubic for the equilibrium radius

      if (rhval .lt. 0.999d0) then
         dry_radius3 = dble(m_s)/(rho_solute*((4.0d0/3.0d0)*pi_dp))
         guess = kohler_equil_radius_dry3(dry_radius3,dble(kappa_p),  &
                                          dble(tval),rhval)
      else 

        guess = radius
        mflag = 1
      end if

      end subroutine rad_solver2

      subroutine gauss_newton_2d(diffnorm,dt_nondim,taup_scale,rt_start, &
                                 rt_zeros,flag,prsval,rhoval,tval,qval, &
                                 Tp,m_s,kappa_p,radius,dry_ratio,np, &
                                 iterations_out)
        !$acc routine seq

        implicit none

        double precision, intent(in) :: diffnorm,dt_nondim,taup_scale,rt_start(2)
        double precision, intent(in) :: prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius,dry_ratio
        double precision, intent(out) :: rt_zeros(2)
        integer, intent(out) :: flag
        integer, intent(out) :: iterations_out
        integer, intent(in) :: np

        double precision :: error,fv1(2),fv2(2),v1(2),rel,det
        double precision :: relax, coeff
        double precision, dimension(1:2, 1:2) :: J,fancy,inv,finalJ
        integer :: iterations,neg,counts,iteration_max

        double precision :: correct(2)

        iterations = 0
        flag = 0
        error = 1.0d-8

        !Initialize the solution vector
        v1(1) = rt_start(1)
        v1(2) = rt_start(2)
        rt_zeros(1) = v1(1)
        rt_zeros(2) = v1(2)

        if (v1(1).le.0.0d0 .or. v1(2).le.0.0d0 .or. &
            v1(1).ne.v1(1) .or. v1(2).ne.v1(2) .or. &
            abs(v1(1)).gt.huge(v1(1)) .or. &
            abs(v1(2)).gt.huge(v1(2))) then
           flag = solver_fail_initial
        endif
         
        !Initialize the correction to zero
        correct(1) = 0.0d0
        correct(2) = 0.0d0

        !Default max iterations before Gauss-Newton deemed failure (and moves onto a new scheme)
        !Rare that it gets above ~5
        iteration_max = 50

        do while (iterations<iteration_max .and. flag.eq.0)

                iterations = iterations + 1

                !Compute the RHS of the droplet temp and radius equations
                call ie_vrt_nd(diffnorm,v1(1),v1(2),fv1,dt_nondim, &
                               taup_scale,prsval,rhoval,tval,qval, &
                               Tp,m_s,kappa_p,radius,dry_ratio,np,flag)
                !Approximate the Jacobian
                call jacob_approx_2d(diffnorm,v1(1),v1(2),dt_nondim,J, &
                                     taup_scale,prsval,rhoval,tval,qval, &
                                     Tp,m_s,kappa_p,radius,dry_ratio,np,flag)

              if( abs(J(1,1)).gt.1.0d76 ) flag = solver_fail_nonfinite
              if( abs(J(1,2)).gt.1.0d76 ) flag = solver_fail_nonfinite
              if( abs(J(2,1)).gt.1.0d76 ) flag = solver_fail_nonfinite
              if( abs(J(2,2)).gt.1.0d76 ) flag = solver_fail_nonfinite

              if( flag.eq.0 )then
                !Matrix to be inverted via G-N method
                fancy(1,1) = J(1,1)*J(1,1)+J(2,1)*J(2,1)
                fancy(1,2) = J(1,1)*J(1,2)+J(2,1)*J(2,2)
                fancy(2,1) = J(1,2)*J(1,1)+J(2,2)*J(2,1)
                fancy(2,2) = J(1,2)*J(1,2)+J(2,2)*J(2,2)

                !Determinant -- exit if it is too near zero, indicates failed convergence
                det = fancy(1,1)*fancy(2,2) - fancy(1,2)*fancy(2,1)
                ! GHB: try this
                if (  (abs(det) .lt. 1.0d-10) .or. (abs(det).gt.1.0d100) ) then
                   flag = solver_fail_matrix
                   EXIT
                end if
              else
                exit
              endif
                
                call inverse_finder_2d(fancy,det,inv)

                finalJ(1,1) = inv(1,1)*J(1,1)+inv(1,2)*J(1,2)
                finalJ(1,2) = inv(1,1)*J(2,1)+inv(1,2)*J(2,2)
                finalJ(2,1) = inv(2,1)*J(1,1)+inv(2,2)*J(1,2)
                finalJ(2,2) = inv(2,1)*J(2,1)+inv(2,2)*J(2,2)

                !How much to correct the solution vector
                correct(1) = finalJ(1,1)*fv1(1)+finalJ(1,2)*fv1(2)
                correct(2) = finalJ(2,1)*fv1(1)+finalJ(2,2)*fv1(2)

                !Update the solution vector
                rt_zeros(1) = v1(1) - correct(1)
                rt_zeros(2) = v1(2) - correct(2)

                relax = 1.0d0
                counts = 0
                !If either the temperature or radius goes negative, take a series of smaller adjustment steps
                do while ((rt_zeros(1).le.0.0d0) .OR. &
                          (rt_zeros(2).le.0.0d0) .OR. &
                          (rt_zeros(1).ne.rt_zeros(1)) .OR. &
                          (rt_zeros(2).ne.rt_zeros(2)))

                   counts = counts + 1
                   coeff = 0.5d0
                   relax = relax * coeff
                   rt_zeros(1) = v1(1)-(finalJ(1,1)*fv1(1)+finalJ(1,2)*fv1(2))*relax
                   rt_zeros(2) = v1(2)-(finalJ(2,1)*fv1(1)+finalJ(2,2)*fv1(2))*relax

                   if (counts>10) EXIT
                end do

                !Only nonpositive states are unsafe.  The radius residual
                !itself now enforces the particle-specific dry-radius bound.
                if (rt_zeros(1).le.0.0d0 .OR. rt_zeros(2).le.0.0d0) then
                   flag = solver_fail_trial
                   EXIT
                end if

                !Converged when the correction is small
                if (sqrt(correct(1)*correct(1)+correct(2)*correct(2))<error) then
                   EXIT
                end if

                v1(1) = rt_zeros(1)
                v1(2) = rt_zeros(2)

        end do
      !These indicate failure and send the particle to the LV solver.
      if (iterations == iteration_max .and. flag.eq.0) &
         flag = solver_fail_iterations
      if (flag.eq.0 .and. ((rt_zeros(1) .ne. rt_zeros(1)) .OR. &
          rt_zeros(1).le.0.0d0 .OR. (rt_zeros(2) .ne. rt_zeros(2)) .OR. &
          rt_zeros(2).le.0.0d0)) flag = solver_fail_trial
      iterations_out = iterations

      end subroutine gauss_newton_2d

      subroutine LV_solver(diffnorm,dt_nondim,taup_scale,rt_start, &
                           rt_zeros,flag,prsval,rhoval,tval,qval, &
                           Tp,m_s,kappa_p,radius,dry_ratio,np,iterations_out)
        !$acc routine seq
        implicit none

        double precision, intent(in) :: diffnorm,dt_nondim,taup_scale,rt_start(2)
        double precision, intent(in) :: prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius,dry_ratio
        double precision, intent(out) :: rt_zeros(2)
        integer, intent(out) :: flag
        integer, intent(out) :: iterations_out
        integer, intent(in) :: np

        double precision :: error,fv1(2),fv2(2),v1(2),rel,det
        double precision :: diff,lambda,lup,ldown
        double precision :: C(2),newC(2),gradC(2),correct(2)
        double precision, dimension(1:2, 1:2) :: J,I,g,invg
        integer :: iterations,neg,iterations_max


        !Performs the Levenberg-Marquardt algorithm -- a modification on Newton's method

        error = 1.0d-8

        
        !Preliminary
        I(1,1)=1.0d0
        I(2,1)=0.0d0
        I(1,2)=0.0d0
        I(2,2)=1.0d0
        iterations = 0
        iterations_max = 1000
        flag = 0
        v1(1) = rt_start(1)
        v1(2) = rt_start(2)
        rt_zeros(1) = v1(1)
        rt_zeros(2) = v1(2)
        fv2(1) = 1.0d0
        fv2(2) = 1.0d0

        if (v1(1).le.0.0d0 .or. v1(2).le.0.0d0 .or. &
            v1(1).ne.v1(1) .or. v1(2).ne.v1(2) .or. &
            abs(v1(1)).gt.huge(v1(1)) .or. &
            abs(v1(2)).gt.huge(v1(2))) then
          flag = solver_fail_initial
        endif

        !These are parameters to the solver, could be adjusted but these work
        lambda = 0.001d0
        lup = 2.0d0
        ldown = 2.0d0

        do while ((sqrt(fv2(1)*fv2(1)+fv2(2)*fv2(2)) > error) .AND. &
                  (iterations<iterations_max) .and. flag.eq.0)

        iterations = iterations + 1

        !Do not evaluate the residual at a singular or nonfinite trial state.
        if (v1(1).le.0.0d0 .or. v1(2).le.0.0d0 .or. &
            v1(1).ne.v1(1) .or. v1(2).ne.v1(2) .or. &
            abs(v1(1)).gt.huge(v1(1)) .or. &
            abs(v1(2)).gt.huge(v1(2))) then
          flag = solver_fail_trial
          exit
        endif

        !Approximate the Jacobian of the system
        call jacob_approx_2d(diffnorm,v1(1),v1(2),dt_nondim,J, &
                             taup_scale,prsval,rhoval,tval,qval, &
                             Tp,m_s,kappa_p,radius,dry_ratio,np,flag)
        !Compute the RHS of the temperature and radius equations
        call ie_vrt_nd(diffnorm,v1(1),v1(2),fv1,dt_nondim,taup_scale, &
                       prsval,rhoval,tval,qval,Tp,m_s,kappa_p, &
                       radius,dry_ratio,np,flag)

      if( abs(J(1,1)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(J(1,2)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(J(2,1)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(J(2,2)).gt.1.0d76 ) flag = solver_fail_nonfinite

      if( flag.eq.0 )then
        !Calculate the update matrix which must be inverted
        g(1,1) = J(1,1)*J(1,1)+J(2,1)*J(2,1)+lambda*I(1,1)
        g(1,2) = J(1,1)*J(1,2)+J(2,1)*J(2,2)+lambda*I(1,2)
        g(2,1) = J(1,2)*J(1,1)+J(2,2)*J(2,1)+lambda*I(2,1)
        g(2,2) = J(1,2)*J(1,2)+J(2,2)*J(2,2)+lambda*I(2,2)

        gradC(1) = J(1,1)*fv1(1)+J(2,1)*fv1(2)
        gradC(2) = J(1,2)*fv1(1)+J(2,2)*fv1(2)

        C(1) = 0.5d0*fv1(1)*fv1(1)
        C(2) = 0.5d0*fv1(2)*fv1(2)

        !Exit if the determinant is too close to zero -- failed convergence
        det = g(1,1)*g(2,2) - g(1,2)*g(2,1)
        ! GHB: try this
        if ( (abs(det) .lt. 1.0d-10) .or. (abs(det).gt.1.0d100) ) then
             flag = solver_fail_matrix
             EXIT
        end if
        call inverse_finder_2d(g,det,invg)
      else
        EXIT
      endif

        !Solve for correction vector
        correct(1) = invg(1,1)*gradC(1)+invg(1,2)*gradC(2)
        correct(2) = invg(2,1)*gradC(1)+invg(2,2)*gradC(2)

        rt_zeros(1) = v1(1) - correct(1)
        rt_zeros(2) = v1(2) - correct(2)

        !Reject a singular or nonfinite trial before evaluating the residual.
        if (rt_zeros(1).le.0.0d0 .or. rt_zeros(2).le.0.0d0 .or. &
            rt_zeros(1).ne.rt_zeros(1) .or. &
            rt_zeros(2).ne.rt_zeros(2) .or. &
            abs(rt_zeros(1)).gt.huge(rt_zeros(1)) .or. &
            abs(rt_zeros(2)).gt.huge(rt_zeros(2))) then
            flag = solver_fail_trial
            EXIT
        end if

        !Successful convergence if correction is small
        if (sqrt(correct(1)*correct(1)+correct(2)*correct(2)) < error) then
           EXIT
        end if

        !Use the RHS to update the lambda parameter
        call ie_vrt_nd(diffnorm,rt_zeros(1),rt_zeros(2),fv2,dt_nondim, &
                       taup_scale,prsval,rhoval,tval,qval,Tp,m_s, &
                       kappa_p,radius,dry_ratio,np,flag)

      if( abs(fv1(1)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(fv1(2)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(fv2(1)).gt.1.0d76 ) flag = solver_fail_nonfinite
      if( abs(fv2(2)).gt.1.0d76 ) flag = solver_fail_nonfinite

      if( flag.eq.0 )then
        newC(1) = 0.5d0*fv2(1)*fv2(1)
        newC(2) = 0.5d0*fv2(2)*fv2(2)

        if (sqrt(newC(1)*newC(1)+newC(2)*newC(2))<sqrt(C(1)*C(1)+C(2)*C(2))) then
           v1(1) = rt_zeros(1)
           v1(2) = rt_zeros(2)
           lambda = lambda/ldown
        else
           lambda = lambda*lup
        end if
      else
        EXIT
      endif

        end do

        !Failed if iterations hits maximum
        if (iterations==iterations_max .and. flag.eq.0) then
           flag = solver_fail_iterations
        end if

        !Failed if it returns a nonpositive or nonfinite state.
        if (flag.eq.0 .and. (rt_zeros(1).le.0.0d0 .or. &
            rt_zeros(2).le.0.0d0 .or. &
            rt_zeros(1).ne.rt_zeros(1) .or. &
            rt_zeros(2).ne.rt_zeros(2) .or. &
            abs(rt_zeros(1)).gt.huge(rt_zeros(1)) .or. &
            abs(rt_zeros(2)).gt.huge(rt_zeros(2)))) then
           flag = solver_fail_trial
        end if
        iterations_out = iterations

      end subroutine LV_solver

      subroutine inverse_finder_2d(C,det,invC)
        !$acc routine seq
        implicit none
        double precision, intent(in) :: det
        double precision, dimension(1:2, 1:2), intent(in) :: C
        double precision, dimension(1:2, 1:2), intent(out) :: invC

        invC = reshape((/C(2, 2), -C(2,1), -C(1, 2), C(1, 1)/),(/2,2/))
        invC = (1.0d0/det)*invC

      end subroutine inverse_finder_2d

      subroutine jacob_approx_2d(diffnorm,rnext,tnext,dt_nondim,J, &
                                 taup_scale,prsval,rhoval,tval,qval, &
                                 Tp,m_s,kappa_p,radius,dry_ratio,np,flag)
        !$acc routine seq
        implicit none
        integer :: n

        double precision, intent(in) :: diffnorm,rnext,tnext,dt_nondim, &
                                        taup_scale,prsval,rhoval,tval, &
                                        qval,Tp,m_s,kappa_p,radius,dry_ratio
        double precision, intent(out), dimension(1:2, 1:2) :: J
        double precision :: diff,v_output(3),rt_output(2),xper(2),fxper(2),ynext(2),xper2(2),fxper2(2)
        integer, intent(in) :: np
        integer, intent(inout) :: flag

        !Take a very small difference to approximate the derivatives
        diff = 1d-12

        ynext(1) = rnext
        ynext(2) = tnext
        J = 0.0d0

        !Evaluate RHS 
        call ie_vrt_nd(diffnorm,rnext,tnext,rt_output,dt_nondim, &
                       taup_scale,prsval,rhoval,tval,qval,Tp,m_s, &
                       kappa_p,radius,dry_ratio,np,flag)
        if (flag.ne.0) return

        xper(1) = ynext(1)
        xper(2) = ynext(2)
        xper2(1) = ynext(1)
        xper2(2) = ynext(2)

        !Now evaluate RHS a bit ahead and behind the base point
        do n=1, 2
           xper(n) = xper(n) + diff
           xper2(n) = xper2(n) - diff

           call ie_vrt_nd(diffnorm,xper(1),xper(2),fxper,dt_nondim, &
                          taup_scale,prsval,rhoval,tval,qval,Tp,m_s, &
                          kappa_p,radius,dry_ratio,np,flag)
           if (flag.ne.0) return
           call ie_vrt_nd(diffnorm,xper2(1),xper2(2),fxper2,dt_nondim, &
                          taup_scale,prsval,rhoval,tval,qval,Tp,m_s, &
                          kappa_p,radius,dry_ratio,np,flag)
           if (flag.ne.0) return

           !Use these differences to compute the Jacobian
           J(1,n) = (fxper(1)-rt_output(1))/diff
           J(2,n) = (fxper(2)-rt_output(2))/diff
           xper(n) = ynext(n)
           xper2(n) = ynext(n)
        end do

      end subroutine jacob_approx_2d

      subroutine ie_vrt_nd(diffnorm,tempr,tempt,rt_output,dt_nondim, &
                           taup_scale,prsval,rhoval,tval,qval,Tp,m_s, &
                           kappa_p,radius,dry_ratio,np,flag)
      !$acc routine seq
      use constants, only : rhow_dp,mw,ru,surften,rho_solute, &
                            cp_dp,cpl_dp,lv1_dp,lv2_dp
      use input, only : viscosity,pr_num,sc_num,pi_dp
      use cm1libs , only : drslf,deslf
      implicit none

      double precision, intent(in) :: diffnorm,tempr,tempt,taup_scale, &
                                      dt_nondim,prsval,rhoval,tval,qval, &
                                      Tp,m_s,kappa_p,radius,dry_ratio
      double precision, intent(out) :: rT_output(2)
      integer, intent(in) :: np
      integer, intent(inout) :: flag

      double precision :: esa,dnext,rhop,Rep,taup,rprime,rprime_effective
      double precision :: Tprime,qstr,Shp,Nup,VolP,lhv,qstr_test
      double precision :: Tnext,rnext
      double precision :: tmp,radius_target_ratio

        !A nonlinear solver can propose an unphysical trial state.  Reject it
        !before evaluating any of the singular radius/temperature expressions.
        rT_output(1) = 0.0d0
        rT_output(2) = 0.0d0
        if (flag.ne.0) return
        if (tempr.le.0.0d0 .or. tempt.le.0.0d0 .or. &
            tempr.ne.tempr .or. tempt.ne.tempt .or. &
            abs(tempr).gt.huge(tempr) .or. &
            abs(tempt).gt.huge(tempt)) then
          flag = solver_fail_trial
          return
        endif
        if (radius.le.0.0d0 .or. Tp.le.0.0d0 .or. &
            rhoval.le.0.0d0 .or. taup_scale.le.0.0d0 .or. &
            tval.le.0.0d0 .or. prsval.le.0.0d0 .or. qval.lt.0.0d0 .or. &
            viscosity.le.0.0 .or. sc_num.le.0.0 .or. pr_num.le.0.0 .or. &
            m_s.lt.0.0d0 .or. kappa_p.lt.0.0d0 .or. &
            dry_ratio.lt.0.0d0 .or. &
            diffnorm.lt.0.0d0 .or. dt_nondim.lt.0.0d0 .or. &
            radius.ne.radius .or. Tp.ne.Tp .or. rhoval.ne.rhoval .or. &
            taup_scale.ne.taup_scale .or. tval.ne.tval .or. &
            prsval.ne.prsval .or. qval.ne.qval .or. &
            viscosity.ne.viscosity .or. sc_num.ne.sc_num .or. &
            pr_num.ne.pr_num .or. m_s.ne.m_s .or. kappa_p.ne.kappa_p .or. &
            dry_ratio.ne.dry_ratio .or. &
            diffnorm.ne.diffnorm .or. dt_nondim.ne.dt_nondim .or. &
            abs(radius).gt.huge(radius) .or. abs(Tp).gt.huge(Tp) .or. &
            abs(rhoval).gt.huge(rhoval) .or. &
            abs(taup_scale).gt.huge(taup_scale) .or. &
            abs(tval).gt.huge(tval) .or. abs(prsval).gt.huge(prsval) .or. &
            abs(qval).gt.huge(qval) .or. &
            abs(viscosity).gt.huge(viscosity) .or. &
            abs(sc_num).gt.huge(sc_num) .or. abs(pr_num).gt.huge(pr_num) .or. &
            abs(m_s).gt.huge(m_s) .or. abs(kappa_p).gt.huge(kappa_p) .or. &
            abs(dry_ratio).gt.huge(dry_ratio) .or. &
            abs(diffnorm).gt.huge(diffnorm) .or. &
            abs(dt_nondim).gt.huge(dt_nondim)) then
          flag = solver_fail_initial
          return
        endif

        ! Quantities arrive nondimensionalized.  A solver trial can lie below
        ! the dry-radius bound, so use the bounded radius in all physical
        ! expressions while retaining tempr itself in the radius residual.
        rnext = max(tempr,dry_ratio)*radius
        Tnext = tempt*Tp
        dnext = rnext*2.0d0

        if (rnext.le.0.0d0 .or. Tnext.le.0.0d0 .or. dnext.le.0.0d0 .or. &
            rnext.ne.rnext .or. Tnext.ne.Tnext .or. dnext.ne.dnext .or. &
            abs(rnext).gt.huge(rnext) .or. &
            abs(Tnext).gt.huge(Tnext) .or. &
            abs(dnext).gt.huge(dnext)) then
          flag = solver_fail_trial
          return
        endif

        esa = deslf(prsval,tval)
        VolP = (4.0d0/3.0d0)*pi_dp*rnext**3
        if (VolP.le.0.0d0 .or. VolP.ne.VolP .or. &
            abs(VolP).gt.huge(VolP) .or. esa.le.0.0d0 .or. &
            esa.ne.esa .or. abs(esa).gt.huge(esa)) then
          flag = solver_fail_thermo
          return
        endif
        rhop = (m_s + VolP*rhow_dp)/VolP

        if (rhop.le.0.0d0 .or. rhop.ne.rhop .or. &
            abs(rhop).gt.huge(rhop)) then
          flag = solver_fail_thermo
          return
        endif

        Rep = max( 0.0d0 , dnext*diffnorm/dble(viscosity) )
        taup = (rhop*dnext**2)/(18.0d0*rhoval*dble(viscosity))
        if (taup.le.0.0d0 .or. taup.ne.taup .or. &
            abs(taup).gt.huge(taup)) then
          flag = solver_fail_thermo
          return
        endif
        Nup = 2.0d0 + 0.6d0*dsqrt(Rep)*dble(pr_num)**(1.0d0/3.0d0)
        Shp = 2.0d0 + 0.6d0*dsqrt(Rep)*dble(sc_num)**(1.0d0/3.0d0)

        lhv=lv1_dp-lv2_dp*tval

        !!! Humidity !!!
        ! GHB prevent overflow by limiting term inside exponent:
        ! The final term below is algebraically equivalent to the original
        ! (kappa_p*m_s*rhow_dp/rho_solute)/(VolP*rhop-m_s).  The original
        ! denominator more clearly represents liquid-water mass, but
        ! VolP*rhop-m_s = VolP*rhow_dp; this form avoids cancellation.
        tmp = ((lhv*mw/ru)*((1.0d0/max(1.0d-10,tval))- &
              (1.0d0/max(1.0d-10,Tnext)))) + &
              ((2.0d0*mw*surften)/(ru*rhow_dp*rnext*Tnext)) - &
              ((kappa_p*m_s)/(rho_solute*VolP))
        if (tmp.ne.tmp .or. abs(tmp).gt.huge(tmp)) then
          flag = solver_fail_thermo
          return
        endif
        if( tmp.gt.600.0 )then
          qstr = qval
          flag = solver_fail_thermo
        else
          qstr = (mw/(ru*Tnext*rhoval))*esa*dexp( tmp )
          qstr_test = drslf(dble(prsval),dble(tval))*dexp( tmp )
        endif
        if (qstr.lt.0.0d0 .or. qstr.ne.qstr .or. &
            abs(qstr).gt.huge(qstr)) then
          flag = solver_fail_thermo
          rT_output(1) = 0.0d0
          rT_output(2) = 0.0d0
          return
        endif

        !!!!!!!!!!!!!!!!!!

        !!! Radius !!!
        rprime = (1.0d0/9.0d0)*(Shp/dble(sc_num))*(rhop/rhow_dp)*(rnext/taup)*(qval - qstr)
        rprime = rprime*(taup_scale/radius)

        !Constrain the implicit Euler update to the particle's dry radius.
        !The corresponding effective rate is used in the latent-heating term
        !so vapor mass and particle temperature see the same bounded change.
        radius_target_ratio = max(dry_ratio,1.0d0+dt_nondim*rprime)
        if (dt_nondim.gt.0.0d0) then
          rprime_effective = (radius_target_ratio-1.0d0)/dt_nondim
        else
          rprime_effective = 0.0d0
        endif

        !!! Temperature !!!
        Tprime = -(1.0d0/3.0d0)*(Nup/dble(pr_num))*(cp_dp/cpl_dp)*(rhop/rhow_dp)/taup*(Tnext-tval) + &
                 3.0d0*lhv/(rnext*cpl_dp)*rprime_effective*(radius/taup_scale)
        Tprime = Tprime*(taup_scale/Tp)

        rT_output(1) = tempr - radius_target_ratio
        rT_output(2) = Tnext/Tp - 1.0d0  - dt_nondim*Tprime

        if (rT_output(1).ne.rT_output(1) .or. &
            rT_output(2).ne.rT_output(2) .or. &
            abs(rT_output(1)).gt.huge(rT_output(1)) .or. &
            abs(rT_output(2)).gt.huge(rT_output(2))) then
          flag = solver_fail_nonfinite
          rT_output(1) = 0.0d0
          rT_output(2) = 0.0d0
          return
        endif

      end subroutine ie_vrt_nd

      subroutine calc_qstar(qstar,prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius)
      !$acc routine seq
      use constants , only : rhow_dp,mw,surften,ru,rho_solute,lv1_dp,lv2_dp
      use input, only : viscosity,pr_num,sc_num,pi_dp
      use cm1libs , only : deslf,drslf
      implicit none

      real, intent(in) :: prsval,rhoval,tval,qval,Tp,m_s,kappa_p,radius
      double precision, intent(out) :: qstar

      double precision :: esa,Rep,taup,rprime,Tprime,qstr,Shp,Nup,lhv
      double precision :: diameter
      double precision :: Volp,rhop

      !Calculate qstar, the specific humidity at the droplet surface 
   
      diameter = dble(radius)*2.0d0

      esa = deslf(dble(prsval),dble(tval))
      VolP = (4.0d0/3.0d0)*pi_dp*dble(radius)**3
      rhop = (dble(m_s) + VolP*rhow_dp)/VolP

      lhv=lv1_dp-lv2_dp*dble(tval)

      ! GHB prevent overflow by limiting term inside exponent:
      qstar = (mw/(ru*dble(Tp)*dble(rhoval)))*esa*dexp( min( 600.0d0 , ((lhv*mw/ru)*((1.0d0/dble(tval))-(1.0d0/dble(Tp)))) + &
              ((2.0d0*mw*surften)/(ru*rhow_dp*dble(radius)*dble(Tp))) - &
              ((dble(kappa_p)*dble(m_s)*rhow_dp/rho_solute)/(VolP*rhop-dble(m_s))) ) )

      end subroutine calc_qstar

      function kohler_equil_radius(dry_radius,kappa_p,temp_p,rh) result(radius)
      !$acc routine seq

      implicit none

      double precision, intent(in) :: dry_radius,kappa_p,temp_p,rh
      double precision :: radius

      radius = kohler_equil_radius_dry3(dry_radius**3,kappa_p,temp_p,rh)

      end function kohler_equil_radius

      subroutine pi_chamber_aerosol(wet_radius,solute_mass)
      use constants, only : pi_chamber,rho_solute
      use input, only : pi_dp
      implicit none

      double precision, intent(out) :: wet_radius
      real, intent(out) :: solute_mass

      ! Use the same 290 K as the startup and injection particle temperatures.
      wet_radius = kohler_equil_radius(pi_chamber%aerosol_dry_radius, &
                                      pi_chamber%aerosol_kappa,290.0d0,pi_chamber%aerosol_rh)
      solute_mass = real((4.0d0/3.0d0)*pi_dp*rho_solute*pi_chamber%aerosol_dry_radius**3)
      end subroutine pi_chamber_aerosol

      subroutine lognormal_droplet(rad_init,m_s,kappa_p,randomNumbers)
      !$acc routine seq
      use constants, only : rho_solute,pi
      use MersenneTwister_mod

      implicit none

      real, intent(out) :: rad_init,m_s
      real, intent(in) :: kappa_p
      type(randomNumberSequence), intent(inout) :: randomNumbers

      double precision, parameter :: lognorm_m = -1.7570d0
      double precision, parameter :: lognorm_s =  0.3500d0
      double precision, parameter :: init_rh = 0.80d0
      double precision, parameter :: init_temp = 290.0d0
      double precision :: rand_dp,rand2_dp,normal_sample
      double precision :: dry_diameter_um,dry_radius,wet_radius

      rand_dp = max(getRandomReal(randomNumbers),1.0d-12)
      rand2_dp = getRandomReal(randomNumbers)
      normal_sample = sqrt(-2.0d0*log(rand_dp))  &
                      *cos(2.0d0*dble(pi)*rand2_dp)

      dry_diameter_um = exp(lognorm_m+lognorm_s*normal_sample)
      dry_radius = 0.5d0*dry_diameter_um*1.0d-6
      wet_radius = kohler_equil_radius(dry_radius,dble(kappa_p),  &
                                       init_temp,init_rh)

      rad_init = real(wet_radius)
      m_s = real(rho_solute*4.0d0/3.0d0*dble(pi)*dry_radius**3)

      end subroutine lognormal_droplet

      subroutine bomex_lognormal_droplet(rad_init,m_s,kappa_p,randomNumbers)
      ! Sample the testcase-3 dry aerosol PSD.  The three modal number
      ! concentrations set the probability of selecting each lognormal mode.
      use constants, only : rho_solute,pi
      use MersenneTwister_mod

      implicit none

      real, intent(out) :: rad_init,m_s
      real, intent(in) :: kappa_p
      type(randomNumberSequence), intent(inout) :: randomNumbers

      double precision, parameter :: mode_n(3) = &
                                      (/ 260.0d0,12.0d0,1.4d0 /)
      double precision, parameter :: mode_dg_um(3) = &
                                      (/ 0.180d0,0.72d0,2.30d0 /)
      double precision, parameter :: mode_sigma(3) = &
                                      (/ 1.45d0,1.65d0,1.90d0 /)
      double precision, parameter :: init_rh = 0.80d0
      double precision, parameter :: init_temp = 290.0d0
      double precision :: mode_total,mode_draw
      double precision :: rand_dp,rand2_dp,normal_sample
      double precision :: dry_diameter_um,dry_radius,wet_radius
      integer :: imode

      mode_total = sum(mode_n)

      mode_draw = getRandomReal(randomNumbers)*mode_total
      if (mode_draw.lt.mode_n(1)) then
        imode = 1
      else if (mode_draw.lt.mode_n(1)+mode_n(2)) then
        imode = 2
      else
        imode = 3
      end if

      rand_dp = max(getRandomReal(randomNumbers),1.0d-12)
      rand2_dp = getRandomReal(randomNumbers)
      normal_sample = sqrt(-2.0d0*log(rand_dp)) &
                      *cos(2.0d0*dble(pi)*rand2_dp)
      dry_diameter_um = mode_dg_um(imode) &
                        *exp(log(mode_sigma(imode))*normal_sample)

      dry_radius = 0.5d0*dry_diameter_um*1.0d-6
      wet_radius = kohler_equil_radius(dry_radius,dble(kappa_p), &
                                       init_temp,init_rh)

      rad_init = real(wet_radius)
      m_s = real(rho_solute*4.0d0/3.0d0*dble(pi)*dry_radius**3)

      end subroutine bomex_lognormal_droplet

      subroutine initialize_bomex_log_bins
      use constants, only : pi

      implicit none

      double precision, parameter :: mode_n(3) = &
                                      (/ 260.0d0,12.0d0,1.4d0 /)
      double precision, parameter :: mode_dg_um(3) = &
                                      (/ 0.180d0,0.72d0,2.30d0 /)
      double precision, parameter :: mode_sigma(3) = &
                                      (/ 1.45d0,1.65d0,1.90d0 /)
      double precision, parameter :: dry_radius_min_log10 = -8.0d0
      double precision, parameter :: dry_radius_max_log10 = -3.0d0
      double precision :: log_bin_width,log_dry_radius,dry_diameter_um
      double precision :: log_sigma,z
      integer :: ibin,imode

      log_bin_width = (dry_radius_max_log10-dry_radius_min_log10) &
                      /dble(nbins-1)
      bomex_bin_weight = 0.0d0
      do ibin=1,nbins
         log_dry_radius = dry_radius_min_log10 &
                          +log_bin_width*dble(ibin-1)
         dry_diameter_um = 2.0d0*(10.0d0**log_dry_radius)*1.0d6
         do imode=1,3
            log_sigma = log10(mode_sigma(imode))
            z = log10(dry_diameter_um/mode_dg_um(imode))/log_sigma
            bomex_bin_weight(ibin) = bomex_bin_weight(ibin) &
               +mode_n(imode)*exp(-0.5d0*z*z) &
               /(sqrt(2.0d0*dble(pi))*log_sigma)*log_bin_width
         end do
      end do
      bomex_total_weight = sum(bomex_bin_weight)
      bomex_bins_initialized = .true.

      end subroutine initialize_bomex_log_bins

      subroutine bomex_logspaced_droplet(global_index,nparcels_total, &
                                          base_mult,rad_init,m_s, &
                                          kappa_p,particle_mult)
      ! Assign equal numbers of testcase-3 superdroplets to the existing
      ! log10 dry-radius histogram bins.  Multiplicity carries the PSD weight.
      use constants, only : i8,rho_solute,pi

      implicit none

      integer(i8), intent(in) :: global_index,nparcels_total
      real, intent(in) :: base_mult,kappa_p
      real, intent(out) :: rad_init,m_s,particle_mult

      double precision, parameter :: dry_radius_min_log10 = -8.0d0
      double precision, parameter :: dry_radius_max_log10 = -3.0d0
      double precision, parameter :: init_rh = 0.80d0
      double precision, parameter :: init_temp = 290.0d0
      double precision :: log_bin_width,log_dry_radius,dry_radius
      double precision :: wet_radius
      integer(i8) :: particles_in_bin
      integer :: ibin

      if (.not.bomex_bins_initialized) call initialize_bomex_log_bins

      log_bin_width = (dry_radius_max_log10-dry_radius_min_log10) &
                      /dble(nbins-1)
      ibin = int(mod(global_index,int(nbins,i8)))+1
      particles_in_bin = nparcels_total/int(nbins,i8)
      if (int(ibin,i8).le.mod(nparcels_total,int(nbins,i8))) &
         particles_in_bin = particles_in_bin+1_i8

      log_dry_radius = dry_radius_min_log10+log_bin_width*dble(ibin-1)
      dry_radius = 10.0d0**log_dry_radius
      wet_radius = kohler_equil_radius(dry_radius,dble(kappa_p), &
                                       init_temp,init_rh)

      rad_init = real(wet_radius)
      m_s = real(rho_solute*4.0d0/3.0d0*dble(pi)*dry_radius**3)
      particle_mult = real(dble(nparcels_total)*dble(base_mult) &
                           *bomex_bin_weight(ibin) &
                           /(bomex_total_weight*dble(particles_in_bin)))

      end subroutine bomex_logspaced_droplet

      function kohler_equil_radius_dry3(dry_radius3,kappa_p,temp_p,rh) result(radius)
      !$acc routine seq
      use input, only : pi_dp
      use constants, only : mw,surften,ru,rhow_dp

      implicit none

      double precision, intent(in) :: dry_radius3,kappa_p,temp_p,rh
      double precision :: radius
      double precision :: a,c,Q,R,M,theta,S,T
      double precision :: log_rh

      if (rh.le.0.0d0 .or. rh.ge.1.0d0 .or. rh.ne.rh .or. &
          temp_p.le.0.0d0 .or. temp_p.ne.temp_p .or. &
          dry_radius3.lt.0.0d0 .or. dry_radius3.ne.dry_radius3 .or. &
          kappa_p.ne.kappa_p) then
        print *, 'BAD KOHLER INPUT'
        print *, '  rh=',rh,' temp_p=',temp_p
        print *, '  dry_radius3=',dry_radius3,' kappa_p=',kappa_p
        stop 'BAD KOHLER INPUT'
      end if

      log_rh = LOG(rh)
      if (log_rh.ne.log_rh .or. abs(log_rh).lt.1.0d-12) then
        print *, 'BAD KOHLER LOG'
        print *, '  rh=',rh,' log_rh=',log_rh
        print *, '  temp_p=',temp_p,' dry_radius3=',dry_radius3
        print *, '  kappa_p=',kappa_p
        stop 'BAD KOHLER LOG'
      end if

      a = -(2.0d0*mw*surften)/(ru*rhow_dp*temp_p)/log_rh
      c = kappa_p*dry_radius3/log_rh

      !Use Cardano's method for cubic solution
      Q = (a*a)/9.0d0
      R = (2.0d0*a*a*a+27.0d0*c)/54.0d0
      M = R*R-Q*Q*Q

      if (M<0.0d0) then
        theta = acos(R/sqrt(Q*Q*Q))
        radius = -(2.0d0*sqrt(Q)*cos((theta-pi_dp*2.0d0)/3.0d0))  &
                 -a/3.0d0

        if (radius < 0.0d0) then
          radius = -(2.0d0*sqrt(Q)*cos((theta+pi_dp*2.0d0)/3.0d0))  &
                   -a/3.0d0
        end if

      else
        S = -(R/abs(R))*(abs(R)+sqrt(M))**(1.0d0/3.0d0)
        T = Q/S
        radius = S + T - a/3.0d0
      end if

      end function kohler_equil_radius_dry3

      function crit_radius(m_s,kappa_p,Tf)
      !$acc routine seq
      use constants
      use input
      use mpi
      implicit none

      integer :: i,maxidx
      integer, parameter :: N=1000
      real, intent(in) :: m_s,kappa_p,Tf
      double precision :: Volp,rhop
      real :: radval(N)
      double precision :: SS(N)
      real :: radstart,radend,dr
      real :: crit_radius

      radstart = -8
      radend = -3
      dr = (radstart-radend)/N
      maxidx = 1

      !$acc loop seq
      do i=1,N
        radval(i) = 10**(radstart - (i-1)*dr)
        Volp = (4.0/3.0)*pi*radval(i)**3
        rhop = (m_s + Volp*rhow)/Volp
        SS(i) = exp((2.0*mw*surften)/(ru*rhow*radval(i)*Tf) - (kappa_p*m_s*rhow/rho_solute)/(Volp*rhop-m_s))
        if (i > 1) then
           if (SS(i) > SS(maxidx)) then
              maxidx = i 
           end if
        end if
      end do
      crit_radius = radval(maxidx)

      end function crit_radius     

      subroutine distribute_injection_bins(total_bin_reintro,my_bin_reintro,my_reintro)

      use input, only : myid,numprocs
      use constants, only : i8
      implicit none

      integer(i8), intent(in) :: total_bin_reintro(ssgf_nbin)
      integer(i8), intent(out) :: my_bin_reintro(ssgf_nbin)
      integer, intent(out) :: my_reintro

      integer :: i
      integer(i8) :: base_count,extra_count,local_total

      local_total = 0_i8
      do i=1,ssgf_nbin
         base_count = total_bin_reintro(i)/int(numprocs,i8)
         extra_count = mod(total_bin_reintro(i),int(numprocs,i8))
         my_bin_reintro(i) = base_count
         if (int(myid,i8) .lt. extra_count) my_bin_reintro(i) = my_bin_reintro(i) + 1_i8
         local_total = local_total + my_bin_reintro(i)
      end do
      my_reintro = int(local_total)

      end subroutine distribute_injection_bins

!----------------------------------------------------------------------

      subroutine droplet_bin_request(bin_owed,bin_request,total_request)

      use constants, only : i8
      use MersenneTwister_mod
      implicit none

      double precision, intent(in) :: bin_owed(ssgf_nbin)
      integer(i8), intent(out) :: bin_request(ssgf_nbin)
      integer(i8), intent(out) :: total_request

      integer :: i,request_seed
      integer(i8) :: n,assigned_total
      double precision :: total_owed,positive_owed,cumulative,draw
      type(randomNumberSequence) :: randomNumbers

      bin_request(:) = 0_i8
      total_owed = sum(bin_owed)
      positive_owed = sum(max(bin_owed,0.0d0))
      total_request = floor(max(total_owed,0.0d0),kind=i8)
      if (total_request.le.0_i8 .or. positive_owed.le.0.0d0) return

      ! Every MPI rank builds the same global request before local distribution.
      ! Keep the sampler seed rank-independent so those requests stay identical.
      drop_inject_sample_count = mod(drop_inject_sample_count,200000) + 1
      request_seed = 104729 + 7919*drop_inject_sample_count
      call new_RandomNumberSequence(randomNumbers, request_seed)

      do n=1_i8,total_request
         draw = getRandomReal(randomNumbers)*positive_owed
         cumulative = 0.0d0
         do i=1,ssgf_nbin
            cumulative = cumulative + max(bin_owed(i),0.0d0)
            if (draw.le.cumulative) then
               bin_request(i) = bin_request(i) + 1_i8
               exit
            end if
         end do
      end do

      assigned_total = sum(bin_request)
      if (assigned_total.lt.total_request) then
         do i=ssgf_nbin,1,-1
            if (bin_owed(i).gt.0.0d0) then
               bin_request(i) = bin_request(i) + (total_request-assigned_total)
               exit
            end if
         end do
      end if

      call finalize_RandomNumberSequence(randomNumbers)

      end subroutine droplet_bin_request

!----------------------------------------------------------------------

      subroutine droplet_scheduled_bin_source(testcase_in,bin_source_rate)

      use input, only : dx,dy,nx,ny,drop_mult
      use constants, only : pi_chamber
      implicit none

      integer, intent(in) :: testcase_in
      double precision, intent(out) :: bin_source_rate(ssgf_nbin)

      integer :: i
      double precision :: bin_flux(ssgf_nbin)
      double precision :: domain_area

      bin_source_rate(:) = 0.0d0
      if (testcase_in.eq.15) then
         call build_sea_spray_distribution(bin_flux)
         domain_area = dble(dx)*dble(nx)*dble(dy)*dble(ny)
         do i=1,ssgf_nbin
            bin_source_rate(i) = domain_area*bin_flux(i)/dble(drop_mult)
         end do
      elseif (testcase_in.eq.16) then
         bin_source_rate(1) = pi_chamber%source_rate*(1.0d0/60.0d0)*(10.0d0**6)*4.0d0
      elseif (testcase_in.eq.17) then
         call build_monahan_aerosol_distribution(bin_flux)
         domain_area = dble(dx)*dble(nx)*dble(dy)*dble(ny)
         do i=1,ssgf_nbin
            bin_source_rate(i) = domain_area*bin_flux(i)/dble(monahan_aerosol_mult)
         end do
      end if

      end subroutine droplet_scheduled_bin_source

!----------------------------------------------------------------------

      subroutine build_sea_spray_bins()

      implicit none

      double precision :: dh_ssgf,rmin10_ssgf,rmax10_ssgf
      integer :: i

      if (ssgf_bins_initialized .and. ssgf_bins_source.eq.source_bins_sea_spray) return

      rmin10_ssgf = log10(2d-06)
      rmax10_ssgf = log10(500d-06)
      dh_ssgf = (rmax10_ssgf-rmin10_ssgf)/dble(ssgf_nbin-1)

      ssgf_binsdata10(1) = rmin10_ssgf
      ssgf_binsdata(1) = 1.0d6*(10**ssgf_binsdata10(1))
      ssgf_binsdata10_edge(1) = rmin10_ssgf - dh_ssgf/2.0
      ssgf_binsdata_edge(1) = 1.0d6*(10**ssgf_binsdata10_edge(1))

      do i = 1,ssgf_nbin-1
        ssgf_binsdata10(i+1)= dh_ssgf+ssgf_binsdata10(i)
        ssgf_binsdata(i+1) = 1.0d6*(10**ssgf_binsdata10(i+1))

        ssgf_binsdata10_edge(i+1) = dh_ssgf + ssgf_binsdata10_edge(i)
        ssgf_binsdata_edge(i+1) = 1.0d6*(10**ssgf_binsdata10_edge(i+1))
      end do

      ssgf_binsdata10_edge(ssgf_nbin+1) = ssgf_binsdata10_edge(ssgf_nbin) + dh_ssgf/2.0
      ssgf_binsdata_edge(ssgf_nbin+1) = 1.0d6*(10**ssgf_binsdata10_edge(ssgf_nbin+1))
      ssgf_bins_initialized = .true.
      ssgf_bins_source = source_bins_sea_spray

      end subroutine build_sea_spray_bins

!----------------------------------------------------------------------

      subroutine build_sea_spray_distribution(bin_flux)

      implicit none

      double precision, intent(out) :: bin_flux(ssgf_nbin)

      double precision :: c1,c2,c3,c4,m
      double precision :: r80,r0
      double precision :: dFsdr80(ssgf_nbin),dFmsdr0(ssgf_nbin)
      real :: u10
      integer :: i,ssgf_type

      call build_sea_spray_bins()

      u10 = min(real(u10_ssgf),50.0)
      ssgf_type = 2

      c1 = 10.0*smithssgf(u10,dble(10.0),dble(0.4))
      c2 = c1*(37.5**1.8)
      c3 = c2*(100.0**5.2)

      m = 0.0434*u10 - 5.83
      c4 = c2*100**-2.8*(10**6*1.963*(100**1.025))**-m

      do i = 1,ssgf_nbin
         r0 = ssgf_binsdata(i)
         r80 = 0.518*r0**0.976

         if (ssgf_type.eq.1) then
             if (r80 .lt. 10.0) then
               dFsdr80(i) =  smithssgf(u10,r80,dble(0.4))
             elseif ((r80 .ge. 10.0) .and. (r80 .lt. 37.5)) then
               dFsdr80(i) = c1/r80
             elseif ((r80 .ge. 37.5) .and. (r80 .lt. 100.0)) then
               dFSdr80(i) = c2*r80**-2.8
             elseif (r80 .ge. 100.0) then
               dFsdr80(i) = c3*r80**-8.0
             endif
         elseif (ssgf_type.eq.2) then
             if (r80 .lt. 10.0) then
               dFsdr80(i) =  smithssgf(u10,r80,dble(0.4))
             elseif ((r80 .ge. 10.0) .and. (r80 .lt. 37.5)) then
               dFsdr80(i) = c1/r80
             elseif ((r80 .ge. 37.5) .and. (r80 .lt. 100.0)) then
               dFSdr80(i) = c2*r80**-2.8
             elseif (r80 .ge. 100.0) then
               dFsdr80(i) = c4*(10**6*1.963*r80**1.025)**m
             endif
         end if

         dFmsdr0(i) = 3.5*dFsdr80(i)*0.506*r0**-0.024

         bin_flux(i) = dFmsdr0(i)*(ssgf_binsdata_edge(i+1)-ssgf_binsdata_edge(i))
      end do

      end subroutine build_sea_spray_distribution

!----------------------------------------------------------------------

      subroutine build_monahan_aerosol_bins()

      implicit none

      double precision :: dh_ssgf,rmin10_ssgf,rmax10_ssgf
      integer :: i

      if (ssgf_bins_initialized .and. ssgf_bins_source.eq.source_bins_monahan) return

      rmin10_ssgf = log10(0.3d-06)
      rmax10_ssgf = log10(20.0d-06)
      dh_ssgf = (rmax10_ssgf-rmin10_ssgf)/dble(ssgf_nbin-1)

      ssgf_binsdata10(1) = rmin10_ssgf
      ssgf_binsdata(1) = 1.0d6*(10**ssgf_binsdata10(1))
      ssgf_binsdata10_edge(1) = rmin10_ssgf - dh_ssgf/2.0d0
      ssgf_binsdata_edge(1) = 1.0d6*(10**ssgf_binsdata10_edge(1))

      do i = 1,ssgf_nbin-1
        ssgf_binsdata10(i+1)= dh_ssgf+ssgf_binsdata10(i)
        ssgf_binsdata(i+1) = 1.0d6*(10**ssgf_binsdata10(i+1))

        ssgf_binsdata10_edge(i+1) = dh_ssgf + ssgf_binsdata10_edge(i)
        ssgf_binsdata_edge(i+1) = 1.0d6*(10**ssgf_binsdata10_edge(i+1))
      end do

      ssgf_binsdata10_edge(ssgf_nbin+1) = rmax10_ssgf + dh_ssgf/2.0d0
      ssgf_binsdata_edge(ssgf_nbin+1) = 1.0d6*(10**ssgf_binsdata10_edge(ssgf_nbin+1))
      ssgf_bins_initialized = .true.
      ssgf_bins_source = source_bins_monahan

      end subroutine build_monahan_aerosol_bins

!----------------------------------------------------------------------

      subroutine build_monahan_aerosol_distribution(bin_flux)

      implicit none

      double precision, intent(out) :: bin_flux(ssgf_nbin)

      double precision :: B,dFdlogr,r_um,u10
      integer :: i

      call build_monahan_aerosol_bins()

      u10 = max(0.0d0,dble(u10_ssgf))
      do i = 1,ssgf_nbin
         r_um = ssgf_binsdata(i)
         B = (0.38d0-log10(r_um))/0.65d0
         dFdlogr = 1.373d0*(u10**3.41d0)*(r_um**(-3.0d0)) &
                  *(1.0d0 + 0.057d0*(r_um**1.05d0)) &
                  *(10.0d0**(1.19d0*exp(-(B**2))))
         bin_flux(i) = dFdlogr*(ssgf_binsdata10_edge(i+1)-ssgf_binsdata10_edge(i))
      end do

      end subroutine build_monahan_aerosol_distribution

!----------------------------------------------------------------------

      subroutine droplet_injection(pdata,xf,yf,total_bin_reintro,mtime,my_reintro,bin_inserted)
      !Inject new particles according to some rule
      !Here use the sea spray generation function (SSGF) of Andreas (1998)
      use input, only : nparcelsLocal,npvals,myid,ni,nj,ib,ie,jb,je, &
                        prx,pry,prz,pru,prv,prw,prvpx,prvpy,prvpz, &
                        prusgs,prvsgs,prwsgs,prsigsgs, &
                        prrp,prrp0,prtp,prms,prkap,pract,prtime, &
                        prpop,prfracb,prncoll, &
                        prmult,prt,prrho,prprs,prqv,prpidx,prprocidx,nparcelsLocalActive,numprocs,nparcelsMax, &
                        time_phys_H2D,time_phys_D2H,time_droplet,timestats,mytime, &
                        drop_mult,tsk0,pi_sp,myid,nx,ny,dx,dy
      use constants
      use MersenneTwister_mod
#ifdef MPI
      use mpi
#endif

      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      integer(i8), intent(in) :: total_bin_reintro(ssgf_nbin)
      double precision, intent(in) :: mtime
      integer, intent(out) :: my_reintro
      integer(i8), intent(out) :: bin_inserted(ssgf_nbin)

      integer :: i,np,idx_tmp,ibin,ihist,idryhist
      integer(i8) :: tot_after_reintro,total_reintro_actual
      integer(i8) :: local_bin_reintro(ssgf_nbin),remaining_count
      integer :: local_capacity_ok,global_capacity_ok

      double precision :: rad_init  !Initial radius, being calculated one at a time according to SSGF
      type(randomNumberSequence) :: randomNumbers

      real :: xrange,yrange,zrange
      real :: salinity

      !implementing the Andreas 1998 sea spray generation function
      !Set the parameters of the two lognormals:
      double precision :: rand,r_interval
      real :: rad10_tmp,dry_rad10_tmp
      integer :: j,ierr

      integer :: local_seed

      call build_sea_spray_bins()
      call distribute_injection_bins(total_bin_reintro,local_bin_reintro,my_reintro)
      bin_inserted(:) = 0_i8

      !Now that my_reintro has been calculated, reset to the LOCAL area for initializing droplet location
      xrange = xf(ni+1)-xf(1)
      yrange = yf(nj+1)-yf(1)
      zrange = 20.0

      total_reintro_actual = sum(total_bin_reintro)

      local_capacity_ok = 1
      if (nparcelsLocalActive + my_reintro .gt. nparcelsLocal) local_capacity_ok = 0
#ifdef MPI
      call mpi_allreduce(local_capacity_ok,global_capacity_ok,1,mpi_integer,mpi_min,mpi_comm_world,ierr)
      !For deciding whether to inject more:
      call mpi_allreduce(my_reintro+nparcelsLocalActive, &
                         tot_after_reintro,1,mpi_integer8,mpi_sum, &
                         mpi_comm_world,ierr)
#else
      global_capacity_ok = local_capacity_ok
      !Calculate the total number which will occur after injection
      tot_after_reintro = my_reintro+nparcelsLocalActive
#endif


      if (tot_after_reintro .le. nparcelsMax .and. global_capacity_ok.eq.1) then   !Only add particles if the total number injected
                                                     !does not make the global exceed nparcelsMax
         !Update the cumulative injection statistics
         num_injected = num_injected + real(my_reintro)*drop_mult
         !$acc update device (num_injected)

         if (myid==0 .and. total_reintro_actual.gt.0_i8) then
            write(*,'(a,1pe15.6,a,i18)') 'DROP INJECTION: mtime=',mtime, &
                                         ' superdroplets=',total_reintro_actual
         end if

         bin_inserted(:) = total_bin_reintro(:)

         !$acc data copyin(ssgf_binsdata_edge,local_bin_reintro) create(randomNumbers,randomNumbers%state)
         !$acc update device(ngidx)
         !$acc parallel loop gang vector default(present) reduction(+:mass_injected,eng_injected,m1_injected,m2_injected) &
         !$acc private(randomNumbers,local_seed,ibin,ihist,idryhist,remaining_count,rad10_tmp,dry_rad10_tmp)
         do j=1,my_reintro
            np=nparcelsLocalActive+j
            if (random_droplets) then
               ! initialize a new random number generator for each
               ! injected droplet

               !To get a repeatable sequence 
               local_seed = floor(29.*mtime) + (97*myid) + (7*j)
               call new_RandomNumberSequence(randomNumbers, local_seed)

               remaining_count = int(j,i8)
               ibin = 0
               !$acc loop seq
               do i = 1,ssgf_nbin
                  if (ibin.eq.0) then
                     if (remaining_count.gt.local_bin_reintro(i)) then
                        remaining_count = remaining_count - local_bin_reintro(i)
                     else
                        ibin = i
                     end if
                  end if
               end do
               if (ibin.eq.0) ibin = ssgf_nbin
               rand = getRandomReal(randomNumbers)
               r_interval = ssgf_binsdata_edge(ibin+1) - ssgf_binsdata_edge(ibin)
               rad_init = ssgf_binsdata_edge(ibin) + rand*r_interval
               rad_init = rad_init*1.0e-6

               !Random location
               rand = getRandomReal(randomNumbers)
               pdata(np,prx) = xf(1)+rand*xrange
               rand = getRandomReal(randomNumbers)
               pdata(np,pry) = yf(1)+rand*yrange
               rand = getRandomReal(randomNumbers)
               pdata(np,prz) = rand*zrange
            else
               rad_init = 10.0e-6
               pdata(np,prx) = xf(1) + xrange/2.0
               pdata(np,pry) = yf(1) + yrange/2.0
               pdata(np,prz) = zrange
            end if
            pdata(np,prvpx) = 0.0
            pdata(np,prvpy) = 0.0
            pdata(np,prvpz) = 3.0 
            pdata(np,prusgs) = 0.0
            pdata(np,prvsgs) = 0.0
            pdata(np,prwsgs) = 0.0
            pdata(np,prsigsgs) = 0.0
            pdata(np,prrp) = rad_init
            pdata(np,prrp0) = rad_init
            salinity = 0.034
            pdata(np,prms) = salinity*rhow*4.0/3.0*pi*pdata(np,prrp)**3
            ! Testcase 15: A = sea salt, B unused. Fresh spray is pure A.
            pdata(np,prncoll) = 0.0  ! Fresh source particle: no ancestral collisions
            pdata(np,prpop) = pop_a
            pdata(np,prfracb) = 0.0
            pdata(np,prkap) = kappa_s
            pdata(np,prtp) = tsk0   !Set to the SST
            pdata(np,prmult) = drop_mult
            pdata(np,pract) = 1.0
            rad10_tmp = log10(rad_init)
            if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               ihist = nbins
            elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               ihist = 1
            else
               ihist = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_injected(ihist) = hist_injected(ihist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),2,ihist,dble(pdata(np,prmult)))
            if (pdata(np,prms) .gt. 0.0) then
               dry_rad10_tmp = log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
            else
               dry_rad10_tmp = rmin10 - 0.5*dhrad
            end if
            if (dry_rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               idryhist = nbins
            elseif (dry_rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               idryhist = 1
            else
               idryhist = floor((dry_rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_dry_injected(idryhist) = hist_dry_injected(idryhist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),3,idryhist,dble(pdata(np,prmult)))
            !Set to something realistic so it doesn't break the stats at initiation
            pdata(np,pru) = 0.0
            pdata(np,prv) = 0.0
            pdata(np,prw) = 0.0
            pdata(np,prt) = 302.0
            pdata(np,prqv) = 0.01
            pdata(np,prprs) = 101325.0
            pdata(np,prrho) = 1.0
            pdata(np,prtime) = 0.0

            !$acc atomic capture
            idx_tmp = ngidx
            ngidx = ngidx+1  !For every new particle update the global ID 
            !$acc end atomic

            !Assign the particle IDs (both rank-local "pidx" and "procidx" -- the combination gives a unique particle ID
            pdata(np,prpidx) = transfer(idx_tmp,0.0)
            pdata(np,prprocidx) = transfer(myid,0.0)

            !Update mass_injected for statistics purposes
            mass_injected = mass_injected + (pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
            call population_event(pdata(np,prpop),14, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)))
            call population_event(pdata(np,prpop),13,dble(pdata(np,prmult)))
            eng_injected = eng_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)
            call population_event(pdata(np,prpop),15, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)))
            m1_injected = m1_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)
            call population_event(pdata(np,prpop),16, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)))
            m2_injected = m2_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)
            call population_event(pdata(np,prpop),17, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)))

            call finalize_randomNumberSequence(randomNumbers)

         end do
         !$acc update host(ngidx)
         !$acc end data
         !$acc wait

         !Then once the new droplets have been added, update nparcelsLocalActive
         nparcelsLocalActive = nparcelsLocalActive + my_reintro
      else
         if (myid == 0) write(*,*) 'WARNING CANNOT ADD MORE PARTICLES, WILL EXCEED NPARCELSMAX OR NPARCELSLOCAL'
         my_reintro = 0
      end if

    end subroutine droplet_injection

!----------------------------------------------------------------------

    subroutine droplet_injection_monahan(pdata,xf,yf,total_bin_reintro,mtime,my_reintro,bin_inserted)
      !Inject Monahan coarse marine aerosols for testcase 17.
      use input, only : nparcelsLocal,npvals,myid,ni,nj,ib,ie,jb,je, &
                        prx,pry,prz,pru,prv,prw,prvpx,prvpy,prvpz, &
                        prusgs,prvsgs,prwsgs,prsigsgs, &
                        prrp,prrp0,prtp,prms,prkap,pract,prtime, &
                        prpop,prfracb,prncoll, &
                        prmult,prt,prrho,prprs,prqv,prpidx,prprocidx,nparcelsLocalActive, &
                        numprocs,nparcelsMax,tsk0,pi_sp
      use constants
      use MersenneTwister_mod
#ifdef MPI
      use mpi
#endif

      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      integer(i8), intent(in) :: total_bin_reintro(ssgf_nbin)
      double precision, intent(in) :: mtime
      integer, intent(out) :: my_reintro
      integer(i8), intent(out) :: bin_inserted(ssgf_nbin)

      integer :: i,np,idx_tmp,ibin,ihist,idryhist
      integer(i8) :: tot_after_reintro,total_reintro_actual
      integer(i8) :: local_bin_reintro(ssgf_nbin),remaining_count
      integer :: local_capacity_ok,global_capacity_ok

      double precision :: rad_init,dry_rad_init
      double precision :: rand,logr_interval
      real :: xrange,yrange,zrange
      real :: rad10_tmp,dry_rad10_tmp
      type(randomNumberSequence) :: randomNumbers
      integer :: j,ierr
      integer :: local_seed

      call build_monahan_aerosol_bins()
      call distribute_injection_bins(total_bin_reintro,local_bin_reintro,my_reintro)
      bin_inserted(:) = 0_i8

      xrange = xf(ni+1)-xf(1)
      yrange = yf(nj+1)-yf(1)
      zrange = 1.5

      total_reintro_actual = sum(total_bin_reintro)

      local_capacity_ok = 1
      if (nparcelsLocalActive + my_reintro .gt. nparcelsLocal) local_capacity_ok = 0
#ifdef MPI
      call mpi_allreduce(local_capacity_ok,global_capacity_ok,1,mpi_integer,mpi_min,mpi_comm_world,ierr)
      call mpi_allreduce(my_reintro+nparcelsLocalActive, &
                         tot_after_reintro,1,mpi_integer8,mpi_sum, &
                         mpi_comm_world,ierr)
#else
      global_capacity_ok = local_capacity_ok
      tot_after_reintro = my_reintro+nparcelsLocalActive
#endif

      if (tot_after_reintro .le. nparcelsMax .and. global_capacity_ok.eq.1) then
         num_injected = num_injected + real(my_reintro)*monahan_aerosol_mult
         !$acc update device (num_injected)

         if (myid==0 .and. total_reintro_actual.gt.0_i8) then
            write(*,'(a,1pe15.6,a,i18)') 'AEROSOL INJECTION: mtime=',mtime, &
                                         ' superdroplets=',total_reintro_actual
         end if

         bin_inserted(:) = total_bin_reintro(:)

         !$acc data copyin(ssgf_binsdata10_edge,local_bin_reintro) create(randomNumbers,randomNumbers%state)
         !$acc update device(ngidx)
         !$acc parallel loop gang vector default(present) reduction(+:mass_injected,eng_injected,m1_injected,m2_injected) &
         !$acc private(randomNumbers,local_seed,ibin,ihist,idryhist,remaining_count,rad10_tmp,dry_rad10_tmp)
         do j=1,my_reintro
            np=nparcelsLocalActive+j
            if (random_droplets) then
               local_seed = floor(29.*mtime) + (97*myid) + (7*j)
               call new_RandomNumberSequence(randomNumbers, local_seed)

               remaining_count = int(j,i8)
               ibin = 0
               !$acc loop seq
               do i = 1,ssgf_nbin
                  if (ibin.eq.0) then
                     if (remaining_count.gt.local_bin_reintro(i)) then
                        remaining_count = remaining_count - local_bin_reintro(i)
                     else
                        ibin = i
                     end if
                  end if
               end do
               if (ibin.eq.0) ibin = ssgf_nbin

               rand = getRandomReal(randomNumbers)
               logr_interval = ssgf_binsdata10_edge(ibin+1) - ssgf_binsdata10_edge(ibin)
               rad_init = 10.0d0**(ssgf_binsdata10_edge(ibin) + rand*logr_interval)

               rand = getRandomReal(randomNumbers)
               pdata(np,prx) = xf(1)+rand*xrange
               rand = getRandomReal(randomNumbers)
               pdata(np,pry) = yf(1)+rand*yrange
               rand = getRandomReal(randomNumbers)
               pdata(np,prz) = rand*zrange
            else
               rad_init = 1.0d-6
               pdata(np,prx) = xf(1) + xrange/2.0
               pdata(np,pry) = yf(1) + yrange/2.0
               pdata(np,prz) = zrange
            end if

            dry_rad_init = 0.5d0*rad_init
            pdata(np,prvpx) = 0.0
            pdata(np,prvpy) = 0.0
            pdata(np,prvpz) = 0.0
            pdata(np,prusgs) = 0.0
            pdata(np,prvsgs) = 0.0
            pdata(np,prwsgs) = 0.0
            pdata(np,prsigsgs) = 0.0
            pdata(np,prrp) = rad_init
            pdata(np,prrp0) = rad_init
            pdata(np,prms) = rho_solute*4.0d0/3.0d0*dble(pi)*dry_rad_init**3
            ! FATIMA (17): A = sea salt, B = sulfate. Monahan source is A.
            pdata(np,prncoll) = 0.0  ! Fresh source particle: no ancestral collisions
            pdata(np,prpop) = pop_a
            pdata(np,prfracb) = 0.0
            pdata(np,prkap) = aerosol_kappa_monahan
            pdata(np,prtp) = tsk0
            pdata(np,prmult) = monahan_aerosol_mult
            pdata(np,pract) = 1.0

            rad10_tmp = log10(rad_init)
            if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               ihist = nbins
            elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               ihist = 1
            else
               ihist = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_injected(ihist) = hist_injected(ihist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),2,ihist,dble(pdata(np,prmult)))

            if (pdata(np,prms) .gt. 0.0) then
               dry_rad10_tmp = log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
            else
               dry_rad10_tmp = rmin10 - 0.5*dhrad
            end if
            if (dry_rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               idryhist = nbins
            elseif (dry_rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               idryhist = 1
            else
               idryhist = floor((dry_rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_dry_injected(idryhist) = hist_dry_injected(idryhist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),3,idryhist,dble(pdata(np,prmult)))

            pdata(np,pru) = 0.0
            pdata(np,prv) = 0.0
            pdata(np,prw) = 0.0
            pdata(np,prt) = tsk0
            pdata(np,prqv) = 0.01
            pdata(np,prprs) = 101325.0
            pdata(np,prrho) = 1.0
            pdata(np,prtime) = 0.0

            !$acc atomic capture
            idx_tmp = ngidx
            ngidx = ngidx+1
            !$acc end atomic

            pdata(np,prpidx) = transfer(idx_tmp,0.0)
            pdata(np,prprocidx) = transfer(myid,0.0)

            mass_injected = mass_injected + (pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
            call population_event(pdata(np,prpop),14, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)))
            call population_event(pdata(np,prpop),13,dble(pdata(np,prmult)))
            eng_injected = eng_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)
            call population_event(pdata(np,prpop),15, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)))
            m1_injected = m1_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)
            call population_event(pdata(np,prpop),16, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)))
            m2_injected = m2_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)
            call population_event(pdata(np,prpop),17, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)))

            call finalize_randomNumberSequence(randomNumbers)
         end do
         !$acc update host(ngidx)
         !$acc end data
         !$acc wait

         nparcelsLocalActive = nparcelsLocalActive + my_reintro
      else
         if (myid == 0) write(*,*) 'WARNING CANNOT ADD MONAHAN AEROSOLS, WILL EXCEED NPARCELSMAX OR NPARCELSLOCAL'
         my_reintro = 0
      end if

    end subroutine droplet_injection_monahan

!----------------------------------------------------------------------

    function smithssgf(u10,r80,vk)
    implicit none
    real :: u10
    double precision :: r80,cdn10,vk,u14
    double precision :: a1,a2,smithssgf


    ! added SEA93 function
    if (u10 .lt. 11.0) then
       cdn10 = 1.2d-3
    elseif (u10 .ge. 11) then
       cdn10 = 1d-3*(0.49 + 0.065*u10)
    end if

    ! calculate 14 m wind speed
    u14 = u10*(1 + (sqrt(cdn10)/vk)*log(14.0/10.0))
  
    a1 = 10**(0.0676*u14 + 2.43)
    a2 = 10**(0.959*sqrt(u14) - 1.476)
  

    ! calcaulate dFs/dr80 (Eq. A1 in Andreas 1998)
    smithssgf = a1*exp(-3.1*(log(r80/2.1))**2) + a2*exp(-3.3*(log(r80/9.2))**2)

    end function smithssgf

    subroutine droplet_injection_pi(pdata,xf,yf,total_bin_reintro,mtime,my_reintro,bin_inserted)
      !Inject new particles according to some rule
      !Here use the pi chamber protocol: uniform aerosols at centerplane
      use input, only : nparcelsLocal,npvals,myid,ni,nj,ib,ie,jb,je, &
                        prx,pry,prz,pru,prv,prw,prvpx,prvpy,prvpz, &
                        prusgs,prvsgs,prwsgs,prsigsgs, &
                        prrp,prrp0,prtp,prms,prkap,pract,prtime, &
                        prpop,prfracb,prncoll, &
                        prmult,prt,prrho,prprs,prqv,prpidx,prprocidx,nparcelsLocalActive,numprocs,nparcelsMax, &
                        time_phys_H2D,time_phys_D2H,time_droplet,timestats,mytime, &
                        drop_mult,tsk0,pi_sp,myid,nx,ny,maxz,dx,dy
      use constants
      use MersenneTwister_mod
#ifdef MPI
      use mpi
#endif

      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      integer(i8), intent(in) :: total_bin_reintro(ssgf_nbin)
      double precision, intent(in) :: mtime
      integer, intent(out) :: my_reintro
      integer(i8), intent(out) :: bin_inserted(ssgf_nbin)
    
      integer :: np,idx_tmp,ihist,idryhist
      integer(i8) :: tot_after_reintro,total_reintro_actual
      integer(i8) :: local_bin_reintro(ssgf_nbin)
      integer :: local_capacity_ok,global_capacity_ok

      double precision :: rad_init  !Initial radius
      double precision :: rand
      real :: rad10_tmp,dry_rad10_tmp
      type(randomNumberSequence) :: randomNumbers

      real :: xrange,yrange,zrange
      logical :: use_dry_radius
      double precision :: aerosol_wet_radius
      real :: aerosol_solute_mass,aerosol_kappa
      
      integer :: j,ierr

      integer :: local_seed

      call distribute_injection_bins(total_bin_reintro,local_bin_reintro,my_reintro)
      bin_inserted(:) = 0_i8

      !Now that my_reintro has been calculated, reset to the LOCAL area for initializing droplet location
      xrange = xf(ni+1)-xf(1)
      yrange = yf(nj+1)-yf(1)
      zrange = 0.5*maxz

      total_reintro_actual = sum(total_bin_reintro)

      local_capacity_ok = 1
      if (nparcelsLocalActive + my_reintro .gt. nparcelsLocal) local_capacity_ok = 0
#ifdef MPI
      call mpi_allreduce(local_capacity_ok,global_capacity_ok,1,mpi_integer,mpi_min,mpi_comm_world,ierr)
      !For deciding whether to inject more:
      call mpi_allreduce(my_reintro+nparcelsLocalActive, &
                         tot_after_reintro,1,mpi_integer8,mpi_sum, &
                         mpi_comm_world,ierr)
#else
      global_capacity_ok = local_capacity_ok
      !Calculate the total number which will occur after injection
      tot_after_reintro = my_reintro+nparcelsLocalActive
#endif


      if (tot_after_reintro .le. nparcelsMax .and. global_capacity_ok.eq.1) then   !Only add particles if the total number injected
                                                     !does not make the global exceed nparcelsMax
         !Update the cumulative injection statistics
         num_injected = num_injected + real(my_reintro)*drop_mult
         !$acc update device (num_injected)

         if (myid==0 .and. total_reintro_actual.gt.0_i8) then
            write(*,'(a,1pe15.6,a,i18)') 'DROP INJECTION: mtime=',mtime, &
                                         ' superdroplets=',total_reintro_actual
         end if

         bin_inserted(:) = total_bin_reintro(:)

         use_dry_radius = pi_chamber%aerosol_dry_radius.gt.0.0d0
         aerosol_wet_radius = 0.0d0
         aerosol_solute_mass = 0.0
         aerosol_kappa = real(kappa_s)
         if (use_dry_radius) then
            call pi_chamber_aerosol(aerosol_wet_radius,aerosol_solute_mass)
            aerosol_kappa = real(pi_chamber%aerosol_kappa)
         endif

         !$acc data create(randomNumbers,randomNumbers%state)
         !$acc update device(ngidx)
         !$acc parallel loop gang vector default(present) reduction(+:mass_injected,eng_injected,m1_injected,m2_injected) &
         !$acc firstprivate(use_dry_radius,aerosol_wet_radius,aerosol_solute_mass,aerosol_kappa) &
         !$acc private(randomNumbers,local_seed,ihist,idryhist,rad_init,rad10_tmp,dry_rad10_tmp)
         do j=1,my_reintro
            np=nparcelsLocalActive+j
            if (random_droplets) then
               ! initialize a new random number generator for each
               ! injected droplet

               !To get a repeatable sequence
               local_seed = floor(29.*mtime) + (97*myid) + (7*j)
               call new_RandomNumberSequence(randomNumbers, local_seed)

               rad_init = 2.0e-7

               !Random location
               rand = getRandomReal(randomNumbers)
               pdata(np,prx) = xf(1)+rand*xrange
               rand = getRandomReal(randomNumbers)
               pdata(np,pry) = yf(1)+rand*yrange
               pdata(np,prz) = zrange
            else
               rad_init = 1.0e-6
               pdata(np,prx) = xf(1) + xrange/2.0
               pdata(np,pry) = yf(1) + yrange/2.0
               pdata(np,prz) = zrange
            end if
            pdata(np,prvpx) = 0.0
            pdata(np,prvpy) = 0.0
            pdata(np,prvpz) = 0.0   !Specified in namelist file
            pdata(np,prusgs) = 0.0
            pdata(np,prvsgs) = 0.0
            pdata(np,prwsgs) = 0.0
            pdata(np,prsigsgs) = 0.0
            if (use_dry_radius) rad_init = aerosol_wet_radius
            pdata(np,prrp) = rad_init
            pdata(np,prrp0) = rad_init
            if (use_dry_radius) then
               pdata(np,prms) = aerosol_solute_mass
            else
               pdata(np,prms) = 0.066*rhow*4.0/3.0*pi*pdata(np,prrp)**3
            endif
            ! Testcase 16: A = salt, B unused. PI chamber source is pure A.
            pdata(np,prncoll) = 0.0  ! Fresh source particle: no ancestral collisions
            pdata(np,prpop) = pop_a
            pdata(np,prfracb) = 0.0
            pdata(np,prkap) = aerosol_kappa
            pdata(np,prtp) = 290.0  
            pdata(np,prmult) = drop_mult
            pdata(np,pract) = 1.0
            rad10_tmp = log10(rad_init)
            if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               ihist = nbins
            elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               ihist = 1
            else
               ihist = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_injected(ihist) = hist_injected(ihist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),2,ihist,dble(pdata(np,prmult)))
            if (pdata(np,prms) .gt. 0.0) then
               dry_rad10_tmp = log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
            else
               dry_rad10_tmp = rmin10 - 0.5*dhrad
            end if
            if (dry_rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               idryhist = nbins
            elseif (dry_rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               idryhist = 1
            else
               idryhist = floor((dry_rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_dry_injected(idryhist) = hist_dry_injected(idryhist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),3,idryhist,dble(pdata(np,prmult)))
            !Set to something realistic so it doesn't break the stats at initiation
            pdata(np,pru) = 0.0
            pdata(np,prv) = 0.0
            pdata(np,prw) = 0.0
            pdata(np,prt) = 290.0
            pdata(np,prqv) = 0.01
            pdata(np,prprs) = 101325.0
            pdata(np,prrho) = 1.0
            pdata(np,prtime) = 0.0

            !$acc atomic capture
            idx_tmp = ngidx
            ngidx = ngidx+1  !For every new particle update the global ID 
            !$acc end atomic

            !Assign the particle IDs (both rank-local "pidx" and "procidx" -- the combination gives a unique particle ID
            pdata(np,prpidx) = transfer(idx_tmp,0.0)
            pdata(np,prprocidx) = transfer(myid,0.0)

            !Update mass_injected for statistics purposes
            mass_injected = mass_injected + (pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
            call population_event(pdata(np,prpop),14, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)))
            call population_event(pdata(np,prpop),13,dble(pdata(np,prmult)))
            eng_injected = eng_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)
            call population_event(pdata(np,prpop),15, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)))
            m1_injected = m1_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)
            call population_event(pdata(np,prpop),16, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)))
            m2_injected = m2_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)
            call population_event(pdata(np,prpop),17, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)))

            call finalize_randomNumberSequence(randomNumbers)

         end do
         !$acc update host(ngidx)
         !$acc end data
         !$acc wait
         !Then once the new droplets have been added, update nparcelsLocalActive
         nparcelsLocalActive = nparcelsLocalActive + my_reintro
      else
         if (myid == 0) write(*,*) 'WARNING CANNOT ADD MORE PARTICLES, WILL EXCEED NPARCELSMAX OR NPARCELSLOCAL'
         my_reintro = 0
      end if

    end subroutine droplet_injection_pi

    subroutine droplet_fallout_reinjection(pdata,xf,yf,num_fallout,mtime,my_reintro)
      !Re-inject one testcase 17 droplet for each droplet removed on this MPI rank.
      use input, only : nparcelsLocal,npvals,myid,ni,nj,ib,ie,jb,je, &
                        prx,pry,prz,pru,prv,prw,prvpx,prvpy,prvpz, &
                        prusgs,prvsgs,prwsgs,prsigsgs, &
                        prrp,prrp0,prtp,prms,prkap,pract,prtime, &
                        prpop,prfracb,prncoll, &
                        prmult,prt,prrho,prprs,prqv,prpidx,prprocidx,nparcelsLocalActive, &
                        drop_mult,pi_sp,maxz,psd_sampling_opt
      use constants
      use MersenneTwister_mod
#ifdef MPI
      use mpi
#endif

      implicit none

      real, intent(inout), dimension(nparcelsLocal,npvals) :: pdata
      real, intent(in), dimension(ib:ie+1) :: xf
      real, intent(in), dimension(jb:je+1) :: yf
      integer, intent(in) :: num_fallout
      double precision, intent(in) :: mtime
      integer, intent(out) :: my_reintro

      integer :: j,np,idx_tmp,ihist,idryhist
      integer :: local_seed
      integer(i8) :: total_reintro
#ifdef MPI
      integer :: ierr
#endif
      real :: xrange,yrange,zrange
      real :: rad10_tmp,dry_rad10_tmp,dry_radius
      double precision :: rand
      type(randomNumberSequence) :: randomNumbers

      if (psd_sampling_opt.eq.1) then
         !$acc update self(background_reinject_count)
         my_reintro = background_reinject_count
         if (my_reintro.ne.num_fallout) then
            write(*,'(a,i8,a,i8,a,i8)') 'WARNING DROP REINJECT rank=',myid, &
                 ' fallout count=',num_fallout,' buffered count=',my_reintro
         end if
      else
         my_reintro = num_fallout
      end if

      xrange = xf(ni+1)-xf(1)
      yrange = yf(nj+1)-yf(1)
      zrange = maxz

      if (my_reintro.gt.0 .and. nparcelsLocalActive + my_reintro .le. nparcelsLocal) then
         total_reintro = int(my_reintro,i8)
      else
         total_reintro = 0_i8
      end if
#ifdef MPI
      call mpi_allreduce(mpi_in_place,total_reintro,1,mpi_integer8,mpi_sum,mpi_comm_world,ierr)
#endif
      if (myid==0 .and. total_reintro.gt.0_i8) then
         write(*,'(a,1pe15.6,a,i18)') 'DROP REINJECT: mtime=',mtime, &
                                      ' superdroplets=',total_reintro
      end if

      if (my_reintro .le. 0) return

      if (nparcelsLocalActive + my_reintro .le. nparcelsLocal) then
         !$acc data create(randomNumbers,randomNumbers%state)
         !$acc update device(ngidx)
         !$acc parallel loop gang vector default(present) &
         !$acc reduction(+:num_injected,mass_injected,eng_injected,m1_injected,m2_injected) &
         !$acc private(randomNumbers,local_seed,ihist,idryhist,rad10_tmp,dry_rad10_tmp,dry_radius)
         do j=1,my_reintro
            np=nparcelsLocalActive+j

            local_seed = floor(29.*mtime) + (97*myid) + (7*j)
            call new_RandomNumberSequence(randomNumbers, local_seed)

            rand = getRandomReal(randomNumbers)
            pdata(np,prx) = xf(1)+rand*xrange
            rand = getRandomReal(randomNumbers)
            pdata(np,pry) = yf(1)+rand*yrange
            rand = getRandomReal(randomNumbers)
            pdata(np,prz) = rand*zrange

            pdata(np,prvpx) = 0.0
            pdata(np,prvpy) = 0.0
            pdata(np,prvpz) = 0.0
            pdata(np,prusgs) = 0.0
            pdata(np,prvsgs) = 0.0
            pdata(np,prwsgs) = 0.0
            pdata(np,prsigsgs) = 0.0
            ! FATIMA (17): A = sea salt, B = sulfate. Replacement is pure B.
            ! Existing source policy: redraw sulfate sizes for option 0;
            ! preserve buffered dry mass/multiplicity for option 1.
            ! This creates a background replacement, not a mixed survivor.
            pdata(np,prncoll) = 0.0  ! Fresh source particle: no ancestral collisions
            pdata(np,prpop) = pop_b
            pdata(np,prfracb) = 1.0
            pdata(np,prkap) = aerosol_kappa_background
            if (psd_sampling_opt.eq.1) then
               pdata(np,prms) = background_reinject_ms(j)
               pdata(np,prmult) = background_reinject_mult(j)
               dry_radius = (3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0)
               pdata(np,prrp) = real(kohler_equil_radius(dble(dry_radius), &
                                      dble(aerosol_kappa_background),290.0d0,0.8d0))
            else
               call lognormal_droplet(pdata(np,prrp),pdata(np,prms), &
                                      pdata(np,prkap),randomNumbers)
               pdata(np,prmult) = drop_mult
            end if
            pdata(np,prrp0) = pdata(np,prrp)
            pdata(np,prtp) = 290.0
            pdata(np,pract) = 1.0
            num_injected = num_injected + pdata(np,prmult)
            rad10_tmp = log10(pdata(np,prrp))
            if (rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               ihist = nbins
            elseif (rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               ihist = 1
            else
               ihist = floor((rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_injected(ihist) = hist_injected(ihist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),2,ihist,dble(pdata(np,prmult)))
            if (pdata(np,prms) .gt. 0.0) then
               dry_rad10_tmp = log10((3.0*pdata(np,prms)/(4.0*pi*real(rho_solute)))**(1.0/3.0))
            else
               dry_rad10_tmp = rmin10 - 0.5*dhrad
            end if
            if (dry_rad10_tmp .gt. rmax10 + 0.5*dhrad) then
               idryhist = nbins
            elseif (dry_rad10_tmp .lt. rmin10 - 0.5*dhrad) then
               idryhist = 1
            else
               idryhist = floor((dry_rad10_tmp-(rmin10-0.5*dhrad))/dhrad)+1
            end if
            !$acc atomic update
            hist_dry_injected(idryhist) = hist_dry_injected(idryhist) + pdata(np,prmult)
            call population_hist_event(pdata(np,prpop),3,idryhist,dble(pdata(np,prmult)))
            pdata(np,pru) = 0.0
            pdata(np,prv) = 0.0
            pdata(np,prw) = 0.0
            pdata(np,prt) = 290.0
            pdata(np,prqv) = 0.01
            pdata(np,prprs) = 101325.0
            pdata(np,prrho) = 1.0
            pdata(np,prtime) = 0.0

            !$acc atomic capture
            idx_tmp = ngidx
            ngidx = ngidx+1
            !$acc end atomic

            pdata(np,prpidx) = transfer(idx_tmp,0.0)
            pdata(np,prprocidx) = transfer(myid,0.0)

            mass_injected = mass_injected + (pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)
            call population_event(pdata(np,prpop),14, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi*pdata(np,prrp)**3)*pdata(np,prmult)))
            call population_event(pdata(np,prpop),13,dble(pdata(np,prmult)))
            eng_injected = eng_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)
            call population_event(pdata(np,prpop),15, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*cpl*pdata(np,prtp)))
            m1_injected = m1_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)
            call population_event(pdata(np,prpop),16, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpx)))
            m2_injected = m2_injected + (pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)
            call population_event(pdata(np,prpop),17, &
                 dble((pdata(np,prms)+rhow*4.0/3.0*pi_sp*pdata(np,prrp)**3)*pdata(np,prmult)*pdata(np,prvpy)))

            call finalize_randomNumberSequence(randomNumbers)
         end do
         !$acc update host(ngidx)
         !$acc end data

         nparcelsLocalActive = nparcelsLocalActive + my_reintro
      else
         if (myid == 0) write(*,*) 'WARNING CANNOT REINJECT PARTICLES, WILL EXCEED NPARCELSLOCAL'
         my_reintro = 0
      end if

      if (psd_sampling_opt.eq.1) then
         background_reinject_count = 0
         !$acc update device(background_reinject_count)
      end if

    end subroutine droplet_fallout_reinjection

    subroutine initialize_droplet_histograms

    implicit none

    !For initializing droplet histogram stat arrays
    integer :: i

    !For the radius histograms
    rmin = 1.0e-8
    rmax = 1.0e-3
    rmin10 = log10(rmin)
    rmax10 = log10(rmax)

    dhrad = (rmax10-rmin10)/(nbins-1)

    bins_radius_edge(1) = rmin10-0.5*dhrad
    do i=1,nbins
       bins_radius(i) = rmin10 + dhrad*real(i-1)
       bins_radius_edge(i+1) = bins_radius_edge(i) + dhrad
    end do 

    !For the residence time histograms
    restime_min = 1.0e0
    restime_max = 1.0e5
    restime_min10 = log10(restime_min)
    restime_max10 = log10(restime_max)

    dhres = (restime_max10-restime_min10)/(nbins-1)

    bins_restime_edge(1) = restime_min10-0.5*dhres
    do i=1,nbins
       bins_restime(i) = restime_min10 + dhres*real(i-1)
       bins_restime_edge(i+1) = bins_restime_edge(i) + dhres
    end do

    call reset_population_events()
    !Initialize histogram to zero
    !(only those which accumulate between dropdiag I/O)
    hist_restime = 0.0
    hist_fallrad = 0.0
    hist_injected = 0.0
    hist_dry_injected = 0.0
    hist_solver_failure_dry_radius = 0.0d0
    ssgf_injected = 0.0
    dN_dlogr_injected = 0.0
    ssgf_dry_injected = 0.0
    dN_dlogr_dry_injected = 0.0
    hist_injected_elapsed = 0.0d0
    num_destroyed = 0.0
    mass_destroyed = 0.0
    mass_evap = 0.0
    mass_dpten = 0.0
    mass_reentry = 0.0
    eng_reentry = 0.0
    m1_reentry = 0.0
    m2_reentry = 0.0
    eng_destroyed = 0.0
    m1_destroyed = 0.0
    m2_destroyed = 0.0
    num_injected = 0.0
    mass_injected = 0.0
    eng_injected = 0.0
    m1_injected = 0.0
    m2_injected = 0.0
    num100 = 0.0
    num1000 = 0.0
    coal_by_pair = 0.0d0
    coal_pair_attempts = 0.0d0
    coal_pair_successes = 0.0d0
    coal_collision_mult = 0.0d0
    coal_palpha_sum = 0.0d0
    coal_palpha_mean = 0.0d0
    coal_palpha_max = 0.0d0
    coal_gamtil_max = 0.0d0

    !$acc update device(hist_restime,hist_fallrad,hist_injected,hist_dry_injected, &
    !$acc               hist_solver_failure_dry_radius,restime_min, &
    !$acc               restime_max,restime_min10,restime_max10, &
    !$acc               dhres,dhrad,rmin,rmax,rmin10,rmax10, &
    !$acc               num_destroyed,mass_destroyed,mass_evap,mass_dpten,num_injected,mass_injected, &
    !$acc               eng_destroyed,m1_destroyed,m2_destroyed,eng_injected,m1_injected,m2_injected, &
    !$acc               mass_reentry,eng_reentry,m1_reentry,m2_reentry, &
    !$acc               coal_pair_attempts,coal_pair_successes,coal_collision_mult, &
    !$acc               coal_palpha_sum,coal_palpha_mean,coal_palpha_max,coal_gamtil_max, &
    !$acc               num100,num1000)

    end subroutine initialize_droplet_histograms


#ifdef NETCDF

      subroutine writedropdiag_nc(nrec,nbins,&
                                  rtime,tnumpart,tnummult,tnumaerosol,tnumdrop,tmasspart,radavg,radsqr,radmin,radmax,Tpavg,Tpsqr,Tpmin,Tpmax,Tfavg,qfavg,prsavg,rhoavg,&
                                  zhvec,numconc,sd_numconc,massconc,vp1mean,vp2mean,vp3mean,uf1mean,uf2mean,uf3mean,&
                                  usgsmean,vsgsmean,wsgsmean,sigm_smean,fsmean,&
                                  vp1msqr,vp2msqr,vp3msqr,m1src,m2src,m3src,Tpsrc,qvsrc,rhovsrc,Tf,qf,Tpmean,Tpmsqr,&
                                  radmean,radmsqr,qfsat,qstarmean,kmoist,mse,wk,multnumrz,vp3meanrz,tnumpart_r, &
                                  dN_dr,dN_dlogr,dN_dr_dry,dN_dlogr_dry, &
                                  hist_solver_failure_dry_radius_out)
      use input
      use constants
      use netcdf
      use writeout_nc_module
      implicit none

      integer, intent(inout) :: nrec
      real,    intent(in)    :: rtime,radavg,radsqr,radmin,radmax,Tpavg,Tpsqr,Tpmin,Tpmax,Tfavg,qfavg,prsavg,rhoavg,tnummult,tnumaerosol,tnumdrop,tmasspart
      real,    intent(in)    :: zhvec(nk),numconc(nk),sd_numconc(nk),massconc(nk),vp1mean(nk),vp2mean(nk),vp3mean(nk),vp1msqr(nk),vp2msqr(nk),vp3msqr(nk),m1src(nk),m2src(nk),m3src(nk),Tpsrc(nk),qvsrc(nk),rhovsrc(nk),Tf(nk),qf(nk),Tpmean(nk),Tpmsqr(nk),radmean(nk),radmsqr(nk),qfsat(nk),qstarmean(nk),uf1mean(nk),uf2mean(nk),uf3mean(nk),kmoist(nk),mse(nk),wk(nk)
      real,    intent(in)    :: usgsmean(nk),vsgsmean(nk),wsgsmean(nk),sigm_smean(nk),fsmean(nk)
      real,    intent(in)    :: multnumrz(nk,nbins),vp3meanrz(nk,nbins)
      real,    intent(in)    :: tnumpart_r(nbins)
      double precision, intent(in) :: dN_dr(nbins),dN_dlogr(nbins), &
                                      dN_dr_dry(nbins),dN_dlogr_dry(nbins), &
                                      hist_solver_failure_dry_radius_out(nbins)
      integer, intent(in)    :: nbins
      real, intent(in) :: tnumpart

      integer :: i,ncid,status,dimid,varid,time_index,timeid,tfile,zhid,binsid,bins_edge_id
      integer :: pair_type,count_type,pop_type,stat_type
      character(len=64) :: pop_varname
      logical :: allinfo

      if( myid.eq.0 ) print *,'  Entering writedropdiag_nc '

      do i=1,maxstring
        string(i:i) = ' '
      enddo

      string = 'cm1out_dropdiag.nc'

    if(myid.eq.0) print *,string

    allinfo = .false.
    IF(nrec.eq.1) allinfo=.true.

    IF( nrec.ne.1 )THEN
      ! cm1r18:  Try to open file.
      !          If error, set nrec to 1 and write all info.
      status = nf90_open( path=string , mode=nf90_write , ncid=ncid )
      if( status.eq.nf90_noerr )then
        ! no error, file exists.  Get number of time levels in file:
        call disp_err( nf90_inq_dimid(ncid,'time',timeid) , .true. )
        call disp_err( nf90_inquire_dimension(ncid=ncid,dimid=timeid,len=tfile), .true. )
        if( (tfile+1).lt.nrec )then
          if(myid.eq.0) print *,'  tfile,nrec = ',tfile,nrec
          nrec = tfile+1
        endif
      else
        ! if error opening file, then write all info:
        if(myid.eq.0) print *,'  status = ',status
!!!        if(myid.eq.0) print *,nf90_strerror(status)
        allinfo = .true.
        nrec = 1
      endif
    ENDIF

    if( myid.eq.0 ) print *,'  nrec = ',nrec


  allinfo2:  IF( allinfo )THEN
    ! Definitions/descriptions:

      if( myid.eq.0 ) print *,'  calling nf90_create '
      ! must do this for netcdf 4.0 (it seems) !
      call disp_err( nf90_create(path=string,cmode=0,ncid=ncid) , .true. )

    call disp_err( nf90_def_dim(ncid,"time",nf90_unlimited,timeid) , .true. )
    call disp_err( nf90_def_dim(ncid,"zh",nk,zhid) , .true. )
    call disp_err( nf90_def_dim(ncid,"bins",nbins,binsid) , .true. )
    call disp_err( nf90_def_dim(ncid,"bins_edge",nbins+1,bins_edge_id) , .true. )

    call disp_err( nf90_def_var(ncid,"time",nf90_float,(/timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","seconds") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"axis","T") , .true. )

    call disp_err( nf90_def_var(ncid,"zh",nf90_float,(/zhid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","height of scalar levels") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"axis","Z") , .true. )

    !Unlike statpack and other nc writes, doing these manually since they aren't all the same size

    !!0th order
    call disp_err( nf90_def_var(ncid,"tnumpart",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total number of computational droplets in domain") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"tnummult",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total number of droplets in domain (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"tnumaerosol",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total number of unactivated aerosols in domain (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"tnumdrop",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total number of activated droplets in domain (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"tmasspart",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total mass of liquid water in droplets (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"radavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average droplet radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m") , .true. )

    call disp_err( nf90_def_var(ncid,"radsqr",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average squared droplet radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2") , .true. )

    call disp_err( nf90_def_var(ncid,"radmin",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Minimum droplet radius for all droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m") , .true. )

    call disp_err( nf90_def_var(ncid,"radmax",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Maximum droplet radius for all droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average droplet temperature") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpsqr",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average squared droplet temperature") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K^2") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpmin",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Minimum droplet temperature for all droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpmax",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Maximum droplet temperature for all droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"Tfavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average air temperature seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"qfavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Multiplicity-weighted average water vapor mixing ratio seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"prsavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average air pressure seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","Pa") , .true. )

    call disp_err( nf90_def_var(ncid,"rhoavg",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted average air density seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg/m^3") , .true. )

    call disp_err( nf90_def_var(ncid,"num100",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Number of superdroplets which required solver fallback since last dropdiag") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"num1000",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Number of superdroplets with failed fallback solves since last dropdiag") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","No units") , .true. )

    call disp_err( nf90_def_var(ncid,"u10_ssgf",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","10-meter wind speed used in the spray SSGF") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s3") , .true. )

    call disp_err( nf90_def_var(ncid,"num_destroyed",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Number of droplets that fell out since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"mass_destroyed",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Mass droplets that fell out since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"mass_evap",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total change in mass due to evaporation since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"mass_dpten",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total change in vapor source due to evaporation since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"mass_reentry",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Net change in re-entrant droplet mass since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"eng_reentry",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Net change in re-entrant droplet energy since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"m1_reentry",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Net change in re-entrant droplet x-momentum since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"m2_reentry",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Net change in re-entrant droplet y-momentum since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"eng_destroyed",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total internal energy in droplets that fell out since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","J") , .true. )

    call disp_err( nf90_def_var(ncid,"m1_destroyed",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total x-momentum in droplets that fell out since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg-m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"m2_destroyed",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total y-momentum in droplets that fell out since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg-m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"num_injected",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Number of droplets injected since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"mass_injected",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total mass of droplets injected since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg") , .true. )

    call disp_err( nf90_def_var(ncid,"eng_injected",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total internal energy of droplets injected since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","J") , .true. )

    call disp_err( nf90_def_var(ncid,"m1_injected",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total x-momentum of droplets injected since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg-m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"m2_injected",nf90_float,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Total y-momentum of droplets injected since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg-m/s") , .true. )

    do count_type=1,3
      do pair_type=1,6
        call disp_err( nf90_def_var(ncid,trim(coal_count_names(count_type))//'_'// &
             coal_pair_names(pair_type),nf90_double,timeid,varid), .true. )
        call disp_err( nf90_put_att(ncid,varid,'pair_class',coal_pair_names(pair_type)), .true. )
        call disp_err( nf90_put_att(ncid,varid,'long_name', &
             trim(coal_count_names(count_type))//' by pre-collision population pair since last entry'), .true. )
        call disp_err( nf90_put_att(ncid,varid,'units','#'), .true. )
      enddo
    enddo
    call disp_err( nf90_put_att(ncid,nf90_global,'coalescence_pair_classes', &
         'aa=A-A; ab=A-B; bb=B-B; am=A-mixed; bm=B-mixed; mm=mixed-mixed'), .true. )

    call disp_err( nf90_def_var(ncid,"coal_pair_attempts",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Number of sampled coalescence candidate pairs since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"coal_pair_successes",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Number of sampled coalescence pairs with nonzero collision count since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"coal_collision_mult",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity removed by droplet coalescence since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"coal_palpha_mean",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Mean coalescence p_alpha over sampled pairs since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","1") , .true. )

    call disp_err( nf90_def_var(ncid,"coal_palpha_max",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Maximum coalescence p_alpha over sampled pairs since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","1") , .true. )

    call disp_err( nf90_def_var(ncid,"coal_gamtil_max",nf90_double,timeid,varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Maximum effective coalescence event count gam_til since last entry") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","1") , .true. )


    !!1st order (horizontal averages)
    call disp_err( nf90_def_var(ncid,"numconc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged number concentration of droplets (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#/m^3") , .true. )

    call disp_err( nf90_def_var(ncid,"sd_numconc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged number concentration of superdroplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#/m^3") , .true. )

    call disp_err( nf90_def_var(ncid,"massconc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged mass concentration of droplets (including multiplicity)") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#/m^3") , .true. )

    call disp_err( nf90_def_var(ncid,"vp1mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet u-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )
    
    call disp_err( nf90_def_var(ncid,"vp2mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet v-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )
    
    call disp_err( nf90_def_var(ncid,"vp3mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet w-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )
    
    call disp_err( nf90_def_var(ncid,"uf1mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted air u-velocity seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )
    
    call disp_err( nf90_def_var(ncid,"uf2mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted air v-velocity seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )
    
    call disp_err( nf90_def_var(ncid,"uf3mean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted air w-velocity seen by droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"usgsmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet SGS u-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"vsgsmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet SGS v-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"wsgsmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet SGS w-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s") , .true. )

    call disp_err( nf90_def_var(ncid,"sigm_smean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet SGS velocity variance sigm_s") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2/s^2") , .true. )

    call disp_err( nf90_def_var(ncid,"fsmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged SGS turbulence fraction") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","1") , .true. )
    
    call disp_err( nf90_def_var(ncid,"vp1msqr",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted squared droplet u-velocity <up^2>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2/s^2") , .true. )
    
    call disp_err( nf90_def_var(ncid,"vp2msqr",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted squared droplet v-velocity <vp^2>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2/s^2") , .true. )
    
    call disp_err( nf90_def_var(ncid,"vp3msqr",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted squared droplet w-velocity <wp^2>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2/s^2") , .true. )

    call disp_err( nf90_def_var(ncid,"m1src",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the u-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s^2") , .true. )

    call disp_err( nf90_def_var(ncid,"m2src",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the v-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s^2") , .true. )

    call disp_err( nf90_def_var(ncid,"m3src",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the w-velocity") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s^2") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpsrc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the potential temperature") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K/s") , .true. )

    call disp_err( nf90_def_var(ncid,"qvsrc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the water vapor mixing ratio") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","(kg/kg)/s") , .true. )

    call disp_err( nf90_def_var(ncid,"rhovsrc",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Droplet-induced tendency term for the water vapor density") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","(kg/m^3)/s") , .true. )

    call disp_err( nf90_def_var(ncid,"Tf",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted air temperature at droplet locations") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"qf",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Multiplicity-weighted water vapor mixing ratio at droplet locations") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet temperature") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K") , .true. )

    call disp_err( nf90_def_var(ncid,"Tpmsqr",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted squared droplet temperature <Tp^2>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","K^2") , .true. )

    call disp_err( nf90_def_var(ncid,"radmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted droplet radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m") , .true. )

    call disp_err( nf90_def_var(ncid,"radmsqr",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Multiplicity-weighted squared droplet radius <rp^2>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^2") , .true. )

    call disp_err( nf90_def_var(ncid,"qfsat",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Multiplicity-weighted ambient saturation mixing ratio at droplet locations") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"qstarmean",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Multiplicity-weighted saturation mixing ratio on droplet surfaces") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","kg/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"kmoist",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged moist enthalpy, including droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","J/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"mse",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged moist static energy, including droplets") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","J/kg") , .true. )

    call disp_err( nf90_def_var(ncid,"wk",nf90_float,(/zhid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Horizontally averaged moist enthalpy flux <w'k'>") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","J-m/kg-s ") , .true. )



    !!2nd order (radiue-height statistics)
    call disp_err( nf90_def_var(ncid,"multnumrz",nf90_float,(/zhid,binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","Size-resolved particle number concentration with height") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#/m^3 ") , .true. )

    call disp_err( nf90_def_var(ncid,"vp3meanrz",nf90_float,(/zhid,binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Multiplicity-weighted size-resolved particle vertical velocity with height") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m/s ") , .true. )



    !!Histograms (histograms of various droplet properties)
    call disp_err( nf90_def_var(ncid,"bins_radius",nf90_float,(/binsid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","histogram bin centers for log10 radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","log10(m)") , .true. )

    call disp_err( nf90_def_var(ncid,"bins_radius_edge",nf90_float,(/bins_edge_id/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","histogram bin edges for log10 radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","log10(m)") , .true. )

    call disp_err( nf90_def_var(ncid,"bins_restime",nf90_float,(/binsid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","histogram bin centers for log10 droplet residence time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","log10(s)") , .true. )

    call disp_err( nf90_def_var(ncid,"bins_restime_edge",nf90_float,(/bins_edge_id/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","histogram bin edges for log10 droplet residence time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","log10(s)") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_radius",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","total count for each bin") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_dry_radius",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","total count for each dry-radius bin from solute mass") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_solver_failure_dry_radius", &
         nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "failed superdroplet solves by dry-radius bin since the previous dropdiag record") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","# of superdroplets") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dr",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "droplet number concentration per wet-radius interval") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","cm^-3 um^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dlogr",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "droplet number concentration per log10 wet-radius interval") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","cm^-3") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dr_dry",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "aerosol number concentration per dry-radius interval") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","cm^-3 um^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dlogr_dry",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "aerosol number concentration per log10 dry-radius interval") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","cm^-3") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_radius10",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","total count for each bin only for those under 10m") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_restime",nf90_float,(/binsid,binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","total count for each residence time bin and radius bin over the past statfrq time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_fallrad",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","total radius count of droplet which fell out over the past statfrq time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_injected",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name","radius histogram of droplets injected over the past statfrq time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"hist_dry_injected",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "dry-radius histogram of droplets injected over the past statfrq time") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )

    call disp_err( nf90_def_var(ncid,"SSGF_injected",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "injected droplet size distribution normalized by area, time, and radius-bin width") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^-2 s^-1 um^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"SSGF_dry_injected",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "injected dry-radius distribution normalized by area, time, and radius-bin width") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^-2 s^-1 um^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dlogr_injected",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "injected droplet size distribution normalized by area, time, and log10 radius-bin width") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^-2 s^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"dN_dlogr_dry_injected",nf90_double,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "injected dry-radius distribution normalized by area, time, and log10 radius-bin width") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","m^-2 s^-1") , .true. )

    call disp_err( nf90_def_var(ncid,"tnumpart_r",nf90_float,(/binsid,timeid/),varid) , .true. )
    call disp_err( nf90_put_att(ncid,varid,"long_name", &
         "Superdroplet count as a function of radius, binned by bins_radius") , .true. )
    call disp_err( nf90_put_att(ncid,varid,"units","#") , .true. )


    if( drop_pop_diag.eq.1 )then
      do stat_type=1,7
        do pop_type=1,4
          pop_varname = trim(pop_diag_names(stat_type))//trim(pop_diag_suffix(pop_type))
          call disp_err(nf90_def_var(ncid,trim(pop_varname),nf90_double,timeid,varid),.true.)
          call disp_err(nf90_put_att(ncid,varid,'_FillValue',pop_diag_missing),.true.)
          call disp_err(nf90_put_att(ncid,varid,'long_name',trim(pop_diag_descriptions(stat_type))),.true.)
          call disp_err(nf90_put_att(ncid,varid,'population',trim(pop_diag_suffix(pop_type))),.true.)
          if( stat_type.le.3 )then
            call disp_err(nf90_put_att(ncid,varid,'units','kg'),.true.)
          else
            call disp_err(nf90_put_att(ncid,varid,'units','1'),.true.)
          endif
          pop_varname = trim(pop_varname)//'_profile'
          call disp_err(nf90_def_var(ncid,trim(pop_varname),nf90_double,(/zhid,timeid/),varid),.true.)
          call disp_err(nf90_put_att(ncid,varid,'_FillValue',pop_diag_missing),.true.)
          call disp_err(nf90_put_att(ncid,varid,'long_name', &
               'Vertical profile: '//trim(pop_diag_descriptions(stat_type))),.true.)
          call disp_err(nf90_put_att(ncid,varid,'population',trim(pop_diag_suffix(pop_type))),.true.)
          if( stat_type.le.3 )then
            call disp_err(nf90_put_att(ncid,varid,'units','kg m-3'),.true.)
          else
            call disp_err(nf90_put_att(ncid,varid,'units','1'),.true.)
          endif
        enddo
      enddo
      call disp_err(nf90_put_att(ncid,NF90_GLOBAL,'population_diagnostic_classes', &
           'total, pure A, pure B, mixed A+B; see variable time_meaning and long_name'),.true.)
      if( testcase.eq.17 )then
        call disp_err(nf90_put_att(ncid,NF90_GLOBAL,'population_components','A=sea salt; B=sulfate'),.true.)
      elseif( testcase.eq.3 )then
        call disp_err(nf90_put_att(ncid,NF90_GLOBAL,'population_components','A=marine/salt aerosol; B=dust'),.true.)
      else
        call disp_err(nf90_put_att(ncid,NF90_GLOBAL,'population_components','A=salt; B=unused'),.true.)
      endif
    endif

    if( drop_pop_diag.eq.1 ) call define_population_extra_nc(ncid,timeid,zhid,binsid)

    call disp_err( nf90_put_att(ncid,NF90_GLOBAL,'CM1 version',trim(cm1version)) , .true. )
    call disp_err( nf90_enddef(ncid=ncid) , .true. )

  ENDIF  allinfo2


  !---------------------------------------------------------------------
    ! Write data:

    time_index = nrec
    if( drop_pop_diag.eq.1 ) call write_population_extra_nc(ncid,time_index)

    call disp_err( nf90_inq_varid(ncid,'time',timeid) , .true. )
    call disp_err( nf90_put_var(ncid,timeid,rtime,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,'zh',zhid) , .true. )
    call disp_err( nf90_put_var(ncid,zhid,zhvec,(/1/)) , .true. )


    if( drop_pop_diag.eq.1 )then
      do stat_type=1,7
        do pop_type=1,4
          pop_varname = trim(pop_diag_names(stat_type))//trim(pop_diag_suffix(pop_type))
          call disp_err(nf90_inq_varid(ncid,trim(pop_varname),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_diag_domain(pop_type,stat_type),(/time_index/)),.true.)
          pop_varname = trim(pop_varname)//'_profile'
          call disp_err(nf90_inq_varid(ncid,trim(pop_varname),varid),.true.)
          call disp_err(nf90_put_var(ncid,varid,pop_diag_profile(:,pop_type,stat_type), &
               (/1,time_index/)),.true.)
        enddo
      enddo
    endif

    !!0th order
    call disp_err( nf90_inq_varid(ncid,"tnumpart",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tnumpart,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"tnummult",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tnummult,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"tnumaerosol",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tnumaerosol,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"tnumdrop",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tnumdrop,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"tmasspart",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tmasspart,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radsqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radsqr,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radmin",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radmin,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radmax",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radmax,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpsqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpsqr,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpmin",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpmin,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpmax",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpmax,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tfavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tfavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"qfavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,qfavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"prsavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,prsavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"rhoavg",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,rhoavg,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"num100",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,num100,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"num1000",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,num1000,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"u10_ssgf",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,u10_ssgf,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"num_destroyed",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,num_destroyed,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mass_destroyed",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,mass_destroyed,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mass_reentry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,mass_reentry,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"eng_reentry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,eng_reentry,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m1_reentry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m1_reentry,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m2_reentry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m2_reentry,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mass_evap",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,real(mass_evap),(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mass_dpten",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,real(mass_dpten),(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"eng_destroyed",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,eng_destroyed,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m1_destroyed",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m1_destroyed,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m2_destroyed",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m2_destroyed,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"num_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,num_injected,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mass_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,mass_injected,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"eng_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,eng_injected,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m1_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m1_injected,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m2_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m2_injected,(/time_index/)) , .true. )

    do count_type=1,3
      do pair_type=1,6
        call disp_err( nf90_inq_varid(ncid,trim(coal_count_names(count_type))//'_'// &
             coal_pair_names(pair_type),varid), .true. )
        call disp_err( nf90_put_var(ncid,varid,coal_by_pair(pair_type,count_type),(/time_index/)), .true. )
      enddo
    enddo

    call disp_err( nf90_inq_varid(ncid,"coal_pair_attempts",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_pair_attempts,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"coal_pair_successes",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_pair_successes,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"coal_collision_mult",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_collision_mult,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"coal_palpha_mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_palpha_mean,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"coal_palpha_max",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_palpha_max,(/time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"coal_gamtil_max",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,coal_gamtil_max,(/time_index/)) , .true. )

    !!1st order
    call disp_err( nf90_inq_varid(ncid,"numconc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,numconc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"sd_numconc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,sd_numconc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"massconc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,massconc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp1mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp1mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp2mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp2mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp3mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp3mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"uf1mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,uf1mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"uf2mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,uf2mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"uf3mean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,uf3mean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"usgsmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,usgsmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vsgsmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vsgsmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"wsgsmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,wsgsmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"sigm_smean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,sigm_smean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"fsmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,fsmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp1msqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp1msqr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp2msqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp2msqr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp3msqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp3msqr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m1src",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m1src,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m2src",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m2src,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"m3src",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,m3src,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpsrc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpsrc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"qvsrc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,qvsrc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"rhovsrc",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,rhovsrc,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tf",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tf,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"qf",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,qf,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"Tpmsqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,Tpmsqr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"radmsqr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,radmsqr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"qfsat",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,qfsat,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"qstarmean",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,qstarmean,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"kmoist",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,kmoist,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"mse",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,mse,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"wk",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,wk,(/1,time_index/)) , .true. )

    !!2nd order
    call disp_err( nf90_inq_varid(ncid,"multnumrz",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,multnumrz,(/1,1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"vp3meanrz",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,vp3meanrz,(/1,1,time_index/)) , .true. )


    !!Histograms
    call disp_err( nf90_inq_varid(ncid,"bins_radius",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,bins_radius,(/1/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"bins_radius_edge",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,bins_radius_edge,(/1/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"bins_restime",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,bins_restime,(/1/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"bins_restime_edge",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,bins_restime_edge,(/1/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_radius",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_radius,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_dry_radius",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_dry_radius,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_solver_failure_dry_radius",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_solver_failure_dry_radius_out, &
                                (/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dlogr",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dlogr,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dr_dry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dr_dry,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dlogr_dry",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dlogr_dry,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_radius10",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_radius10,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_restime",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_restime,(/1,1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_fallrad",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_fallrad,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"hist_dry_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,hist_dry_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"SSGF_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,ssgf_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"SSGF_dry_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,ssgf_dry_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dlogr_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dlogr_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"dN_dlogr_dry_injected",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,dN_dlogr_dry_injected,(/1,time_index/)) , .true. )

    call disp_err( nf90_inq_varid(ncid,"tnumpart_r",varid) , .true. )
    call disp_err( nf90_put_var(ncid,varid,tnumpart_r,(/1,time_index/)) , .true. )

    ! close file

    call disp_err( nf90_close(ncid) , .true. )

    ! all done

      if( myid.eq.0 ) print *,'  Leaving writedropdiag_nc '

   end subroutine writedropdiag_nc


#endif

!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      subroutine check_droplet_ownership(x3d,y3d,xf,yf,is_local, &
                                         neighbor,errcode)

      ! This subroutine will check if a droplet falls into this MPI region or not
      !     Exception case:
      !       - if droplet is on a tile boundary, let the eastmost/northmost tile own it
      !       - if droplet is on the northmost or eastmost boundary of the whole domain,
      !         let the MPI rank which inclues that boundary owns it
      !
      ! Optionally, this subroutine will also calculate which neighbor
      ! a droplet will move to.

      !$acc routine seq

      use input, only : ni,nj,ib,ie,jb,je,ngxy,nx,ny,dx,dy,mywest, &
                        mysw,mynw,myeast,myse,myne,mysouth,mynorth
      use constants, only : undefined_index

      implicit none

      real, intent(in) :: x3d, y3d
      real, dimension(ib:ie+1), intent(in) :: xf
      real, dimension(jb:je+1), intent(in) :: yf
      logical, intent(out) :: is_local
      integer, intent(out), optional :: neighbor, errcode

      ! Local variable

      is_local = .false.

      ! normal case: a droplet falls within the domain or
      !              on the westmost/southmost boundary
      if ( x3d .ge. xf(1) .and. x3d .le. xf(ni+1) .and. &
           y3d .ge. yf(1) .and. y3d .le. yf(nj+1) ) then
         is_local = .true.
      end if

      ! check optional input
      if ( present(neighbor) ) then
         if ( .not. present(errcode) ) then
            stop "neighbor is provided but errcode is not provided ..."
         end if
      end if
      if ( present(errcode) ) then
         if ( .not. present(neighbor) ) then
            stop "errcode is provided but neighbor is not provided ..."
         end if
      end if

      if ( present(neighbor) ) then
         if ( is_local ) then 
            neighbor = undefined_index
            return
         end if
         if ( x3d .lt. xf(1) .and. y3d .ge. yf(1) .and. &
              y3d .le. yf(nj+1) ) then
            if ( x3d .lt. xf(1)-dx*ni ) then
               errcode = 50
            end if
            neighbor = mywest
         else if ( x3d .lt. xf(1) .and. y3d .lt. yf(1) ) then
            if ( x3d .lt. xf(1)-dx*ni .or. y3d .lt. yf(1)-dy*nj ) then
               errcode = 50
            end if
            neighbor = mysw
         else if ( x3d .lt. xf(1) .and. y3d .gt. yf(nj+1) ) then
            if ( x3d .lt. xf(1)-dx*ni .or. y3d .gt. yf(nj+1)+dy*nj ) then
               errcode = 50
            end if
            neighbor = mynw
         else if ( x3d .gt. xf(ni+1) .and. y3d .ge. yf(1) .and. &
                   y3d .le. yf(nj+1) ) then
            if ( x3d .gt. xf(ni+1)+dx*ni ) then
               errcode = 50
            end if
            neighbor = myeast
         else if ( x3d .gt. xf(ni+1) .and. y3d .lt. yf(1) ) then
            if ( x3d .gt. xf(ni+1)+dx*ni .or. y3d .lt. yf(1)-dy*nj ) then
               errcode = 50
            end if
            neighbor = myse
         else if ( x3d .gt. xf(ni+1) .and. y3d .gt. yf(nj+1) ) then
            if ( x3d .gt. xf(ni+1)+dx*ni .or. y3d .gt. yf(nj+1)+dy*nj ) then
               errcode = 50
            end if
            neighbor = myne
         else if ( x3d .ge. xf(1) .and. x3d .le. xf(ni+1) .and. &
                   y3d .lt. yf(1) ) then
            if ( y3d .lt. yf(1)-dy*nj ) then
               errcode = 50
            end if
            neighbor = mysouth
         else if ( x3d .ge. xf(1) .and. x3d .le. xf(ni+1) .and. &
                   y3d .gt. yf(nj+1) ) then
            if ( y3d .gt. yf(nj+1)+dy*nj ) then
               errcode = 50
            end if
            neighbor = mynorth
         else
            ! This condition should never be entered
            errcode = 12345
         end if     ! if statement for neighbor check
      end if        ! if "neighbor" is present

      end subroutine check_droplet_ownership

!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
!ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

recursive subroutine quicksort(a, first, last)
     implicit none
  integer  a(:), x, t
  integer first, last
  integer i, j

  x = a( (first+last) / 2 )
  i = first
  j = last
  do
     do while (a(i) < x)
        i=i+1
     end do
     do while (x < a(j))
        j=j-1
     end do
     if (i >= j) exit
     t = a(i);  a(i) = a(j);  a(j) = t
     i=i+1
     j=j-1
  end do
  if (first < i-1) call quicksort(a, first, i-1)
  if (j+1 < last)  call quicksort(a, j+1, last)
end subroutine quicksort


  END MODULE droplet_module
