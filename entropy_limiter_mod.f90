! =============================================================================
! >>> Limiting Method Using a Local Minimum Entropy Principal <<<
!
!  >> Procedure:
!     1 - Calculate minimum entropy bounds by taking the min on an element &
!         face neighbors
!     2 - Update the solution (No entropy-related source terms[reactions])
!     3 - Limit to enforce thermodynamic positivity (need valid rho, P)
!     4 - Limit to enforce the local entropy principal
!     5 - Add contribution from entropy-related source terms (chem. reactions)
!     6 - Additional positivity limiter for good luck
!
!  >> Input Options:
!     1 - entropy_limiter%Option = 0 (Off) / 1 (Flat) / 2 (ScaledFilter)
!         >> ScaledFilter uses Limiter_Filter_Option (auto-falls back to Flat
!            if Limiter_Filter_Option == 0)
!
!     2 - entropy_limiter%Interpolant = 0-4
!         >> How damping ratio is calculated, probably doesn't matter, use 0
!
!     3 - entropy_limiter%Tolerance = [real(wp)]
!         >> Relax the entropy limit to lower dissipation
!
!     4 - entropy_limiter%Check_Faces = T/F
!         >> Whether to include face points in damping ratio calculation
!
!     5 - entropy_limiter%Check_Nodes = T/F
!         >> Whether to include cell node points (via interp_cv_to_nodepts)
!
!     6 - entropy_limiter%Check_Global = T/F  !!! NOT IMPLEMENTED > global min
!
!     7 - entropy_limiter%Jump_Gating = T/F, Jump_Tol = [real(wp)]
!         >> Skip smooth cells where all interior face pressure jumps are
!            below Jump_Tol
!
!  << Output:  output_marker_variables = T
!     - outputs entropy limiter filter strength per stage
!     - outputs local minimum entropy limit after the last stage
!
! =============================================================================
module entropy_limiter_mod
  !.. Use Statements ..
  use module_kind_types, global_debug_timer =>      debug_timer, &
                    pure_global_debug_timer => pure_debug_timer
  !
  use eqn_idx_mod, only : nec,nmx,nmy,nmz,nmb,nme,nee,nq
  use eqn_idx_mod, only : ncs,npres,ntemp,ng
  !
  use ovar, only : force_nd_subroutines
  use ovar, only : entropy_limiter
  !
  implicit none
  !
  private
  !
  real(wp), save, public, allocatable, dimension(:) :: entropy_minimum
  !.. Module Arrays ..
  real(wp),     save, allocatable, dimension(:)     :: entropy_sp
  real(wp),     save, allocatable, dimension(:)     :: entropy_fp
  real(wp),     save, allocatable, dimension(:)     :: cell_ave_entropy
  logical(ldk), save, allocatable, dimension(:)     :: bad_cell_ws
  logical(ldk), save, allocatable, dimension(:)     :: troubled_cell_ws
  real(wp),     save, allocatable, dimension(:,:)   :: usp_filtered_ws
  real(wp),     save, allocatable, dimension(:,:)   :: usp_temp_ws
  real(wp),     save, allocatable, dimension(:,:,:) :: ufp_filtered_ws
  real(wp),     save, allocatable, dimension(:,:,:) :: ufp_temp_ws
  real(wp),     save, allocatable, dimension(:)     :: smin_tmp_ws
  !
  !.. Public Procedures ..
  public :: perform_entropy_limiting
  public :: update_parallel_entropy_bounds
  public :: calculate_entropy_bounds
  !
  !.. Private Procedures ..
  private :: compute_entropy_badness
  private :: compute_scaled_filter_strength
  private :: cell_has_pressure_jump
  private :: recover_filtered_positivity
  private :: calculate_entropy_1p
  !
contains
!
!###############################################################################
!###############################################################################
!###############################################################################
!
subroutine perform_entropy_limiting(nst)
  !> Carries out a limiting procedure based on a local minimum entropy
  !
  !> Zhang-Shu entropy limiting
  !> Dzanic, Trojak, Witherden stuff n things
  !
  !.. Use Statements ..
  use geomvar_mod,  only : ncell,cell,face,n_solpts,n_flxpts,n_bnd_flxpts
  use ovar,         only : rhoref, aref, gam, positivity, Limiter_Filter_Option
  use flux_mod,     only : interp_cv_to_flxpts
  use mlp_mod,      only : interp_cv_to_nodepts
  use cell_ave_mod, only : allocate_cell_ave, deallocate_cell_ave, &
                           compute_cell_ave_sol, cell_ave_sol, cell_ave_gp, &
                           cell_ave_is_allocated
  use limiters_mod, only : apply_filter_limiter_to_usp
  use flowvar_mod,  only : scaled_marker, get_marker_index, nmarker
  use flowvar_mod,  only : usp,gpsp,faceusp,facegpsp
  use flowvar_mod,  only : entropy_limiter_strength, entropy_jump_marker
  use thermo_mod,   only : update_thermo_properties, update_mixture_density
  use eqn_idx_mod,  only : ngamm
  !
  !.. Arguments ..
  integer,     intent(in)    :: nst
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "perform_entropy_limiting"
  integer,          parameter :: maxNP = 8  ! Max node points per cell
  !
  !.. Local Scalars ..
  integer       :: n,n0,n1,n2,ic,midx,nn,imarker,num_cell_nodes
  integer       :: nf,sf,f1,f2,ncf,nfp
  real(wp)      :: badness, filter_strength, fssp
  real(wp)      :: g_pt, node_entropy, dens_lim, u_lim
  logical(lk)   :: bad_entropy, any_bad_cell
  !
  integer :: entropy_filter_type,ierr
  !
  !.. Local Arrays ..
  real(wp) :: gp_filtered(1:ng)
  real(wp) :: cell_nodeusp(1:maxNP,1:nq)
  real(wp) :: cell_nodegpsp(1:maxNP,1:ng)
  real(wp) :: cell_nodeusp_filt(1:maxNP,1:nq)
  !
continue
  !
  entropy_filter_type = entropy_limiter%Option
  !
  ! Make sure we immediately return without doing
  ! anything if entropy limiting is not turned on.
  if (entropy_filter_type == ENTLIM_OPT__OFF) return
  !
  ! Auto-fallback to Flat Zhang-Shu scaling if ScaledFilter was requested
  ! without an active modal limiter filter.
  if (entropy_filter_type == ENTLIM_OPT__ScaledFilter .and. &
      Limiter_Filter_Option == 0) then
    entropy_filter_type = ENTLIM_OPT__Flat
  end if
  !
  call debug_timer(entering_procedure,pname)
  !
  ! Allocate the array storing the amount of limiting occurring
  !
  if (.not. allocated(entropy_limiter_strength)) then
    allocate ( entropy_limiter_strength(1:ncell,1:nmarker) , source=zero , &
               stat=ierr , errmsg=error_message )
    call alloc_error(pname,"entropy_limiter_strength",1,__LINE__,__FILE__, &
                     ierr,error_message)
    !$ACC UPDATE DEVICE(entropy_limiter_strength)
  end if
  imarker = get_marker_index(nst)
  midx    = imarker
  entropy_limiter_strength(:,imarker) = zero
  !
  ! Allocate and reset the jump-gating troubled-cell marker when enabled
  !
  if (entropy_limiter%Jump_Gating) then
    if (.not. allocated(entropy_jump_marker)) then
      allocate ( entropy_jump_marker(1:ncell,1:nmarker) , source=zero , &
                 stat=ierr , errmsg=error_message )
      call alloc_error(pname,"entropy_jump_marker",1,__LINE__,__FILE__, &
                       ierr,error_message)
      !$ACC UPDATE DEVICE(entropy_jump_marker)
    end if
    entropy_jump_marker(:,imarker) = zero
  end if
  !
  if (allocated(bad_cell_ws)) then
    if (size(bad_cell_ws) /= ncell) then
      deallocate ( bad_cell_ws , stat=ierr , errmsg=error_message )
      call alloc_error(pname,"bad_cell_ws",2,__LINE__,__FILE__,ierr,error_message)
    end if
  end if
  if (.not. allocated(bad_cell_ws)) then
    allocate ( bad_cell_ws(1:ncell) , stat=ierr , errmsg=error_message )
    call alloc_error(pname,"bad_cell_ws",1,__LINE__,__FILE__,ierr,error_message)
  end if
  bad_cell_ws(1:ncell) = fals
  !
  !>>  Make sure needed arrays are allocated
  !
  if (allocated(cell_ave_entropy)) then
    if (size(cell_ave_entropy) /= ncell) then
      deallocate ( cell_ave_entropy , stat=ierr , errmsg=error_message )
      call alloc_error(pname,"cell_ave_entropy",2,__LINE__,__FILE__,ierr,error_message)
    end if
  end if
  if (.not. allocated(cell_ave_entropy)) then
    allocate ( cell_ave_entropy(1:ncell) , source=one , &
               stat=ierr , errmsg=error_message )
    call alloc_error(pname,"cell_ave_entropy",1,__LINE__,__FILE__,ierr,error_message)
    !$ACC UPDATE DEVICE(cell_ave_entropy)
  end if
  !
  if (.not. allocated(scaled_marker)) then
    allocate ( scaled_marker(1:ncell,1:nmarker) , source=one )
    !$ACC UPDATE DEVICE(scaled_marker)
  end if
  !
  if (positivity%Option == POSLIM_OPT__OFF) then
    ! If we are not using the positivity preservation limiter,
    ! refresh thermo at solution points and faces first.
    call update_thermo_properties(1,n_solpts,usp,gpsp, &
                                  loc="cell",caller_name=pname)
    if (entropy_limiter%Check_Faces .or. entropy_limiter%Jump_Gating) then
      call interp_cv_to_flxpts(999,nst,cv_only=true)
      call update_thermo_properties(1,n_flxpts, &
                                    faceusp(:,:,1),facegpsp(:,:,1), &
                                    loc="face",caller_name=pname)
      if (n_flxpts > n_bnd_flxpts) then
        call update_thermo_properties(n_bnd_flxpts+1,n_flxpts, &
                                      faceusp(:,:,2),facegpsp(:,:,2), &
                                      loc="face",caller_name=pname)
      end if
    end if
  end if
  !
  ! Reuse cell_ave_sol / cell_ave_gp from positivity_preserving_limiter when
  ! active (cell_ave_is_allocated > 0); otherwise activate and compute them here.
  ! NOTE: cell_ave_sol remains persistently allocated across stages, so we MUST
  !       test cell_ave_is_allocated rather than allocated(cell_ave_sol) to
  !       avoid reusing stale averages when Positivity%Option == 0.
  if (cell_ave_is_allocated == 0) then
    call allocate_cell_ave()
    call compute_cell_ave_sol()
  end if
  !
  ! > Get entropy at every solpt and facepoint
  ! entropycalculation
  ! SETH : MAKE A SUBROUTINE TO COMPUTE ENTROPY OVER A LOOP OF POINTS
  if (ncs == 0) then
    entropy_sp(1:n_solpts) = gpsp(1:n_solpts,npres) * &
                             (usp(1:n_solpts,nec)**(-gam))
  else
    entropy_sp(1:n_solpts) = gpsp(1:n_solpts,npres) * &
                             (usp(1:n_solpts,nec)**(-gpsp(1:n_solpts,ngamm)))
  end if
  !
  if (entropy_limiter%Check_Faces) then
    !SETH: CHANGE THIS TO JUST DO ONE BIG LOOP OVER ALL FACE POINTS
    !      INSTEAD OF OVER CELLS AND THEN OVER FACE POINTS OF EACH CELL
    do ic = 1,ncell
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        ! over the face points
        if (ncs == 0) then
          entropy_fp(f1:f2) = facegpsp(f1:f2,npres,sf) * &
                              (faceusp(f1:f2,nec,sf)**(-gam))
        else
          entropy_fp(f1:f2) = facegpsp(f1:f2,npres,sf) * &
                              (faceusp(f1:f2,nec,sf)**(-facegpsp(f1:f2,ngamm,sf)))
        end if
      end do
    end do
  end if
  !
  ! -----------------------------------
  ! >>> LOOP TO CHECK FOR BAD CELLS <<<
  ! -----------------------------------
  any_bad_cell = fals
  cellloop : do ic = 1,ncell
    !
    ! Optional pressure-jump gating: skip smooth cells where all interior
    ! (and MPI partition) face pressure jumps are below Jump_Tol
    if (entropy_limiter%Jump_Gating) then
      if (.not. cell_has_pressure_jump(ic, entropy_limiter%Jump_Tol)) then
        cycle cellloop
      end if
      entropy_jump_marker(ic,imarker) = one
    end if
    !
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    do n = n1,n2
      !
      bad_entropy = entropy_sp(n) < entropy_minimum(ic)
      !
      ! Skip rest of cell if we know it needs limiting
      if (bad_entropy) then
        bad_cell_ws(ic) = true
        any_bad_cell = true
        cycle cellloop
      end if
    end do
    !
    if (entropy_limiter%Check_Faces) then
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        ! over the face points
        ! SETH: PROBABLY DONT NEED THE "bad_entropy .or." PART SINCE WE ARE
        !       CYCLING TO THE NEW CELL AS SOON AS BAD_ENTROPY IS TRUE.
        bad_entropy = any(entropy_fp(f1:f2) < entropy_minimum(ic))
        !
        ! Skip rest of cell if we know it needs limiting
        if (bad_entropy) then
          bad_cell_ws(ic) = true
          any_bad_cell = true
          cycle cellloop
        end if
      end do
    end if
    !
    if (entropy_limiter%Check_Nodes) then
      num_cell_nodes = size(cell(ic)%node)
      n0 = cell(ic)%beg_sp - 1
      call interp_cv_to_nodepts(cell(ic), n0, usp, cell_nodeusp)
      if (ncs > 0) then
        call update_mixture_density(1, num_cell_nodes, cell_nodeusp)
      end if
      do nn = 1,num_cell_nodes
        if (cell_nodeusp(nn,nec) <= zero) then
          bad_cell_ws(ic) = true
          any_bad_cell = true
          cycle cellloop
        end if
      end do
      call update_thermo_properties(1, num_cell_nodes, &
                                    cell_nodeusp, cell_nodegpsp, &
                                    loc='node', caller_name=pname)
      do nn = 1,num_cell_nodes
        if (cell_nodegpsp(nn,npres) <= zero) then
          bad_cell_ws(ic) = true
          any_bad_cell = true
          cycle cellloop
        end if
        if (ncs == 0) then
          g_pt = gam
        else
          g_pt = cell_nodegpsp(nn,ngamm)
        end if
        node_entropy = cell_nodegpsp(nn,npres) * (cell_nodeusp(nn,nec)**(-g_pt))
        if (node_entropy < entropy_minimum(ic)) then
          bad_cell_ws(ic) = true
          any_bad_cell = true
          cycle cellloop
        end if
      end do
    end if
    !
  end do cellloop
  !
  ! Early exit if no cells require entropy limiting
  if (.not. any_bad_cell) then
    call deallocate_cell_ave()
    call debug_timer(leaving_procedure,pname)
    return
  end if
  !
  ! ---------------------------------
  ! >>> GET CELL AVERAGED ENTROPY <<<
  ! ---------------------------------
  do ic = 1,ncell
    if (.not. bad_cell_ws(ic)) cycle
    ! entropycalculation
    if (ncs == 0) then
      g_pt = gam
    else
      g_pt = cell_ave_gp(ic,ngamm)
    end if
    cell_ave_entropy(ic) = cell_ave_gp(ic,npres) * &
                           (cell_ave_sol(ic,nec)**(-g_pt))
  end do
  !
  ! -------------------------------
  ! >>> GET FILTERED QUANTITIES <<<
  ! -------------------------------
  if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
    !
    ! Ensure persistent ScaledFilter workspace arrays are allocated
    if (allocated(usp_filtered_ws)) then
      if (size(usp_filtered_ws,dim=1) /= n_solpts .or. &
          size(usp_filtered_ws,dim=2) /= nq) then
        deallocate ( usp_filtered_ws , stat=ierr , errmsg=error_message )
        call alloc_error(pname,"usp_filtered_ws",2,__LINE__,__FILE__,ierr,error_message)
      end if
    end if
    if (.not. allocated(usp_filtered_ws)) then
      allocate ( usp_filtered_ws(1:n_solpts,1:nq) , stat=ierr , errmsg=error_message )
      call alloc_error(pname,"usp_filtered_ws",1,__LINE__,__FILE__,ierr,error_message)
    end if
    !
    if (allocated(troubled_cell_ws)) then
      if (size(troubled_cell_ws) /= ncell) then
        deallocate ( troubled_cell_ws , stat=ierr , errmsg=error_message )
        call alloc_error(pname,"troubled_cell_ws",2,__LINE__,__FILE__,ierr,error_message)
      end if
    end if
    if (.not. allocated(troubled_cell_ws)) then
      allocate ( troubled_cell_ws(1:ncell) , stat=ierr , errmsg=error_message )
      call alloc_error(pname,"troubled_cell_ws",1,__LINE__,__FILE__,ierr,error_message)
    end if
    !
    ! Compute the reference modal-filtered solution in bad cells
    usp_filtered_ws(1:n_solpts,1:nq) = usp(1:n_solpts,1:nq)
    troubled_cell_ws(1:ncell)        = bad_cell_ws(1:ncell)
    !
    gp_filtered(1:ng) = zero
    !
    scaled_marker(:,midx) = one
    call apply_filter_limiter_to_usp(troubled_cell_ws,usp_filtered_ws)
    scaled_marker(:,midx) = zero
    !
    if (entropy_limiter%Check_Faces) then
      !
      if (allocated(usp_temp_ws)) then
        if (size(usp_temp_ws,dim=1) /= n_solpts .or. &
            size(usp_temp_ws,dim=2) /= nq) then
          deallocate ( usp_temp_ws , stat=ierr , errmsg=error_message )
          call alloc_error(pname,"usp_temp_ws",2,__LINE__,__FILE__,ierr,error_message)
        end if
      end if
      if (.not. allocated(usp_temp_ws)) then
        allocate ( usp_temp_ws(1:n_solpts,1:nq) , stat=ierr , errmsg=error_message )
        call alloc_error(pname,"usp_temp_ws",1,__LINE__,__FILE__,ierr,error_message)
      end if
      !
      if (allocated(ufp_filtered_ws)) then
        if (size(ufp_filtered_ws,dim=1) /= n_flxpts .or. &
            size(ufp_filtered_ws,dim=2) /= nq .or. &
            size(ufp_filtered_ws,dim=3) /= 2) then
          deallocate ( ufp_filtered_ws , stat=ierr , errmsg=error_message )
          call alloc_error(pname,"ufp_filtered_ws",2,__LINE__,__FILE__,ierr,error_message)
        end if
      end if
      if (.not. allocated(ufp_filtered_ws)) then
        allocate ( ufp_filtered_ws(1:n_flxpts,1:nq,1:2) , stat=ierr , errmsg=error_message )
        call alloc_error(pname,"ufp_filtered_ws",1,__LINE__,__FILE__,ierr,error_message)
      end if
      !
      if (allocated(ufp_temp_ws)) then
        if (size(ufp_temp_ws,dim=1) /= n_flxpts .or. &
            size(ufp_temp_ws,dim=2) /= nq .or. &
            size(ufp_temp_ws,dim=3) /= 2) then
          deallocate ( ufp_temp_ws , stat=ierr , errmsg=error_message )
          call alloc_error(pname,"ufp_temp_ws",2,__LINE__,__FILE__,ierr,error_message)
        end if
      end if
      if (.not. allocated(ufp_temp_ws)) then
        allocate ( ufp_temp_ws(1:n_flxpts,1:nq,1:2) , stat=ierr , errmsg=error_message )
        call alloc_error(pname,"ufp_temp_ws",1,__LINE__,__FILE__,ierr,error_message)
      end if
      !
      !SETH: SHOULD PROBABLY ADD USP AND FACEUSP AS INPUTS TO
      !      INTERP_CV_TO_FLXPTS TO PREVENT HAVING TO SWAP ARRAYS LIKE THIS.
      usp_temp_ws(1:n_solpts,1:nq)       = usp(1:n_solpts,1:nq)
      ufp_temp_ws(1:n_flxpts,1:nq,1:2)   = faceusp(1:n_flxpts,1:nq,1:2)
      ! Get facepoints from filtered solution
      usp(1:n_solpts,1:nq)               = usp_filtered_ws(1:n_solpts,1:nq)
      call interp_cv_to_flxpts(999,nst,cv_only=true)
      !
      ufp_filtered_ws(1:n_flxpts,1:nq,1:2) = faceusp(1:n_flxpts,1:nq,1:2)
      faceusp(1:n_flxpts,1:nq,1:2)         = ufp_temp_ws(1:n_flxpts,1:nq,1:2)
      usp(1:n_solpts,1:nq)                 = usp_temp_ws(1:n_solpts,1:nq)
      !
    end if
    !
    ! Stage 1 of 2-stage positivity-guarded homotopy:
    ! Verify modal-filtered state positivity (density, species, internal energy)
    ! and recover positivity along u_filt -> u_ave if violated.
    dens_lim = max(eps12, positivity%Density_Limit / rhoref)
    u_lim    = max(eps12, positivity%Pressure_Limit / (rhoref*aref*aref))
    !
    do ic = 1,ncell
      if (.not. bad_cell_ws(ic)) cycle
      n1 = cell(ic)%beg_sp
      n2 = cell(ic)%end_sp
      if (entropy_limiter%Check_Faces) then
        call recover_filtered_positivity(ic, n1, n2, true, &
                                         entropy_limiter%Check_Nodes, &
                                         cell_ave_sol(ic,1:nq), &
                                         usp_filtered_ws, dens_lim, u_lim, &
                                         ufp_filt=ufp_filtered_ws)
      else
        call recover_filtered_positivity(ic, n1, n2, fals, &
                                         entropy_limiter%Check_Nodes, &
                                         cell_ave_sol(ic,1:nq), &
                                         usp_filtered_ws, dens_lim, u_lim)
      end if
    end do
    !
  end if
  !
  ! -------------------------------
  ! >>> LOOP TO LIMIT BAD CELLS <<<
  ! -------------------------------
  cells_of_grid: &
  do ic = 1,ncell
    if (.not. bad_cell_ws(ic)) cycle
    !
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    ! >>> badness = point local damping ratio needed to meet limit
    !       closer to zero => more bad...
    !
    if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
      filter_strength = zero   ! weakest = no filter applied
    else ! entropy_filter_type = ENTLIM_OPT__Flat
      filter_strength = one    ! weakest = no damping of H-O modes
    end if
    !
    ! -------------------------------------------------------------------------
    ! >>>           Find filter strength for solution points                <<<
    ! -------------------------------------------------------------------------
    !
    points_of_cell_loop: &
    do n = n1,n2
      !
      bad_entropy = entropy_sp(n) < entropy_minimum(ic)
      !
      if (.not. bad_entropy) then
        cycle  ! cell is bad but not this particular point
      end if
      !
      if (ncs == 0) then
        g_pt = gam
      else
        g_pt = gpsp(n,ngamm)
      end if
      !
      badness = compute_entropy_badness(entropy_sp(n), usp(n,nec), g_pt, &
                                        cell_ave_entropy(ic), &
                                        cell_ave_sol(ic,nec), &
                                        entropy_minimum(ic), &
                                        entropy_limiter%Interpolant)
      !
      if (entropy_filter_type == ENTLIM_OPT__Flat) then
        ! If we're doing scaling that is equiv to Zhang and Shu
        filter_strength = min(filter_strength, badness)
      else if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
        fssp = compute_scaled_filter_strength(entropy_sp(n), badness, &
                                              cell_ave_entropy(ic), &
                                              usp_filtered_ws(n,1:nq), &
                                              gp_filtered, pname)
        filter_strength = max(fssp, filter_strength)
      end if
      !
    end do points_of_cell_loop
    !
    ! -------------------------------------------------------------------------
    ! >>>           Find filter strength for face points                    <<<
    ! -------------------------------------------------------------------------
    !
    if (entropy_limiter%Check_Faces) then
      points_of_cell_face_loop: &
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        do nfp = f1,f2
          !
          bad_entropy = entropy_fp(nfp) < entropy_minimum(ic)
          !
          if (.not. bad_entropy) then
            cycle  ! cell is bad but not this particular point
          end if
          !
          if (ncs == 0) then
            g_pt = gam
          else
            g_pt = facegpsp(nfp,ngamm,sf)
          end if
          !
          badness = compute_entropy_badness(entropy_fp(nfp), faceusp(nfp,nec,sf), &
                                            g_pt, cell_ave_entropy(ic), &
                                            cell_ave_sol(ic,nec), &
                                            entropy_minimum(ic), &
                                            entropy_limiter%Interpolant)
          !
          if (entropy_filter_type == ENTLIM_OPT__Flat) then
            filter_strength = min(filter_strength, badness)
          else if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
            fssp = compute_scaled_filter_strength(entropy_fp(nfp), badness, &
                                                  cell_ave_entropy(ic), &
                                                  ufp_filtered_ws(nfp,1:nq,sf), &
                                                  gp_filtered, pname)
            filter_strength = max(fssp, filter_strength)
          end if
          !
        end do
      end do points_of_cell_face_loop
    end if
    !
    ! -------------------------------------------------------------------------
    ! >>>           Find filter strength for node points                    <<<
    ! -------------------------------------------------------------------------
    !
    if (entropy_limiter%Check_Nodes) then
      num_cell_nodes = size(cell(ic)%node)
      n0 = cell(ic)%beg_sp - 1
      call interp_cv_to_nodepts(cell(ic), n0, usp, cell_nodeusp)
      if (ncs > 0) then
        call update_mixture_density(1, num_cell_nodes, cell_nodeusp)
      end if
      if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
        call interp_cv_to_nodepts(cell(ic), n0, usp_filtered_ws, cell_nodeusp_filt)
        if (ncs > 0) then
          call update_mixture_density(1, num_cell_nodes, cell_nodeusp_filt)
        end if
      end if
      !
      points_of_cell_node_loop: &
      do nn = 1,num_cell_nodes
        if (cell_nodeusp(nn,nec) <= zero) then
          if (entropy_filter_type == ENTLIM_OPT__Flat) then
            filter_strength = zero
          else
            filter_strength = two
          end if
          exit points_of_cell_node_loop
        end if
        call update_thermo_properties(cell_nodeusp(nn,1:nq), &
                                      cell_nodegpsp(nn,1:ng), pname)
        if (cell_nodegpsp(nn,npres) <= zero) then
          if (entropy_filter_type == ENTLIM_OPT__Flat) then
            filter_strength = zero
          else
            filter_strength = two
          end if
          exit points_of_cell_node_loop
        end if
        if (ncs == 0) then
          g_pt = gam
        else
          g_pt = cell_nodegpsp(nn,ngamm)
        end if
        node_entropy = cell_nodegpsp(nn,npres) * (cell_nodeusp(nn,nec)**(-g_pt))
        if (node_entropy >= entropy_minimum(ic)) cycle
        !
        badness = compute_entropy_badness(node_entropy, cell_nodeusp(nn,nec), &
                                          g_pt, cell_ave_entropy(ic), &
                                          cell_ave_sol(ic,nec), &
                                          entropy_minimum(ic), &
                                          entropy_limiter%Interpolant)
        !
        if (entropy_filter_type == ENTLIM_OPT__Flat) then
          filter_strength = min(filter_strength, badness)
        else if (entropy_filter_type == ENTLIM_OPT__ScaledFilter) then
          fssp = compute_scaled_filter_strength(node_entropy, badness, &
                                                cell_ave_entropy(ic), &
                                                cell_nodeusp_filt(nn,1:nq), &
                                                gp_filtered, pname)
          filter_strength = max(fssp, filter_strength)
        end if
      end do points_of_cell_node_loop
    end if
    !
    ! -------------------------------------------
    ! >>> APPLY FILTER WITH COMPUTED STRENGTH <<<
    ! -------------------------------------------
    !
    if (entropy_filter_type == ENTLIM_OPT__Flat) then
      filter_strength = min(max(zero,filter_strength),one)
      !
      do n = n1,n2
        usp(n,:) = filter_strength * (usp(n,:) - cell_ave_sol(ic,:)) &
                                               + cell_ave_sol(ic,:)
      end do
      !
      entropy_limiter_strength(ic,imarker) = one - filter_strength
      !
    else ! filter == ENTLIM_OPT__ScaledFilter
      filter_strength = max(min(two,filter_strength),zero)
      !
      if (filter_strength <= one) then
        ! 0 <= fs <= 1: blend u -> u_safe
        do n = n1,n2
          usp(n,:) = (one - filter_strength)*usp(n,:) + &
                     filter_strength*usp_filtered_ws(n,:)
        end do
      else ! 1 < fs <= 2: blend u_safe -> u_ave
        do n = n1,n2
          usp(n,:) = (two - filter_strength) * &
                     (usp_filtered_ws(n,:) - cell_ave_sol(ic,:)) + &
                     cell_ave_sol(ic,:)
        end do
      end if
      !
      entropy_limiter_strength(ic,imarker) = filter_strength
      !
    end if ! Filter IF
    !
    ! Update solution point thermo and entropy for limited cells
    call update_thermo_properties(n1,n2,usp,gpsp,loc="cell",caller_name=pname)
    !
    ! SETH : MAKE A SUBROUTINE TO COMPUTE ENTROPY OVER A LOOP OF POINTS
    ! entropycalculation
    if (ncs == 0) then
      entropy_sp(n1:n2) = gpsp(n1:n2,npres) * (usp(n1:n2,nec)**(-gam))
    else
      entropy_sp(n1:n2) = gpsp(n1:n2,npres) * &
                          (usp(n1:n2,nec)**(-gpsp(n1:n2,ngamm)))
    end if
    !
  end do cells_of_grid
  !
  if (entropy_limiter%Check_Faces) then
    call interp_cv_to_flxpts(999,nst,cv_only=true)
    do ic = 1,ncell
      if (.not. bad_cell_ws(ic)) cycle
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        call update_thermo_properties(f1,f2, &
                                      faceusp(:,:,sf),facegpsp(:,:,sf), &
                                      loc="face",caller_name=pname)
        ! over the face points
        if (ncs == 0) then
          entropy_fp(f1:f2) = facegpsp(f1:f2,npres,sf) * &
                              (faceusp(f1:f2,nec,sf)**(-gam))
        else
          entropy_fp(f1:f2) = facegpsp(f1:f2,npres,sf) * &
                              (faceusp(f1:f2,nec,sf)**(-facegpsp(f1:f2,ngamm,sf)))
        end if
      end do
    end do
  end if
  ! SETH: NEED TO RECOMPUTE ENTROPY_SP AND ENTROPY_FP AT THE END OF STABILIZE_USP
  !       JUST ADD THE IS_CURRENT CRAP
  !
  call deallocate_cell_ave()
  !
  call debug_timer(leaving_procedure,pname)
  !
end subroutine perform_entropy_limiting
!
!###############################################################################
!###############################################################################
!###############################################################################
!
pure function compute_entropy_badness(s_pt, rho_pt, gam_pt, s_ave, rho_ave, &
                                      s_min, interp_opt) result(badness)
  !> Compute the point-local Zhang-Shu damping ratio (badness in [0,1])
  !> needed to satisfy the minimum entropy bound s_min.
  !
  !.. Formal Arguments ..
  real(wp), intent(in) :: s_pt, rho_pt, gam_pt, s_ave, rho_ave, s_min
  integer,  intent(in) :: interp_opt
  real(wp)             :: badness
  !
  !.. Local Scalars ..
  real(wp) :: s_delta, rrat, denom, badsp
  !
continue
  !
  select case (interp_opt)
    case (ENTLIM_FUN__Linear)
      ! standard linear interpolant
      s_delta = s_ave - s_min
      denom   = s_pt - s_min
      denom   = denom + sign(eps12, denom)
      badsp   = s_delta / denom
      !
    case (ENTLIM_FUN__DensityWeighted)
      ! Density weighted interpolant
      s_delta = rho_ave * (s_ave - s_min)
      denom   = s_delta - rho_pt * (s_pt - s_min)
      denom   = denom + sign(eps12, denom)
      badsp   = s_delta / denom
      !
    case (ENTLIM_FUN__LogScaled)
      ! Totally obvious formula which adds some extra concavity to the interpolant fxn
      ! NOTE: these equations probably merit some kind of explanation either here or in docs
      s_delta = log(max(eps12, s_ave) / max(eps12, s_min))
      denom   = log(max(eps12, s_ave) / max(eps12, s_pt))
      denom   = denom + sign(eps12, denom)
      badsp   = s_delta / denom
      !
    case (ENTLIM_FUN__LogScaledPade)
      ! Pade approx (log scaled using an approximation for the log function)
      s_delta = (s_ave - s_min) / max(eps12, s_ave - s_pt)
      badsp   = s_delta * (s_ave + s_pt) / max(eps12, s_ave + s_min)
      !
    case default ! (ENTLIM_FUN__LinearLvIhme)
      ! entropy bounded dg scheme for euler eqns - Lv, Ihme - plus some algebra
      ! if rrat == 1, it should reproduce ENTLIM_FUN__Linear
      ! if rrat <  1, it will add more dissipation
      s_delta = s_pt - s_min
      rrat    = (rho_ave / max(eps12, rho_pt))**gam_pt
      denom   = s_delta - rrat * (s_ave - s_min)
      denom   = denom + sign(eps12, denom)
      badsp   = s_delta / denom
      !
  end select
  !
  badness = min(max(badsp, zero), one)
  !
end function compute_entropy_badness
!
!###############################################################################
!###############################################################################
!###############################################################################
!
function compute_scaled_filter_strength(s_pt, badness, s_ave, u_filt_pt, &
                                        gp_filt, pname) result(fssp)
  !> Stage 2 of 2-stage positivity-guarded homotopy for ENTLIM_OPT__ScaledFilter:
  !> Translate point badness to filter strength fssp in [0, 2] along the
  !> piecewise homotopy u -> u_safe (0..1) -> u_ave (1..2).
  !
  use thermo_mod, only : update_thermo_properties
  !
  !.. Formal Arguments ..
  real(wp),         intent(in)    :: s_pt, badness, s_ave
  real(wp),         intent(inout) :: u_filt_pt(:)
  real(wp),         intent(inout) :: gp_filt(:)
  character(len=*), intent(in)    :: pname
  real(wp)                        :: fssp
  !
  !.. Local Scalars ..
  real(wp) :: sol_ave_jump, fil_ave_jump, target_jump, denom, entropy_filtered
  !
continue
  !
  sol_ave_jump = s_pt - s_ave
  target_jump  = badness * sol_ave_jump
  !
  ! Evaluate thermo and entropy of the positivity-guarded filtered state u_safe
  call update_thermo_properties(u_filt_pt, gp_filt, pname)
  call calculate_entropy_1p(u_filt_pt, gp_filt, entropy_filtered)
  fil_ave_jump = entropy_filtered - s_ave
  !
  if (fil_ave_jump >= target_jump) then
    ! Stage 2a: u_safe satisfies the target entropy; blend u -> u_safe (fssp in [0,1])
    denom = sol_ave_jump - fil_ave_jump
    denom = denom + sign(eps12, denom)
    fssp  = (one - badness) * sol_ave_jump / denom
    fssp  = min(one, max(zero, fssp))
  else
    ! Stage 2b: u_safe still violates target entropy; blend u_safe -> u_ave (fssp in [1,2])
    if (fil_ave_jump >= -eps12) then
      fssp = two
    else
      denom = fil_ave_jump + sign(eps12, fil_ave_jump)
      fssp  = (two * fil_ave_jump - target_jump) / denom
      fssp  = min(two, max(one, fssp))
    end if
  end if
  !
end function compute_scaled_filter_strength
!
!###############################################################################
!###############################################################################
!###############################################################################
!
pure function cell_has_pressure_jump(ic, jump_tol) result(has_jump)
  !> Returns true if any interior or MPI-partition face of cell ic has a
  !> relative pressure jump |p_L - p_R| / (0.5*(|p_L| + |p_R|)) >= jump_tol.
  !
  use geomvar_mod, only : cell, face, bface, nfbnd
  use flowvar_mod, only : facegpsp
  !
  !.. Formal Arguments ..
  integer,  intent(in) :: ic
  real(wp), intent(in) :: jump_tol
  logical(lk)          :: has_jump
  !
  !.. Local Scalars ..
  integer  :: ncf, nf, f1, f2, nfp
  real(wp) :: p_l, p_r, p_avg
  !
continue
  !
  has_jump = fals
  !
  do ncf = 1,size(cell(ic)%face)
    nf = cell(ic)%face(ncf)%idx
    ! Check interior faces and MPI partition faces (skip physical boundaries)
    if (nf <= nfbnd) then
      if (bface(1,nf) /= bc_cpu_bnd) cycle
    end if
    f1 = face(nf)%beg_fp
    f2 = face(nf)%end_fp
    do nfp = f1,f2
      p_l   = facegpsp(nfp,npres,1)
      p_r   = facegpsp(nfp,npres,2)
      p_avg = half * (abs(p_l) + abs(p_r))
      if (p_avg > eps12) then
        if (abs(p_l - p_r) / p_avg >= jump_tol) then
          has_jump = true
          return
        end if
      end if
    end do
  end do
  !
end function cell_has_pressure_jump
!
!###############################################################################
!###############################################################################
!###############################################################################
!
subroutine recover_filtered_positivity(ic, n1, n2, check_faces, check_nodes, &
                                       u_ave, usp_filt, dens_lim, u_lim, &
                                       ufp_filt)
  !> Stage 1 of 2-stage positivity-guarded homotopy for ENTLIM_OPT__ScaledFilter:
  !> Verify that the modal-filtered state u_filt satisfies mixture density,
  !> species density, and internal energy positivity at solution points (and
  !> face/node points if active). If violated, scale u_filt -> u_ave by the
  !> minimum required convex factor theta_pos in [0,1].
  !
  use geomvar_mod,    only : cell, face
  use mlp_mod,        only : interp_cv_to_nodepts
  use positivity_mod, only : solve_quadratic_internal_energy
  use thermo_mod,     only : e_species_min, update_mixture_density
  !
  !.. Formal Arguments ..
  integer,     intent(in)    :: ic, n1, n2
  logical(lk), intent(in)    :: check_faces, check_nodes
  real(wp),    intent(in)    :: u_ave(:)
  real(wp),    intent(inout) :: usp_filt(:,:)
  real(wp),    intent(in)    :: dens_lim, u_lim
  real(wp),    intent(inout), optional :: ufp_filt(:,:,:)
  !
  !.. Local Parameters ..
  integer, parameter :: maxNP = 8
  !
  !.. Local Scalars ..
  integer     :: n, n0, m, ncf, nf, sf, f1, f2, nfp, nn, num_cell_nodes
  real(wp)    :: theta_pos, theta_pt, e_min_ave
  logical(lk) :: use_tpg_emin
  !
  !.. Local Arrays ..
  real(wp) :: node_u_filt(1:maxNP,1:nq)
  !
continue
  !
  use_tpg_emin = (ncs > 0) .and. allocated(e_species_min)
  !
  e_min_ave = zero
  if (use_tpg_emin) then
    do m = 1,ncs
      e_min_ave = e_min_ave + max(zero, u_ave(m)) * e_species_min(m)
    end do
  end if
  !
  theta_pos = one
  !
  ! Ensure mixture density is consistent with species densities before checks
  if (ncs > 0) then
    call update_mixture_density(n1, n2, usp_filt)
  end if
  !
  ! Check solution points
  do n = n1,n2
    call point_positivity_theta(usp_filt(n,1:nq), theta_pt)
    if (theta_pt < theta_pos) theta_pos = theta_pt
  end do
  !
  ! Check face points if active
  if (check_faces .and. present(ufp_filt)) then
    do ncf = 1,size(cell(ic)%face)
      nf = cell(ic)%face(ncf)%idx
      sf = cell(ic)%face(ncf)%side
      f1 = face(nf)%beg_fp
      f2 = face(nf)%end_fp
      do nfp = f1,f2
        call point_positivity_theta(ufp_filt(nfp,1:nq,sf), theta_pt)
        if (theta_pt < theta_pos) theta_pos = theta_pt
      end do
    end do
  end if
  !
  ! Check node points if active
  if (check_nodes) then
    num_cell_nodes = size(cell(ic)%node)
    n0 = n1 - 1
    call interp_cv_to_nodepts(cell(ic), n0, usp_filt, node_u_filt)
    if (ncs > 0) then
      call update_mixture_density(1, num_cell_nodes, node_u_filt)
    end if
    do nn = 1,num_cell_nodes
      call point_positivity_theta(node_u_filt(nn,1:nq), theta_pt)
      if (theta_pt < theta_pos) theta_pos = theta_pt
    end do
  end if
  !
  if (theta_pos >= one) return
  !
  ! Recover positivity along u_filt -> u_ave
  do n = n1,n2
    usp_filt(n,1:nq) = u_ave(1:nq) + theta_pos * (usp_filt(n,1:nq) - u_ave(1:nq))
  end do
  !
  if (check_faces .and. present(ufp_filt)) then
    do ncf = 1,size(cell(ic)%face)
      nf = cell(ic)%face(ncf)%idx
      sf = cell(ic)%face(ncf)%side
      f1 = face(nf)%beg_fp
      f2 = face(nf)%end_fp
      do nfp = f1,f2
        ufp_filt(nfp,1:nq,sf) = u_ave(1:nq) + &
                                theta_pos * (ufp_filt(nfp,1:nq,sf) - u_ave(1:nq))
      end do
    end do
  end if
  !
contains
  !
  pure subroutine point_positivity_theta(u_pt, th_out)
    real(wp), intent(in)  :: u_pt(:)
    real(wp), intent(out) :: th_out
    real(wp)              :: th_tmp, th_e, e_min_pt
    integer               :: ms
    !
    th_out = one
    !
    ! Linear mixture-density bound
    if (u_pt(nec) < dens_lim) then
      if (u_ave(nec) > dens_lim) then
        th_tmp = (u_ave(nec) - dens_lim) / max(eps14, u_ave(nec) - u_pt(nec))
        th_out = min(th_out, min(one, max(zero, th_tmp)))
      else
        th_out = zero
        return
      end if
    end if
    !
    ! Linear species-density bounds
    if (ncs > 0) then
      do ms = 1,ncs
        if (u_pt(ms) < zero) then
          if (u_ave(ms) > zero) then
            th_tmp = u_ave(ms) / max(eps14, u_ave(ms) - u_pt(ms))
            th_out = min(th_out, min(one, max(zero, th_tmp)))
          else
            th_out = zero
            return
          end if
        end if
      end do
    end if
    !
    ! Exact quadratic internal-energy bound
    e_min_pt = zero
    if (use_tpg_emin) then
      do ms = 1,ncs
        e_min_pt = e_min_pt + max(zero, u_pt(ms)) * e_species_min(ms)
      end do
    end if
    call solve_quadratic_internal_energy(u_ave, u_pt, e_min_ave, e_min_pt, &
                                         u_lim, th_e)
    th_out = min(th_out, th_e)
    !
  end subroutine point_positivity_theta
  !
end subroutine recover_filtered_positivity
!
!###############################################################################
!###############################################################################
!###############################################################################
!
subroutine calculate_entropy_bounds(is_first_iter)
  ! Find the minimum entropy on an element and its face neighbors
  !
  ! -Communicate the cell minimum to MPI partition neighbors
  ! -Find the neighborhood minimum among MPI Rank partners
  !
  !.. Use Statements ..
  use geomvar_mod,  only : ncell,cell,face,n_solpts,bface,n_flxpts
  use flowvar_mod,  only : gpsp, usp, faceusp, facegpsp
  use eqn_idx_mod,  only : ngamm
  use ovar,         only : gam
  use parallel_mod, only : entropy_comm
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "calculate_entropy_bounds"
  logical, intent(in)         :: is_first_iter
  !
  !.. Local Scalars ..
  real(wp)      :: stol
  integer       :: ierr,ic,lif,gif,icfn,side,n1,n2,n,nf,f1,f2
  !
continue
  !
  call debug_timer(entering_procedure,pname)
  !
  stol = entropy_limiter%Tolerance
  !
  if (.not. allocated(entropy_minimum)) then
    allocate(entropy_minimum(ncell), source=1.0E99_wp)
  end if
  !
  if (.not. allocated(entropy_sp)) then
    allocate(entropy_sp(n_solpts), source=1.0E99_wp)
  end if
  !
  if (.not. allocated(entropy_fp)) then
    allocate(entropy_fp(n_flxpts), source=1.0E99_wp)
  end if
  !
  if (.not. allocated(entropy_comm)) then
    allocate(entropy_comm(n_flxpts,2), source=1.0E99_wp)
  end if
  !
  ! ===============================================
  ! >>> Calculate the Minimum Entropy on a Cell <<<
  ! ===============================================
  ! NOTE: Can optimize by saving entropy calculated during filter application
  !
  ! > Reset at each evaluation of fxn
  entropy_minimum(:) = 1.0E99_wp
  !
  if (ncs == 0) then
    ! regular plain old air, no funny business
    gpsp(1:n_solpts,ngamm) = gam
  end if
  !
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    do n = n1,n2
      !
      if (is_first_iter) then
        ! entropycalculation
        entropy_sp(n) = gpsp(n,npres) * (usp(n,nec)**(-gpsp(n,ngamm)))
      end if
      !
      entropy_minimum(ic) = min(entropy_sp(n), entropy_minimum(ic))
      !
    end do
    !
    ! >> get minimum from face points too
    ! ..... disabled because this kills the dissipation from the method
!!!    if (entropy_limiter%Check_Faces) then
!!!    do ncf = 1,size(cell(ic)%face)
!!!      nf  = cell(ic)%face(ncf)%idx  ! index of the current face
!!!      sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
!!!      f1  = face(nf)%beg_fp
!!!      f2  = face(nf)%end_fp
!!!      ! over the face points
!!!      if (is_first_iter) then
!!!        entropy_fp(f1:f2)= (facegpsp(f1:f2,npres,sf)*&
!!!                         (faceusp(f1:f2,nec,sf)**(-facegpsp(f1:f2,ngamm,sf))))
!!!      end if
!!!      !
!!!!!!      entropy_minimum(ic) = min(minval(entropy_fp(f1:f2)), entropy_minimum(ic))
!!!      !
!!!    end do
!!!    end if
    !
  end do
  !
  ! > Step 1.5: Set up the entropy comms to be shared with face neighbors
  ! entropy_comm(1:nfp*nf,1:2) = entropy minimum of the cell on sides of a face
  !
  ! > Loop parallel boundary faces
  do nf = 1,size(bface,dim=2)
    if (bface(1,nf) /= bc_cpu_bnd) cycle
    ! This is a communication / boundary element
    ! Set the appropriate entry in the comm array
    !
    f1  = face(nf)%beg_fp
    f2  = face(nf)%end_fp
    !
    entropy_comm(f1:f2,1) = entropy_minimum(bface(2,nf))
    !
  end do
  !
  ! > Step 2: Compare face neighbors and update rank local minimum bounds
  if (allocated(smin_tmp_ws)) then
    if (size(smin_tmp_ws) /= ncell) then
      deallocate ( smin_tmp_ws , stat=ierr , errmsg=error_message )
      call alloc_error(pname,"smin_tmp_ws",2,__LINE__,__FILE__,ierr,error_message)
    end if
  end if
  if (.not. allocated(smin_tmp_ws)) then
    allocate ( smin_tmp_ws(1:ncell) , stat=ierr , errmsg=error_message )
    call alloc_error(pname,"smin_tmp_ws",1,__LINE__,__FILE__,ierr,error_message)
  end if
  smin_tmp_ws(1:ncell) = entropy_minimum(1:ncell)
  !
  do ic = 1,ncell
    do lif = 1, size(cell(ic)%face(:))
      ! lif = local index of face
      ! gif = global index of face
      !
      side = cell(ic)%face(lif)%side
      gif  = cell(ic)%face(lif)%idx
      !
      ! icfn = index of cell face neighbor
      if (side == 1) then ! we are left,  look at right
        icfn = face(gif)%right%cell
      else                ! we are right, look at left
        icfn = face(gif)%left%cell
      end if
      !
      if (icfn > ncell) then
        cycle
      end if
      !
      smin_tmp_ws(ic) = min(smin_tmp_ws(ic), entropy_minimum(icfn))
      !
    end do
  end do
  !
  ! First try exp(Entropy) - stol    (good tolerancing for low entropy)
  entropy_minimum(1:ncell) = max(eps12, smin_tmp_ws(1:ncell) - stol)
  ! Then try exp(Entropy - stol)     (tolerancing for high entropy)
  entropy_minimum(1:ncell) = min(entropy_minimum(1:ncell), &
                                 (smin_tmp_ws(1:ncell) * exp(-stol)))
 !entropy_minimum(:) = min(entropy_minimum(:), (smin_tmp_ws(:) * exp(-one+stol)))
  !
  call debug_timer(leaving_procedure,pname)
  !
end subroutine calculate_entropy_bounds
!
!###############################################################################
!###############################################################################
!###############################################################################
!
subroutine update_parallel_entropy_bounds
  !
  ! communication happens during exchange faceusp
  !
  ! After communication of entropy is done, update minimums for face neighbors.
  ! Also check for physical boundary conditions which will lower the entropy
  ! (isothermal cold walls).
  ! Applies the exact same stol / exp(-stol) relaxation as interior faces
  ! uniformly on both MPI partition faces and physical boundary faces.
  !
  use geomvar_mod,  only : bface,face,n_phys_bnd_flxpts
  use parallel_mod, only : entropy_comm
  use eqn_idx_mod,  only : nec,ngamm,npres
  use flowvar_mod,  only : facegpsp,faceusp
  use ovar,         only : gam
  !
  ! .. Variable Declarations ..
  !
  integer  :: nf,f1,f2,ie,n
  real(wp) :: stol,s_raw,s_rel,g_pt
  !
  ! bc_comm = + periodic
  !
continue
  !
  stol = entropy_limiter%Tolerance
  !
  ! > Loop parallel and physical boundary faces
  do nf = 1,size(bface,dim=2)
    if (bface(1,nf) == bc_cpu_bnd) then
      ! Communication / partition boundary face:
      ! Apply the same stol / exp(-stol) relaxation as interior faces
      f1    = face(nf)%beg_fp
      ie    = bface(2,nf)
      s_raw = entropy_comm(f1,2)
      s_rel = min(max(eps12, s_raw - stol), s_raw * exp(-stol))
      entropy_minimum(ie) = min(entropy_minimum(ie), s_rel)
      !
    else if (face(nf)%beg_fp <= n_phys_bnd_flxpts) then
      ! Physical boundary face: include ghost/boundary entropy with uniform
      ! stol / exp(-stol) relaxation
      f1    = face(nf)%beg_fp
      f2    = face(nf)%end_fp
      s_raw = 1.0E99_wp
      do n = f1,f2
        if (faceusp(n,nec,2) > zero .and. facegpsp(n,npres,2) > zero) then
          if (ncs == 0) then
            g_pt = gam
          else
            g_pt = facegpsp(n,ngamm,2)
          end if
          s_raw = min(s_raw, facegpsp(n,npres,2) * (faceusp(n,nec,2)**(-g_pt)))
        end if
      end do
      if (s_raw < 1.0E98_wp) then
        ie    = bface(2,nf)
        s_rel = min(max(eps12, s_raw - stol), s_raw * exp(-stol))
        entropy_minimum(ie) = min(entropy_minimum(ie), s_rel)
      end if
    end if
    !
  end do
  !
end subroutine update_parallel_entropy_bounds
!
!###############################################################################
!###############################################################################
!###############################################################################
!
subroutine calculate_entropy_1p(cv,gp,entropy)
  ! Calculates entropy at a single point with given cv
  !
  use eqn_idx_mod,  only : ncs,nec,ncr,ngamm
  use thermo_mod,   only : rspec,wtmol
  use thermo_mod,   only : compute_mixture_rgas
  use ovar,         only : gam
  !
  ! .. Arguments ..
  real(wp)  :: cv(:), gp(:), entropy
  !
  ! .. Locals ..
  integer   :: ics
  real(wp)  :: wtmol_mix_inv, rgas_mix
  real(wp), allocatable  :: ysp(:), xsp(:)
  real(wp), allocatable  :: s_sp(:,:)
  !
continue
  !
  if (ncs == 0) then
    ! regular plain old air, no funny business
    gp(ngamm) = gam
  end if
  !
  ! entropycalculation
  entropy = (gp(npres)*(cv(nec)**(-gp(ngamm))))
  !
end subroutine calculate_entropy_1p
!
!###############################################################################
!###############################################################################
!###############################################################################
!
#include "Functions/debug_timer.f90"
!
end module entropy_limiter_mod
