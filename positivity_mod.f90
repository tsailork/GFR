!!!##############################################################################
!
! > A collection of routines for enforcing specific boundedness or minimum value
! > constratins on the solution. This is motivated by the 
! > Positivity-Preservation, entropy limiting, and Invariant Domain Preserving
! > Bodies of work. (see Zhang & Shu for literature)
!
!
! > Density pressure positivity 
!       [Zhang Shu]
!
! > Internal energy positivty
!       [Jenre: Johnson, Ching]
!
! SETH: THIS AUTOMATICALLY CHECKS FACES, WHICH IS NEEDED TO REMAIN ROBUST.
!       IT MIGHT BE A GOOD IDEA TO ALSO CHECK CELL P0 NODES.
!!!##############################################################################
!
module positivity_mod 
  !
  use module_kind_types, global_debug_timer =>      debug_timer, &
                    pure_global_debug_timer => pure_debug_timer
  !
  implicit none
  !
  private
  !
  public :: positivity_preserving_limiter
  public :: solve_quadratic_internal_energy
  !
  private :: limit_density
  private :: limit_species_densities_by_mixture
  private :: limit_species_densities_to_zero
  private :: limit_cv_by_pressure
  private :: limit_internal_energy
  !
contains
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
subroutine positivity_preserving_limiter(nst)
  ! Apply limiters on thermodynamic quantities
  !
  !.. Use Statements ..
  !
  use cell_ave_mod, only : allocate_cell_ave, deallocate_cell_ave
  use cell_ave_mod, only : compute_cell_ave_sol, cell_ave_sol, cell_ave_gp
  use eqn_idx_mod,  only : nq,ncs
  use flowvar_mod,  only : usp,gpsp,faceusp,facegpsp
  use flowvar_mod,  only : get_marker_index,nmarker
  use flowvar_mod,  only : positivity_limiter_theta
  use flux_mod,     only : interp_cv_to_flxpts
  use geomvar_mod,  only : ncell,n_solpts,n_flxpts,n_bnd_flxpts
  use ovar,         only : positivity,rhoref,aref
  use thermo_mod,   only : update_thermo_properties
  !
  !.. Input ..
  integer, intent(in)   :: nst
  !
  !.. Local Scalars ..
  real(wp)    :: dens_tolerance, U_tolerance, limpres
  integer     :: imarker,ierr
  logical(lk) :: do_lim_flxpts, clipped_species
  !
  character(len=*), parameter :: pname = "positivity_preserving_limiter"
  !
  continue
  !
  ! Allocate the array storing the amount of limitng occuring
  if (.not. allocated(positivity_limiter_theta)) then
    allocate ( positivity_limiter_theta(1:ncell,1:nmarker) , source=one , &
               stat=ierr , errmsg=error_message )
    call alloc_error(pname,"positivity_limiter_theta",1,__LINE__,__FILE__, &
                     ierr,error_message)
    !$ACC UPDATE DEVICE(positivity_limiter_theta)
  end if
  !
  imarker = get_marker_index(nst)
  do_lim_flxpts = true ! Checking face points is needed for robustness
  clipped_species = fals
  !
  ! ___________________________________
  ! >>> Get Cell Average quantities <<<
  !
  call allocate_cell_ave()  !!! NOTE: Make sure cell ave is deallocated
  ! NOTE: This also updates cell_ave_gp
  call compute_cell_ave_sol()
  !
  ! _______________________________________
  ! >>> Get Limiting Pressure / Density <<<
  !
  dens_tolerance  = positivity%Density_Limit / rhoref
  limpres = positivity%Pressure_Limit / (rhoref*aref*aref) 
  U_tolerance  = limpres 
  ! >>> Pressure is used as a stand in for internal energy
  ! >>>> this works because 0 < P < U
  !
  call interp_cv_to_flxpts(0,0,true) ! only interp CV, do not calculate GP
  !
  ! Density Limiter
  if (ncs>0) then  ! Special order of operations / procedure for multispecies
    !
    call limit_species_densities_by_mixture(usp,cell_ave_sol,dens_tolerance,&
                    do_lim_flxpts,faceusp,positivity_limiter_theta(:,imarker))
    call limit_species_densities_to_zero(usp,cell_ave_sol,do_lim_flxpts,faceusp,&
                                         positivity_limiter_theta(:,imarker), &
                                         clipped_any=clipped_species)
    if (clipped_species) then
      call compute_cell_ave_sol()
    end if
    !
  else ! single species flow
    !
    call limit_density(usp,cell_ave_sol,dens_tolerance,do_lim_flxpts,faceusp,&
                       positivity_limiter_theta(:,imarker))
    !
  end if
  !
  !
  ! NOTE: Technically internal energy limiter is the only one needed for 
  !       a robust solution. The pressure limiter enables extra
  !       dissipation via the user input limit. This lets you run at higher
  !       CFL numbers than strict positivity.
  !
  ! Internal Energy Limiter (exact quadratic Zhang-Shu solver)
  call limit_internal_energy(usp,cell_ave_sol,U_tolerance,do_lim_flxpts,&
                             faceusp,positivity_limiter_theta(:,imarker))
  !
  ! Refresh thermodynamic state before pressure limiting
  call update_thermo_properties(1,n_solpts,usp,gpsp,caller_name=pname)
  if (do_lim_flxpts) then
    call update_thermo_properties(1,n_flxpts,faceusp(:,:,1),facegpsp(:,:,1), &
                                  caller_name=pname)
    if (n_flxpts > n_bnd_flxpts) then
      call update_thermo_properties(n_bnd_flxpts+1,n_flxpts, &
                                    faceusp(:,:,2),facegpsp(:,:,2), &
                                    caller_name=pname)
    end if
  end if
  !
  ! Pressure Limiter
  call limit_cv_by_pressure(usp,gpsp,cell_ave_sol,cell_ave_gp,&
    limpres,do_lim_flxpts,facegpsp,faceusp,positivity_limiter_theta(:,imarker))
  !
  ! Deallocate the cell_ave_sol and cell_ave_gp arrays
  !#############################################################################
  !#############################################################################
  !#############################################################################
  ! NOTE: Not sure if this is needed
  !#############################################################################
  !#############################################################################
  !#############################################################################
  !
  call deallocate_cell_ave()
  !
end subroutine positivity_preserving_limiter
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine limit_density(usp,cell_ave_sol,limrho,limit_flxpts,faceusp,plt)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE: 
  !   Ensure the positivity of density by scaling about the cell average
  !-----------------------------------------------------------------------------
  ! ASSUMPTIONS: 
  !   INPUT:
  !   -> This is a single-species flow (ncs > 0)
  !   -> CV has been interpolated to flux points if limit_flxpts=T
  !   OUTPUT:
  !   <- faceusp  is     valid after this routine
  !-----------------------------------------------------------------------------
  ! Notes:
  !-----------------------------------------------------------------------------
  ! .. Use Statements  ..
  use geomvar_mod,   only : ncell,cell,face,n_solpts
  use eqn_idx_mod,   only : nec
  !
  ! .. Arguments       ..
  logical(lk), intent(in)                 :: limit_flxpts ! do we treat faces
  real(wp), intent(in)                    :: limrho      ! limiting density
  real(wp), dimension(:,:), intent(inout) :: usp
  real(wp), dimension(:,:), intent(in)    :: cell_ave_sol
  real(wp), dimension(:,:,:),intent(inout),optional   :: faceusp
  real(wp), dimension(:), intent(inout)   :: plt
  !
  ! .. Local Variables ..
  character(len=*), parameter :: pname = "limit_density"
  integer  :: ic,n,n1,n2,m,ncf,nf,sf,f1,f2
  real(wp) :: averho,minrho,theta
  !
continue
  !
  ! Loop Over Elements
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    ! Find scaling factor based on mixture density
    averho = cell_ave_sol(ic,nec)
    minrho = minval(usp(n1:n2,nec))
    !
    if (limit_flxpts .and. present(faceusp)) then
    do ncf = 1,size(cell(ic)%face)
      nf  = cell(ic)%face(ncf)%idx  ! index of the current face
      sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
      f1  = face(nf)%beg_fp
      f2  = face(nf)%end_fp
      ! over the face points
      minrho  = min(minrho ,minval(faceusp(f1:f2,nec,sf)))
    end do
    end if
    !
    if (minrho >= limrho) cycle
    if (abs(averho-minrho) <= ten*rndoff) cycle
    !
    !SETH: MAKE SURE DENOMINATOR IS NONZERO
    theta  = (averho - limrho) / (averho - minrho)  ! Z-S scaling factor
    theta = max(min(theta,one),zero)
    !
    ! >> Perform the Limiting <<
    !
    ! Scale the solution density
    usp(n1:n2,nec) = cell_ave_sol(ic,nec) + &
                             theta*(usp(n1:n2,nec)-cell_ave_sol(ic,nec))
    !
    ! Update the output marker
    plt(ic) = min(plt(ic),theta)
    !
    !
    !
    if (limit_flxpts .and. present(faceusp)) then
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        faceusp(f1:f2,nec,sf) = cell_ave_sol(ic,nec) + &
                           theta*(faceusp(f1:f2,nec,sf)-cell_ave_sol(ic,nec))
      end do
    end if
    !
  end do
  !
end subroutine limit_density
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine limit_species_densities_by_mixture(usp,cell_ave_sol,limrho, &
                                              limit_flxpts,faceusp,plt)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE: 
  !   Ensure the positivity of mixture density by modifying the species'.
  !-----------------------------------------------------------------------------
  ! ASSUMPTIONS: 
  !   INPUT:
  !   -> Mixture density has already been calculated -> u(:,nec) is valid
  !   -> This is a multispecies flow (ncs > 0)
  !   -> CV has been interpolated to flux points if limit_flxpts=T
  !   OUTPUT:
  !   <- u(:,nec) is     valid after this routine
  !   <- faceusp  is     valid after this routine
  !-----------------------------------------------------------------------------
  ! Notes:
  !   It's okay if an individual species density is negative. It's important
  !    to NOT treat / fix them before this.
  !-----------------------------------------------------------------------------
  ! .. Use Statements  ..
  use geomvar_mod,   only : ncell,cell,face,n_solpts
  use eqn_idx_mod,   only : nec
  !
  ! .. Arguments       ..
  logical(lk), intent(in)                 :: limit_flxpts ! do we treat faces
  real(wp), intent(in)                    :: limrho      ! limiting density
  real(wp), dimension(:,:), intent(inout) :: usp
  real(wp), dimension(:,:), intent(in)    :: cell_ave_sol
  real(wp), dimension(:,:,:),intent(inout),optional   :: faceusp
  real(wp), dimension(:), intent(inout)   :: plt
  !
  ! .. Local Variables ..
  integer  :: ic,n,n1,n2,m,ncf,nf,sf,f1,f2
  real(wp) :: averho,minrho,theta
  !
continue
  !
  ! Loop Over Elements
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    !
    ! >> Find minimum density on set of points of interest
    averho = cell_ave_sol(ic,nec)
    minrho = minval(usp(n1:n2,nec))
    !
    if (limit_flxpts .and. present(faceusp)) then
    do ncf = 1,size(cell(ic)%face)
      nf  = cell(ic)%face(ncf)%idx  ! index of the current face
      sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
      f1  = face(nf)%beg_fp
      f2  = face(nf)%end_fp
      ! over the face points
      minrho  = min(minrho ,minval(faceusp(f1:f2,nec,sf)))
    end do
    end if
    !
    ! >> Find scaling factor needed to limit density
    !
    if (minrho > limrho) cycle
    if ((averho-minrho) < ten*rndoff) then
      !
      theta = zero
      !
      else
      !
      theta  = 0.99_wp * (averho-limrho) / (averho - minrho)  ! Z-S scaling factor
      theta = max(min(theta,one),zero)
      !
    end if
    !
    ! Update the output marker
    plt(ic) = min(plt(ic),theta)
    !
    !
    ! >> Perform the Limiting <<
    !
    ! Scale the individual species
    do m=1,nec
      usp(n1:n2,m) = cell_ave_sol(ic,m) + &
                                     theta*(usp(n1:n2,m)-cell_ave_sol(ic,m))
    end do
    !
    if (limit_flxpts .and. present(faceusp)) then
      do m=1,nec
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        faceusp(f1:f2,m,sf) = cell_ave_sol(ic,m) + &
                           theta*(faceusp(f1:f2,m,sf)-cell_ave_sol(ic,m))
      end do
      end do
    end if
    !
  end do
  !
end subroutine limit_species_densities_by_mixture
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine limit_species_densities_to_zero(usp,cell_ave_sol,lim_flxpts,&
                                           faceusp,plt,clipped_any)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE: 
  !   Ensure the non-negativity of species density.
  !-----------------------------------------------------------------------------
  ! ASSUMPTIONS: 
  !   INPUT:
  !   -> This is a multispecies flow (ncs > 0)
  !   -> CV has been interpolated to flux points if limit_flxpts=T
  !   -> Mixture density has already been limited. This is for species positivit
  !   OUTPUT:
  !   <- usp     is     valid after call
  !   <- faceusp is     valid after call
  !-----------------------------------------------------------------------------
  ! Notes:
  !   This is where we fix the negative species density AFTER limiting mixture 
  !     density. I.E. this help ensure a valid state for chemistry.
  !-----------------------------------------------------------------------------
  !
  ! .. Use Statements  ..
  use geomvar_mod,   only : ncell,cell,face,n_solpts
  use thermo_mod,    only : update_mixture_density
  use eqn_idx_mod,   only : ncs
  !
  ! .. Arguments       ..
  logical(lk), intent(in)                 :: lim_flxpts ! do we treat faces
  real(wp), dimension(:,:), intent(inout) :: usp
  real(wp), dimension(:,:), intent(in)    :: cell_ave_sol
  real(wp), dimension(:,:,:),intent(inout),optional   :: faceusp
  real(wp), dimension(:), intent(inout)   :: plt
  logical(lk), intent(out), optional      :: clipped_any
  !
  ! .. Local Variables ..
  integer  :: ic,n,n1,n2,m,ncf,nf,sf,f1,f2
  logical(lk) :: did_clip
  logical(lk), allocatable :: bad_cel_loc(:)
  real(wp) :: averho,minrho,theta
  !
continue
  !
  did_clip = fals
  if (.not. allocated(bad_cel_loc)) then
    allocate(bad_cel_loc(1:ncell), source = fals)
  end if
  !
  ! Loop Over Species and Elements
  do m=1,ncs
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    ! >> Find minimum species density on set of points of interest
    !
    averho = cell_ave_sol(ic,m)
    minrho = minval(usp(n1:n2,m))
    !
    if (lim_flxpts .and. present(faceusp)) then
    do ncf = 1,size(cell(ic)%face)
      nf  = cell(ic)%face(ncf)%idx  ! index of the current face
      sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
      f1  = face(nf)%beg_fp
      f2  = face(nf)%end_fp
      ! over the face points
      minrho  = min(minrho ,minval(faceusp(f1:f2,m,sf)))
    end do
    end if
    !
    !
    ! >> Find scaling factor needed to limit species density
    !
    if (minrho >= zero) cycle
    if (averho <= zero) then
      averho   = zero
      theta    = zero
      did_clip = true
    else if ((averho-minrho) < ten*rndoff) then
      theta = zero
    else
      theta = 0.99_wp*(averho-rndoff) / (averho - minrho)  ! Z-S scaling factor
      theta = max(min(theta,one),zero)
    end if
    !
    ! Update the output marker
    plt(ic) = min(plt(ic),theta)
    bad_cel_loc(ic) = true
    !
    !
    ! >> Perform the Limiting <<
    !
    ! Scale the individual species toward non-negative cell average
    usp(n1:n2,m) = averho + theta*(usp(n1:n2,m)-averho)
    if (any(usp(n1:n2,m) < zero)) then
      usp(n1:n2,m) = max(usp(n1:n2,m), zero)
      did_clip = true
    end if
    !
    if (lim_flxpts .and. present(faceusp)) then
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        faceusp(f1:f2,m,sf) = averho + theta*(faceusp(f1:f2,m,sf)-averho)
        if (any(faceusp(f1:f2,m,sf) < zero)) then
          faceusp(f1:f2,m,sf) = max(faceusp(f1:f2,m,sf), zero)
          did_clip = true
        end if
      end do
    end if
    !
  end do
  end do
  !
  ! >> Update the mixture density
  do ic = 1,ncell
    if (bad_cel_loc(ic)) then
      n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
      n2 = cell(ic)%end_sp ! ending    solution point index for this cell
      call update_mixture_density(n1,n2,usp)
      !
      if (lim_flxpts .and. present(faceusp)) then
        do ncf = 1,size(cell(ic)%face)
          nf  = cell(ic)%face(ncf)%idx  ! index of the current face
          sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
          f1  = face(nf)%beg_fp
          f2  = face(nf)%end_fp
          call update_mixture_density(1,f2-f1+1,faceusp(f1:f2,:,sf))
        end do
      end if
    end if
  end do
  !
  if (present(clipped_any)) clipped_any = did_clip
  !
  if ( allocated(bad_cel_loc)) then
    deallocate(bad_cel_loc)
  end if
  !
end subroutine limit_species_densities_to_zero
!
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine limit_cv_by_pressure(usp,gpsp,cell_ave_sol,cell_ave_gp,&
                                limpres,lim_flxpts,facegpsp,faceusp,plt)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE: 
  !   Ensure the non-negativity of pressure. (Step 3 of Zhang-huS PP Limiter) 
  !-----------------------------------------------------------------------------
  ! ASSUMPTIONS: 
  !   INPUT:
  !   -> This can be a multispecies flow (ncs > 0)
  !   -> Pressure, gpsp(:,npres), is valid
  !   -> Has been interpolated to flux points if limit_flxpts=T
  !   -> facegpsp is valid (dependant on bool in interp_to_cv call)
  !   OUTPUT:
  !   <- faceusp  IS     valid after routine
  !   <- facegsp  IS     valid after routine
  !   <- usp      IS     valid after routine
  !   <- gpsp     IS     valid after routine
  !-----------------------------------------------------------------------------
  ! Notes:
  !  -In theory this preceeded by the density limiting should ensure robustness
  !     of the solution.
  !-----------------------------------------------------------------------------
  !
  ! .. Use Statements  ..
  use eqn_idx_mod,   only : npres,nq,ng
  use geomvar_mod,   only : ncell,cell,face,n_solpts
  use thermo_mod,    only : update_thermo_properties
  !
  ! .. Arguments       ..
  logical(lk), intent(in)                           :: lim_flxpts   ! faces?
  real(wp), intent(in)                              :: limpres     ! limiting P
  real(wp), dimension(:,:), intent(inout)           :: usp
  real(wp), dimension(:,:), intent(inout)           :: gpsp
  real(wp), dimension(:,:), intent(in)              :: cell_ave_sol
  real(wp), dimension(:,:), intent(in), optional    :: cell_ave_gp
  real(wp), dimension(:,:,:),intent(inout),optional :: facegpsp
  real(wp), dimension(:,:,:),intent(inout),optional :: faceusp
  real(wp), dimension(:), intent(inout)             :: plt
  !
  ! .. Local Variables ..
  integer  :: ic,n,n1,n2,ncf,nf,sf,f1,f2,m
  integer  :: numbad
  real(wp) :: avepres,minpres,theta,mincellpres,minfacepres
  real(wp) :: cv_ave_1p(1:nq), gp_ave_1p(1:ng)
  !
  character(len=*), parameter :: pname = "limit_cv_by_pressure"
continue
  !
  numbad = 0
  !
  ! Loop all Cells
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    ! >> Find the Minimum pressure on the point set of interest <<
    !
    mincellpres = minval(gpsp(n1:n2,npres))
    minfacepres = mincellpres
    !
    if (lim_flxpts .and. present(facegpsp)) then
    do ncf = 1,size(cell(ic)%face)
      nf  = cell(ic)%face(ncf)%idx  ! index of the current face
      sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
      f1  = face(nf)%beg_fp
      f2  = face(nf)%end_fp
      ! over the face points
      minfacepres  = min(minfacepres ,minval(facegpsp(f1:f2,npres,sf)))
    end do
    end if
    !
    minpres = min(minfacepres,mincellpres)
    !
    !
    ! >> Find the damping ratio needed to limit the cell <<
    !
    if (minpres > limpres) cycle
    numbad = numbad + 1
    if (present(cell_ave_gp)) then
      avepres = cell_ave_gp(ic,npres)
    else
      cv_ave_1p(1:nq) = cell_ave_sol(ic,1:nq)
      call update_thermo_properties(cv_ave_1p,gp_ave_1p)
      avepres = gp_ave_1p(npres)
    end if
    if ((avepres-minpres) < ten*rndoff) then
        theta = zero
    else
        !
        theta  = 0.99_wp*(avepres-limpres) / (avepres-minpres)  ! Z-S scaling factor
        theta = max(min(theta,one),zero)
        !
    end if
    !
    ! Update the output marker
    plt(ic) = min(plt(ic),theta)
    !
    !
    ! >> Perform the Pressure Limiting <<
    !
    ! Scale all CV
    do m=1,nq
    usp(n1:n2,m) = cell_ave_sol(ic,m) + &
                              theta*(usp(n1:n2,m)-cell_ave_sol(ic,m))
    end do
    !
    call update_thermo_properties(n1,n2,usp,gpsp)
    !
    if (lim_flxpts .and. present(faceusp)) then
      do ncf = 1,size(cell(ic)%face)
        nf  = cell(ic)%face(ncf)%idx  ! index of the current face
        sf  = cell(ic)%face(ncf)%side ! side of face that cell nc is on
        f1  = face(nf)%beg_fp
        f2  = face(nf)%end_fp
        !
        do m=1,nq
          faceusp(f1:f2,m,sf) = cell_ave_sol(ic,m) + &
                             theta*(faceusp(f1:f2,m,sf)-cell_ave_sol(ic,m))
        end do
        !
        call update_thermo_properties(f1,f2,faceusp(:,:,sf),&
                                facegpsp(:,:,sf),"pressure_positivity")
        !
      end do
    end if
    !
  end do
  !
end subroutine limit_cv_by_pressure
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine solve_quadratic_internal_energy(u_ave,u_pt,e_min_ave,e_min_pt, &
                                           u_limit,theta_pt)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE:
  !   Compute the exact Zhang-Shu convex scaling factor theta_pt in [0,1] such
  !   that u(tau) = u_pt + tau*(u_ave - u_pt), with tau = 1 - theta_pt, satisfies
  !     rho(tau) * (E(tau) - e_min(tau) - u_limit) - 0.5 * |m(tau)|^2 >= 0.
  !-----------------------------------------------------------------------------
  !
  use eqn_idx_mod, only : nec,nee,nmb,nme
  !
  !.. Formal Arguments ..
  real(wp), intent(in)  :: u_ave(:)
  real(wp), intent(in)  :: u_pt(:)
  real(wp), intent(in)  :: e_min_ave
  real(wp), intent(in)  :: e_min_pt
  real(wp), intent(in)  :: u_limit
  real(wp), intent(out) :: theta_pt
  !
  !.. Local Scalars ..
  real(wp) :: rho_a,rho_b,drho
  real(wp) :: ea,eb,de,ea_star
  real(wp) :: ma_sq,dm_sq,ma_dm,dm_i
  real(wp) :: a_coef,b_coef,c_coef,disc,sqrt_disc,tau
  integer  :: m
  !
continue
  !
  rho_a = u_pt(nec)
  rho_b = u_ave(nec)
  drho  = rho_b - rho_a
  !
  ea      = u_pt(nee)  - e_min_pt
  eb      = u_ave(nee) - e_min_ave
  de      = eb - ea
  ea_star = ea - u_limit
  !
  ma_sq = zero
  dm_sq = zero
  ma_dm = zero
  do m = nmb,nme
    dm_i  = u_ave(m) - u_pt(m)
    ma_sq = ma_sq + u_pt(m)*u_pt(m)
    dm_sq = dm_sq + dm_i*dm_i
    ma_dm = ma_dm + u_pt(m)*dm_i
  end do
  !
  a_coef = two*drho*de - dm_sq
  b_coef = two*(rho_a*de + drho*ea_star - ma_dm)
  c_coef = two*rho_a*ea_star - ma_sq
  !
  if (c_coef >= zero) then
    theta_pt = one
    return
  end if
  !
  if (a_coef + b_coef + c_coef <= zero) then
    theta_pt = zero
    return
  end if
  !
  disc = max(zero, b_coef*b_coef - four*a_coef*c_coef)
  sqrt_disc = sqrt(disc)
  !
  if (b_coef >= zero) then
    tau = (-two*c_coef) / max(eps14, b_coef + sqrt_disc)
  else if (abs(a_coef) > eps14) then
    tau = (-b_coef + sqrt_disc) / (two*a_coef)
  else
    tau = one
  end if
  !
  ! Small safety margin against floating-point roundoff
  tau = min(one, max(zero, tau*(one + eps12) + eps14))
  theta_pt = min(one, max(zero, one - tau))
  !
end subroutine solve_quadratic_internal_energy
!
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
#ifndef DISABLE_PURE
pure &
#endif
subroutine limit_internal_energy(usp,cell_ave_sol,Ulim,lim_flxpts,faceusp,&
                                 plt)
  !
  !-----------------------------------------------------------------------------
  ! PURPOSE: 
  !   Ensure the non-negativity of internal energy via exact quadratic
  !   Zhang-Shu scaling toward the cell average (zero heap allocations).
  !-----------------------------------------------------------------------------
  ! ASSUMPTIONS: 
  !   INPUT:
  !   -> Either this is a single species flow, or the mixture density is good
  !   -> CV has been interpolated to flux points if limit_flxpts=T
  !   OUTPUT:
  !   <- usp     is     valid after call
  !   <- faceusp is     valid after call
  !-----------------------------------------------------------------------------
  !
  ! .. Use Statements  ..
  use geomvar_mod,   only : ncell,cell,face
  use eqn_idx_mod,   only : ncs,nq
  use thermo_mod,    only : e_species_min
  !
  ! .. Arguments       ..
  logical(lk), intent(in)                           :: lim_flxpts ! do we treat faces
  real(wp), intent(in)                              :: Ulim
  real(wp), dimension(:,:), intent(inout)           :: usp
  real(wp), dimension(:,:), intent(in)              :: cell_ave_sol
  real(wp), dimension(:,:,:),intent(inout),optional :: faceusp
  real(wp), dimension(:), intent(inout)             :: plt
  !
  ! .. Local Variables ..
  integer  :: ic,n,n1,n2,ncf,nf,sf,f1,f2,m
  real(wp) :: e_min_ave,e_min_pt,theta,theta_pt
  logical(lk) :: use_tpg_emin
  !
continue
  !
  use_tpg_emin = (ncs > 0) .and. allocated(e_species_min)
  !
  ! Loop Over Elements
  do ic = 1,ncell
    n1 = cell(ic)%beg_sp ! beginning solution point index for this cell
    n2 = cell(ic)%end_sp ! ending    solution point index for this cell
    !
    e_min_ave = zero
    if (use_tpg_emin) then
      do m = 1,ncs
        e_min_ave = e_min_ave + max(zero,cell_ave_sol(ic,m))*e_species_min(m)
      end do
    end if
    !
    theta = one
    !
    ! Check all solution points in cell
    do n = n1,n2
      e_min_pt = zero
      if (use_tpg_emin) then
        do m = 1,ncs
          e_min_pt = e_min_pt + max(zero,usp(n,m))*e_species_min(m)
        end do
      end if
      call solve_quadratic_internal_energy(cell_ave_sol(ic,1:nq),usp(n,1:nq), &
                                           e_min_ave,e_min_pt,Ulim,theta_pt)
      if (theta_pt < theta) theta = theta_pt
    end do
    !
    ! Check all face flux points belonging to this cell
    if (lim_flxpts .and. present(faceusp)) then
      do ncf = 1,size(cell(ic)%face)
        nf = cell(ic)%face(ncf)%idx
        sf = cell(ic)%face(ncf)%side
        f1 = face(nf)%beg_fp
        f2 = face(nf)%end_fp
        do n = f1,f2
          e_min_pt = zero
          if (use_tpg_emin) then
            do m = 1,ncs
              e_min_pt = e_min_pt + max(zero,faceusp(n,m,sf))*e_species_min(m)
            end do
          end if
          call solve_quadratic_internal_energy(cell_ave_sol(ic,1:nq), &
                                               faceusp(n,1:nq,sf), &
                                               e_min_ave,e_min_pt,Ulim,theta_pt)
          if (theta_pt < theta) theta = theta_pt
        end do
      end do
    end if
    !
    if (theta >= one) cycle
    !
    ! Update the output marker
    plt(ic) = min(plt(ic),theta)
    !
    ! Scale all conserved variables toward cell average
    do m = 1,nq
      usp(n1:n2,m) = cell_ave_sol(ic,m) + &
                     theta*(usp(n1:n2,m) - cell_ave_sol(ic,m))
    end do
    !
    if (lim_flxpts .and. present(faceusp)) then
      do ncf = 1,size(cell(ic)%face)
        nf = cell(ic)%face(ncf)%idx
        sf = cell(ic)%face(ncf)%side
        f1 = face(nf)%beg_fp
        f2 = face(nf)%end_fp
        do m = 1,nq
          faceusp(f1:f2,m,sf) = cell_ave_sol(ic,m) + &
                                theta*(faceusp(f1:f2,m,sf) - cell_ave_sol(ic,m))
        end do
      end do
    end if
    !
  end do
  !
end subroutine limit_internal_energy
!
!
!  \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
! //////////////////////////////////////////////////////////////////////////// !
! //////////////////////////////////////////////////////////////////////////// !
! \\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\\ !
!
end module positivity_mod
