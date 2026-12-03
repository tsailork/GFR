module visc_flux_mod
  !
  !.. Use Statements ..
  use module_kind_types
  use eqn_idx_mod, only : nec,nmx,nmy,nmz,nmb,nme,nee,nq
  use eqn_idx_mod, only : ncs,ntemp,nvisc,ncond,ng
  use timer_mod, only : solver_timer
  !
  implicit none
  !
  private
  !
  public :: visc_flx_cv_gpu
  public :: visc_wall_flx_gpu
  public :: common_vflx_ave_fluxes_gpu
  public :: common_vflx_ave_sol_and_grad_gpu
  !
  !.. Persistent Workspaces (grow-only on leading dimension) ..
  real(wp), save, allocatable :: hsi_ws(:,:)
  real(wp), save, allocatable :: dpvdx_ws(:,:,:)
  real(wp), save, allocatable :: mixture_flux_ws(:,:)
  real(wp), save, allocatable :: lvflx_ws(:,:,:)
  real(wp), save, allocatable :: rvflx_ws(:,:,:)
  real(wp), save, allocatable :: com_cv_ws(:,:)
  real(wp), save, allocatable :: com_gp_ws(:,:)
  real(wp), save, allocatable :: com_dcvdx_ws(:,:,:)
  real(wp), save, allocatable :: com_vflx_ws(:,:,:)
  !
contains
!
!###############################################################################
!###############################################################################
!###############################################################################
!
! Procedures for viscous fluxes
!
!###############################################################################
!###############################################################################
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_flx_cv_gpu(n1,n2,cv,gp,dcvdx,return_value,output_visc_fluxes)
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: cv(:,:)
  real(wp),    intent(in) :: gp(:,:)
  real(wp),    intent(in) :: dcvdx(:,:,:)
  real(wp), intent(inout) :: return_value(:,:,:)
  !
  logical(lk), optional, intent(in) :: output_visc_fluxes
  !
  !.. Local Scalars ..
  integer :: nr
  !
  !. Local Saved Scalars ..
  integer, save :: idx = -1
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "visc_flx_cv_gpu"
  !
continue
  !
  call solver_timer(entering_procedure,pname,idx)
  !
  nr = size(return_value,dim=2)
  !
  if (nr == 3) then
    call visc_flx_cv_gpu_3d(n1,n2,cv,gp,dcvdx,return_value)
  else if (nr == 2) then
    call visc_flx_cv_gpu_2d(n1,n2,cv,gp,dcvdx,return_value,output_visc_fluxes)
  else
    call visc_flx_cv_gpu_1d(n1,n2,cv,gp,dcvdx,return_value)
  end if
  !
  call solver_timer(leaving_procedure,pname,idx)
  !
end subroutine visc_flx_cv_gpu
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_flx_cv_gpu_3d(n1,n2,cv,gp,dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use gpu_mod,    only : grad_cv_to_grad_pv_gpu
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: cv(:,:)
  real(wp),    intent(in) :: gp(:,:)
  real(wp),    intent(in) :: dcvdx(:,:,:)
  real(wp), intent(inout) :: return_value(:,:,:)
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: mvsc,mcdt
  real(wp) :: rho_inv,ave_ext_rate
  real(wp) :: dudx,dudy,dudz
  real(wp) :: dvdx,dvdy,dvdz
  real(wp) :: dwdx,dwdy,dwdz
  real(wp) :: tauxx,tauyy,tauzz
  real(wp) :: tauxy,tauxz,tauyz
  real(wp) :: val,hi,dsdx,dsdy,dsdz
  real(wp) :: schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  if (.not. allocated(dpvdx_ws)) then
    allocate ( dpvdx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  else if (size(dpvdx_ws,1) < np .or. &
           size(dpvdx_ws,2) /= 3 .or. &
           size(dpvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(dpvdx_ws)
    deallocate ( dpvdx_ws )
    allocate ( dpvdx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  end if
  !
  ! Compute the gradients of the primitive variables
  !
  call grad_cv_to_grad_pv_gpu(n1,n2,cv,gp,dcvdx,dpvdx_ws)
  !
  !$ACC PARALLEL LOOP PRESENT(cv,gp,return_value,dpvdx_ws)
  do n = n1,n2
    !
    mvsc = gp(n,nvisc)
    mcdt = gp(n,ncond)
    !
    dudx = mvsc * dpvdx_ws(n,1,nmx)
    dudy = mvsc * dpvdx_ws(n,2,nmx)
    dudz = mvsc * dpvdx_ws(n,3,nmx)
    !
    dvdx = mvsc * dpvdx_ws(n,1,nmy)
    dvdy = mvsc * dpvdx_ws(n,2,nmy)
    dvdz = mvsc * dpvdx_ws(n,3,nmy)
    !
    dwdx = mvsc * dpvdx_ws(n,1,nmz)
    dwdy = mvsc * dpvdx_ws(n,2,nmz)
    dwdz = mvsc * dpvdx_ws(n,3,nmz)
    !
    ave_ext_rate = two3 * (dudx + dvdy + dwdz)
    !
    tauxx = dudx + dudx - ave_ext_rate
    tauyy = dvdy + dvdy - ave_ext_rate
    tauzz = dwdz + dwdz - ave_ext_rate
    !
    tauxy = dvdx + dudy
    tauxz = dwdx + dudz
    tauyz = dwdy + dvdz
    !
    ! Density flux is zero
    !
    return_value(n,1,nec) = zero
    return_value(n,2,nec) = zero
    return_value(n,3,nec) = zero
    !
    ! Momentum equations
    !
    return_value(n,1,nmx) = tauxx
    return_value(n,2,nmx) = tauxy
    return_value(n,3,nmx) = tauxz
    !
    return_value(n,1,nmy) = tauxy
    return_value(n,2,nmy) = tauyy
    return_value(n,3,nmy) = tauyz
    !
    return_value(n,1,nmz) = tauxz
    return_value(n,2,nmz) = tauyz
    return_value(n,3,nmz) = tauzz
    !
    ! Energy Equation
    !
    rho_inv = one/cv(n,nec)
    !
    return_value(n,1,nee) = mcdt*dpvdx_ws(n,1,nee) + rho_inv*cv(n,nmx)*tauxx &
                                                   + rho_inv*cv(n,nmy)*tauxy &
                                                   + rho_inv*cv(n,nmz)*tauxz
    !
    return_value(n,2,nee) = mcdt*dpvdx_ws(n,2,nee) + rho_inv*cv(n,nmx)*tauxy &
                                                   + rho_inv*cv(n,nmy)*tauyy &
                                                   + rho_inv*cv(n,nmz)*tauyz
    !
    return_value(n,3,nee) = mcdt*dpvdx_ws(n,3,nee) + rho_inv*cv(n,nmx)*tauxz &
                                                   + rho_inv*cv(n,nmy)*tauyz &
                                                   + rho_inv*cv(n,nmz)*tauzz
    !
  end do
  !
  if (ncs > 0) then
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,gp(:,ntemp),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(hsi_ws,gp,dpvdx_ws,return_value)
      do n = n1,n2
        !
        val = gp(n,nvisc) * schmidt_lam_inv
        hi = hsi_ws(n,m)
        !
        dsdx = val*dpvdx_ws(n,1,m)
        dsdy = val*dpvdx_ws(n,2,m)
        dsdz = val*dpvdx_ws(n,3,m)
        !
        return_value(n,1,m) = dsdx
        return_value(n,2,m) = dsdy
        return_value(n,3,m) = dsdz
        !
        return_value(n,1,nee) = return_value(n,1,nee) + hi*dsdx
        return_value(n,2,nee) = return_value(n,2,nee) + hi*dsdy
        return_value(n,3,nee) = return_value(n,3,nee) + hi*dsdz
        !
      end do
      !
    end do
    !
  end if
  !
end subroutine visc_flx_cv_gpu_3d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_flx_cv_gpu_2d(n1,n2,cv,gp,dcvdx,return_value,output_visc_fluxes)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use gpu_mod,    only : grad_cv_to_grad_pv_gpu
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: cv(:,:)
  real(wp),    intent(in) :: gp(:,:)
  real(wp),    intent(in) :: dcvdx(:,:,:)
  real(wp), intent(inout) :: return_value(:,:,:)
  !
  logical(lk), optional, intent(in) :: output_visc_fluxes
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: mvsc,mcdt
  real(wp) :: rho_inv,ave_ext_rate
  real(wp) :: dudx,dudy
  real(wp) :: dvdx,dvdy
  real(wp) :: tauxx,tauyy,tauxy
  real(wp) :: val,hi,dsdx,dsdy
  real(wp) :: schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  if (.not. allocated(dpvdx_ws)) then
    allocate ( dpvdx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  else if (size(dpvdx_ws,1) < np .or. &
           size(dpvdx_ws,2) /= 2 .or. &
           size(dpvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(dpvdx_ws)
    deallocate ( dpvdx_ws )
    allocate ( dpvdx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  end if
  !
  ! Compute the gradients of the primitive variables
  !
  call grad_cv_to_grad_pv_gpu(n1,n2,cv,gp,dcvdx,dpvdx_ws)
  !
  !$ACC PARALLEL LOOP PRESENT(cv,gp,return_value,dpvdx_ws)
  do n = n1,n2
    !
    mvsc = gp(n,nvisc)
    mcdt = gp(n,ncond)
    !
    dudx = mvsc * dpvdx_ws(n,1,nmx)
    dudy = mvsc * dpvdx_ws(n,2,nmx)
    !
    dvdx = mvsc * dpvdx_ws(n,1,nmy)
    dvdy = mvsc * dpvdx_ws(n,2,nmy)
    !
    ave_ext_rate = two3 * (dudx + dvdy)
    !
    tauxx = dudx + dudx - ave_ext_rate
    tauyy = dvdy + dvdy - ave_ext_rate
    tauxy = dvdx + dudy
    !
    ! Density flux is zero
    !
    return_value(n,1,nec) = zero
    return_value(n,2,nec) = zero
    !
    ! Momentum equations
    !
    return_value(n,1,nmx) = tauxx
    return_value(n,2,nmx) = tauxy
    !
    return_value(n,1,nmy) = tauxy
    return_value(n,2,nmy) = tauyy
    !
    ! Energy Equation
    !
    rho_inv = one/cv(n,nec)
    !
    return_value(n,1,nee) = mcdt*dpvdx_ws(n,1,nee) + rho_inv*cv(n,nmx)*tauxx &
                                                   + rho_inv*cv(n,nmy)*tauxy
    !
    return_value(n,2,nee) = mcdt*dpvdx_ws(n,2,nee) + rho_inv*cv(n,nmx)*tauxy &
                                                   + rho_inv*cv(n,nmy)*tauyy
    !
  end do
  !
  if (present(output_visc_fluxes)) then
    if (output_visc_fluxes) then
      block
        !
        use ovar, only : itcur
        use geomvar_mod, only : xyz
        integer :: io,l,m,n
        character(len=50) :: fname
        !
        write (fname,1) itcur
        open (newunit=io,file=fname,status="replace",action="write")
        do n = 1,size(return_value,dim=1)
          write (io,2) n, (xyz(l,n), l=1,2), &
                         ((return_value(n,l,m), l=1,2), m=nec,nee)
        end do
        close (io)
        !
        1 format ("base_visc_fluxes_at_sp.",i0,".dat")
        2 format (i7,2x,10(2es14.6,:,","))
        !
      end block
    end if
  end if
  !
  if (ncs > 0) then
    !
    if (.not. allocated(mixture_flux_ws)) then
      allocate ( mixture_flux_ws(1:np,1:2) )
      !$ACC ENTER DATA CREATE(mixture_flux_ws)
    else if (size(mixture_flux_ws,1) < np .or. size(mixture_flux_ws,2) /= 2) then
      !$ACC EXIT DATA DELETE(mixture_flux_ws)
      deallocate ( mixture_flux_ws )
      allocate ( mixture_flux_ws(1:np,1:2) )
      !$ACC ENTER DATA CREATE(mixture_flux_ws)
    end if
    !$ACC PARALLEL LOOP PRESENT(mixture_flux_ws)
    do n = n1,n2
      mixture_flux_ws(n,1) = zero
      mixture_flux_ws(n,2) = zero
    end do
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,gp(:,ntemp),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(hsi_ws,gp,dpvdx_ws,return_value,mixture_flux_ws)
      do n = n1,n2
        !
        val = gp(n,nvisc) * schmidt_lam_inv
        hi = hsi_ws(n,m)
        !
        dsdx = val*dpvdx_ws(n,1,m)
        dsdy = val*dpvdx_ws(n,2,m)
        !
        return_value(n,1,m) = dsdx
        return_value(n,2,m) = dsdy
        !
        mixture_flux_ws(n,1) = mixture_flux_ws(n,1) + hi*dsdx
        mixture_flux_ws(n,2) = mixture_flux_ws(n,2) + hi*dsdx
        !
       !return_value(n,1,nee) = return_value(n,1,nee) + hi*dsdx
       !return_value(n,2,nee) = return_value(n,2,nee) + hi*dsdy
        !
      end do
      !
    end do
    !
    if (present(output_visc_fluxes)) then
      if (output_visc_fluxes) then
        block
          !
          use ovar, only : itcur
          use geomvar_mod, only : xyz
          integer :: io,l,m,n
          character(len=50) :: fname
          !
          write (fname,3) itcur
          open (newunit=io,file=fname,status="replace",action="write")
          do n = 1,size(return_value,dim=1)
            write (io,4) n, (xyz(l,n), l=1,2), &
                           ((return_value(n,l,m), l=1,2), m=1,ncs), &
                            (mixture_flux_ws(n,l), l=1,2)
          end do
          close (io)
          3 format ("species_visc_fluxes_at_sp.",i0,".dat")
          4 format (i7,2x,10(2es14.6,:,","))
          !
        end block
      end if
    end if
    !
    !$ACC PARALLEL LOOP PRESENT(return_value,mixture_flux_ws)
    do n = n1,n2
      return_value(n,1,nee) = return_value(n,1,nee) + mixture_flux_ws(n,1)
      return_value(n,2,nee) = return_value(n,2,nee) + mixture_flux_ws(n,2)
    end do
    !
  end if
  !
end subroutine visc_flx_cv_gpu_2d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_flx_cv_gpu_1d(n1,n2,cv,gp,dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use gpu_mod,    only : grad_cv_to_grad_pv_gpu
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: cv(:,:)
  real(wp),    intent(in) :: gp(:,:)
  real(wp),    intent(in) :: dcvdx(:,:,:)
  real(wp), intent(inout) :: return_value(:,:,:)
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: tauxx,dsdx
  real(wp) :: schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  if (.not. allocated(dpvdx_ws)) then
    allocate ( dpvdx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  else if (size(dpvdx_ws,1) < np .or. &
           size(dpvdx_ws,2) /= 1 .or. &
           size(dpvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(dpvdx_ws)
    deallocate ( dpvdx_ws )
    allocate ( dpvdx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(dpvdx_ws)
  end if
  !
  ! Get the gradients of the primitive variables using the
  ! gradients of the conservative variables and the product rule
  !
  call grad_cv_to_grad_pv_gpu(n1,n2,cv,gp,dcvdx,dpvdx_ws)
  !
  ! Density flux is zero
  !
  !$ACC PARALLEL LOOP PRESENT(cv,gp,return_value,dpvdx_ws)
  do n = n1,n2
    !
    tauxx = two * two3 * gp(n,nvisc) * dpvdx_ws(n,1,nmx)
    !
    ! Density flux is zero
    !
    return_value(n,1,nec) = zero
    !
    ! Momentum equation
    !
    return_value(n,1,nmx) = tauxx
    !
    ! Energy Equation
    !
    return_value(n,1,nee) = gp(n,ncond)*dpvdx_ws(n,1,nee) &
                          + tauxx*cv(n,nmx)/cv(n,nec)
    !
  end do
  !
  if (ncs > 0) then
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,gp(:,ntemp),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(hsi_ws,gp,dpvdx_ws,return_value)
      do n = n1,n2
        !
        dsdx = gp(n,nvisc)*schmidt_lam_inv*dpvdx_ws(n,1,m)
        !
        return_value(n,1,m) = dsdx
        !
        return_value(n,1,nee) = return_value(n,1,nee) + hsi_ws(n,m)*dsdx
        !
      end do
      !
    end do
    !
  end if
  !
end subroutine visc_flx_cv_gpu_1d
!
!###############################################################################
!
#ifndef DISABLE_PURE
!pure &
#endif
subroutine visc_wall_flx_gpu(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                             return_value)
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer :: nr
  !
  !. Local Saved Scalars ..
  integer, save :: idx = -1
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "visc_wall_flx_gpu"
  !
continue
  !
  call solver_timer(entering_procedure,pname,idx)
  !
  nr = size(facenrm,dim=1)
  !
  if (nr == 3) then
    call visc_wall_flx_gpu_3d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                              return_value)
  else if (nr == 2) then
    call visc_wall_flx_gpu_2d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                              return_value)
  else
    call visc_wall_flx_gpu_1d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                              return_value)
  end if
  !
  call solver_timer(leaving_procedure,pname,idx)
  !
end subroutine visc_wall_flx_gpu
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_wall_flx_gpu_3d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                                     return_value)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: rho_inv,mvsc,mcdt,ave_ext_rate,tflux
  real(wp) :: tauxx,tauyy,tauzz,tauxy,tauxz,tauyz
  real(wp) :: rnx,velx,dudx,dvdx,dwdx,dtdx,tflx_x,uflux
  real(wp) :: rny,vely,dudy,dvdy,dwdy,dtdy,tflx_y,vflux
  real(wp) :: rnz,velz,dudz,dvdz,dwdz,dtdz,tflx_z,wflux
  real(wp) :: val,dsdx,dsdy,dsdz,sflux,schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  ! For slip wall: all gradients /= zero
  !                uwall /= zero
  !
  ! For adiabatic wall: Temperature gradient == zero
  !                     Velocity gradients /= zero
  !                     uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! For isothermal wall: all gradients /= zero
  !                      uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! Initialize the viscous fluxes to zero.
  ! NOTE: This takes care of the continuity equation
  !
  !$ACC PARALLEL LOOP PRESENT(facenrm,face_cv,face_gp,face_dcvdx,return_value)
  do n = n1,n2
    !
    rnx = facenrm(1,n)
    rny = facenrm(2,n)
    rnz = facenrm(3,n)
    !
    rho_inv = one/face_cv(n,nec,2)
    !
    velx = face_cv(n,nmx,2)*rho_inv
    vely = face_cv(n,nmy,2)*rho_inv
    velz = face_cv(n,nmz,2)*rho_inv
    !
    mvsc = face_gp(n,nvisc,2)
    mcdt = face_gp(n,ncond,2)
    !
    ! NOTE: FOR WALL BCs, THE GRADIENTS STORED IN FACE_DCVDX(:,:,2)
    !       ARE ACTUALLY THE PRIMITVE VARIABLE GRADIENTS
    !
    dudx = mvsc * face_dcvdx(n,1,nmx,2)
    dudy = mvsc * face_dcvdx(n,2,nmx,2)
    dudz = mvsc * face_dcvdx(n,3,nmx,2)
    !
    dvdx = mvsc * face_dcvdx(n,1,nmy,2)
    dvdy = mvsc * face_dcvdx(n,2,nmy,2)
    dvdz = mvsc * face_dcvdx(n,3,nmy,2)
    !
    dwdx = mvsc * face_dcvdx(n,1,nmz,2)
    dwdy = mvsc * face_dcvdx(n,2,nmz,2)
    dwdz = mvsc * face_dcvdx(n,3,nmz,2)
    !
    dtdx = mcdt * face_dcvdx(n,1,nee,2)
    dtdy = mcdt * face_dcvdx(n,2,nee,2)
    dtdz = mcdt * face_dcvdx(n,3,nee,2)
    !
    ave_ext_rate = two3 * (dudx + dvdy + dwdz)
    !
    tauxx = dudx + dudx - ave_ext_rate
    tauyy = dvdy + dvdy - ave_ext_rate
    tauzz = dwdz + dwdz - ave_ext_rate
    !
    tauxy = dvdx + dudy
    tauxz = dwdx + dudz
    tauyz = dwdy + dvdz
    !
    tflx_x = dtdx + velx*tauxx + vely*tauxy + velz*tauxz
    tflx_y = dtdy + velx*tauxy + vely*tauyy + velz*tauyz
    tflx_z = dtdz + velx*tauxz + vely*tauyz + velz*tauzz
    !
    uflux = rnx*tauxx  + rny*tauxy  + rnz*tauxz
    vflux = rnx*tauxy  + rny*tauyy  + rnz*tauyz
    wflux = rnx*tauxz  + rny*tauyz  + rnz*tauzz
    tflux = rnx*tflx_x + rny*tflx_y + rnz*tflx_z
    !
    ! Subtract the normal viscous flux from the
    ! inviscid flux already stored in return_value
    !
    return_value(n,nmx) = return_value(n,nmx) - uflux
    return_value(n,nmy) = return_value(n,nmy) - vflux
    return_value(n,nmz) = return_value(n,nmz) - wflux
    return_value(n,nee) = return_value(n,nee) - tflux
    !
  end do
  !
  ! Compute the viscous fluxes for the species continuity equations
  ! and include their contributions to the energy equation.
  !
  if (ncs > 0) then
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,face_gp(:,ntemp,2),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(facenrm,hsi_ws,face_gp,face_dcvdx,return_value)
      do n = n1,n2
        !
        val = face_gp(n,nvisc,2) * schmidt_lam_inv
        !
        dsdx = val*face_dcvdx(n,1,m,2)*facenrm(1,n)
        dsdy = val*face_dcvdx(n,2,m,2)*facenrm(2,n)
        dsdz = val*face_dcvdx(n,3,m,2)*facenrm(3,n)
        !
        sflux = dsdx + dsdy + dsdz
        !
        return_value(n,m)   = return_value(n,m)   - sflux
        return_value(n,nee) = return_value(n,nee) - sflux*hsi_ws(n,m)
        !
      end do
      !
    end do
    !
  end if
  !
end subroutine visc_wall_flx_gpu_3d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_wall_flx_gpu_2d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                                return_value)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: rho_inv,mvsc,mcdt,ave_ext_rate,tflux
  real(wp) :: tauxx,tauyy,tauxy
  real(wp) :: rnx,velx,dudx,dvdx,dwdx,dtdx,tflx_x,uflux
  real(wp) :: rny,vely,dudy,dvdy,dwdy,dtdy,tflx_y,vflux
  real(wp) :: val,dsdx,dsdy,sflux,schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  ! For slip wall: all gradients /= zero
  !                uwall /= zero
  !
  ! For adiabatic wall: Temperature gradient == zero
  !                     Velocity gradients /= zero
  !                     uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! For isothermal wall: all gradients /= zero
  !                      uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! Initialize the viscous fluxes to zero.
  ! NOTE: This takes care of the continuity equation
  !
  !$ACC PARALLEL LOOP PRESENT(facenrm,face_cv,face_gp,face_dcvdx,return_value)
  do n = n1,n2
    !
    rnx = facenrm(1,n)
    rny = facenrm(2,n)
    !
    rho_inv = one/face_cv(n,nec,2)
    !
    velx = face_cv(n,nmx,2)*rho_inv
    vely = face_cv(n,nmy,2)*rho_inv
    !
    mvsc = face_gp(n,nvisc,2)
    mcdt = face_gp(n,ncond,2)
    !
    ! NOTE: FOR WALL BCs, THE GRADIENTS STORED IN FACE_DCVDX(:,:,2)
    !       ARE ACTUALLY THE PRIMITVE VARIABLE GRADIENTS
    !
    dudx = mvsc * face_dcvdx(n,1,nmx,2)
    dudy = mvsc * face_dcvdx(n,2,nmx,2)
    !
    dvdx = mvsc * face_dcvdx(n,1,nmy,2)
    dvdy = mvsc * face_dcvdx(n,2,nmy,2)
    !
    dtdx = mcdt * face_dcvdx(n,1,nee,2)
    dtdy = mcdt * face_dcvdx(n,2,nee,2)
    !
    ave_ext_rate = two3 * (dudx + dvdy)
    !
    tauxx = dudx + dudx - ave_ext_rate
    tauyy = dvdy + dvdy - ave_ext_rate
    tauxy = dvdx + dudy
    !
    tflx_x = dtdx + velx*tauxx + vely*tauxy
    tflx_y = dtdy + velx*tauxy + vely*tauyy
    !
    uflux = rnx*tauxx  + rny*tauxy
    vflux = rnx*tauxy  + rny*tauyy
    tflux = rnx*tflx_x + rny*tflx_y
    !
    ! Subtract the normal viscous flux from the
    ! inviscid flux already stored in return_value
    !
    return_value(n,nmx) = return_value(n,nmx) - uflux
    return_value(n,nmy) = return_value(n,nmy) - vflux
    return_value(n,nee) = return_value(n,nee) - tflux
    !
  end do
  !
  ! Compute the viscous fluxes for the species continuity equations
  ! and include their contributions to the energy equation.
  !
  if (ncs > 0) then
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,face_gp(:,ntemp,2),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(facenrm,hsi_ws,face_gp,face_dcvdx,return_value)
      do n = n1,n2
        !
        val = face_gp(n,nvisc,2) * schmidt_lam_inv
        !
        dsdx = val*face_dcvdx(n,1,m,2)*facenrm(1,n)
        dsdy = val*face_dcvdx(n,2,m,2)*facenrm(2,n)
        !
        sflux = dsdx + dsdy
        !
        return_value(n,m)   = return_value(n,m)   - sflux
        return_value(n,nee) = return_value(n,nee) - sflux*hsi_ws(n,m)
        !
      end do
      !
    end do
    !
  end if
  !
end subroutine visc_wall_flx_gpu_2d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine visc_wall_flx_gpu_1d(n1,n2,facenrm,face_cv,face_gp,face_dcvdx, &
                                     return_value)
  !
  !.. Use Statements ..
  use ovar,       only : schmidt_lam
  use thermo_mod, only : compute_species_enthalpy
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: m,n,np
  real(wp) :: mvsc,mcdt,tflux,tauxx
  real(wp) :: rnx,velx,dudx,dtdx,tflx_x,uflux
  real(wp) :: val,sflux,schmidt_lam_inv
  !
continue
  !
  np = size(return_value,dim=1)
  !
  ! For slip wall: all gradients /= zero
  !                uwall /= zero
  !
  ! For adiabatic wall: Temperature gradient == zero
  !                     Velocity gradients /= zero
  !                     uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! For isothermal wall: all gradients /= zero
  !                      uwall(nmb:nme) [i.e., wall velocities] == zero
  !
  ! Initialize the viscous fluxes to zero.
  ! NOTE: This takes care of the continuity equation
  !
  !$ACC PARALLEL LOOP PRESENT(facenrm,face_cv,face_gp,face_dcvdx,return_value)
  do n = n1,n2
    !
    rnx = facenrm(1,n)
    !
    velx = face_cv(n,nmx,2)/face_cv(n,nec,2)
    !
    mvsc = face_gp(n,nvisc,2)
    mcdt = face_gp(n,ncond,2)
    !
    ! NOTE: FOR WALL BCs, THE GRADIENTS STORED IN FACE_DCVDX(:,:,2)
    !       ARE ACTUALLY THE PRIMITVE VARIABLE GRADIENTS
    !
    dudx = mvsc * face_dcvdx(n,1,nmx,2)
    dtdx = mcdt * face_dcvdx(n,1,nee,2)
    !
    tauxx = two * two3 * dudx
    !
    tflx_x = dtdx + velx*tauxx
    !
    uflux = rnx*tauxx
    tflux = rnx*tflx_x
    !
    ! Subtract the normal viscous flux from the
    ! inviscid flux already stored in return_value
    !
    return_value(n,nmx) = return_value(n,nmx) - uflux
    return_value(n,nee) = return_value(n,nee) - tflux
    !
  end do
  !
  ! Compute the viscous fluxes for the species continuity equations
  ! and include their contributions to the energy equation.
  !
  if (ncs > 0) then
    !
    if (.not. allocated(hsi_ws)) then
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    else if (size(hsi_ws,1) < np .or. size(hsi_ws,2) /= ncs) then
      !$ACC EXIT DATA DELETE(hsi_ws)
      deallocate ( hsi_ws )
      allocate ( hsi_ws(1:np,1:ncs) )
      !$ACC ENTER DATA CREATE(hsi_ws)
    end if
    !
    call compute_species_enthalpy(n1,n2,face_gp(:,ntemp,2),hsi_ws)
    !
    schmidt_lam_inv = one / schmidt_lam
    !
    do m = 1,ncs
      !
      !$ACC PARALLEL LOOP PRESENT(facenrm,hsi_ws,face_gp,face_dcvdx,return_value)
      do n = n1,n2
        !
        val = face_gp(n,nvisc,2) * schmidt_lam_inv
        !
        sflux = val*face_dcvdx(n,1,m,2)*facenrm(1,n)
        !
        return_value(n,m)   = return_value(n,m)   - sflux
        return_value(n,nee) = return_value(n,nee) - sflux*hsi_ws(n,m)
        !
      end do
      !
    end do
    !
  end if
  !
end subroutine visc_wall_flx_gpu_1d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
     subroutine common_vflx_ave_fluxes_gpu(n1,n2,facenrm,face_cv,face_gp, &
                                           face_dcvdx,return_value)
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer :: nr
  !
  !. Local Saved Scalars ..
  integer, save :: idx = -1
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "common_vflx_ave_fluxes_gpu"
  !
continue
  !
  call solver_timer(entering_procedure,pname,idx)
  !
  nr = size(facenrm,dim=1)
  !
  if (nr == 3) then
    call common_vflx_ave_fluxes_gpu_3d(n1,n2,facenrm,face_cv,face_gp, &
                                       face_dcvdx,return_value)
  else if (nr == 2) then
    call common_vflx_ave_fluxes_gpu_2d(n1,n2,facenrm,face_cv,face_gp, &
                                       face_dcvdx,return_value)
  else
    call common_vflx_ave_fluxes_gpu_1d(n1,n2,facenrm,face_cv,face_gp, &
                                       face_dcvdx,return_value)
  end if
  !
  call solver_timer(leaving_procedure,pname,idx)
  !
end subroutine common_vflx_ave_fluxes_gpu
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine common_vflx_ave_fluxes_gpu_3d(n1,n2,facenrm,face_cv,face_gp, &
                                              face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar, only : LDG_tau, LDG_beta
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np
  real(wp) :: rnx,rny,rnz
  real(wp) :: unx,uny,unz
  real(wp) :: lcv,lfx,lfy,lfz
  real(wp) :: rcv,rfx,rfy,rfz
  real(wp) :: vavex,vavey,vavez
  real(wp) :: ds,vjump,penalty,vflux
  real(wp) :: vflx_x,vflx_y,vflx_z
  !
continue
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(lvflx_ws)) then
    allocate ( lvflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  else if (size(lvflx_ws,1) < np .or. &
           size(lvflx_ws,2) /= 3 .or. &
           size(lvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(lvflx_ws)
    deallocate ( lvflx_ws )
    allocate ( lvflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  end if
  if (.not. allocated(rvflx_ws)) then
    allocate ( rvflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  else if (size(rvflx_ws,1) < np .or. &
           size(rvflx_ws,2) /= 3 .or. &
           size(rvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(rvflx_ws)
    deallocate ( rvflx_ws )
    allocate ( rvflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  end if
  !
  ! Get the left viscous fluxes
  !
  call visc_flx_cv_gpu_3d(n1,n2,face_cv(:,:,1),face_gp(:,:,1), &
                          face_dcvdx(:,:,:,1),lvflx_ws)
  !
  ! Get the right viscous fluxes
  !
  call visc_flx_cv_gpu_3d(n1,n2,face_cv(:,:,2),face_gp(:,:,2), &
                          face_dcvdx(:,:,:,2),rvflx_ws)
  !
  ! Use the LDG method to compute the common viscous flux vector
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,return_value,lvflx_ws,rvflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      rny = facenrm(2,n)
      rnz = facenrm(3,n)
      ds = sqrt(rnx*rnx + rny*rny + rnz*rnz)
      unx = rnx/ds
      uny = rny/ds
      unz = rnz/ds
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      lfx = lvflx_ws(n,1,m)
      lfy = lvflx_ws(n,2,m)
      lfz = lvflx_ws(n,3,m)
      !
      rfx = rvflx_ws(n,1,m)
      rfy = rvflx_ws(n,2,m)
      rfz = rvflx_ws(n,3,m)
      !
      ! Compute the common averaging terms by applying the
      ! averaging operator {{.}} to the viscous flux vectors
      !
      vavex = half*(lfx + rfx)
      vavey = half*(lfy + rfy)
      vavez = half*(lfz + rfz)
      !
      ! Compute the common jump term by applying the differencing (jump)
      ! operator [[.]] to the interface viscous flux vectors
      !
      vjump = unx*(lfx-rfx) + uny*(lfy-rfy) + unz*(lfz-rfz)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Compute the directional common interface viscous fluxes
      !
      vflx_x = vavex + LDG_beta(1)*vjump + penalty*unx
      vflx_y = vavey + LDG_beta(2)*vjump + penalty*uny
      vflx_z = vavez + LDG_beta(3)*vjump + penalty*unz
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      !
      vflux = rnx*vflx_x + rny*vflx_y + rnz*vflx_z
      !
      ! Subtract the common viscous flux from the common
      ! inviscid flux already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - vflux
      !
    end do
  end do
  !
end subroutine common_vflx_ave_fluxes_gpu_3d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine common_vflx_ave_fluxes_gpu_2d(n1,n2,facenrm,face_cv,face_gp, &
                                              face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar, only : LDG_tau, LDG_beta
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np
  real(wp) :: rnx,rny
  real(wp) :: unx,uny
  real(wp) :: lcv,lfx,lfy
  real(wp) :: rcv,rfx,rfy
  real(wp) :: vavex,vavey
  real(wp) :: ds,vjump,penalty,vflux
  real(wp) :: vflx_x,vflx_y
  !
continue
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(lvflx_ws)) then
    allocate ( lvflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  else if (size(lvflx_ws,1) < np .or. &
           size(lvflx_ws,2) /= 2 .or. &
           size(lvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(lvflx_ws)
    deallocate ( lvflx_ws )
    allocate ( lvflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  end if
  if (.not. allocated(rvflx_ws)) then
    allocate ( rvflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  else if (size(rvflx_ws,1) < np .or. &
           size(rvflx_ws,2) /= 2 .or. &
           size(rvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(rvflx_ws)
    deallocate ( rvflx_ws )
    allocate ( rvflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  end if
  !
  ! Get the left viscous fluxes
  !
  call visc_flx_cv_gpu_2d(n1,n2,face_cv(:,:,1),face_gp(:,:,1), &
                          face_dcvdx(:,:,:,1),lvflx_ws)
  !
  ! Get the right viscous fluxes
  !
  call visc_flx_cv_gpu_2d(n1,n2,face_cv(:,:,2),face_gp(:,:,2), &
                          face_dcvdx(:,:,:,2),rvflx_ws)
  !
  ! Use the LDG method to compute the common viscous flux vector
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,return_value,lvflx_ws,rvflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      rny = facenrm(2,n)
      ds = sqrt(rnx*rnx + rny*rny)
      unx = rnx/ds
      uny = rny/ds
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      lfx = lvflx_ws(n,1,m)
      lfy = lvflx_ws(n,2,m)
      !
      rfx = rvflx_ws(n,1,m)
      rfy = rvflx_ws(n,2,m)
      !
      ! Compute the common averaging terms by applying the
      ! averaging operator {{.}} to the viscous flux vectors
      !
      vavex = half*(lfx + rfx)
      vavey = half*(lfy + rfy)
      !
      ! Compute the common jump term by applying the differencing (jump)
      ! operator [[.]] to the interface viscous flux vectors
      !
      vjump = unx*(lfx-rfx) + uny*(lfy-rfy)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Compute the directional common interface viscous fluxes
      !
      vflx_x = vavex + LDG_beta(1)*vjump + penalty*unx
      vflx_y = vavey + LDG_beta(2)*vjump + penalty*uny
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      !
      vflux = rnx*vflx_x + rny*vflx_y
      !
      ! Subtract the common viscous flux from the common
      ! inviscid flux already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - vflux
      !
    end do
  end do
  !
end subroutine common_vflx_ave_fluxes_gpu_2d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine common_vflx_ave_fluxes_gpu_1d(n1,n2,facenrm,face_cv,face_gp, &
                                              face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar, only : LDG_tau, LDG_beta
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_gp(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np
  real(wp) :: rnx,lcv,lfx,rcv,rfx,vavex
  real(wp) :: vjump,penalty,vflux,vflx_x
  !
continue
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(lvflx_ws)) then
    allocate ( lvflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  else if (size(lvflx_ws,1) < np .or. &
           size(lvflx_ws,2) /= 1 .or. &
           size(lvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(lvflx_ws)
    deallocate ( lvflx_ws )
    allocate ( lvflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(lvflx_ws)
  end if
  if (.not. allocated(rvflx_ws)) then
    allocate ( rvflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  else if (size(rvflx_ws,1) < np .or. &
           size(rvflx_ws,2) /= 1 .or. &
           size(rvflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(rvflx_ws)
    deallocate ( rvflx_ws )
    allocate ( rvflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(rvflx_ws)
  end if
  !
  ! Get the left viscous fluxes
  !
  call visc_flx_cv_gpu_1d(n1,n2,face_cv(:,:,1),face_gp(:,:,1), &
                          face_dcvdx(:,:,:,1),lvflx_ws)
  !
  ! Get the right viscous fluxes
  !
  call visc_flx_cv_gpu_1d(n1,n2,face_cv(:,:,2),face_gp(:,:,2), &
                          face_dcvdx(:,:,:,2),rvflx_ws)
  !
  ! Use the LDG method to compute the common viscous flux vector
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,return_value,lvflx_ws,rvflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      lfx = lvflx_ws(n,1,m)
      !
      rfx = rvflx_ws(n,1,m)
      !
      ! Compute the common averaging terms by applying the
      ! averaging operator {{.}} to the viscous flux vectors
      !
      vavex = half*(lfx + rfx)
      !
      ! Compute the common jump term by applying the differencing (jump)
      ! operator [[.]] to the interface viscous flux vectors
      !
      vjump = rnx*(lfx-rfx)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Compute the directional common interface viscous fluxes
      !
      vflx_x = vavex + LDG_beta(1)*vjump + penalty*rnx
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      !
      vflux = rnx*vflx_x
      !
      ! Subtract the common viscous flux from the common
      ! inviscid flux already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - vflux
      !
    end do
  end do
  !
end subroutine common_vflx_ave_fluxes_gpu_1d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
     subroutine common_vflx_ave_sol_and_grad_gpu(n1,n2,facenrm,face_cv, &
                                                 face_dcvdx,return_value)
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer :: nr
  !
  !. Local Saved Scalars ..
  integer, save :: idx = -1
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "common_vflx_ave_sol_and_grad_gpu"
  !
continue
  !
  call solver_timer(entering_procedure,pname,idx)
  !
  nr = size(facenrm,dim=1)
  !
  if (nr == 3) then
    call common_vflx_ave_sol_and_grad_gpu_3d(n1,n2,facenrm,face_cv, &
                                             face_dcvdx,return_value)
  else if (nr == 2) then
    call common_vflx_ave_sol_and_grad_gpu_2d(n1,n2,facenrm,face_cv, &
                                             face_dcvdx,return_value)
  else
    call common_vflx_ave_sol_and_grad_gpu_1d(n1,n2,facenrm,face_cv, &
                                             face_dcvdx,return_value)
  end if
  !
  call solver_timer(leaving_procedure,pname,idx)
  !
end subroutine common_vflx_ave_sol_and_grad_gpu
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
    subroutine common_vflx_ave_sol_and_grad_gpu_3d(n1,n2,facenrm,face_cv, &
                                                    face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar,          only : LDG_tau, LDG_beta
  use thermo_mod,    only : update_thermo_properties
  use transport_mod, only : update_transport_properties
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np,nr
  real(wp) :: vflux,ds,lcv,rcv,vjump,penalty
  real(wp) :: rnx,unx,ldx,rdx,vavex
  real(wp) :: rny,uny,ldy,rdy,vavey
  real(wp) :: rnz,unz,ldz,rdz,vavez
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "common_vflx_ave_sol_and_grad_gpu_3d"
  !
continue
  !
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(com_cv_ws)) then
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  else if (size(com_cv_ws,1) < np .or. size(com_cv_ws,2) /= nq) then
    !$ACC EXIT DATA DELETE(com_cv_ws)
    deallocate ( com_cv_ws )
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  end if
  if (.not. allocated(com_gp_ws)) then
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  else if (size(com_gp_ws,1) < np .or. size(com_gp_ws,2) /= ng) then
    !$ACC EXIT DATA DELETE(com_gp_ws)
    deallocate ( com_gp_ws )
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  end if
  if (.not. allocated(com_dcvdx_ws)) then
    allocate ( com_dcvdx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  else if (size(com_dcvdx_ws,1) < np .or. &
           size(com_dcvdx_ws,2) /= 3 .or. &
           size(com_dcvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_dcvdx_ws)
    deallocate ( com_dcvdx_ws )
    allocate ( com_dcvdx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  end if
  if (.not. allocated(com_vflx_ws)) then
    allocate ( com_vflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  else if (size(com_vflx_ws,1) < np .or. &
           size(com_vflx_ws,2) /= 3 .or. &
           size(com_vflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_vflx_ws)
    deallocate ( com_vflx_ws )
    allocate ( com_vflx_ws(1:np,1:3,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  end if
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,face_dcvdx,com_cv_ws,com_dcvdx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      rny = facenrm(2,n)
      rnz = facenrm(3,n)
      ds = sqrt(rnx*rnx + rny*rny + rnz*rnz)
      unx = rnx/ds
      uny = rny/ds
      unz = rnz/ds
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      ldx = face_dcvdx(n,1,m,1)
      ldy = face_dcvdx(n,2,m,1)
      ldz = face_dcvdx(n,3,m,1)
      !
      rdx = face_dcvdx(n,1,m,2)
      rdy = face_dcvdx(n,2,m,2)
      rdz = face_dcvdx(n,3,m,2)
      !
      ! Get the common solution at the interface using a simple average
      !
      com_cv_ws(n,m) = half*(lcv + rcv)
      !
      ! Apply the averaging operator {{.}} to the gradients
      !
      vavex = half*(ldx + rdx)
      vavey = half*(ldy + rdy)
      vavez = half*(ldz + rdz)
      !
      ! Compute the common jump term by applying the
      ! differencing (jump) operator [[.]] to the gradients
      !
      vjump = unx*(ldx-rdx) + uny*(ldy-rdy) + unz*(ldz-rdz)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Finally, compute the directional common interface gradients
      !
      com_dcvdx_ws(n,1,m) = vavex + LDG_beta(1)*vjump + penalty*unx
      com_dcvdx_ws(n,2,m) = vavey + LDG_beta(2)*vjump + penalty*uny
      com_dcvdx_ws(n,3,m) = vavez + LDG_beta(3)*vjump + penalty*unz
      !
    end do
  end do
  !
  ! Update the common thermodynamic and transport properties from
  ! the common solution
  !
  call update_thermo_properties(n1,n2,com_cv_ws,com_gp_ws, &
                                loc="face",caller_name=pname)
  call update_transport_properties(n1,n2,com_cv_ws,com_gp_ws)
  !
  ! Compute the common viscous flux vector using
  ! the common solution and common gradient
  !
  call visc_flx_cv_gpu_3d(n1,n2,com_cv_ws,com_gp_ws,com_dcvdx_ws,com_vflx_ws)
  !
  ! Subtract the common viscous fluxes from the common
  ! inviscid fluxes already stored within return_value
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,return_value,com_vflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      !
      vflux = facenrm(1,n)*com_vflx_ws(n,1,m) &
            + facenrm(2,n)*com_vflx_ws(n,2,m) &
            + facenrm(3,n)*com_vflx_ws(n,3,m)
      !
      ! Subtract the common viscous flux from the common
      ! inviscid flux already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - vflux
      !
    end do
  end do
  !
end subroutine common_vflx_ave_sol_and_grad_gpu_3d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
subroutine common_vflx_ave_sol_and_grad_gpu_2d(n1,n2,facenrm,face_cv, &
                                                    face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar,          only : LDG_tau, LDG_beta
  use thermo_mod,    only : update_thermo_properties
  use transport_mod, only : update_transport_properties
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np,nr
  real(wp) :: vflux,ds,lcv,rcv,vjump,penalty
  real(wp) :: rnx,unx,ldx,rdx,vavex
  real(wp) :: rny,uny,ldy,rdy,vavey
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "common_vflx_ave_sol_and_grad_gpu_2d"
  !
continue
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(com_cv_ws)) then
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  else if (size(com_cv_ws,1) < np .or. size(com_cv_ws,2) /= nq) then
    !$ACC EXIT DATA DELETE(com_cv_ws)
    deallocate ( com_cv_ws )
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  end if
  if (.not. allocated(com_gp_ws)) then
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  else if (size(com_gp_ws,1) < np .or. size(com_gp_ws,2) /= ng) then
    !$ACC EXIT DATA DELETE(com_gp_ws)
    deallocate ( com_gp_ws )
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  end if
  if (.not. allocated(com_dcvdx_ws)) then
    allocate ( com_dcvdx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  else if (size(com_dcvdx_ws,1) < np .or. &
           size(com_dcvdx_ws,2) /= 2 .or. &
           size(com_dcvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_dcvdx_ws)
    deallocate ( com_dcvdx_ws )
    allocate ( com_dcvdx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  end if
  if (.not. allocated(com_vflx_ws)) then
    allocate ( com_vflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  else if (size(com_vflx_ws,1) < np .or. &
           size(com_vflx_ws,2) /= 2 .or. &
           size(com_vflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_vflx_ws)
    deallocate ( com_vflx_ws )
    allocate ( com_vflx_ws(1:np,1:2,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  end if
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,face_dcvdx,com_cv_ws,com_dcvdx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      rny = facenrm(2,n)
      ds = sqrt(rnx*rnx + rny*rny)
      unx = rnx/ds
      uny = rny/ds
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      ldx = face_dcvdx(n,1,m,1)
      ldy = face_dcvdx(n,2,m,1)
      !
      rdx = face_dcvdx(n,1,m,2)
      rdy = face_dcvdx(n,2,m,2)
      !
      ! Get the common solution at the interface using a simple average
      !
      com_cv_ws(n,m) = half*(lcv + rcv)
      !
      ! Apply the averaging operator {{.}} to the gradients
      !
      vavex = half*(ldx + rdx)
      vavey = half*(ldy + rdy)
      !
      ! Compute the common jump term by applying the
      ! differencing (jump) operator [[.]] to the gradients
      !
      vjump = unx*(ldx-rdx) + uny*(ldy-rdy)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Finally, compute the directional common interface gradients
      !
      com_dcvdx_ws(n,1,m) = vavex + LDG_beta(1)*vjump + penalty*unx
      com_dcvdx_ws(n,2,m) = vavey + LDG_beta(2)*vjump + penalty*uny
      !
    end do
  end do
  !
  ! Update the common thermodynamic and transport properties from
  ! the common solution
  !
  call update_thermo_properties(n1,n2,com_cv_ws,com_gp_ws, &
                                loc="face",caller_name=pname)
  call update_transport_properties(n1,n2,com_cv_ws,com_gp_ws)
  !
  ! Compute the common viscous flux vector using
  ! the common solution and common gradient
  !
  call visc_flx_cv_gpu_2d(n1,n2,com_cv_ws,com_gp_ws,com_dcvdx_ws,com_vflx_ws)
  !
  ! Subtract the common viscous fluxes from the common
  ! inviscid fluxes already stored within return_value
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,return_value,com_vflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      !
      vflux = facenrm(1,n)*com_vflx_ws(n,1,m) + facenrm(2,n)*com_vflx_ws(n,2,m)
      !
      ! Subtract the common viscous flux from the common
      ! inviscid flux already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - vflux
      !
    end do
  end do
  !
end subroutine common_vflx_ave_sol_and_grad_gpu_2d
!
!###############################################################################
!
!#ifndef DISABLE_PURE
!pure &
!#endif
    subroutine common_vflx_ave_sol_and_grad_gpu_1d(n1,n2,facenrm,face_cv, &
                                                    face_dcvdx,return_value)
  !
  !.. Use Statements ..
  use ovar,          only : LDG_tau, LDG_beta
  use thermo_mod,    only : update_thermo_properties
  use transport_mod, only : update_transport_properties
  !
  !.. Formal Arguments ..
  integer,     intent(in) :: n1,n2
  real(wp),    intent(in) :: facenrm(:,:)
  real(wp),    intent(in) :: face_cv(:,:,:)
  real(wp),    intent(in) :: face_dcvdx(:,:,:,:)
  real(wp), intent(inout) :: return_value(:,:)
  !
  !.. Local Scalars ..
  integer  :: n,m,np
  real(wp) :: lcv,rcv,vjump,penalty
  real(wp) :: rnx,ldx,rdx,vavex
  !
  !.. Local Parameters ..
  character(len=*), parameter :: pname = "common_vflx_ave_sol_and_grad_gpu_1d"
  !
continue
  !
  np = size(face_dcvdx,dim=1)
  !
  if (.not. allocated(com_cv_ws)) then
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  else if (size(com_cv_ws,1) < np .or. size(com_cv_ws,2) /= nq) then
    !$ACC EXIT DATA DELETE(com_cv_ws)
    deallocate ( com_cv_ws )
    allocate ( com_cv_ws(1:np,1:nq) )
    !$ACC ENTER DATA CREATE(com_cv_ws)
  end if
  if (.not. allocated(com_gp_ws)) then
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  else if (size(com_gp_ws,1) < np .or. size(com_gp_ws,2) /= ng) then
    !$ACC EXIT DATA DELETE(com_gp_ws)
    deallocate ( com_gp_ws )
    allocate ( com_gp_ws(1:np,1:ng) )
    !$ACC ENTER DATA CREATE(com_gp_ws)
  end if
  if (.not. allocated(com_dcvdx_ws)) then
    allocate ( com_dcvdx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  else if (size(com_dcvdx_ws,1) < np .or. &
           size(com_dcvdx_ws,2) /= 1 .or. &
           size(com_dcvdx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_dcvdx_ws)
    deallocate ( com_dcvdx_ws )
    allocate ( com_dcvdx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(com_dcvdx_ws)
  end if
  if (.not. allocated(com_vflx_ws)) then
    allocate ( com_vflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  else if (size(com_vflx_ws,1) < np .or. &
           size(com_vflx_ws,2) /= 1 .or. &
           size(com_vflx_ws,3) /= nq) then
    !$ACC EXIT DATA DELETE(com_vflx_ws)
    deallocate ( com_vflx_ws )
    allocate ( com_vflx_ws(1:np,1:1,1:nq) )
    !$ACC ENTER DATA CREATE(com_vflx_ws)
  end if
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,face_cv,face_dcvdx,com_cv_ws,com_dcvdx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      rnx = facenrm(1,n)
      !
      lcv = face_cv(n,m,1)
      rcv = face_cv(n,m,2)
      !
      ldx = face_dcvdx(n,1,m,1)
      rdx = face_dcvdx(n,1,m,2)
      !
      ! Get the common solution at the interface using a simple average
      !
      com_cv_ws(n,m) = half*(lcv + rcv)
      !
      ! Apply the averaging operator {{.}} to the gradients
      !
      vavex = half*(ldx + rdx)
      !
      ! Compute the common jump term by applying the
      ! differencing (jump) operator [[.]] to the gradients
      !
      vjump = rnx*(ldx-rdx)
      !
      ! Compute the penalty term (simply the differencing (jump)
      ! operator [[.]] applied to the interface solutions)
      !
      penalty = LDG_tau*(rcv-lcv)
      !
      ! Finally, compute the directional common interface gradients
      !
      com_dcvdx_ws(n,1,m) = vavex + LDG_beta(1)*vjump + penalty*rnx
      !
    end do
  end do
  !
  ! Update the common thermodynamic and transport properties from
  ! the common solution
  !
  call update_thermo_properties(n1,n2,com_cv_ws,com_gp_ws, &
                                loc="face",caller_name=pname)
  call update_transport_properties(n1,n2,com_cv_ws,com_gp_ws)
  !
  ! Compute the common viscous flux vector using
  ! the common solution and common gradient
  !
  call visc_flx_cv_gpu_1d(n1,n2,com_cv_ws,com_gp_ws,com_dcvdx_ws,com_vflx_ws)
  !
  ! Subtract the common viscous fluxes from the common
  ! inviscid fluxes already stored within return_value
  !
  !$ACC PARALLEL LOOP COLLAPSE(2) &
  !$ACC&              PRESENT(facenrm,return_value,com_vflx_ws)
  do m = 1,nq
    do n = n1,n2
      !
      ! Use area face normals to compute the final common
      ! viscous flux normal to the face at this flux point
      ! and subtract it from the common inviscid flux
      ! already stored within return_value
      !
      return_value(n,m) = return_value(n,m) - facenrm(1,n)*com_vflx_ws(n,1,m)
      !
    end do
  end do
  !
end subroutine common_vflx_ave_sol_and_grad_gpu_1d
!
!###############################################################################
!
end module visc_flux_mod
