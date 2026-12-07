subroutine eqm_bpsi(ivec,zR,zZ,zphi,init,BR,BZ,BPHI,zpsi,ipsi,ierr)

  !  compute B vector on (R,Z) grid -- psi(R,Z) presumed known.

  !  **valid only for axisymmetric equilibria**

  !  axisymmetry is assumed... phi argument is ignored, but left in so
  !  that the routine can be used as an argument of the eqm_brz subroutine

  use xplasma_definitions
  use eqi_rzbox_module
  implicit NONE

  integer ivec                      ! vector lengths
  real*8 zR(ivec),zZ(ivec),zphi(ivec) ! locations to evaluate B vector

  integer init                      ! init-cleanup-compute control flag

  !  init=1  -- initialize
  !  init=2  -- cleanup
  !  init=0  -- compute

  !  ...a vector of B vectors...
  real*8 BR(ivec),BZ(ivec),BPHI(ivec) ! field vectors components (returned)

  real*8 zpsi(ivec)                 ! psi(poloidal) returned.
  !  for this routine, zpsi is a placeholder, it is not touched.
  !  the place holder is necessary to make this routine usable as a passed
  !  argument "userbvec" in xplasma_brz.

  integer ipsi                      ! =0 returned, no psi(poloidal) flag
  !  Psi is input, not output, in this routine.

  integer ierr                      ! completion code, 0=OK

  !--------------------------------

  real*8, dimension(:), allocatable :: zg,zrho,zchi,zRloc,zZloc,zdeti
  real*8, dimension(:,:), allocatable :: f2,f5
  real*8 zRaxis,zZaxis,zdum

  logical ioutsid(ivec),axisymm

  integer i,id_bmod,id_psi,id_g,id_Rgrid,id_Zgrid,id_R,id_Z,id_map

  integer :: id5(5),idth(5),idrho(5)
  integer :: id2(2),idR(2),idZ(2)
  integer,parameter :: idRdth=1,idRdrho=2,idZdth=3,idZdrho=4,idpsidrho=5

  integer :: nsnccwb,nsnccwi

  integer ivecin,ivecout
  integer, dimension(:), allocatable :: iregion

  real*8, parameter :: zrhomin = 1.0d-12
  !--------------------------------

  call xplasma_global_info(sp,ierr, axisymm=axisymm, &
       bphi_ccw=nsnccwb, jphi_ccw=nsnccwi)
  if(ierr.ne.0) return

  if(.not.axisymm) then
     ierr=107
     call xplasma_errmsg_append(sp,' ?eqm_bpsi: plasma must be axisymmetric!')
     go to 900
  endif

  ipsi=0

  !  cleanup call

  if(init.eq.2) then
     !  nothing need be done
     go to 900
  endif

  !  initialization; error checks done once...

  call xplasma_common_ids(sp,ierr, id_bmod=id_bmod,id_psi=id_psi,id_g=id_g, &
       id_R=id_R,id_Z=id_Z)

  if(init.eq.1) then

     if(min(id_bmod,id_psi,abs(nsnccwi),abs(nsnccwb)).eq.0) then
        call xplasma_errmsg_append(sp, &
             ' ?eqm_bpsi: core plasma equilibrium & fields must be defined!')
        ierr=608
        go to 900
     endif

     call xplasma_find_item(sp,'__RGRID',id_Rgrid,ierr,nf_noerr=.TRUE.)
     call xplasma_find_item(sp,'__ZGRID',id_Zgrid,ierr,nf_noerr=.TRUE.)

     if(min(id_Rgrid,id_Zgrid).eq.0) then
        call xplasma_errmsg_append(sp, &
             ' ?eqm_bpsi: R & Z external grids must be defined first.')
        ierr=615
        go to 900
     endif

     call xplasma_mag_axis(sp,ierr, zRaxis,zZaxis)
     if(ierr.ne.0) then
        ierr=9999
        call xplasma_errmsg_append(sp, &
             ' ?eqm_bpsi: unexpected error in xplasma_mag_axis call.')
        go to 900
     endif

     !  psi(R,Z) must exist

     call xplasma_eval_prof(sp,id_psi, &
          xplasma_R_coord,zRaxis,xplasma_Z_coord,zZaxis, &
          zdum,ierr)
     if(ierr.ne.0) then
        call xplasma_errmsg_append(sp, &
             ' ?eqm_bpsi: test evaluation of Psi(R,Z) failed.')
        go to 900
     endif

     !----------------------------------
     !  OK...
     go to 900                      ! exit initialization
  endif

  !  evaluation...

  allocate(zrho(ivec),zchi(ivec),zg(ivec),iregion(ivec))
  call eqi_fastinv(ivec,zR,zZ,zphi,zrhomin,zrho,zchi,iregion,ierr)
  if(ierr.ne.0) then
     deallocate(zrho,zchi,zg,iregion)
     go to 900
  endif

  do i=1,ivec
     if(zrho(i).gt.(1.0d0)) then
        !  outside core region
        ioutsid(i)=.TRUE.
        zrho(i)=1.00d0
     else
        !  inside core region and...
        ioutsid(i)=.FALSE.       ! core BR,BZ are available
     endif
  enddo

  !  ioutsid(i)=.FALSE. means (BR,BZ) will be evaluated by interpolating
  !    core BR(chi,phi) and BZ(chi,phi) functions;
  !  ioutsid(i)=.TRUE. means (BR,BZ) will be evaluated via 1/R * grad(psi)

  !  do Bphi now...

  call xplasma_eval_prof(sp,id_g,zrho,zg,ierr)
  if(ierr.ne.0) then
     deallocate(zrho,zchi,zg,iregion)
     go to 900
  endif

  do i=1,ivec
     Bphi(i)=nsnccwb*zg(i)/zR(i)
  enddo

  !  OK for (1/R)grad(Psi) ^ e_phi need to sort inside and outside pts...

  allocate(zRloc(ivec),zZloc(ivec))

  ivecin=0
  ivecout=0
  do i=1,ivec
     if(ioutsid(i)) then
        ivecout=ivecout+1
        zRloc(ivecout)=zR(i)
        zZloc(ivecout)=zZ(i)
     else
        ivecin=ivecin+1
        zrho(ivecin)=zrho(i)
        zchi(ivecin)=zchi(i)
     endif
  enddo

  !  evaluate inside pts

  if(ivecin.gt.0) then

     !  set up to evaluate {R,Z,Psi} derivatives; settings must be consistent
     !  with parameters idRdrho, etc.
     id5(1:2)=id_R
     id5(3:4)=id_Z
     id5(5)=id_psi
     idth = (/1, 0, 1, 0, 0/)  ! d/dth controls
     idrho= (/0, 1, 0, 1, 1/)  ! d/drho controls

     allocate(f5(ivecin,5),zdeti(ivecin))

     call xplasma_eval_prof(sp,id5, &
          xplasma_theta_coord,zchi(1:ivecin),xplasma_rho_coord,zrho(1:ivecin),&
          f5,ierr, ideriv1s=idth, ideriv2s=idrho)

     if(ierr.eq.0) then
        ! fold in sign factor (direction of current) & 1/det[metric Jacobian]

        zdeti = nsnccwi/(f5(1:ivecin,idRdth)*f5(1:ivecin,idZdrho) - &
             f5(1:ivecin,idZdth)*f5(1:ivecin,idRdrho))

        !  copy back

        ivecin=0
        do i=1,ivec
           if(.not.ioutsid(i)) then
              ivecin=ivecin+1
              BR(i)=f5(ivecin,idpsidrho)*f5(ivecin,idRdth)*zdeti(ivecin)/zR(i)
              BZ(i)=f5(ivecin,idpsidrho)*f5(ivecin,idZdth)*zdeti(ivecin)/zR(i)
           endif
        enddo
     endif
     deallocate(f5,zdeti)
  endif
  if(ierr.ne.0) then
     deallocate(zrho,zchi,zg,iregion,zRloc,zZloc)
     go to 900
  endif

  !  evaluate outside points using gradpsi & note sign factor...

  if(ivecout.gt.0) then

     !  lookup on psi's R,Z grid

     allocate(f2(ivecout,2))

     id2(1:2)=id_psi
     idR = (/ 1, 0 /)
     idZ = (/ 0, 1 /)

     call xplasma_eval_prof(sp,id2, &
          xplasma_R_coord,zRloc(1:ivecout),xplasma_Z_coord,zZloc(1:ivecout), &
          f2,ierr, ideriv1s=idR, ideriv2s=idZ)

     if(ierr.eq.0) then

        !  f2(:,1) = dPsi/dR
        !  f2(:,2) = dPsi/dZ

        ivecout=0
        do i=1,ivec
           if(ioutsid(i)) then
              ivecout=ivecout+1
              BR(i)=nsnccwi*f2(ivecout,2)/zRloc(ivecout)  ! or /zR(i)
              BZ(i)=-nsnccwi*f2(ivecout,1)/zRloc(ivecout) ! or /zR(i)
           endif
        enddo
     endif

  endif

  deallocate(zrho,zchi,zg,iregion,zRloc,zZloc)
  if(ierr.ne.0) then
     go to 900
  else
     go to 1000
  endif

900 continue
  bphi=0.0d0
  bz=0.0d0
  br=0.0d0

1000 continue

end subroutine eqm_bpsi

! Opt-in experimental callback. Original eqm_bpsi remains unchanged.
! Same callback ABI; uses the active XPLASMA object, as eqm_bpsi does.
subroutine eqm_bpsi_unified(ivec,zR,zZ,zphi,init,BR,BZ,BPHI,zpsi,ipsi,ierr)
  use xplasma_definitions
  use eqi_rzbox_module, only: sp
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  implicit none
  integer :: ivec,init,ipsi,ierr
  real*8 :: zR(ivec),zZ(ivec),zphi(ivec),BR(ivec),BZ(ivec),BPHI(ivec),zpsi(ivec)
  real*8 :: deriv(ivec,2)
  integer :: idp,ids(2),sgn
  ! Preserve native toroidal field and initialization semantics.
  call eqm_bpsi(ivec,zR,zZ,zphi,init,BR,BZ,BPHI,zpsi,ipsi,ierr)
  if(ierr/=0.or.init/=0) return
  if(any(zR<=0.0d0)) then
     ierr=9999
     return
  endif
  call xplasma_global_info(sp,ierr,jphi_ccw=sgn)
  if(ierr/=0) return
  call xplasma_profId(sp,'PSI_RZ',idp)
  if(idp<=0.or.abs(sgn)/=1) then
     ierr=615
     return
  endif
  ids=idp
  call xplasma_eval_prof(sp,ids,xplasma_R_coord,zR,xplasma_Z_coord,zZ, &
       deriv,ierr,ideriv1s=[1,0],ideriv2s=[0,1])
  if(ierr/=0) return
  if(.not.all(ieee_is_finite(deriv))) then
     ierr=9999
     return
  endif
  BR=sgn*deriv(:,2)/zR
  BZ=-sgn*deriv(:,1)/zR
end subroutine eqm_bpsi_unified

! Read-only comparison at caller-supplied points (meters). No profile creation.
! Caller must establish the same active sp and fast inverse map as eqm_bpsi.
subroutine xplasma_check_rz_consistency(n,r,z,phi,lun,ierr)
  use xplasma_definitions
  use eqi_rzbox_module, only: sp
  implicit none
  integer, intent(in) :: n,lun
  integer, intent(out) :: ierr
  real*8, intent(in) :: r(n),z(n),phi(n)
  real*8 :: rr(n),zz(n),pp(n),a(n),b(n),c(n),u(n),v(n),w(n),psi(n)
  real*8 :: rho(n),chi(n),f(n,3),res(n),bp1,bp2,angle,mag1,mag2
  integer :: ipsi,i,idp,ids(3),region(n)
  ierr=0
  if(n<=0) return
  rr=r; zz=z; pp=phi; psi=0.0d0
  call eqm_bpsi(n,rr,zz,pp,0,a,b,c,psi,ipsi,ierr)
  if(ierr/=0) return
  call eqm_bpsi_unified(n,rr,zz,pp,0,u,v,w,psi,ipsi,ierr)
  if(ierr/=0) return
  call eqi_fastinv(n,rr,zz,pp,1.0d-12,rho,chi,region,ierr)
  if(ierr/=0) return
  call xplasma_profId(sp,'PSI_RZ',idp)
  if(idp<=0) then
     ierr=615
     return
  endif
  ids=idp
  call xplasma_eval_prof(sp,ids,xplasma_R_coord,rr,xplasma_Z_coord,zz, &
       f,ierr,ideriv1s=[2,1,0],ideriv2s=[0,0,2])
  if(ierr/=0) return
  res=f(:,1)-f(:,2)/rr+f(:,3)
  write(lun,'(a)') '# R Z rho BR_old BZ_old Bphi_old BR_psi BZ_psi Bphi_psi B_old B_psi angle_deg GS_res'
  do i=1,n
     bp1=hypot(a(i),b(i)); bp2=hypot(u(i),v(i))
     angle=-1.0d0 ! undefined at a poloidal null
     if(min(bp1,bp2)>1.0d-12) then
        angle=atan2(abs(a(i)*v(i)-b(i)*u(i)),a(i)*u(i)+b(i)*v(i))*180.0d0/acos(-1.0d0)
     endif
     mag1=hypot(bp1,c(i)); mag2=hypot(bp2,w(i))
     write(lun,'(13(es23.15,1x))') rr(i),zz(i),rho(i),a(i),b(i),c(i),u(i),v(i),w(i),mag1,mag2,angle,res(i)
  enddo
end subroutine xplasma_check_rz_consistency

! Stage 2: explicit object, existing grid and cell centers; no profile changes.
subroutine xplasma_rz_stage2(s,lun,ierr)
  use xplasma_definitions
  use eqi_rzbox_module, only: sp
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  implicit none
  type(xplasma), pointer, intent(in) :: s
  integer,intent(in) :: lun
  integer,intent(out) :: ierr
  type(xplasma),pointer :: saved
  integer :: ir,iz,nr,nz,ip,ib(4),ids(12),map,sgn,i,j,k,m,n,ipsi,ios
  integer,allocatable :: region(:)
  real*8,allocatable :: rg(:),zg(:),r(:),z(:),phi(:),rho(:),chi(:),a(:,:),f(:,:),c(:,:),dummy(:)
  real*8 :: b(3),bm,db(2),g,gr,gz,ang,divc,gs,den
  integer :: dr(12),dz(12)
  integer :: ie,failed,written,first_error
  character(40) :: operation
  ierr=0
  saved=>sp
  sp=>s
  call xplasma_find_item(s,'__FASTMAP',map,ierr,nf_noerr=.TRUE.)
  if(ierr/=0) goto 900
  if(map<=0) then
     ierr=615 ! do not create a map in a diagnostic
     goto 900
  endif
  call xplasma_gridId(s,'__RGRID',ir)
  call xplasma_gridId(s,'__ZGRID',iz)
  call xplasma_profId(s,'PSI_RZ',ip)
  call xplasma_profId(s,'BR_RZ',ib(1))
  call xplasma_profId(s,'BZ_RZ',ib(2))
  call xplasma_profId(s,'BPHI_RZ',ib(3))
  call xplasma_profId(s,'BMOD_RZ',ib(4))
  if(min(ir,iz,ip,minval(ib))<=0) then
     ierr=615
     goto 900
  endif
  call xplasma_global_info(s,ierr,jphi_ccw=sgn)
  if(ierr/=0) goto 900
  if(abs(sgn)/=1) then
     ierr=9999
     goto 900
  endif
  call xplasma_grid_size(s,ir,nr,ierr)
  if(ierr/=0) goto 900
  call xplasma_grid_size(s,iz,nz,ierr)
  if(ierr/=0) goto 900
  allocate(rg(nr),zg(nz))
  call xplasma_grid(s,ir,rg,ierr)
  if(ierr/=0) goto 900
  call xplasma_grid(s,iz,zg,ierr)
  if(ierr/=0) goto 900
  if(min(nr,nz)<2.or.minval(rg)<=0) then
     ierr=9999
     goto 900
  endif
  write(lun,'(a)',iostat=ios) '# kind R Z rho region psi psi_R psi_Z psi_RR psi_RZ psi_ZZ '// &
       'BR_A BZ_A BT_A BR_B BZ_B BT_B BR_C BZ_C BT_C B_C B_A B_B '// &
       'dB_C_dR dB_C_dZ dB_Bmix_dR dB_Bmix_dZ angle_AB_deg divB_C GS'
  if(ios/=0) goto 800
  if(any(rg(2:)<=rg(:nr-1)).or.any(zg(2:)<=zg(:nz-1))) goto 800
  write(lun,'(a)') '# Stage 2.2: second derivatives estimated from first derivatives; step 0.01 grid spacing'
  ! Bmix uses scalar-flux poloidal components and stored toroidal spline;
  ! its derivatives are exact for that mixed representation, not native g.
  failed=0; written=0; first_error=0
  do m=0,1
     do j=1,nz-m
        n=nr-m
        allocate(r(n),z(n),phi(n),rho(n),chi(n),region(n),a(n,3),f(n,6),c(n,12),dummy(n))
        do i=1,n
           r(i)=0.5d0*(rg(i)+rg(i+m))
           z(i)=0.5d0*(zg(j)+zg(j+m))
        enddo
        phi=0; dummy=0
        call evaluate(1,n,ie,operation)
        if(ie==0) then
           call write_rows(1,n)
           if(ios/=0) goto 800
        else
           if(failed==0) then
              write(lun,'(a,a,i8,a,2i8)') '# Batch failure: ',trim(operation),ie,' kind,row=',m,j
              call xplasma_error(s,ie,6)
           endif
           if(ie==513) then
              ierr=ie
              goto 900
           endif
           do i=1,n
              call evaluate(i,i,ie,operation)
              if(ie==0) then
                 call write_rows(i,i)
                 if(ios/=0) goto 800
              else
                 failed=failed+1
                 if(first_error==0) first_error=ie
                 if(failed<=20) then
                    write(lun,'(a,a,2i8,2es24.16)') '# Point failure: ',trim(operation),ie,m,r(i),z(i)
                    call xplasma_error(s,ie,6)
                 endif
                 if(ie==513.or.failed>=100) then
                    ierr=ie
                    goto 900
                 endif
              endif
           enddo
        endif
        deallocate(r,z,phi,rho,chi,region,a,f,c,dummy)
     enddo
  enddo
  write(lun,'(a,i8,a,i8)') '# Successful rows: ',written,' failed points: ',failed
  ierr=first_error
  goto 900
800 ierr=9999
900 continue
  if(ierr/=0) then
     write(lun,'(a,i8)') '# STAGE2 ierr = ',ierr
     call xplasma_error(s,ierr,6)
  endif
  flush(lun)
  sp=>saved
contains
  subroutine evaluate(lo,hi,err,op)
    integer,intent(in) :: lo,hi
    integer,intent(out) :: err
    character(*),intent(out) :: op
    integer :: nv
    real*8 :: rl(hi-lo+1),ru(hi-lo+1),zl(hi-lo+1),zu(hi-lo+1)
    real*8 :: fm(hi-lo+1,2),fp(hi-lo+1,2),hr,hz
    nv=hi-lo+1
    op='eqi_fastinv'
    call eqi_fastinv(nv,r(lo:hi),z(lo:hi),phi(lo:hi),1.0d-12, &
         rho(lo:hi),chi(lo:hi),region(lo:hi),err)
    if(err/=0) return
    op='eqm_bpsi'
    call eqm_bpsi(nv,r(lo:hi),z(lo:hi),phi(lo:hi),0, &
         a(lo:hi,1),a(lo:hi,2),a(lo:hi,3),dummy(lo:hi),ipsi,err)
    if(err/=0) return
    op='PSI_RZ derivatives'
    ids=ip
    call xplasma_eval_prof(s,ids(1:3),xplasma_R_coord,r(lo:hi),xplasma_Z_coord,z(lo:hi), &
         f(lo:hi,1:3),err,ideriv1s=[0,1,0],ideriv2s=[0,0,1])
    if(err/=0) return
    ! C1 Hermite: estimate second derivatives from first derivatives.
    hr=0.01d0*minval(rg(2:)-rg(:nr-1))
    hz=0.01d0*minval(zg(2:)-zg(:nz-1))
    rl=max(rg(1),r(lo:hi)-hr); ru=min(rg(nr),r(lo:hi)+hr)
    zl=max(zg(1),z(lo:hi)-hz); zu=min(zg(nz),z(lo:hi)+hz)
    op="PSI_RZ finite differences R"
    call xplasma_eval_prof(s,ids(1:2),xplasma_R_coord,rl,xplasma_Z_coord,z(lo:hi), &
         fm,err,ideriv1s=[1,0],ideriv2s=[0,1])
    if(err/=0) return
    call xplasma_eval_prof(s,ids(1:2),xplasma_R_coord,ru,xplasma_Z_coord,z(lo:hi), &
         fp,err,ideriv1s=[1,0],ideriv2s=[0,1])
    if(err/=0) return
    f(lo:hi,4)=(fp(:,1)-fm(:,1))/(ru-rl)
    f(lo:hi,5)=(fp(:,2)-fm(:,2))/(ru-rl)
    op="PSI_RZ finite differences Z"
    call xplasma_eval_prof(s,ids(1:2),xplasma_R_coord,r(lo:hi),xplasma_Z_coord,zl, &
         fm,err,ideriv1s=[1,0],ideriv2s=[0,1])
    if(err/=0) return
    call xplasma_eval_prof(s,ids(1:2),xplasma_R_coord,r(lo:hi),xplasma_Z_coord,zu, &
         fp,err,ideriv1s=[1,0],ideriv2s=[0,1])
    if(err/=0) return
    f(lo:hi,5)=0.5d0*(f(lo:hi,5)+(fp(:,1)-fm(:,1))/(zu-zl))
    f(lo:hi,6)=(fp(:,2)-fm(:,2))/(zu-zl)
    if(err/=0) return
    op='magnetic profile derivatives'
    ids=[ib,ib,ib]; dr=[0,0,0,0,1,1,1,1,0,0,0,0]; dz=[0,0,0,0,0,0,0,0,1,1,1,1]
    call xplasma_eval_prof(s,ids,xplasma_R_coord,r(lo:hi),xplasma_Z_coord,z(lo:hi), &
         c(lo:hi,:),err,ideriv1s=dr,ideriv2s=dz)
    if(err/=0) return
    op='nonfinite values'
    if(.not.all(ieee_is_finite(a(lo:hi,:))).or. &
       .not.all(ieee_is_finite(f(lo:hi,:))).or. &
       .not.all(ieee_is_finite(c(lo:hi,:))).or. &
       .not.all(ieee_is_finite(rho(lo:hi)))) err=9999
  end subroutine evaluate
  subroutine write_rows(lo,hi)
    integer,intent(in) :: lo,hi
    integer :: k
    ios=0
    do k=lo,hi
        b=[sgn*f(k,3)/r(k),-sgn*f(k,2)/r(k),a(k,3)]
        bm=norm2(b); ang=-1
        if(min(norm2(a(k,1:2)),norm2(b(1:2)))>1d-10) &
             ang=atan2(abs(a(k,1)*b(2)-a(k,2)*b(1)),dot_product(a(k,1:2),b(1:2)))*180/acos(-1d0)
        g=r(k)*c(k,3); gr=c(k,3)+r(k)*c(k,7); gz=r(k)*c(k,11)
        den=sqrt(f(k,2)**2+f(k,3)**2+g*g)
        db=0
        if(den>tiny(den)) then
           db(1)=-den/r(k)**2+(f(k,2)*f(k,4)+f(k,3)*f(k,5)+g*gr)/(r(k)*den)
           db(2)=(f(k,2)*f(k,5)+f(k,3)*f(k,6)+g*gz)/(r(k)*den)
        endif
        divc=c(k,1)/r(k)+c(k,5)+c(k,10)
        gs=f(k,4)-f(k,2)/r(k)+f(k,6)
        write(lun,'(i1,1x,3(es24.16,1x),i2,1x,25(es24.16,1x))',iostat=ios) &
             m,r(k),z(k),rho(k),region(k),f(k,:),a(k,:),b,c(k,1:4),norm2(a(k,:)),bm, &
             c(k,8),c(k,12),db,ang,divc,gs
        if(ios/=0) return
        written=written+1
    enddo
  end subroutine write_rows
end subroutine xplasma_rz_stage2
