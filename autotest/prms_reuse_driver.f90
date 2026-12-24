! Compare the complete PRMS gravity kernel with exact reuse disabled/enabled.
program test_prms_reuse
  use iso_fortran_env, only: int64
  use PRMS_MODULE, only: Timestep, Dprst_flag, Print_debug
  use GLOBAL, only: IUNIT
  use PRMS_FLOWVARS, only: Gravity_stor_res
  use PRMS_SRUNOFF, only: Dprst_seep_hru
  use PRMS_SOILZONE, only: Hru_gvr_count,Hru_gvr_index,Gvr_hru_pct_adjusted, &
       Gw2sm_grav,Sm2gw_grav,Grav_uz_depth,Grav_reuse_enabled,grav_reuse_reset, &
       Grav_reuse_hits,Grav_cells_reused,Grav_step
  implicit none
  integer :: mode,trial,block,hru,j,lateral
  real :: cap,topref,togw,flow,stor,tosm,dunnian,soilgw,density
  double precision :: gwin,reference(28,32),candidate(28,32)
  double precision :: result(28)
  external compute_gravflow
  allocate(IUNIT(100));IUNIT=0
  allocate(Hru_gvr_count(2),Hru_gvr_index(2,2),Gvr_hru_pct_adjusted(4))
  allocate(Gw2sm_grav(4),Sm2gw_grav(4),Grav_uz_depth(4),Gravity_stor_res(4),Dprst_seep_hru(2))
  Hru_gvr_count=2
  Hru_gvr_index(:,1)=[1,2];Hru_gvr_index(:,2)=[3,4]
  Print_debug=-2
  do mode=1,2
    call grav_reuse_reset(.false.)
    Grav_reuse_enabled=mode==2
    do trial=1,32
      block=(trial-1)/4
      Timestep=1+(trial-1)/16
      Dprst_flag=mod(block,2)
      Dprst_seep_hru=0.001d0*(block+1)
      lateral=mod(block/2,2)
      Gvr_hru_pct_adjusted=[0.4d0,0.6d0,0.3d0,0.7d0]
      if (block>=4) Gvr_hru_pct_adjusted(:2)=[0.5d0,0.5d0]
      Gw2sm_grav=[0.0,0.0,0.0,0.0]
      if (mod(block,3)==1) Gw2sm_grav(1)=0.1
      if (mod(block,3)==2) Gw2sm_grav(1)=transfer(int(z'80000000'),0.0)
      Sm2gw_grav=0.0
      Grav_uz_depth=-1.0
      Gravity_stor_res=[0.25,0.75,0.4,0.6]
      if (block>=6) Gravity_stor_res(4)=0.61
      soilgw=0.02+0.001*block
      density=merge(0.2,0.3,block<4)
      do hru=1,2
        cap=merge(0.1,0.0,mod(block,2)==0)
        call compute_gravflow(hru,cap,0.01,0.02,0.1,1.4,0.05, &
             0.5,topref,togw,flow,stor,tosm,soilgw,gwin,lateral, &
             density,1.0,0.1,dunnian)
        j=(hru-1)*8
        result(j+1:j+7)=dble([cap,topref,togw,flow,stor,tosm,dunnian])
        result(j+8)=gwin
      end do
      result(17:20)=dble(Gravity_stor_res)
      result(21:24)=dble(Sm2gw_grav)
      result(25:28)=dble(Grav_uz_depth)
      if (mode==1) reference(:,trial)=result
      if (mode==2) candidate(:,trial)=result
    end do
    if (mode==2) then
      if (any(transfer(reference,[0_int64],size(reference))/= &
              transfer(candidate,[0_int64],size(candidate)))) then
        do trial=1,32
          do j=1,28
            if (transfer(reference(j,trial),0_int64)==transfer(candidate(j,trial),0_int64)) cycle
            write(*,'(A,2I5,2ES24.15)') 'Mismatch trial/field: ',trial,j,reference(j,trial),candidate(j,trial)
          end do
        end do
        error stop 'Cached PRMS gravity results differ'
      end if
      if (Grav_reuse_hits==0.or.Grav_cells_reused==0) error stop 'No exact reuse exercised'
      write(*,'(A,I0,A,I0)') 'PASS: PRMS gravity bit-exact outputs; HRU hits=',Grav_reuse_hits, &
                            ' reservoir computations reused=',Grav_cells_reused
    end if
  end do
  call grav_reuse_reset(.false.)
  if (allocated(Grav_step)) error stop 'Cleanup left cached model state'
  print *, 'PASS: feedback/storage/parameter/fraction/step changes, lateral/depression flags, signed zero, and cleanup'
end program test_prms_reuse
