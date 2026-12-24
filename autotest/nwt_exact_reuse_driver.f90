! Exact reuse regression: compile against the optimized model objects.
program test_nwt_exact_reuse
  use iso_fortran_env, only: int64
  use UZFCELL
  use UZF_NWT_MAP, only: uzf_nwt_allocate_cells, uzf_nwt_release_cells
  use GWFSFRMODULE, only: NSS, IOTSG, IDIVAR, SFR_CONNECTIONS, &
                         SFR_ENSURE_CONNECTIONS, SFR_CLEAR_CONNECTIONS
  implicit none
  double precision :: reference(12,32), cached(12,32), savedflux
  integer :: mode, step, cell, j, n, seed, dest, count, grid
  integer :: expected(80)
  integer(int64) :: hits, evaluations, builds
  double precision :: total, rhs, hcof, derivative, wc, head
  integer :: ierr
  logical :: commit

  allocate(ITMUNI,DELT)
  ITMUNI=4
  do mode=1,2
    call uzf_nwt_allocate_cells(2,200)
    ! This routing-only driver excludes groundwater ET; set its feedback explicitly.
    gwet=0.0d0
    route_reuse_enabled = mode==2
    DELT=1.0
    do cell=1,2
      call setdata(cell,100.0d0,30.0d0-10.0d0*cell, &
                   20.0d0-10.0d0*cell,0.1d0,0.1d0,0.1d0, &
                   0.4d0,0.22d0,3.5d0,10,merge(1,0,cell==1),0)
      if (cell==1) ivertcon(cell)=2
      call sethead(cell,celbot(cell)-1.0d0)
      call setwaves(cell)
      rootact(cell)=1.0d0
      ha(cell)=-1.0d0
      hroot(cell)=-100.0d0
    end do
    do step=1,32
      DELT=merge(0.5,1.0,step>20)
      finf(1)=merge(0.03d0,0.02d0,step>8)
      finf(2)=0.0d0
      call setdataet(1,2,merge(0.00002d0,0.00001d0,step>12),15.0d0)
      call setdataet(2,0,0.0d0,15.0d0)
      call setdataetwc(1,2,0.12d0)
      call setdataetwc(2,0,0.12d0)
      commit=step==16.or.step==32
      do cell=1,2
        if (step==24) call advance(cell)
        if (step==28) then
          call sethead(cell,celbot(cell)-1.0d0)
          call setwaves(cell)
        end if
        head=celbot(cell)-1.0d0
        ! Same effective clamped head, followed by an interior water table.
        if (step==3.or.step==4) head=celbot(cell)-2.0d0
        if (step>=5.and.step<=7) head=celbot(cell)+1.0d0
        total=0.0d0;rhs=0.0d0;hcof=0.0d0;derivative=0.0d0;wc=0.0d0;ierr=0
        ! Covers ET off, water-content ET and pressure-based ET.
        call solve(ivertcon(cell),cell,total,mod((step-1)/10,3),0,1,head, &
                   0.0d0,ierr,.not.commit,rhs,hcof,derivative,wc)
        if (ierr/=0) error stop 'Synthetic UZF case ran out of waves'
        j=(cell-1)*6
        if (mode==1) then
          reference(j+1:j+6,step)=[total,rhs,hcof,derivative,wc,etact(cell)]
        else
          cached(j+1:j+6,step)=[total,rhs,hcof,derivative,wc,etact(cell)]
        end if
        call setgwpet(cell)
        if (cell==1) call setbelowpet(1,2)
      end do
    end do
    if (mode==2) then
      if (any(transfer(reference,[0_int64],size(reference))/= &
              transfer(cached,[0_int64],size(cached)))) then
        do step=1,32
          do j=1,12
            if (transfer(reference(j,step),0_int64)==transfer(cached(j,step),0_int64)) cycle
            write(*,'(A,I0,A,I0,2ES25.16)') 'Mismatch step=',step,' field=',j,reference(j,step),cached(j,step)
          end do
        end do
        error stop 'Cached UZF results differ at the bit level'
      end if
      if (route_reuse_hits<=0) error stop 'Synthetic case had no cache hits'
      hits=route_reuse_hits
      evaluations=route_evaluations
    end if
    call uzf_nwt_release_cells()
  end do
  route_reuse_enabled=.true.
  write(*,'(A,I0,A,I0)') 'UZF bit-exact invalidation test PASS; hits=',hits, &
                         ' routed evaluations=',evaluations

  allocate(NSS)
  do n=0,64
    NSS=n
    allocate(IOTSG(n),IDIVAR(2,n))
    do seed=1,5
      do j=1,n
        IOTSG(j)=mod(j*17+seed*7,n+5)-2
        IDIVAR(1,j)=mod(j*13+seed*11,n+5)-2
      end do
      grid=1+mod(seed,2)
      call SFR_ENSURE_CONNECTIONS(grid)
      builds=SFR_CONNECTIONS(grid)%BUILDS
      call SFR_ENSURE_CONNECTIONS(grid)
      if (builds/=SFR_CONNECTIONS(grid)%BUILDS) &
        error stop 'Unchanged SFR topology rebuilt its lists'
      do dest=1,n
        count=0
        do j=1,n
          if (IOTSG(j)/=dest) cycle
          count=count+1;expected(count)=j
        end do
        if (count/=SFR_CONNECTIONS(grid)%TRIBPTR(dest+1)- &
                   SFR_CONNECTIONS(grid)%TRIBPTR(dest)) &
          error stop 'Wrong tributary count'
        do j=1,count
          if (expected(j)/=SFR_CONNECTIONS(grid)%TRIBIDX( &
             SFR_CONNECTIONS(grid)%TRIBPTR(dest)+j-1)) &
            error stop 'Tributary order differs from full scan'
        end do
        count=0
        do j=2,n
          if (IDIVAR(1,j)/=dest) cycle
          count=count+1;expected(count)=j
        end do
        if (count/=SFR_CONNECTIONS(grid)%DIVPTR(dest+1)- &
                   SFR_CONNECTIONS(grid)%DIVPTR(dest)) &
          error stop 'Wrong diversion count'
        do j=1,count
          if (expected(j)/=SFR_CONNECTIONS(grid)%DIVIDX( &
             SFR_CONNECTIONS(grid)%DIVPTR(dest)+j-1)) &
            error stop 'Diversion order differs from full scan'
        end do
      end do
    end do
    deallocate(IOTSG,IDIVAR)
  end do
  call SFR_CLEAR_CONNECTIONS(1)
  call SFR_CLEAR_CONNECTIONS(2)
  deallocate(NSS,ITMUNI,DELT)
  print *, 'SFR ordered lists, topology updates, grid switching, empty networks: PASS'
end program test_nwt_exact_reuse
