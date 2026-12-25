! Regression for the NWT line-search stagnation guard.
program test_nwt_backtrack_stagnation
  use GWFNWTMODULE, only: NWT_BACKTRACK_STALLED
  implicit none
  real(kind=8) :: e, head, residual
  integer :: retry
  e=epsilon(1.0d0)
  if (NWT_BACKTRACK_STALLED(0,100d0,100d0,0d0,1d-4)) stop 1
  if (.not.NWT_BACKTRACK_STALLED(1,100d0,100d0,1d0,1d-4)) stop 2
  if (.not.NWT_BACKTRACK_STALLED(2,101d0,100d0,1d0,1d-4)) stop 3
  if (.not.NWT_BACKTRACK_STALLED(2,100d0*(1d0-e),100d0,1d0,1d-4)) stop 4
  if (NWT_BACKTRACK_STALLED(2,90d0,100d0,1d-2,1d-4)) stop 5
  if (.not.NWT_BACKTRACK_STALLED(2,90d0,100d0,1d-7,1d-4)) stop 6
  if (NWT_BACKTRACK_STALLED(2,90d0,100d0,1d-7,1d-9)) stop 7
  if (.not.NWT_BACKTRACK_STALLED(1,0d0,0d0,0d0,0d0)) stop 8
! An improving line search ends once its correction reaches HEADTOL.
  head=1d0; residual=100d0
  do retry=1,1000
    head=0.5d0*head
    if (NWT_BACKTRACK_STALLED(retry,0.9d0*residual,residual,head,1d-7)) exit
    residual=0.9d0*residual
  end do
  if (retry>=1000.or.head>1d-7) stop 9
  print *, 'PASS: flat/roundoff residuals and sub-HEADTOL steps end retries'
  print *, 'PASS: improving resolvable steps and first Newton solve continue'
  print *, 'PASS: HEADTOL controls scale; no fixed 1e-7 cutoff'
end program test_nwt_backtrack_stagnation
