"""Compile actual production writer blocks in tiny non-model test harnesses.

Set FORTRAN_COMPILER to ifx or gfortran (including an absolute path).
No GSFLOW simulation or model files are read/written. Compiler-less CI skips.
"""
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

SOURCE = Path(os.environ.get('GSFLOW_SOURCE_ROOT', str(Path(__file__).resolve().parents[1]/'GSFLOW/src/modflow')))
COMPILER = os.environ.get('FORTRAN_COMPILER') or shutil.which('gfortran') or shutil.which('ifx')


@unittest.skipUnless(COMPILER, 'Fortran compiler not available')
class BudgetOutputContracts(unittest.TestCase):
    def compile_run(self, source, extension):
        with tempfile.TemporaryDirectory(prefix='gsflow_cbc_contract_') as folder:
            work = Path(folder).resolve()
            assert work.is_relative_to(Path(tempfile.gettempdir()).resolve())
            path = work/('contract'+extension); path.write_text(source)
            exe = work/('contract.exe' if os.name == 'nt' else 'contract')
            if Path(COMPILER).stem.lower() in {'ifx','ifort'}:
                command = [COMPILER,'/nologo','/Od','/libs:static','/threads','/exe:'+str(exe),str(path)]
            else:
                command = [COMPILER,'-O0','-o',str(exe),str(path)]
            built = subprocess.run(command,cwd=work,capture_output=True,text=True)
            self.assertEqual(built.returncode,0,built.stdout+built.stderr)
            ran = subprocess.run([str(exe)],cwd=work,capture_output=True,text=True)
            self.assertEqual(ran.returncode,0,ran.stdout+ran.stderr)

    def test_table_regular_and_zero_well_header_count(self):
        source = (SOURCE/'gwf2wel7_NWT.f').read_text()
        start = source.index('      IF(IBD.EQ.2) THEN',source.index('SUBROUTINE GWF2WEL7BD'))
        end = source.index('      END IF',start)+len('      END IF')
        block = source[start:end]
        harness = '''      PROGRAM TESTWEL
      IMPLICIT NONE
      INTEGER IBD,NAUX,NWELVL,IAUXSV,NBUDWEL,NWELLS,NWELLSTEMP
      INTEGER KSTP,KPER,IWELCB,NCOL,NROW,NLAY,IOUT,IBOUND(1,1,1)
      INTEGER EXPECT,J
      REAL DELT,PERTIM,TOTIM
      CHARACTER*16 TEXT,WELAUX(20)
      COMMON /CONTRACT/ EXPECT
      IBD=2
      NWELVL=5
      IAUXSV=0
      KSTP=1
      KPER=1
      IWELCB=744
      NCOL=1
      NROW=1
      NLAY=1
      IOUT=6
      IBOUND=1
      DELT=1.0
      PERTIM=1.0
      TOTIM=1.0
      TEXT='WELLS'
      WELAUX=' '
      DO J=1,3
        IF(J.EQ.1) THEN
          NWELLS=1
          NWELLSTEMP=128
          EXPECT=128
        ELSE IF(J.EQ.2) THEN
          NWELLS=7
          NWELLSTEMP=7
          EXPECT=7
        ELSE
          NWELLS=0
          NWELLSTEMP=128
          EXPECT=0
        END IF
'''+block+'''
      END DO
      END
      SUBROUTINE UBDSV4(KSTP,KPER,TEXT,NAUX,WELAUX,IWELCB,NCOL,
     1 NROW,NLAY,NLIST,IOUT,DELT,PERTIM,TOTIM,IBOUND)
      IMPLICIT NONE
      INTEGER KSTP,KPER,NAUX,IWELCB,NCOL,NROW,NLAY,NLIST,IOUT
      INTEGER IBOUND(NCOL,NROW,NLAY),EXPECT
      REAL DELT,PERTIM,TOTIM
      CHARACTER*16 TEXT,WELAUX(*)
      COMMON /CONTRACT/ EXPECT
      IF(NLIST.NE.EXPECT) STOP 11
      END
'''
        self.compile_run(harness,'.f')

    def test_uzf_recharge_et_leakage_signs_layers_and_inactive_cells(self):
        source = (SOURCE/'gwf2uzf_cell_nwt.f90').read_text()
        start = source.index('  ibd = 0',source.index('subroutine GWF2UZF1BD'))
        end = source.index('  call uzf_nwt_save_wcavg',start)
        block = source[start:end]
        self.assertNotIn('UZF EQN FLUX',source)
        harness = '''program testuzf
implicit none
integer,parameter :: NCOL=1,NROW=1,NLAY=3,nuzf=3
integer :: n,ic,ir,k,ibd,IUZFCB1,ICBCFL,Kkstp,Kkper,IOUT,count
integer :: cell_ic(3),cell_ir(3),cell_k(3),IBOUND(1,1,3),landflag(3)
real :: BUFF(1,1,3),DELT,SEEPOUT(1,1)
double precision :: totflux(3),uzfarea(3),cell_gwet(3),surfseep(3)
character(len=16) :: textrch,textet,textexfl
IUZFCB1=743
ICBCFL=2
Kkstp=1
Kkper=1
IOUT=6
count=0
cell_ic=1
cell_ir=1
cell_k=[1,2,3]
landflag=[1,0,0]
SEEPOUT=1.0
IBOUND=1
IBOUND(1,1,3)=0
DELT=1.0
totflux=[0.2d0,0.3d0,0.4d0]
uzfarea=[10.d0,20.d0,30.d0]
cell_gwet=[2.d0,3.d0,4.d0]
surfseep=[1.d0,0.d0,0.5d0]
textrch='UZF RECHARGE'
textet='GW ET'
textexfl='SURFACE LEAKAGE'
'''+block+'''
if(count/=3) stop 21
contains
subroutine UBUDSV(s,p,label,u,values,nc,nr,nl,o)
integer :: s,p,u,nc,nr,nl,o
character(len=16) :: label
real :: values(nc,nr,nl),expected(3)
count=count+1
select case(trim(adjustl(label)))
case('UZF RECHARGE')
expected=[2.,6.,0.]
case('GW ET')
expected=[-2.,-3.,0.]
case('SURFACE LEAKAGE')
expected=[-1.,0.,0.]
case default
stop 22
end select
if(any(abs(values(1,1,:)-expected)>1.e-5)) stop 23
end subroutine
end program
'''
        self.compile_run(harness,'.f90')


if __name__=='__main__':
    unittest.main()
