      SUBROUTINE EXTMAS
C     *************************************************************************
C
C     EXTMAS
C     ======
C
C     AUTHOR
C     ------
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     20-MAY-2021:  CREATED
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     INTRODUCES EXTERNAL MAGNETIC FIELD SOFT SOURCE
C
C     IMPORTANT NOTE:
C     THE SOURCE MUST BE INPUTED ON FDTD NODES. IF SOURCE HAS TO BE INPUTED
C     ON SENGA NODES THEN INTERPOLATION MUST BE INPUTED BY THE USER
C
C     NOTE:
C     ALL ARRAYS ARE INITIALLY EMPTIED SO NO NEED TO INITIALIZE
C     ANY REDUNDANT ARRAY HERE
C
C     *************************************************************************
C
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========

C      DOUBLE PRECISION FARRAYX(NXSIZE,NYSIZE,NZSIZE)
C      DOUBLE PRECISION FARRAYY(NXSIZE,NYSIZE,NZSIZE)
C      DOUBLE PRECISION FARRAYZ(NXSIZE,NYSIZE,NZSIZE)
C      INTEGER IC,JC,KC

C      DOUBLE PRECISION OMEGA, KAPPA, POS, GHZ1, TIME_LIMIT
C      DOUBLE PRECISION BTIME
C      PARAMETER(GHZ1 = 1.0D9) ! 1 GHZ
C      PARAMETER(OMEGA = GHZ1)
C      PARAMETER(KAPPA = OMEGA/C0)

C     SPECIFY TIME LIMIT FOR THE SOURCE
C      TIME_LIMIT = 1.0D15
      ! IF (ETIME < TIME_LIMIT) THEN
C      IF (EM_COUNTER .LT. 100) THEN
C
C        DO KC = KSTAL,KSTOL
C          DO JC = JSTAL,JSTOL
C            DO IC = ISTAL,ISTOL
C
CC             POSITION DEPENDED SOURCE
C              POS = KAPPA*IC*DELTAZ
C              FARRAYX(IC,JC,KC) = ZERO
C              FARRAYY(IC,JC,KC) = ZERO
C              FARRAYZ(IC,JC,KC) = ZERO !SIN(OMEGA*ETIME-POS)
C
C            ENDDO
C          ENDDO
C        ENDDO
C
C      END IF
C
C      ELSE
C
C        DO KC = KSTAL,KSTOL
C          DO JC = JSTAL,JSTOL
C            DO IC = ISTAL,ISTOL
C
CC             POSITION DEPENDED SOURCE
C              POS = KAPPA*IC*DELTAX
C              FARRAYX(IC,JC,KC) = ZERO
C              FARRAYY(IC,JC,KC) = ZERO
C              FARRAYZ(IC,JC,KC) = ZERO
C
C            ENDDO
C          ENDDO
C        ENDDO
C
C      END IF
C
C
CC     SUPERIMPOSE SOURCE TO THE SOLUTION
C      DO KC = KSTAL,KSTOL
C        DO JC = JSTAL,JSTOL
C          DO IC = ISTAL,ISTOL
C
C            HCX(IC,JC,KC) = HCX(IC,JC,KC) + FARRAYX(IC,JC,KC)
C            HCY(IC,JC,KC) = HCY(IC,JC,KC) + FARRAYY(IC,JC,KC)
C            HCZ(IC,JC,KC) = HCZ(IC,JC,KC) + FARRAYZ(IC,JC,KC)
C
C          ENDDO
C        ENDDO
C      ENDDO
C
C
      END SUBROUTINE

C     =========================================================================
