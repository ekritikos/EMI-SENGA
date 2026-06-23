      SUBROUTINE EXTELS
C     *************************************************************************
C
C     EXTELS
C     ======
C
C     AUTHOR
C     ------
C     E.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     20-MAY-2021:  CREATED
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     INTRODUCES EXTERNAL ELECTRIC FIELD SOFT SOURCE
C
C     IMPORTANT NOTE:
C     THE SOURCE MUST BE INPUTED ON FDTD NODES. IF SOURCE HAS TO BE INPUTED
C     ON SENGA NODES THEN INTERPOLATION MUST BE INPUTED BY THE USER
C
C     NOTE:
C     1) ALL ARRAYS ARE INITIALLY EMPTIED SO NO NEED TO INITIALIZE
C        ANY REDUNDANT ARRAY HERE
C     2) DO NOT PUT ANY SOURCES AT THE BOUNDARIES OF CORES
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
      INTEGER XOFFST,YOFFST,ZOFFST
      INTEGER IC,JC,KC

      DOUBLE PRECISION SOURCE,FREQ,KAPPA,POS,GHZ1,AMPLIT,TIME_LIMIT
      DOUBLE PRECISION BTIME,EMRC,ZETAC,CHIC
      PARAMETER(GHZ1 = 1.0D9) ! 1 GHZ
      PARAMETER(FREQ = 1.0D0*GHZ1)
      PARAMETER(AMPLIT = 0.0016D0)
      PARAMETER(KAPPA = FREQ/C0)

C     SPECIFY TIME LIMIT FOR THE SOURCE
!       TIME_LIMIT = 10000.0D0*EM_TSTEP !1.0D15
!       IF (EM_ETIME < TIME_LIMIT) THEN
! C      IF (EM_COUNTER .LT. 2) THEN

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

C             POSITION DEPENDED SOURCE
C              ! IF (KC .EQ. KSTAL+1) THEN
C              !   POS = KAPPA*IC*DELTAY
C              !   FARRAYX(IC,JC,KC) = ZERO
C              !   FARRAYY(IC,JC,KC) = SIN(FREQ*EM_ETIME) !SIN(FREQ*EM_ETIME-POS)
C              !   FARRAYZ(IC,JC,KC) = ZERO
C              ! ENDIF
C              ! IF (IC .EQ. 100 .AND. JC .EQ. 100) THEN
C              !   FARRAYZ(IC,JC,KC) = SIN(FREQ*EM_ETIME)
C              ! ENDIF
C
C              FARRAYX(IC,JC,KC) = ZERO
C              FARRAYY(IC,JC,KC) = ZERO
C              FARRAYZ(IC,JC,KC) = ZERO

C             GLOBAL INDEXING (OUTPUTS IN INDEX FORMAT)
              XOFFST = IXPROC*NXSIZE+IC
              YOFFST = IYPROC*NYSIZE+JC
              ZOFFST = IZPROC*NZSIZE+KC

C             NOTE: CHANGE ALSO GRID POINTS BELOW ON SUPERPOSITION
C             IF (IXPROC.EQ.0.AND.IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
!               IF (XOFFST .EQ. 21 .AND.
!      +            YOFFST .EQ. 16 .AND.
!      +            ZOFFST .EQ. 16) THEN
            
              IF (XOFFST .EQ. 10 .AND.
     +            YOFFST .EQ. 5 .AND.
     +            ZOFFST .EQ. 5) THEN

! C                 GAUSSIAN DOT
!                   ZETAC = TWO*PIC*PIC*FREQ*FREQ
!                   CHIC = ONE/FREQ
!                   SOURCE = -TWO*ZETAC*(EM_ETIME-CHIC)
!      +                     *EXP(-ZETAC*(EM_ETIME-CHIC)*(EM_ETIME-CHIC))
!      +                     /DELTAX/DELTAY

!                   ECZ(IC,JC,KC) = ECZ(IC,JC,KC) - EMC06(IC,JC,KC)*SOURCE

!                   WRITE(*,*) EM_COUNTER,EM_ETIME,EMC06(IC,JC,KC)*SOURCE,
!      +              EMC06(IC,JC,KC),
!      +            -TWO*ZETAC*(EM_ETIME-CHIC)
!      +                     *EXP(-ZETAC*(EM_ETIME-CHIC)*(EM_ETIME-CHIC)),
!      + DELTAX


!C               SOURCE VALUE
!                EMRC = 0.25D0*FREQ*EM_ETIME
!                IF (EMRC .GT. ONE) EMRC = ONE

!                SOURCE = EMRC*SIN(TWO*PIC*FREQ*EM_ETIME)/DELTAX/DELTAY

C               SOURCE VALUE
                EMRC = 0.25D0*FREQ*EM_ETIME
                IF (EMRC .GT. ONE) EMRC = ONE

                SOURCE =
     +            AMPLIT*EMRC*SIN(TWO*PIC*FREQ*EM_ETIME)/DELTAX/DELTAY

                ECZ(IC,JC,KC) = ECZ(IC,JC,KC) - EMC06(IC,JC,KC)*SOURCE
      
C                WRITE(*,*) EM_ETIME,SOURCE
C                WRITE(*,*) EM_ETIME,
C     +                     ECX(IC,JC,KC),ECY(IC,JC,KC),ECZ(IC,JC,KC),
C     +                     HCX(IC,JC,KC),HCY(IC,JC,KC),HCZ(IC,JC,KC)
              ENDIF

C             PROBE 


CC             SOURCE AT SENGA NODE (25,25,26) THUS SOURCE IS INTERPOLATED
CC             AT FDTD NODES (25,25,25) AND (25,25,26)
CC             NOTE: CHANGE ALSO GRID POINTS BELOW ON SUPERPOSITION
C              IF (IC .EQ. 25 .AND. JC .EQ. 25 .AND. KC .EQ. 25
C     +           .OR.
C     +            IC .EQ. 25 .AND. JC .EQ. 25 .AND. KC .EQ. 26) THEN
C
CC                SOURCE VALUE
C                 SOURCE = SIN(FREQ*EM_ETIME)
C
CC                INTERPOLATION ON FDTD NODES
C
C                 FARRAYZ(IC,JC,KC) = SOURCE
C
C              ENDIF

            ENDDO
          ENDDO
        ENDDO

!       ENDIF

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
C      ENDIF
C

CC     SUPERIMPOSE SOURCE TO THE SOLUTION
C      DO KC = KSTAL,KSTOL
C        DO JC = JSTAL,JSTOL
C          DO IC = ISTAL,ISTOL
C
C            ECX(IC,JC,KC) = ECX(IC,JC,KC) + FARRAYX(IC,JC,KC)
C            ECY(IC,JC,KC) = ECY(IC,JC,KC) + FARRAYY(IC,JC,KC)
C            ECZ(IC,JC,KC) = ECZ(IC,JC,KC) + FARRAYZ(IC,JC,KC)
C
C            IF (IC .EQ. 25 .AND. JC .EQ. 25 .AND. KC .EQ. 26) THEN
C              ECX(IC,JC,KC) = FARRAYX(IC,JC,KC)
C              ECY(IC,JC,KC) = FARRAYY(IC,JC,KC)
C              ECZ(IC,JC,KC) = FARRAYZ(IC,JC,KC)
C            ENDIF
C
C          ENDDO
C        ENDDO
C      ENDDO
C

      END SUBROUTINE

C     =========================================================================
