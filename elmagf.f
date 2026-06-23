      SUBROUTINE ELMAGF()

C     *************************************************************************
C
C     ELMAGF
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
C     COMPUTES ELECTROMAGNETIC WAVES
C     TWO- OR THREE-DIMENSIONAL SOLVERS
C
C     @TODO:
C     1) CREATE FUNCTIONS FOR GRID SHIFTING TO DEFINE INPUT WAVES
C
C     *************************************************************************

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     LOCAL DATA
C     ==========
      DOUBLE PRECISION EM_TOT_TIME

C     BEGIN
C     =====

C     =========================================================================

C     COMPUTE MEDIUM PROPERTIES
      CALL MPAREM

C     CHECK STABILITY CRITERION
      IF (KSTAL.EQ.KSTOL) THEN

        CALL STABILITY(2)

      ELSE

        CALL STABILITY(3)

      END IF

C     NOTE: THE FDTD SOLVER IS DECOUPLED TO THE RUNGE-KUTTA SUBSTEP LOOP
C     IDEALLY THE ELECTROMAGNETIC FIELDS SHOULD BE PROPAGATED FROM ETIME
C     TILL ETIME + RKTIM(IRKSTP). NEVERTHELESS, THE EM_TSTEP CANNOT BE 
C     PERFECTLY DIVISIBLE BY RKTIM(IRKSTP), DUE TO THE FACT THAT THE 
C     RKTIM(IRKSTP) IS BASED ON COEFFICIENTS WITH MANY DECIMAL POINTS.

C     NOTE: EM_ETIME IS ETIME-TSTEP SINCE IT IS CALLED AT THE BEGINNING 
C     AND HAS TO PROPAGATE FROM THE PREVIOUS TIMESTEP TILL THE CURRENT ONE
      EM_ETIME = ETIME - TSTEP
      EM_TOT_TIME = ETIME

C     SUB-TIMESTEP ITERATION FOR ELECTROMAGNETIC WAVES PROPAGATION
      DO WHILE (EM_ETIME .LE. EM_TOT_TIME)

C       PROPAGATE E, M FIELDS WITH FDTD ALGORITHM
        CALL FDTDEM

C       LAST EM ITERATION FOR THIS TSTEP (EM_ETIME HAS BEEN UPDATED IN
C       FDTDEM SUBROUTINE)
        IF (EM_ETIME + EM_TSTEP .GT. EM_TOT_TIME .AND.
     +      EM_ETIME .LE. EM_TOT_TIME) THEN

          CALL COPY_ARRAY(HCX,HPX)
          CALL COPY_ARRAY(HCY,HPY)
          CALL COPY_ARRAY(HCZ,HPZ)

        END IF

C       PRINT EM FIELDS
        IF(MOD(EM_COUNTER,EM_NTDUMP).EQ.0) CALL EMFOUT
        
C       SAVE PREVIOUS H FIELD IF EMFOUT IS CALLED AT NEXT STEP 
        IF(MOD(EM_COUNTER,EM_NTDUMP-1).EQ.0) THEN 

          CALL COPY_ARRAY(HCX,HPX)
          CALL COPY_ARRAY(HCY,HPY)
          CALL COPY_ARRAY(HCZ,HPZ)

        ENDIF

        EM_COUNTER = EM_COUNTER + 1

      END DO

C     INTERPOLATE ELECTRIC & MAGNETIC FIELDS ON DNS SPATIAL NODES AND TIME
      CALL EMFINT

C     COMPUTE ELECTROMAGNETIC FORCE
      CALL EMLPMF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     CHECK STABILITY CRITERIA
C     ------------------
      SUBROUTINE STABILITY(DIM_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION DX2,DY2,DZ2,STAB_LIM
      INTEGER DIM_FLAG !2/3 FOR TWO/THREE DIMENSION DOMAIN

C     INITIALIZE (NOT NEEDED, FOR COMPILER)
      STAB_LIM = 0 

C     CFL CONDITION
      DX2 = ONE/(DELTAX*DELTAX)
      DY2 = ONE/(DELTAY*DELTAY)
      DZ2 = ONE/(DELTAZ*DELTAZ)

      IF (DIM_FLAG .EQ. 2) THEN

        STAB_LIM = ONE/(SQRT(DX2+DY2)*C0)

      ELSE IF (DIM_FLAG .EQ. 3) THEN

        STAB_LIM = ONE/(SQRT(DX2+DY2+DZ2)*C0)

      END IF

      IF(EM_TSTEP .GE. STAB_LIM) THEN
        IF(IPROC.EQ.0)THEN
        OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCERRM,*) "ELECTROMAGNETIC FIELD TIMESTEP VALUE OF ", 
     +        EM_TSTEP, " EXCEEDS THE STABILITY LIMIT OF ", STAB_LIM
        CLOSE(NCERRM)
        ENDIF
        CALL FINISH
        CALL FINISH
        CALL FINISH
      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     COPY CURRENT DATA TO PREVIOUS DATA ARRAY
C     ------------------
      SUBROUTINE COPY_ARRAY(FARRAYC,FARRAYP)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAYC(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYP(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER IC,JC,KC

      DO KC = EMKSTAB,EMKSTOB
        DO JC = EMJSTAB,EMJSTOB
          DO IC = EMISTAB,EMISTOB

            FARRAYP(IC,JC,KC) = FARRAYC(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================
