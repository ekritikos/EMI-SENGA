      SUBROUTINE EMINIT 
 
C     *************************************************************************
C
C     EMINIT
C     ======
C
C     AUTHOR
C     ------
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     DESCRIPTION
C     -----------
C     READ ELECTROSTATIC SOLUTION FOR FDTD SOLVER
C
C     NOTES:
C     1) FIRST LINE: NUMBER OF POINTS 
C     2) SECOND LINE: HEADER (NOT READ BY SENGA)
C     3) REST OF LINES: DATA SEPARATED BY SPACE
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     PARAMETERS
C     ==========
      CHARACTER*32 INPUTFILE
      PARAMETER(INPUTFILE = 'input_em_log.dat')
      INTEGER NCINPT
      PARAMETER(NCINPT = 1996)

C     LOCAL DATA
C     ==========
      INTEGER NPOINTS
      INTEGER IC,JC,KC,POINTS
      DOUBLE PRECISION IN1,IN2
      DOUBLE PRECISION FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)

      OPEN(UNIT=NCINPT,FILE=INPUTFILE,STATUS='OLD',FORM='FORMATTED')
      
C     BEGIN
C     =====

C     READ NUMBER OF POINTS
      READ(NCINPT,*) NPOINTS
      
C     SKIP HEADER FILE
      READ(NCINPT,*) 

C     READ DATA
      IC = 1
      DO POINTS = 1,NPOINTS
        READ(NCINPT,*) IN1,IN2

        IF (IN1.GE.IXPROC*XGDLEN/NXPROC.AND.IC.LE.NXSIZE) THEN
        
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              FARRAY(IC,JC,KC) = IN2
              EIX(IC,JC,KC) = IN2

            ENDDO
          ENDDO

          IC = IC+1
        ENDIF
      ENDDO
      
C     =========================================================================

      CLOSE(NCINPT)

C     =========================================================================

      IF (IXPROC.EQ.NXPRM1) THEN

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL

            FARRAY(ISTOL+1,JC,KC) = FARRAY(ISTOL,JC,KC)

          ENDDO
        ENDDO
    
      ENDIF  

      CALL PARFRF(FARRAY)

      CALL LIN_INTERP_EM_INPUT_X(FARRAY,ECX)

      END

C     =========================================================================
C     =========================================================================

C     LINEAR INTERPOLATION IN THREE-DIMENSIONS IN X DIRECTION
C     ------------------
      SUBROUTINE LIN_INTERP_EM_INPUT_X(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K0,K1
      INTEGER IC,JC,KC

C     X COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K0 = FARRAY(IC,JC,KC)
            K1 = FARRAY(IC+1,JC,KC)

            FARRAYIN(IC,JC,KC) = HALF*(K0+K1)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================
