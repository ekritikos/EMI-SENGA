      SUBROUTINE IMPVAL
C     *************************************************************************
C
C     IMPVAL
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
C     IMPOSE A SPECIFIC VALUE TO THE LAST MDIST ELEMENTS OF AN ARRAY
C     IF THE DIFFERENCE BETWEEN FARRAY(NXSIZE-MDIST) AND FARRAY(NXSIZE) 
C     IS BIGGER THAN PERDIFF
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
      INTEGER MDIST
      DOUBLE PRECISION PERDIFF 
      PARAMETER(MDIST=200)
      PARAMETER(PERDIFF=20.0D0)

      CALL IMPVALPROCESS(QDENS, MDIST, PERDIFF)

      END

C     =========================================================================
C     =========================================================================

      SUBROUTINE IMPVALPROCESS(FARRAY, MDIST, PERDIFF)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION 
     +           FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER MDIST
      DOUBLE PRECISION PERDIFF,DIFF
      INTEGER IC,JC,KC
      

C     ONLY FOR THE RIGHT X CORES
      IF (IXPROC.EQ.NXPRM1) THEN
      
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
  
            DIFF = ABS(FARRAY(NXSIZE,JC,KC)-FARRAY(NXSIZE-MDIST,JC,KC))
  
            IF (DIFF.GT.PERDIFF/100.0D0*FARRAY(NXSIZE-MDIST,JC,KC)) THEN
  
              DO IC = ISTOL-MDIST+1,ISTOL
    
                  FARRAY(IC,JC,KC) = FARRAY(NXSIZE-MDIST,JC,KC)

              ENDDO
  
            ENDIF
  
          ENDDO
        ENDDO

      ENDIF

      END
