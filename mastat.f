      SUBROUTINE MASTAT

C     *************************************************************************
C
C     MASTAT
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
C     MAGNETOSTATICS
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
      INTEGER IC,JC,KC

C     FILTER USING THE SAVITZKY-GOLAY FILTER
      IF(EMFLTRFLG.EQ.1) CALL SAVGOL

C     MEDIUM PROPERTIES
      CALL MPAREM

C     FILTER FINAL VALUES
      IF(EMFLTRFLG.EQ.1) CALL IMPVAL

C     MAGNETIC SUSCEPTIBILITY DERIVATIVES
      CALL DFBYDX(CHIM,EMSTORE1)
      CALL DFBYDY(CHIM,EMSTORE2)
      CALL DFBYDZ(CHIM,EMSTORE3)

C     ADDITIONAL PARAMETERS
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            EMSTORE4(IC,JC,KC) = ONE/(ONE+CHIM(IC,JC,KC))
            EMSTORE5(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     COMPUTE POTENTIAL
      CALL EMSTCF
      
C     COMPUTE MAGNETIC FIELD
      CALL DFBYDX(-EMPHI,HIX)
      CALL DFBYDY(-EMPHI,HIY)
      CALL DFBYDZ(-EMPHI,HIZ)

C     COMPUTE ELECTROMAGNETIC FORCE
      CALL EMLPMF

      END SUBROUTINE