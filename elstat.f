      SUBROUTINE ELSTAT

C     *************************************************************************
C
C     ELSTAT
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
C     ELECTROSTATICS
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

C     ELECTRIC SUSCEPTIBILITY DERIVATIVES
      CALL DFBYDX(CHIE,EMSTORE1)
      CALL DFBYDY(CHIE,EMSTORE2)
      CALL DFBYDZ(CHIE,EMSTORE3)

C     ADDITIONAL PARAMETERS
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            EMSTORE4(IC,JC,KC) = ONE/(ONE+CHIE(IC,JC,KC))
            EMSTORE5(IC,JC,KC) = -QDENS(IC,JC,KC)/EAP(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

C     COMPUTE POTENTIAL
      CALL EMSTCF

C     COMPUTE ELECTRIC FIELD
      CALL DFBYDX(-EMPHI,EIX)
      CALL DFBYDY(-EMPHI,EIY)
      CALL DFBYDZ(-EMPHI,EIZ)

C     COMPUTE ELECTROMAGNETIC FORCE
      CALL EMLPMF

      END SUBROUTINE