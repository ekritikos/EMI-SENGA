      SUBROUTINE EMSTBT
C     *************************************************************************
C
C     BCELEC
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
C     ASSIGNS TIME DEPENDENT XL & XR BOUNDARY CONDITIONS FOR THE POTENTIAL OF 
C     ELECTROSTATICS OR MAGNETOSTATIC FIELDS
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

      INTEGER JC,KC
    
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL

          PHIBCL(JC,KC) = PHIBCLIN(JC,KC)
          PHIBCR(JC,KC) = PHIBCRIN(JC,KC)

        ENDDO
      ENDDO

      END SUBROUTINE