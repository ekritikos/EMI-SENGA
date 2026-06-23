      SUBROUTINE BCYTXL
 
C     *************************************************************************
C
C     BCYTXL
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     30-DEC-2003:  CREATED
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     EVALUATES TIME-DEPENDENT BOUNDARY CONDITIONS FOR MASS FRACTIONS
C     AND THEIR TIME DERIVATIVES
C
C     X-DIRECTION LEFT-HAND END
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
      DOUBLE PRECISION FORNOW,F04E2,F04E3,F04E4,F04E5
      PARAMETER(F04E2=48.0D0/25.0D0)
      PARAMETER(F04E3=-36.0D0/25.0D0)
      PARAMETER(F04E4=48.0D0/75.0D0)
      PARAMETER(F04E5=-12.0D0/100.0D0)
      INTEGER JC,KC
      INTEGER ISPEC


C     BEGIN
C     =====

C     =========================================================================

C     RK TIME INCREMENT IS HELD IN RKTIM(IRKSTP)

C     =========================================================================

      IF (EM_FLAG.EQ.0 .OR. ITIME.EQ.NTIME1 .OR. EMBC_FLAG.EQ.0) THEN

C       EVALUATE AND RETURN STRYXL,DYDTXL
        DO ISPEC = 1,NSPEC

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

C             SET MASS FRACTIONS TO CONSTANT (INITIAL) VALUES
              STRYXL(JC,KC,ISPEC) = YRIN(ISPEC)

C             SET MASS FRACTION TIME DERIVATIVES TO ZERO
              DYDTXL(JC,KC,ISPEC) = ZERO

            ENDDO
          ENDDO

        ENDDO

      ENDIF 

      IF (EM_FLAG.EQ.1 .AND. ITIME.NE.NTIME1 .AND. EMBC_FLAG.NE.0) THEN

C       EVALUATE AND RETURN STRYXL,DYDTXL
        DO ISPEC = 1,NSPEC

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

C             SET MASS FRACTIONS TO CONSTANT (INITIAL) VALUES
              STRYXL(JC,KC,ISPEC) = YRIN(ISPEC)

C             SET MASS FRACTION TIME DERIVATIVES TO ZERO
              DYDTXL(JC,KC,ISPEC) = ZERO

            ENDDO
          ENDDO

        ENDDO

        DO ISPEC = 1,NSPEC

C         TO AVOID ANY ROUNDING ISSUES ASSUME THAT IF A MASS FRACTION
C         IN THE INPUT IS GREATER THAN 1E-5 IT WAS INPUTTED BY THE USER.
          IF (YRIN(ISPEC).LT.1.0D-5) THEN

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                FORNOW = EMSTOR10(1,JC,KC,ISPEC)*
     +                  (FEMX(ISTAL,JC,KC,ISPEC) - SYFEMX(ISTAL,JC,KC))

C               IF THE MASS FRACTION NEAR THE BOUNDARY IS LOWER THAN 
C               EMSPTOL THEN IT IS ASSUMED THAT THE SPECIES IS ZERO 
C               (MAY BE NEEDED FOR NUMERICAL ERRORS)
                IF (FORNOW.LT.ZERO .AND. 
     +              YRHS(ISTAL+1,JC,KC,ISPEC).GT.EMSPTOL .AND.
     +              ABS(FORNOW).GT.
     +              ABS(URUN(ISTAL,JC,KC)+EMSTOR11(1,JC,KC,ISPEC))) THEN

                  FORNOW = 
     +                   (F04E2*YRHS(ISTAL+1,JC,KC,ISPEC)
     +                   +F04E3*YRHS(ISTAL+2,JC,KC,ISPEC)
     +                   +F04E4*YRHS(ISTAL+3,JC,KC,ISPEC)
     +                   +F04E5*YRHS(ISTAL+4,JC,KC,ISPEC))/STRDXL(JC,KC)

C                 REMOVE ANY EXTRA MASS FRACTION FROM THE LAST SPECIES
C                 LAST SPECIES SHOULD BE NITROGEN
                  STRYXL(JC,KC,NSPEC) = STRYXL(JC,KC,NSPEC)
     +                                 -STRYXL(JC,KC,ISPEC)
     +                                 +FORNOW

C                 ASSIGN NEW VALUE TO CURRENT YRHS
                  STRYXL(JC,KC,ISPEC) = FORNOW

                ENDIF

              ENDDO
            ENDDO

          ENDIF 

        ENDDO

      ENDIF 

C     =========================================================================


      RETURN
      END
