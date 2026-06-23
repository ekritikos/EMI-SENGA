      SUBROUTINE EMBNDS 
 
C     *************************************************************************
C
C     EMBNDS
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     01-AUG-1996:  CREATED
C     13-JUL-2003:  RSC MODIFIED FOR SENGA2
C     08-AUG-2012:  RSC EVALUATE ALL SPECIES
C     26-OCT-2013:  RSC ACTIVATE ALL BCS ON ALL SIDES
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     COMPUTES CHARACTERISTIC BOUNDARY CONDITIONS FOR ALL PDES
C
C     NOTE:
C     ONLY XL INFLOW 1 AND XR OUTFLOW IS IMPLEMENTED NOW
C     AND ONLY PERIODIC BC IN ALL OTHER DIRECTIONS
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
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================


C     X-DIRECTION LEFT-HAND END
C     -------------------------
      IF(FXLCNV)THEN

C       =======================================================================

C       STR ARRAYS CONTAIN STORED VALUES
C       STRUXL = PRIMITIVE U-VELOCITY COMPONENT
C       STRVXL = PRIMITIVE V-VELOCITY COMPONENT
C       STRWXL = PRIMITIVE W-VELOCITY COMPONENT
C       STRPXL = PRESSURE
C       STRDXL = DENSITY
C       STRTXL = TEMPERATURE
C       STREXL = INTERNAL ENERGY
C       STRGXL = MIXTURE CP
C       STRRXL = MIXTURE SPECIFIC GAS CONSTANT
C       STRYXL(ISPEC) = SPECIES MASS FRACTION
C       RATEXL(ISPEC) = SPECIES REACTION RATE
C       STRHXL(ISPEC) = SPECIES ENTHALPY

C       BCL ARRAYS CONTAIN FIRST DERIVATIVES
C       BCL1XL = DUDX
C       BCL2XL = DRHODX
C       BCL3XL = DVDX
C       BCL4XL = DWDX
C       BCL5XL = DPDX
C       BCLYXL(ISPEC) = DYDX

C       =======================================================================

C       REDUCED SPECIES ENTHALPY
C       ------------------------
        DO ISPEC = 1,NSPEC

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              STRHXL(JC,KC,ISPEC) = STRHXL(JC,KC,ISPEC)
     +         - STRGXL(JC,KC)*STRTXL(JC,KC)*RGSPEC(ISPEC)/STRRXL(JC,KC)

            ENDDO
          ENDDO

        ENDDO

C       REDUCED INTERNAL ENERGY
C       -----------------------
C       GAMMA-1, 1/(GAMMA-1)
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL

            GAM1XL(JC,KC) = STRGXL(JC,KC) - STRRXL(JC,KC)
            STREXL(JC,KC) = STREXL(JC,KC) - GAM1XL(JC,KC)*STRTXL(JC,KC)

            GAM1XL(JC,KC) = STRRXL(JC,KC)/GAM1XL(JC,KC)
            OVGMXL(JC,KC) = ONE/GAM1XL(JC,KC)

          ENDDO
        ENDDO

C       SPEED OF SOUND
C       --------------
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL

            FORNOW = STRGXL(JC,KC)*GAM1XL(JC,KC)*STRTXL(JC,KC)
            ACOUXL(JC,KC) = SQRT(FORNOW)
            OVA2XL(JC,KC) = ONE/FORNOW

          ENDDO
        ENDDO

C       =======================================================================

C       OUTFLOW BOUNDARY CONDITIONS
C       ---------------------------

        IF(NSBCXL.EQ.NSBCO1)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH


        ENDIF

C       =======================================================================

C       INFLOW BOUNDARY CONDITIONS
C       --------------------------

        IF(NSBCXL.EQ.NSBCI1)THEN

C         INFLOW BC No 1
C         SUBSONIC NON-REFLECTING LAMINAR INFLOW

C         PRECOMPUTE CHEMISTRY TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              SORPXL(JC,KC) = ZERO

            ENDDO
          ENDDO

          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                SORPXL(JC,KC) = SORPXL(JC,KC)
     +        + STRHXL(JC,KC,ISPEC)*RATEXL(JC,KC,ISPEC)

              ENDDO
            ENDDO

          ENDDO

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              SORPXL(JC,KC) = -SORPXL(JC,KC)*GAM1XL(JC,KC)

            ENDDO
          ENDDO

C         SPECIFY L's AS REQUIRED
C         L2X-L5X
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

C             OLD VALUE OF L's
              FORNOW = STRDXL(JC,KC)*ACOUXL(JC,KC)*BCL1XL(JC,KC)
              BCL2XL(JC,KC) = STRUXL(JC,KC)
     +                      *(BCL2XL(JC,KC)-BCL5XL(JC,KC)*OVA2XL(JC,KC))
              BCL3XL(JC,KC) = STRUXL(JC,KC)*BCL3XL(JC,KC)
              BCL4XL(JC,KC) = STRUXL(JC,KC)*BCL4XL(JC,KC)
              BCL5XL(JC,KC) = HALF*(STRUXL(JC,KC)+ACOUXL(JC,KC))
     +                      *(BCL5XL(JC,KC)+FORNOW)

C             SUBTRACT FROM NEW VALUE OF L's (=0 FOR L2X-L4X)
C             L1X UNCHANGED
              BCL2XL(JC,KC) = -BCL2XL(JC,KC)
              BCL3XL(JC,KC) = -BCL3XL(JC,KC)
              BCL4XL(JC,KC) = -BCL4XL(JC,KC)
              BCL5XL(JC,KC) = HALF*SORPXL(JC,KC)
     +                     + COBCXL*ACOUXL(JC,KC)*(STRPXL(JC,KC)-PINFXL)
     +                      - BCL5XL(JC,KC)

            ENDDO
          ENDDO

C         LYX
          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

C               OLD VALUE OF L's
                BCLYXL(JC,KC,ISPEC) = STRUXL(JC,KC)*BCLYXL(JC,KC,ISPEC)

C               SUBTRACT FROM NEW VALUE OF L's (=0 FOR LYX)
                BCLYXL(JC,KC,ISPEC) = RATEXL(JC,KC,ISPEC)/STRDXL(JC,KC)
     +                              - BCLYXL(JC,KC,ISPEC)

              ENDDO
            ENDDO

          ENDDO

C         ADD TO CONSERVATIVE SOURCE TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              DRHS(ISTAL,JC,KC) = DRHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)
     +                          - BCL5XL(JC,KC)*OVA2XL(JC,KC)

              URHS(ISTAL,JC,KC) = URHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)*STRUXL(JC,KC)
     +      - BCL5XL(JC,KC)*OVA2XL(JC,KC)*(STRUXL(JC,KC)+ACOUXL(JC,KC))

              VRHS(ISTAL,JC,KC) = VRHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)*STRVXL(JC,KC)
     +                          - BCL3XL(JC,KC)*STRDXL(JC,KC)
     +                      - BCL5XL(JC,KC)*OVA2XL(JC,KC)*STRVXL(JC,KC)

              WRHS(ISTAL,JC,KC) = WRHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)*STRWXL(JC,KC)
     +                          - BCL4XL(JC,KC)*STRDXL(JC,KC)
     +                      - BCL5XL(JC,KC)*OVA2XL(JC,KC)*STRWXL(JC,KC)

              ERHS(ISTAL,JC,KC) = ERHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)*STREXL(JC,KC)
     +                      - BCL3XL(JC,KC)*STRDXL(JC,KC)*STRVXL(JC,KC)
     +                      - BCL4XL(JC,KC)*STRDXL(JC,KC)*STRWXL(JC,KC)
     +                      - BCL5XL(JC,KC)*(OVA2XL(JC,KC)*STREXL(JC,KC)
     +                                     + STRUXL(JC,KC)/ACOUXL(JC,KC)
     +                                     + OVGMXL(JC,KC))

            ENDDO
          ENDDO

          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL
  
                FORNOW = BCLYXL(JC,KC,ISPEC)*STRDXL(JC,KC)
  
                ERHS(ISTAL,JC,KC) = ERHS(ISTAL,JC,KC)
     +                            - FORNOW*STRHXL(JC,KC,ISPEC)
  
              ENDDO
            ENDDO

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL
  
                FORNOW = BCLYXL(JC,KC,ISPEC)*STRDXL(JC,KC)
  
                YRHS(ISTAL,JC,KC,ISPEC) = YRHS(ISTAL,JC,KC,ISPEC)
     + - (BCL2XL(JC,KC)+BCL5XL(JC,KC)*OVA2XL(JC,KC))*STRYXL(JC,KC,ISPEC)
     +                                   - FORNOW

              ENDDO
            ENDDO
          ENDDO 

          DO ISPEC = 1,NSPEC

C           TO AVOID ANY ROUNDING ISSUES ASSUME THAT IF A MASS FRACTION
C           IN THE INPUT IS GREATER THAN 1E-5 IT WAS INPUTTED BY THE USER.
            IF (YRIN(ISPEC).LT.1.0D-5) THEN 

              DO KC = KSTAL,KSTOL
                DO JC = JSTAL,JSTOL

                 FORNOW = EMSTOR10(1,JC,KC,ISPEC)*
     +                   (FEMX(ISTAL,JC,KC,ISPEC) - SYFEMX(ISTAL,JC,KC))

C               IF THE MASS FRACTION NEAR THE BOUNDARY IS LOWER THAN 
C               EMSPTOL THEN IT IS ASSUMED THAT THE SPECIES IS ZERO 
C               (NUMERICAL ERROR FROM SENGA)
                 IF (FORNOW.LT.ZERO .AND. 
     +              YRHS(ISTAL+1,JC,KC,ISPEC).GT.EMSPTOL .AND.
     +              ABS(FORNOW).GT.
     +              ABS(URUN(ISTAL,JC,KC)+EMSTOR11(1,JC,KC,ISPEC))) THEN

                    FORNOW =  F04E2*YRHS(ISTAL+1,JC,KC,ISPEC)
     +                       +F04E3*YRHS(ISTAL+2,JC,KC,ISPEC)
     +                       +F04E4*YRHS(ISTAL+3,JC,KC,ISPEC)
     +                       +F04E5*YRHS(ISTAL+4,JC,KC,ISPEC)

C                   REMOVE ANY EXTRA MASS FRACTION FROM THE LAST SPECIES
C                   LAST SPECIES SHOULD BE NITROGEN
                    YRHS(ISTAL,JC,KC,NSPEC) = YRHS(ISTAL,JC,KC,NSPEC)
     +                                       -YRHS(ISTAL,JC,KC,ISPEC)
     +                                       +FORNOW

C                   ASSIGN NEW VALUE TO CURRENT YRHS
                    YRHS(ISTAL,JC,KC,ISPEC) = FORNOW

                  ENDIF
                ENDDO
              ENDDO
            ENDIF
          ENDDO
        ENDIF

C       =======================================================================

        IF(NSBCXL.EQ.NSBCI2)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

        IF(NSBCXL.EQ.NSBCI3)THEN

C         INFLOW BOUNDARY CONDITION No 3
C         SUBSONIC REFLECTING INFLOW WITH SPECIFIED DENSITY

C         VELOCITY, DENSITY AND MASS FRACTIONS IMPOSED
C         AS FUNCTIONS OF TIME
C         VALUES AND TIME DERIVATIVES OF PRIMITIVE VARIABLES
C         SET IN SUBROUTINE BOUNDT
C         ELECTROMAGNETIC FIELD MODIFICATIONS IN BCYXL

C         SPECIFY L's AS REQUIRED
C         L1X-L5X
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
           
C             OLD VALUE OF L's
              FORNOW = STRDXL(JC,KC)*ACOUXL(JC,KC)*BCL1XL(JC,KC)
              BCL1XL(JC,KC) = HALF*(STRUXL(JC,KC)-ACOUXL(JC,KC))
     +                      *(BCL5XL(JC,KC)-FORNOW)
              BCL2XL(JC,KC) = STRUXL(JC,KC)
     +                    *(BCL2XL(JC,KC)-BCL5XL(JC,KC)*OVA2XL(JC,KC))
              BCL3XL(JC,KC) = STRUXL(JC,KC)*BCL3XL(JC,KC)
              BCL4XL(JC,KC) = STRUXL(JC,KC)*BCL4XL(JC,KC)
              BCL5XL(JC,KC) = HALF*(STRUXL(JC,KC)+ACOUXL(JC,KC))
     +                      *(BCL5XL(JC,KC)+FORNOW)

C             SUBTRACT FROM NEW VALUE OF L's
C             L1X UNCHANGED
              FORNOW = BCL1XL(JC,KC)
     +               - STRDXL(JC,KC)*ACOUXL(JC,KC)*DUDTXL(JC,KC)
              BCL2XL(JC,KC) = -DDDTXL(JC,KC)
     +                      - OVA2XL(JC,KC)*(BCL1XL(JC,KC)+FORNOW)
     +                      - BCL2XL(JC,KC)
              BCL3XL(JC,KC) = -DVDTXL(JC,KC) - BCL3XL(JC,KC)
              BCL4XL(JC,KC) = -DWDTXL(JC,KC) - BCL4XL(JC,KC)
              BCL5XL(JC,KC) = FORNOW - BCL5XL(JC,KC)

            ENDDO
          ENDDO

C         ADD TO CONSERVATIVE SOURCE TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              ERHS(ISTAL,JC,KC) = ERHS(ISTAL,JC,KC)
     +                          - BCL2XL(JC,KC)*STREXL(JC,KC)
     +                  - BCL3XL(JC,KC)*STRDXL(JC,KC)*STRVXL(JC,KC)
     +                  - BCL4XL(JC,KC)*STRDXL(JC,KC)*STRWXL(JC,KC)
     +                  - BCL5XL(JC,KC)*(OVA2XL(JC,KC)*STREXL(JC,KC)
     +                                 + STRUXL(JC,KC)/ACOUXL(JC,KC)
     +                                 + OVGMXL(JC,KC))

            ENDDO
          ENDDO

          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                BCLYXL(JC,KC,ISPEC) = RATEXL(JC,KC,ISPEC)/STRDXL(JC,KC)
     +                              - DYDTXL(JC,KC,ISPEC)
     +                              - STRUXL(JC,KC)*BCLYXL(JC,KC,ISPEC)

                ERHS(ISTAL,JC,KC) = ERHS(ISTAL,JC,KC)
     +          - BCLYXL(JC,KC,ISPEC)*STRDXL(JC,KC)*STRHXL(JC,KC,ISPEC)

              ENDDO
            ENDDO

          ENDDO

        ENDIF  

C       =======================================================================

C       WALL BOUNDARY CONDITIONS
C       ------------------------

        IF(NSBCXL.EQ.NSBCW1)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

        IF(NSBCXL.EQ.NSBCW2)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

      ENDIF  
C     X-DIRECTION LEFT-HAND END

C     =========================================================================
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================

C     X-DIRECTION RIGHT-HAND END
C     --------------------------
      IF(FXRCNV)THEN

C       =======================================================================

C       STR ARRAYS CONTAIN STORED VALUES
C       STRUXR = PRIMITIVE U-VELOCITY COMPONENT
C       STRVXR = PRIMITIVE V-VELOCITY COMPONENT
C       STRWXR = PRIMITIVE W-VELOCITY COMPONENT
C       STRPXR = PRESSURE
C       STRDXR = DENSITY
C       STRTXR = TEMPERATURE
C       STREXR = INTERNAL ENERGY
C       STRGXR = MIXTURE CP
C       STRRXR = MIXTURE SPECIFIC GAS CONSTANT
C       STRYXR(ISPEC) = SPECIES MASS FRACTION
C       RATEXR(ISPEC) = SPECIES REACTION RATE
C       STRHXR(ISPEC) = SPECIES ENTHALPY

C       BCL ARRAYS CONTAIN FIRST DERIVATIVES
C       BCL1XR = DUDX
C       BCL2XR = DRHODX
C       BCL3XR = DVDX
C       BCL4XR = DWDX
C       BCL5XR = DPDX
C       BCLYXR(ISPEC) = DYDX

C       =======================================================================

C       REDUCED SPECIES ENTHALPY
C       ------------------------
        DO ISPEC = 1,NSPEC

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              STRHXR(JC,KC,ISPEC) = STRHXR(JC,KC,ISPEC)
     +         - STRGXR(JC,KC)*STRTXR(JC,KC)*RGSPEC(ISPEC)/STRRXR(JC,KC)

            ENDDO

          ENDDO

        ENDDO

C       REDUCED INTERNAL ENERGY
C       -----------------------
C       GAMMA-1, 1/(GAMMA-1)
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL

            GAM1XR(JC,KC) = STRGXR(JC,KC) - STRRXR(JC,KC)
            STREXR(JC,KC) = STREXR(JC,KC) - GAM1XR(JC,KC)*STRTXR(JC,KC)

            GAM1XR(JC,KC) = STRRXR(JC,KC)/GAM1XR(JC,KC)
            OVGMXR(JC,KC) = ONE/GAM1XR(JC,KC)

          ENDDO
        ENDDO

C       SPEED OF SOUND
C       --------------
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL

            FORNOW = STRGXR(JC,KC)*GAM1XR(JC,KC)*STRTXR(JC,KC)
            ACOUXR(JC,KC) = SQRT(FORNOW)
            OVA2XR(JC,KC) = ONE/FORNOW

          ENDDO
        ENDDO

C       =======================================================================

C       OUTFLOW BOUNDARY CONDITIONS
C       ---------------------------

        IF(NSBCXR.EQ.NSBCO1)THEN

C         OUTFLOW BC No 1
C         SUBSONIC NON-REFLECTING OUTFLOW
C         WITH OPTION TO SET PRESSURE AT INFINITY

C         PRECOMPUTE CHEMISTRY TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              SORPXR(JC,KC) = ZERO

            ENDDO
          ENDDO

          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                SORPXR(JC,KC) = SORPXR(JC,KC)
     +        + STRHXR(JC,KC,ISPEC)*RATEXR(JC,KC,ISPEC)

              ENDDO
            ENDDO

          ENDDO

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              SORPXR(JC,KC) = -SORPXR(JC,KC)*GAM1XR(JC,KC)

            ENDDO
          ENDDO

C         SPECIFY L1X AS REQUIRED
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

C             OLD VALUE OF L1X
              BCL1XR(JC,KC) = HALF*(STRUXR(JC,KC)-ACOUXR(JC,KC))
     +        *(BCL5XR(JC,KC)-STRDXR(JC,KC)*ACOUXR(JC,KC)*BCL1XR(JC,KC))

C             SUBTRACT FROM NEW VALUE OF L1X
              BCL1XR(JC,KC)= HALF*SORPXR(JC,KC)
     +                     + COBCXR*ACOUXR(JC,KC)*(STRPXR(JC,KC)-PINFXR)
     +                     - BCL1XR(JC,KC)

            ENDDO
          ENDDO

C         ADD TO CONSERVATIVE SOURCE TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              DRHS(ISTOL,JC,KC) = DRHS(ISTOL,JC,KC)
     +                          - BCL1XR(JC,KC)*OVA2XR(JC,KC)

              URHS(ISTOL,JC,KC) = URHS(ISTOL,JC,KC)
     +   - BCL1XR(JC,KC)*OVA2XR(JC,KC)*(STRUXR(JC,KC)-ACOUXR(JC,KC))

              VRHS(ISTOL,JC,KC) = VRHS(ISTOL,JC,KC)
     +                   - BCL1XR(JC,KC)*OVA2XR(JC,KC)*STRVXR(JC,KC)

              WRHS(ISTOL,JC,KC) = WRHS(ISTOL,JC,KC)
     +                   - BCL1XR(JC,KC)*OVA2XR(JC,KC)*STRWXR(JC,KC)

              ERHS(ISTOL,JC,KC) = ERHS(ISTOL,JC,KC)
     +               - BCL1XR(JC,KC)*(OVA2XR(JC,KC)*STREXR(JC,KC)
     +                              - STRUXR(JC,KC)/ACOUXR(JC,KC)
     +                              + OVGMXR(JC,KC))

            ENDDO
          ENDDO

C         RSC 08-AUG-2012 EVALUATE ALL SPECIES
C          DO ISPEC = 1,NSPM1
          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                YRHS(ISTOL,JC,KC,ISPEC) = YRHS(ISTOL,JC,KC,ISPEC)
     +                 - BCL1XR(JC,KC)*OVA2XR(JC,KC)*STRYXR(JC,KC,ISPEC)

              ENDDO
            ENDDO

          ENDDO

          DO ISPEC = 1,NSPEC

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL

                FORNOW = EMSTOR10(2,JC,KC,ISPEC)*
     +                   (FEMX(ISTOL,JC,KC,ISPEC) - SYFEMX(ISTOL,JC,KC))

C               IF THE MASS FRACTION NEAR THE BOUNDARY IS LOWER THAN 
C               EMSPTOL THEN IT IS ASSUMED THAT THE SPECIES IS ZERO 
C               (MAY BE NEEDED FOR NUMERICAL ERRORS)
                IF (EMBC_FLAG.EQ.1 .AND.
     +              FORNOW.LT.ZERO .AND.
     +              YRHS(ISTOL-1,JC,KC,ISPEC).GT.EMSPTOL .AND.
     +              ABS(FORNOW).GT.
     +              ABS(URUN(ISTOL,JC,KC)+EMSTOR11(2,JC,KC,ISPEC))) THEN

                  FORNOW = EMSPTOL

C                 ADD ANY EXTRA MASS FRACTION FROM THE LAST SPECIES
C                 LAST SPECIES SHOULD BE NITROGEN
                  YRHS(ISTOL,JC,KC,NSPEC) = YRHS(ISTOL,JC,KC,NSPEC)
     +                                      +YRHS(ISTOL,JC,KC,ISPEC)

                  YRUN(ISTOL,JC,KC,NSPEC) = YRUN(ISTOL,JC,KC,NSPEC)
     +                                      +YRUN(ISTOL,JC,KC,ISPEC)

C                 ASSIGN NEW VALUE TO CURRENT YRHS
                  YRHS(ISTOL,JC,KC,ISPEC) = FORNOW

C                 ALSO ASSIGN IT TO YRUN
                  YRUN(ISTOL,JC,KC,ISPEC) = FORNOW

                ENDIF
              ENDDO
            ENDDO

          ENDDO

        ENDIF

C       =======================================================================

C       INFLOW BOUNDARY CONDITIONS
C       --------------------------

        IF(NSBCXR.EQ.NSBCI1)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF

C       =======================================================================

        IF(NSBCXR.EQ.NSBCI2)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

        IF(NSBCXR.EQ.NSBCI3)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

C       WALL BOUNDARY CONDITIONS
C       ------------------------

        IF(NSBCXR.EQ.NSBCW1)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

        IF(NSBCXR.EQ.NSBCW2)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

        ENDIF  

C       =======================================================================

      ENDIF
C     X-DIRECTION RIGHT-HAND END

C     =========================================================================
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================

C     Y-DIRECTION LEFT-HAND END
C     -------------------------
      IF(FYLCNV)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

      ENDIF
C     Y-DIRECTION LEFT-HAND END

C     =========================================================================
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================

C     Y-DIRECTION RIGHT-HAND END
C     --------------------------
      IF(FYRCNV)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

      ENDIF
C     Y-DIRECTION RIGHT-HAND END

C     =========================================================================
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================

C     Z-DIRECTION LEFT-HAND END
C     -------------------------
      IF(FZLCNV)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

      ENDIF
C     Z-DIRECTION LEFT-HAND END

C     =========================================================================
C     XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
C     =========================================================================

C     Z-DIRECTION RIGHT-HAND END
C     --------------------------
      IF(FZRCNV)THEN

          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THIS B.C. HAS NOT BEEN IMPLEMENTED YET"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH

C       =======================================================================

      ENDIF
C     Z-DIRECTION RIGHT-HAND END

C     =========================================================================


      RETURN
      END