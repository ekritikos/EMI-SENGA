      SUBROUTINE EMLPMF

C     *************************************************************************
C
C     EMLPMF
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
C     COMPUTES ELECTROMAGNETIC FORCE (LORENTZ/POLARIZATION/MAGNETIZATION)
C     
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
      INTEGER IC,JC,KC,ISPEC
      DOUBLE PRECISION DERIVX,DERIVY,DERIVZ
      DOUBLE PRECISION FORNOW1,FORNOW2,FORNOW3,FORNOW4,NUMDEN
      DOUBLE PRECISION HDGCHI,OLDCHI
      DOUBLE PRECISION FPOLX,FPOLY,FPOLZ
      DOUBLE PRECISION FMAGX,FMAGY,FMAGZ

C     BEGIN
C     =====
C     NOTE: YRHS CORRESPONDS TO DENSITY*Y
C           URHS, VRHS, WRHS ARE DENSITY*VELOCITIES
C           WMOLAR IS IN KG/KMOL
C
C     NOTE 2: THE FOLLOWING CODE CAN BE INSERTED
C               IF(YRHS(IC,JC,KC,ISPEC).GT.EMSPTOL)THEN
C                 FORNOW1 = (AVOGNO/WMOLAR(ISPEC))*QS(ISPEC)
C               ELSE
C                 FORNOW1 = ZERO 
C               ENDIF 
C             TO MAKE SURE THAT ELECTROMAGNETIC FORCE IS ONLY 
C             COMPUTED FOR YRHS ABOVE TOLERANCE (FOR EFFICIENCY
C             IT IS NOT IMPLEMENTED NOW)
C     
C     =========================================================================

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            SYFEMX(IC,JC,KC) = ZERO
            SYFEMY(IC,JC,KC) = ZERO
            SYFEMZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     ELECTROSTATIC FIELD
C     --------------------
      IF (EMSL_FLAG .EQ. 0) THEN 

        IF (FPM_FLAG .EQ. 1) THEN 

C         COMPUTE ELECTRIC FIELD GRADIENT TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = EIX(IC,JC,KC)
                EMSTORE8(IC,JC,KC) = EIY(IC,JC,KC)
                EMSTORE9(IC,JC,KC) = EIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

          CALL PARFRF(EMSTORE7)
          CALL PARFRF(EMSTORE8)
          CALL PARFRF(EMSTORE9)

C         EX
C         EX*DEX/DX+EY*DEX/DY+EZ*DEX/DZ
          CALL DFBYDX(EMSTORE7,EMSTORE1)
          CALL DFBYDY(EMSTORE7,EMSTORE2)
          CALL DFBYDZ(EMSTORE7,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE4(IC,JC,KC) = EIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +EIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +EIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO


C         EY
C         EX*DEY/DX+EY*DEY/DY+EZ*DEY/DZ
          CALL DFBYDX(EMSTORE8,EMSTORE1)
          CALL DFBYDY(EMSTORE8,EMSTORE2)
          CALL DFBYDZ(EMSTORE8,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE5(IC,JC,KC) = EIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +EIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +EIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO


C         EZ
C         EX*DEZ/DX+EY*DEZ/DY+EZ*DEZ/DZ
          CALL DFBYDX(EMSTORE9,EMSTORE1)
          CALL DFBYDY(EMSTORE9,EMSTORE2)
          CALL DFBYDZ(EMSTORE9,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE6(IC,JC,KC) = EIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +EIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +EIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO
        ENDIF


        DO ISPEC = 1,NSPEC

          FORNOW1 = (AVOGNO/WMOLAR(ISPEC))*QS(ISPEC)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                FPOLX = ZERO
                FPOLY = ZERO
                FPOLZ = ZERO

                IF (FPM_FLAG .EQ. 1) THEN 

                  IF(YRHS(IC,JC,KC,ISPEC).GT.EMSPTOL)THEN
                    FORNOW2 = 
     +                    E0*CHIELS(IC,JC,KC,ISPEC)/YRHS(IC,JC,KC,ISPEC)
                  ELSE
                    FORNOW2 = ZERO 
                  ENDIF 


                  FPOLX = FORNOW2*EMSTORE4(IC,JC,KC)
                  FPOLY = FORNOW2*EMSTORE5(IC,JC,KC)
                  FPOLZ = FORNOW2*EMSTORE6(IC,JC,KC)

                ENDIF
   
C               COMPUTE TOTAL ELECTROSTATIC FORCE

                FEMX(IC,JC,KC,ISPEC) = FORNOW1*EIX(IC,JC,KC) + FPOLX

                FEMY(IC,JC,KC,ISPEC) = FORNOW1*EIY(IC,JC,KC) + FPOLY

                FEMZ(IC,JC,KC,ISPEC) = FORNOW1*EIZ(IC,JC,KC) + FPOLZ

C               COMPUTE SUMMED ELECTROSTATIC FORCES OVER ALL SPECIES
                FORNOW4 = YRHS(IC,JC,KC,ISPEC)/DRHS(IC,JC,KC)

                SYFEMX(IC,JC,KC) = SYFEMX(IC,JC,KC)
     +                            +FORNOW4*FEMX(IC,JC,KC,ISPEC)
  
                SYFEMY(IC,JC,KC) = SYFEMY(IC,JC,KC)
     +                            +FORNOW4*FEMY(IC,JC,KC,ISPEC)
  
                SYFEMZ(IC,JC,KC) = SYFEMZ(IC,JC,KC)
     +                            +FORNOW4*FEMZ(IC,JC,KC,ISPEC)

              ENDDO
            ENDDO
          ENDDO
        ENDDO

C     MAGNETOSTATIC FIELD
C     --------------------
      ELSE IF (EMSL_FLAG .EQ. 1) THEN 

        IF (FPM_FLAG .EQ. 1) THEN 
C         COMPUTE MAGNETIC FIELD GRADIENT TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = HIX(IC,JC,KC)
                EMSTORE8(IC,JC,KC) = HIY(IC,JC,KC)
                EMSTORE9(IC,JC,KC) = HIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

          CALL PARFRF(EMSTORE7)
          CALL PARFRF(EMSTORE8)
          CALL PARFRF(EMSTORE9)


C         HX
C         HX*DHX/DX+HY*DHX/DY+HZ*DHX/DZ
          CALL DFBYDX(EMSTORE7,EMSTORE1)
          CALL DFBYDY(EMSTORE7,EMSTORE2)
          CALL DFBYDZ(EMSTORE7,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE4(IC,JC,KC) = HIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +HIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +HIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO


C         HY
C         HX*DHY/DX+HY*DHY/DY+HZ*DHY/DZ
          CALL DFBYDX(EMSTORE8,EMSTORE1)
          CALL DFBYDY(EMSTORE8,EMSTORE2)
          CALL DFBYDZ(EMSTORE8,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE5(IC,JC,KC) = HIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +HIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +HIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO


C         HZ
C         HX*DHZ/DX+HY*DHZ/DY+HZ*DHZ/DZ
          CALL DFBYDX(EMSTORE9,EMSTORE1)
          CALL DFBYDY(EMSTORE9,EMSTORE2)
          CALL DFBYDZ(EMSTORE9,EMSTORE3)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE6(IC,JC,KC) = HIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                              +HIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                              +HIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

C         COMPUTE MAGNETIC SUSCEPTIBILITY DERIVATIVE TERMS

C         HX^2+HY^2+HZ^2
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = HIX(IC,JC,KC)*HIX(IC,JC,KC)
     +                              +HIY(IC,JC,KC)*HIY(IC,JC,KC)
     +                              +HIZ(IC,JC,KC)*HIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

C         PAULI SPIN PARAMAGNETISM
C         HERE WE SHOULD UPDATE THE BOUNDARY VALUES AS WELL BUT WE ASSUME
C         THAT THEY DID NOT CHANGE BEFORE AND AFTER THE NEW FIELD COMPUTATION
          IF (E_INDEX .NE. -1) THEN

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL
                DO IC = ISTAL,ISTOL

C                 THE YRHS MAY TAKE A SMALL BUT NEGATIVE VALUE
                  NUMDEN = ZERO
                  IF(YRHS(IC,JC,KC,E_INDEX) .GT. EMSPTOL) 
     +            NUMDEN = AVOGNO*YRHS(IC,JC,KC,E_INDEX)/WMOLAR(E_INDEX)

                  FORNOW1 = EFERMIC/WMOLAR(E_INDEX)*NUMDEN**(TWO/THREE)

                  FORNOW1 = PSPINC0*NUMDEN/TRUN(IC,JC,KC)
     +                     *(ONE-THRD*((TWO/PIC)**HALF)
     +                     *(FORNOW1/(KB*TRUN(IC,JC,KC)))**(THREE/TWO)
     +                     -7.0D0/15.0D0*(M0*MB
     +                     *(EMSTORE7(IC,JC,KC))**HALF
     +                     /(KB*TRUN(IC,JC,KC)))**TWO)

                  OLDCHI = CHIMLS(IC,JC,KC,E_INDEX)
                  CHIMLS(IC,JC,KC,E_INDEX) = FORNOW1
                  CHIM(IC,JC,KC) = CHIM(IC,JC,KC) + FORNOW1 - OLDCHI

                ENDDO
              ENDDO
            ENDDO

          ENDIF 

        ENDIF  

        IF (FPM_FLAG .EQ. 1) THEN 

          CALL PARFRF(CHIM)

          CALL DFBYDX(CHIM,EMSTORE1)
          CALL DFBYDY(CHIM,EMSTORE2)
          CALL DFBYDZ(CHIM,EMSTORE3)

        ENDIF

        DO ISPEC = 1,NSPEC

          FORNOW1 = (AVOGNO/WMOLAR(ISPEC))*QS(ISPEC)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

C               COMPUTE TOTAL MAGNETOSTATIC FORCE 

                FORNOW2 = M0*(ONE+CHIM(IC,JC,KC))

                FMAGX = ZERO
                FMAGY = ZERO
                FMAGZ = ZERO

                IF (FPM_FLAG .EQ. 1) THEN 

                  IF(YRHS(IC,JC,KC,ISPEC).GT.EMSPTOL)THEN
                   FORNOW3 = CHIMLS(IC,JC,KC,ISPEC)/YRHS(IC,JC,KC,ISPEC)
                  ELSE
                    FORNOW3 = ZERO 
                  ENDIF 

                  HDGCHI = HIX(IC,JC,KC)*EMSTORE1(IC,JC,KC)
     +                    +HIY(IC,JC,KC)*EMSTORE2(IC,JC,KC)
     +                    +HIZ(IC,JC,KC)*EMSTORE3(IC,JC,KC)

                  FMAGX = 
     +                  M0*FORNOW3*HIX(IC,JC,KC)*HDGCHI
     +                 +FORNOW3*FORNOW2*EMSTORE4(IC,JC,KC)
                  
                  FMAGY = 
     +                  M0*FORNOW3*HIY(IC,JC,KC)*HDGCHI
     +                 +FORNOW3*FORNOW2*EMSTORE5(IC,JC,KC)

                  FMAGZ =
     +                  M0*FORNOW3*HIZ(IC,JC,KC)*HDGCHI
     +                 +FORNOW3*FORNOW2*EMSTORE6(IC,JC,KC)

                ENDIF

                FEMX(IC,JC,KC,ISPEC) = 
     +                 FORNOW1*(FORNOW2*(VRHS(IC,JC,KC)*HIZ(IC,JC,KC)
     +                    -WRHS(IC,JC,KC)*HIY(IC,JC,KC)))/DRHS(IC,JC,KC)
     +                 +FMAGX

                FEMY(IC,JC,KC,ISPEC) = 
     +                 FORNOW1*(FORNOW2*(WRHS(IC,JC,KC)*HIX(IC,JC,KC)
     +                    -URHS(IC,JC,KC)*HIZ(IC,JC,KC)))/DRHS(IC,JC,KC)
     +                 +FMAGY

                FEMZ(IC,JC,KC,ISPEC) = 
     +                 FORNOW1*(FORNOW2*(URHS(IC,JC,KC)*HIY(IC,JC,KC)
     +                    -VRHS(IC,JC,KC)*HIX(IC,JC,KC)))/DRHS(IC,JC,KC)
     +                 +FMAGZ 

C               COMPUTE SUMMED ELECTROMAGNETIC FORCE OVER ALL SPECIES
                FORNOW4 = YRHS(IC,JC,KC,ISPEC)/DRHS(IC,JC,KC)

                SYFEMX(IC,JC,KC) = SYFEMX(IC,JC,KC)
     +                           +FORNOW4*FEMX(IC,JC,KC,ISPEC)
  
                SYFEMY(IC,JC,KC) = SYFEMY(IC,JC,KC)
     +                           +FORNOW4*FEMY(IC,JC,KC,ISPEC)
  
                SYFEMZ(IC,JC,KC) = SYFEMZ(IC,JC,KC)
     +                           +FORNOW4*FEMZ(IC,JC,KC,ISPEC)

              ENDDO
            ENDDO
          ENDDO

        ENDDO


C     ELECTROMAGNETIC FIELD
C     ----------------------
      ELSE IF (EMSL_FLAG .EQ. 2) THEN 

        IF (FPM_FLAG .EQ. 1) THEN 

C         COMPUTE MAGNETIC FIELD GRADIENT TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = EIX(IC,JC,KC)
                EMSTORE8(IC,JC,KC) = EIY(IC,JC,KC)
                EMSTORE9(IC,JC,KC) = EIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

          CALL EMPFRF(EMSTORE7)
          CALL EMPFRF(EMSTORE8)
          CALL EMPFRF(EMSTORE9)

C         EX
C         EX*DEX/DX+EY*DEX/DY+EZ*DEX/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE7(IC+1,JC,KC)
     +                   -EMSTORE7(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE7(IC,JC+1,KC)
     +                   -EMSTORE7(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE7(IC,JC,KC+1)
     +                   -EMSTORE7(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE1(IC,JC,KC) = EIX(IC,JC,KC)*DERIVX
     +                              +EIY(IC,JC,KC)*DERIVY
     +                              +EIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO

C         EY
C         EX*DEY/DX+EY*DEY/DY+EZ*DEY/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE8(IC+1,JC,KC)
     +                   -EMSTORE8(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE8(IC,JC+1,KC)
     +                   -EMSTORE8(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE8(IC,JC,KC+1)
     +                   -EMSTORE8(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE2(IC,JC,KC) = EIX(IC,JC,KC)*DERIVX
     +                              +EIY(IC,JC,KC)*DERIVY
     +                              +EIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO

C         EZ
C         EX*DEZ/DX+EY*DEZ/DY+EZ*DEZ/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE9(IC+1,JC,KC)
     +                   -EMSTORE9(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE9(IC,JC+1,KC)
     +                   -EMSTORE9(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE9(IC,JC,KC+1)
     +                   -EMSTORE9(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE3(IC,JC,KC) = EIX(IC,JC,KC)*DERIVX
     +                              +EIY(IC,JC,KC)*DERIVY
     +                              +EIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO


C         COMPUTE MAGNETIC FIELD GRADIENT TERMS
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = HIX(IC,JC,KC)
                EMSTORE8(IC,JC,KC) = HIY(IC,JC,KC)
                EMSTORE9(IC,JC,KC) = HIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

          CALL EMPFRF(EMSTORE7)
          CALL EMPFRF(EMSTORE8)
          CALL EMPFRF(EMSTORE9)

C         HX
C         HX*DHX/DX+HY*DHX/DY+HZ*DHX/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE7(IC+1,JC,KC)
     +                   -EMSTORE7(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE7(IC,JC+1,KC)
     +                   -EMSTORE7(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE7(IC,JC,KC+1)
     +                   -EMSTORE7(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE4(IC,JC,KC) = HIX(IC,JC,KC)*DERIVX
     +                              +HIY(IC,JC,KC)*DERIVY
     +                              +HIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO

C         HY
C         HX*DHY/DX+HY*DHY/DY+HZ*DHY/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE8(IC+1,JC,KC)
     +                   -EMSTORE8(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE8(IC,JC+1,KC)
     +                   -EMSTORE8(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE8(IC,JC,KC+1)
     +                   -EMSTORE8(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE5(IC,JC,KC) = HIX(IC,JC,KC)*DERIVX
     +                              +HIY(IC,JC,KC)*DERIVY
     +                              +HIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO

C         HZ
C         HX*DHZ/DX+HY*DHZ/DY+HZ*DHZ/DZ
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                DERIVX = (EMSTORE9(IC+1,JC,KC)
     +                   -EMSTORE9(IC-1,JC,KC))/(TWO*DELTAX)

                DERIVY = (EMSTORE9(IC,JC+1,KC)
     +                   -EMSTORE9(IC,JC-1,KC))/(TWO*DELTAY)
 
                DERIVZ = (EMSTORE9(IC,JC,KC+1)
     +                   -EMSTORE9(IC,JC,KC-1))/(TWO*DELTAZ)
  
                EMSTORE6(IC,JC,KC) = HIX(IC,JC,KC)*DERIVX
     +                              +HIY(IC,JC,KC)*DERIVY
     +                              +HIZ(IC,JC,KC)*DERIVZ

              ENDDO
            ENDDO
          ENDDO

C         COMPUTE MAGNETIC SUSCEPTIBILITY DERIVATIVE TERMS

C         HX^2+HY^2+HZ^2
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE7(IC,JC,KC) = HIX(IC,JC,KC)*HIX(IC,JC,KC)
     +                              +HIY(IC,JC,KC)*HIY(IC,JC,KC)
     +                              +HIZ(IC,JC,KC)*HIZ(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

C         PAULI SPIN PARAMAGNETISM
C         HERE WE SHOULD UPDATE THE BOUNDARY VALUES AS WELL BUT WE ASSUME
C         THAT THEY DID NOT CHANGE BEFORE AND AFTER THE NEW FIELD COMPUTATION
          IF (E_INDEX .NE. -1) THEN

            DO KC = KSTAL,KSTOL
              DO JC = JSTAL,JSTOL
                DO IC = ISTAL,ISTOL

C                 THE YRHS MAY TAKE A SMALL BUT NEGATIVE VALUE
                  NUMDEN = ZERO
                  IF(YRHS(IC,JC,KC,E_INDEX) .GT. EMSPTOL) 
     +            NUMDEN = AVOGNO*YRHS(IC,JC,KC,E_INDEX)/WMOLAR(E_INDEX)

                  FORNOW1 = EFERMIC/WMOLAR(E_INDEX)*NUMDEN**(TWO/THREE)

                  FORNOW1 = PSPINC0*NUMDEN/TRUN(IC,JC,KC)
     +                     *(ONE-THRD*((TWO/PIC)**HALF)
     +                     *(FORNOW1/(KB*TRUN(IC,JC,KC)))**(THREE/TWO)
     +                     -7.0D0/15.0D0*(M0*MB
     +                     *(EMSTORE7(IC,JC,KC))**HALF
     +                     /(KB*TRUN(IC,JC,KC)))**TWO)

                  OLDCHI = CHIMLS(IC,JC,KC,E_INDEX)
                  CHIMLS(IC,JC,KC,E_INDEX) = FORNOW1
                  CHIM(IC,JC,KC) = CHIM(IC,JC,KC) + FORNOW1 - OLDCHI

                ENDDO
              ENDDO
            ENDDO

          ENDIF 

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

                EMSTORE8(IC,JC,KC) = CHIM(IC,JC,KC)

              ENDDO
            ENDDO
          ENDDO

          CALL EMPFRF(EMSTORE8)

        ENDIF


        DO ISPEC = 1,NSPEC

          FORNOW1 = (AVOGNO/WMOLAR(ISPEC))*QS(ISPEC)

          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL
              DO IC = ISTAL,ISTOL

C               COMPUTE TOTAL ELECTROMAGNETIC FORCE

                FORNOW2 = M0*(ONE+CHIM(IC,JC,KC))

                FPOLX = ZERO
                FPOLY = ZERO
                FPOLZ = ZERO
                FMAGX = ZERO
                FMAGY = ZERO
                FMAGZ = ZERO

                IF (FPM_FLAG .EQ. 1) THEN 

                  IF(YRHS(IC,JC,KC,ISPEC).GT.EMSPTOL)THEN
                    FORNOW3 = 
     +                    E0*CHIELS(IC,JC,KC,ISPEC)/YRHS(IC,JC,KC,ISPEC)
                  ELSE
                    FORNOW3 = ZERO 
                  ENDIF 

                  FPOLX = FORNOW3*EMSTORE1(IC,JC,KC)
                  FPOLY = FORNOW3*EMSTORE2(IC,JC,KC)
                  FPOLZ = FORNOW3*EMSTORE3(IC,JC,KC)
  
                  IF(YRHS(IC,JC,KC,ISPEC).GT.EMSPTOL)THEN
                   FORNOW4 = CHIMLS(IC,JC,KC,ISPEC)/YRHS(IC,JC,KC,ISPEC)
                  ELSE
                    FORNOW4 = ZERO 
                  ENDIF 
                  
                  DERIVX = (EMSTORE8(IC+1,JC,KC)
     +                     -EMSTORE8(IC-1,JC,KC))/(TWO*DELTAX)

                  DERIVY = (EMSTORE8(IC,JC+1,KC)
     +                     -EMSTORE8(IC,JC-1,KC))/(TWO*DELTAY)
  
                  DERIVZ = (EMSTORE8(IC,JC,KC+1)
     +                     -EMSTORE8(IC,JC,KC-1))/(TWO*DELTAZ)

                  HDGCHI = HIX(IC,JC,KC)*DERIVX
     +                    +HIY(IC,JC,KC)*DERIVY
     +                    +HIZ(IC,JC,KC)*DERIVZ

                  FMAGX = M0*FORNOW4*HIX(IC,JC,KC)*HDGCHI
     +                   +FORNOW4*FORNOW2*EMSTORE4(IC,JC,KC)

                  FMAGY = M0*FORNOW4*HIY(IC,JC,KC)*HDGCHI
     +                   +FORNOW4*FORNOW2*EMSTORE5(IC,JC,KC)

                  FMAGZ = M0*FORNOW4*HIZ(IC,JC,KC)*HDGCHI
     +                   +FORNOW4*FORNOW2*EMSTORE6(IC,JC,KC)


                ENDIF

                FEMX(IC,JC,KC,ISPEC) = FORNOW1*(EIX(IC,JC,KC)
     +                 +FORNOW2*(VRHS(IC,JC,KC)*HIZ(IC,JC,KC)
     +                    -WRHS(IC,JC,KC)*HIY(IC,JC,KC))/DRHS(IC,JC,KC))
     +                 + FPOLX + FMAGX

                FEMY(IC,JC,KC,ISPEC) = FORNOW1*(EIY(IC,JC,KC)
     +                 +FORNOW2*(WRHS(IC,JC,KC)*HIX(IC,JC,KC)
     +                    -URHS(IC,JC,KC)*HIZ(IC,JC,KC))/DRHS(IC,JC,KC))
     +                 + FPOLY + FMAGY

                FEMZ(IC,JC,KC,ISPEC) = FORNOW1*(EIZ(IC,JC,KC)
     +                 +FORNOW2*(URHS(IC,JC,KC)*HIY(IC,JC,KC)
     +                    -VRHS(IC,JC,KC)*HIX(IC,JC,KC))/DRHS(IC,JC,KC))
     +                 + FPOLZ + FMAGZ      
 

C               COMPUTE SUMMED ELECTROMAGNETIC FORCE OVER ALL SPECIES
                FORNOW4 = YRHS(IC,JC,KC,ISPEC)/DRHS(IC,JC,KC)

                SYFEMX(IC,JC,KC) = SYFEMX(IC,JC,KC)
     +                           +FORNOW4*FEMX(IC,JC,KC,ISPEC)
  
                SYFEMY(IC,JC,KC) = SYFEMY(IC,JC,KC)
     +                           +FORNOW4*FEMY(IC,JC,KC,ISPEC)
  
                SYFEMZ(IC,JC,KC) = SYFEMZ(IC,JC,KC)
     +                           +FORNOW4*FEMZ(IC,JC,KC,ISPEC)

              ENDDO
            ENDDO
          ENDDO
        ENDDO
      
      ENDIF
 
      END SUBROUTINE
