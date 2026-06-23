      SUBROUTINE MPAREM
C     *************************************************************************
C
C     MPAREM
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
C     COMPUTES MEDIUM PARAMETERS
C
C     @TODO:
C     1) NO NEED TO CALL CPML_INIT_PARAM AT EACH TIMESTEP. ONLY
C        AT THE BEGINNING
C     2) PARAMS ARE COMPUTED FROM *STAB TO *STOB, WHICH IS UNECESSARY
C        FOR FDTD SOLVER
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

C     ABSOLUTE PERMITTIVITY & ELECTRICAL CONDUCTIVITY
      CALL COMPUTE_EAP_ELC
  
C     ABSOLUTE PERMEABILITY
      CALL COMPUTE_MAP
  
C     MAGNETIC CONDUCTIVITY
C     NOT APPLICABLE HERE. CAN BE ADDED EASILY IF NEEDED
  
      IF (EMSL_FLAG .EQ. 2) THEN
  
C       COMPUTE PARAMETERS OF CPML REGIONS
        IF (CPML_FLAG .EQ. 1) THEN
    
          CALL CPML_INIT_PARAM
    
        END IF
    
C       EM PARAMETERS COMPUTATION
        CALL COMPUTE_EM_PARAM
  
      ENDIF 

      END SUBROUTINE


C     COMPUTE ABSOLUTE PERMITTIVITY & ELECTRICAL CONDUCTIVITY
C     ------------------
      SUBROUTINE COMPUTE_EAP_ELC
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION NUMDEN,CHIE_SUM,QDENS_SUM,ELC_SUM,FORNOW
      INTEGER IC,JC,KC,ISPEC

C     IN ORDER TO INTERPOLATE THE MEDIUM PROPERTIES ON THE FDTD GRID
C     THE VALUES OUTSIDE THE PROCESSOR'S GRID ARE NEEDED. THEREFORE,
C     PERMITTIVITY, PERMEABILITY AND CONDUCTIVITY ARE COMPUTED FROM
C     *STAL-1 TO *STOL+1. THE MEDIUM'S PROPERTIES ARE ALREADY ON THE
C     PROCESSOR SINCE THE PARFER FUNCTION IS CALLED BEFORE THE ELMAGF.
C     THUS THE HALO CELLS SHOULD BE ABOVE 1
C     NOTE THAT SINCE EACH PROCESSOR USES -1 AND +1 CELLS FOR 
C     INTERPOLATION ALL ARRAYS SHOULD BE COMPUTED ALSO AT -1 AND + 
C     CELLS. THIS IS ONLY VALID FOR INTERNAL PROCESSORS. FOR BOUNDARY 
C     PROCESSORS THE AFOREMENTIONED ZERO GRADIENT IS APPLIED.
      
C     NOTE: YRHS CONTAINS DENSITY*Y
      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

C           COMPUTE MIXTURE-AVERAGED MOBILITIES
C           ELECTRIC CONDUCTIVITY
C           AND ELECTRIC SUSCEPTIBILITY (CLAUSIUS-MOSSORTTI RELATION)

            CHIE_SUM = ZERO
            ELC_SUM = ZERO
            QDENS_SUM = ZERO

            DO ISPEC = 1, NSPEC

C             THE YRHS MAY TAKE A SMALL BUT NEGATIVE VALUE
              NUMDEN = ZERO
              IF(YRHS(IC,JC,KC,ISPEC) .GT. EMSPTOL) 
     +          NUMDEN = AVOGNO*YRHS(IC,JC,KC,ISPEC)/WMOLAR(ISPEC)

              IF (QS_E(ISPEC) .NE. 0) THEN

                QDENS_SUM = QDENS_SUM + NUMDEN*QS(ISPEC)

                ELC_SUM = ELC_SUM+NUMDEN*MOBIL(IC,JC,KC,ISPEC)*QS(ISPEC)

              ENDIF

C             NOTE: TRANSFORM POLAR TO SI UNITS (FROM ANG.^3 TO C*M^2/v) 
              IF (MOLECPOLAR(ISPEC) .GT. ZERO) THEN

                FORNOW = NUMDEN*MOLECPOLAR(ISPEC)*FOUR*PI*E0*1.0D-30

                CHIELS(IC,JC,KC,ISPEC) = FORNOW

                CHIELS(IC,JC,KC,ISPEC) = THREE*FORNOW/(THREE-FORNOW)

                CHIE_SUM = CHIE_SUM  + FORNOW

              END IF

            ENDDO

            CHIE_SUM = THREE*CHIE_SUM/(THREE-CHIE_SUM)

            CHIE(IC,JC,KC) = CHIE_SUM
        
            EAP(IC,JC,KC) = (ONE + CHIE_SUM)*E0

            ELC(IC,JC,KC) = ELC_SUM
           
            QDENS(IC,JC,KC) = QDENS_SUM

          ENDDO
        ENDDO
      ENDDO


C     IMPOSE ZERO GRADIENT CONDITION AT THE BOUNDARIES
      CALL MPZEROGRADBC(CHIE)
      CALL MPZEROGRADBC(EAP)
      CALL MPZEROGRADBC(ELC)
      CALL MPZEROGRADBC(QDENS)

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     COMPUTE ABSOLUTE PERMEABILITY
C     ------------------
      SUBROUTINE COMPUTE_MAP
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION CHIM_SUM,NUMDEN,PARVOL,FORNOW
      INTEGER IC,JC,KC,ISPEC

      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

C           NOTE: YRHS CONTAINS DENSITY*Y

            CHIM_SUM = ZERO
            DO ISPEC = 1, NSPEC

              PARVOL = (WMOMIX(IC,JC,KC)/WMOLAR(ISPEC))*
     +                 YRHS(IC,JC,KC,ISPEC)/DRHS(IC,JC,KC)

C             PAULI SPIN SUSCEPTIBILITY
              IF (ISPEC .EQ. E_INDEX) THEN 

C               THE YRHS MAY TAKE A SMALL BUT NEGATIVE VALUE
                NUMDEN = ZERO
                IF(YRHS(IC,JC,KC,ISPEC) .GT. EMSPTOL) 
     +                NUMDEN = AVOGNO*YRHS(IC,JC,KC,ISPEC)/WMOLAR(ISPEC)

                FORNOW = EFERMIC/WMOLAR(ISPEC)*NUMDEN**(TWO/THREE)

                FORNOW = PSPINC0*NUMDEN/TRUN(IC,JC,KC)
     +                   *(ONE-THRD*((TWO/PIC)**HALF)
     +                   *(FORNOW/(KB*TRUN(IC,JC,KC)))**(THREE/TWO)
     +                   -7.0D0/15.0D0*(M0*MB
     +                   *(HIX(IC,JC,KC)*HIX(IC,JC,KC)
     +                    +HIY(IC,JC,KC)*HIY(IC,JC,KC)
     +                    +HIZ(IC,JC,KC)*HIZ(IC,JC,KC))**HALF
     +                   /(KB*TRUN(IC,JC,KC)))**TWO)

                CHIMLS(IC,JC,KC,ISPEC) = FORNOW

                CHIM_SUM = CHIM_SUM + FORNOW

C             MAGNETIC SUSCEPTIBILITY (CURIE'S LAW)
C             A REAL NUMBER IS GIVEN TO AVOID ROUNDING ERRORS
              ELSE IF (ELECSPIN(ISPEC) .GT. 1.0D-3) THEN 

C               THE YRHS MAY TAKE A SMALL BUT NEGATIVE VALUE
                NUMDEN = ZERO
                IF(YRHS(IC,JC,KC,ISPEC) .GT. EMSPTOL) 
     +                NUMDEN = AVOGNO*YRHS(IC,JC,KC,ISPEC)/WMOLAR(ISPEC)

                FORNOW = CLCPM*NUMDEN*
     +              ELECSPIN(ISPEC)*(ELECSPIN(ISPEC)+ONE)/TRUN(IC,JC,KC)

                CHIMLS(IC,JC,KC,ISPEC) = FORNOW

                CHIM_SUM = CHIM_SUM + FORNOW

              ELSE 

                FORNOW = CHIMS(ISPEC)*YRHS(IC,JC,KC,ISPEC)
     +                               /(WMOLAR(ISPEC)/1000.0D0)

                CHIMLS(IC,JC,KC,ISPEC) = FORNOW

                CHIM_SUM = CHIM_SUM + FORNOW

              END IF

            ENDDO

            CHIM(IC,JC,KC) = CHIM_SUM

            MAP(IC,JC,KC) = (ONE + CHIM_SUM)*M0

          ENDDO
        ENDDO
      ENDDO


C     IMPOSE ZERO GRADIENT CONDITION AT THE BOUNDARIES
      CALL MPZEROGRADBC(CHIM)
      CALL MPZEROGRADBC(MAP)

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     APPLY ZERO GRADIENT AT THE BOUNDARIES FOR EM PARAMETERS
C     ------------------
      SUBROUTINE MPZEROGRADBC(FARRAY)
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
      INTEGER IC,JC,KC

      IF (IXPROC.EQ.0.AND.NHALOX.NE.0) THEN

        DO KC = KSTALO,KSTORO
          DO JC = JSTALO,JSTORO
            DO IC = ISTALO,ISTOLO

            FARRAY(IC,JC,KC) = FARRAY(1,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      IF (IXPROC.EQ.NXPRM1.AND.NHALOX.NE.0) THEN

        DO KC = KSTALO,KSTORO
          DO JC = JSTALO,JSTORO
            DO IC = ISTARO,ISTORO

            FARRAY(IC,JC,KC) = FARRAY(NXSIZE,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      IF (IYPROC.EQ.0.AND.NHALOY.NE.0) THEN

        DO KC = KSTALO,KSTORO
          DO JC = JSTALO,JSTOLO
            DO IC = ISTALO,ISTORO

            FARRAY(IC,JC,KC) = FARRAY(IC,1,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      IF (IYPROC.EQ.NYPRM1.AND.NHALOY.NE.0) THEN

        DO KC = KSTALO,KSTORO
          DO JC = JSTARO,JSTORO
            DO IC = ISTALO,ISTORO

            FARRAY(IC,JC,KC) = FARRAY(IC,NYSIZE,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      IF (IZPROC.EQ.0.AND.NHALOZ.NE.0) THEN

        DO KC = KSTALO,KSTOLO
          DO JC = JSTALO,JSTORO
            DO IC = ISTALO,ISTORO

            FARRAY(IC,JC,KC) = FARRAY(IC,JC,1)

            ENDDO
          ENDDO
        ENDDO

      END IF

      IF (IZPROC.EQ.NZPRM1.AND.NHALOZ.NE.0) THEN

        DO KC = KSTARO,KSTORO
          DO JC = JSTALO,JSTORO
            DO IC = ISTALO,ISTORO

            FARRAY(IC,JC,KC) = FARRAY(IC,JC,NZSIZE)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     EM PARAMETERS COMPUTATION
C     ------------------
      SUBROUTINE COMPUTE_EM_PARAM
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION NOMINATOR, DENOMINATOR
      INTEGER IC,JC,KC

C     COMMUNICATE ARRAYS SINCE PARFER IS CALLED AFTERWARDS IN SENGA.H
C     THUS YRHS DOES NOT HAVE LATEST GHOST CELLS
      CALL EMPFRF(EAP)
      CALL EMPFRF(ELC)
      CALL EMPFRF(MAP)

C     INTEGRATE ON FDTD GRID AND COMPUTE PARAMETERS
      CALL LIN_INTERP_PARAM_X(EAP,EAPI)
      CALL LIN_INTERP_PARAM_X(ELC,ELCI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = (TWO*EAPI(IC,JC,KC) - EM_TSTEP*ELCI(IC,JC,KC))
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC01(IC,JC,KC) = NOMINATOR/DENOMINATOR

            NOMINATOR = TWO*EM_TSTEP
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC02(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

      CALL LIN_INTERP_PARAM_Y(EAP,EAPI)
      CALL LIN_INTERP_PARAM_Y(ELC,ELCI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = (TWO*EAPI(IC,JC,KC) - EM_TSTEP*ELCI(IC,JC,KC))
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC03(IC,JC,KC) = NOMINATOR/DENOMINATOR

            NOMINATOR = TWO*EM_TSTEP
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC04(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

      CALL LIN_INTERP_PARAM_Z(EAP,EAPI)
      CALL LIN_INTERP_PARAM_Z(ELC,ELCI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = (TWO*EAPI(IC,JC,KC) - EM_TSTEP*ELCI(IC,JC,KC))
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC05(IC,JC,KC) = NOMINATOR/DENOMINATOR

            NOMINATOR = TWO*EM_TSTEP
            DENOMINATOR = (TWO*EAPI(IC,JC,KC) + EM_TSTEP*ELCI(IC,JC,KC))
            EMC06(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

C     ASSUMING NO MAGNETIC CONDUCTIVITY:
      CALL BIL_INTERP_PARAM_X(MAP,MAPI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = EM_TSTEP
            DENOMINATOR = MAPI(IC,JC,KC)
            EMC08(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

      CALL BIL_INTERP_PARAM_Y(MAP,MAPI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = EM_TSTEP
            DENOMINATOR = MAPI(IC,JC,KC)
            EMC10(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

      CALL BIL_INTERP_PARAM_Z(MAP,MAPI)

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            NOMINATOR = EM_TSTEP
            DENOMINATOR = MAPI(IC,JC,KC)
            EMC12(IC,JC,KC) = NOMINATOR/DENOMINATOR

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BILINEAR INTERPOLATION IN THREE-DIMENSIONS IN X DIRECTION
C     ------------------
      SUBROUTINE BIL_INTERP_PARAM_X(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K00,K01,K10,K11
      INTEGER IC,JC,KC

C     X COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K00 = FARRAY(IC,JC-1,KC-1)
            K10 = FARRAY(IC,JC,KC-1)
            K01 = FARRAY(IC,JC-1,KC)
            K11 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = QRTR*(K00+K10+K01+K11)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BILINEAR INTERPOLATION IN THREE-DIMENSIONS IN Y DIRECTION
C     ------------------
      SUBROUTINE BIL_INTERP_PARAM_Y(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K00,K01,K10,K11
      INTEGER IC,JC,KC

C     Y COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K00 = FARRAY(IC-1,JC,KC-1)
            K10 = FARRAY(IC,JC,KC-1)
            K01 = FARRAY(IC-1,JC,KC)
            K11 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = QRTR*(K00+K10+K01+K11)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BILINEAR INTERPOLATION IN THREE-DIMENSIONS IN Z DIRECTION
C     ------------------
      SUBROUTINE BIL_INTERP_PARAM_Z(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K00,K01,K10,K11
      INTEGER IC,JC,KC

C     Z COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K00 = FARRAY(IC-1,JC-1,KC)
            K10 = FARRAY(IC,JC-1,KC)
            K01 = FARRAY(IC-1,JC,KC)
            K11 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = QRTR*(K00+K10+K01+K11)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     LINEAR INTERPOLATION IN THREE-DIMENSIONS IN X DIRECTION
C     ------------------
      SUBROUTINE LIN_INTERP_PARAM_X(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K0,K1
      INTEGER IC,JC,KC

C     X COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K0 = FARRAY(IC-1,JC,KC)
            K1 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = HALF*(K0+K1)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     LINEAR INTERPOLATION IN THREE-DIMENSIONS IN Y DIRECTION
C     ------------------
      SUBROUTINE LIN_INTERP_PARAM_Y(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K0,K1
      INTEGER IC,JC,KC

C     Y COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K0 = FARRAY(IC,JC-1,KC)
            K1 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = HALF*(K0+K1)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     LINEAR INTERPOLATION IN THREE-DIMENSIONS IN Z DIRECTION
C     ------------------
      SUBROUTINE LIN_INTERP_PARAM_Z(FARRAY,FARRAYIN)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYIN(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION K0,K1
      INTEGER IC,JC,KC

C     Z COORDINATE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            K0 = FARRAY(IC,JC,KC-1)
            K1 = FARRAY(IC,JC,KC)

            FARRAYIN(IC,JC,KC) = HALF*(K0+K1)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     COMPUTE PROPERTIES OF CPML REGIONS
C     ------------------
      SUBROUTINE CPML_INIT_PARAM

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION SIGMA,KAPPA,ALPHA
      INTEGER IC,JC,KC
      DOUBLE PRECISION SIGMAMAX,CPMLRATIO,ALPHADIFF,CPMLCOUNT

C     X LEFT REGION
C     =======================================================
      IF (IXPROC.EQ.0) THEN
        IF (EMXL .EQ. 2) THEN

C         ELECTRIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSXL
          DO IC = CPMLNXL,0
            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSXL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAX)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDX (WHICH IS INITIALIZED WITH DX)
            KEDX(IC) = KAPPA*DELTAX

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEXL(IC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEXL(IC) = SIGMA*(CMPLBETAEXL(IC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO KC = EMKSTAL,EMKSTOL
              DO JC = EMJSTAL,EMJSTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO
          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSXL-HALF
          DO IC = CPMLNXL,-1

            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSXL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAX)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDX (WHICH IS INITIALIZED WITH DX)
            KHDX(IC) = KAPPA*DELTAX

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHXL(IC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHXL(IC) = SIGMA*(CMPLBETAHXL(IC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO IC = CPMLNXL,0
            DO KC = EMKSTAL,EMKSTOL
              DO JC = EMJSTAL,EMJSTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
         ENDDO

        END IF
      END IF


C     X RIGHT REGION
C     =======================================================
      IF (IXPROC.EQ.NXPRM1) THEN
        IF (EMXR .EQ. 2) THEN

C         ELECTRIC FIELD
C       ------------------------------------------------
          CPMLCOUNT = -ONE
          DO IC = NXSIZE+1,CPMLNXR

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSXR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAX)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDX (WHICH IS INITIALIZED WITH DX)
            KEDX(IC) = KAPPA*DELTAX

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEXR(IC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEXR(IC) = SIGMA*(CMPLBETAEXR(IC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO KC = EMKSTAL,EMKSTOL
              DO JC = EMJSTAL,EMJSTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO

          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = -HALF
          DO IC = NXSIZE+1,CPMLNXR-1

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSXR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAX)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDX (WHICH IS INITIALIZED WITH DX)
            KHDX(IC) = KAPPA*DELTAX

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHXR(IC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHXR(IC) = SIGMA*(CMPLBETAHXR(IC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO IC = NXSIZE+1,CPMLNXR
            DO KC = EMKSTAL,EMKSTOL
              DO JC = EMJSTAL,EMJSTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
          ENDDO

        END IF
      END IF

C     Y LEFT REGION
C     =======================================================
      IF (IYPROC.EQ.0) THEN
        IF (EMYL .EQ. 2) THEN

C         ELECTRIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSYL
          DO JC = CPMLNYL,0

            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSYL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAY)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDY (WHICH IS INITIALIZED WITH DY)
            KEDY(JC) = KAPPA*DELTAY

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEYL(JC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEYL(JC) = SIGMA*(CMPLBETAEYL(JC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO KC = EMKSTAL,EMKSTOL
              DO IC = EMISTAL,EMISTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO

          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSYL-HALF
          DO JC = CPMLNYL,-1

            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSYL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAY)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDY (WHICH IS INITIALIZED WITH DY)
            KHDY(JC) = KAPPA*DELTAY

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHYL(JC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHYL(JC) = SIGMA*(CMPLBETAHYL(JC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO JC = CPMLNYL,0
            DO KC = EMKSTAL,EMKSTOL
              DO IC = EMISTAL,EMISTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
          ENDDO

        END IF
      END IF


C     Y RIGHT REGION
C     =======================================================
      IF (IYPROC.EQ.NYPRM1) THEN
        IF (EMYR .EQ. 2) THEN

C         ELECTRIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = -ONE
          DO JC = NYSIZE+1,CPMLNYR

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSYR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAY)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDY (WHICH IS INITIALIZED WITH DY)
            KEDY(JC) = KAPPA*DELTAY

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEYR(JC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEYR(JC) = SIGMA*(CMPLBETAEYR(JC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO KC = EMKSTAL,EMKSTOL
              DO IC = EMISTAL,EMISTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO

          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = -HALF
          DO JC = NYSIZE+1,CPMLNYR-1

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSYR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAY)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDY (WHICH IS INITIALIZED WITH DY)
            KHDY(JC) = KAPPA*DELTAY

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHYR(JC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHYR(JC) = SIGMA*(CMPLBETAHYR(JC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO JC = NYSIZE+1,CPMLNYR
            DO KC = EMKSTAL,EMKSTOL
              DO IC = EMISTAL,EMISTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
          ENDDO

        END IF
      END IF


C     Z LEFT REGION
C     =======================================================
      IF (IZPROC.EQ.0) THEN
        IF (EMZL .EQ. 2) THEN

C         ELECTRIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSZL
          DO KC = CPMLNZL,0

            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSZL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAZ)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDZ (WHICH IS INITIALIZED WITH DZ)
            KEDZ(KC) = KAPPA*DELTAZ

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEZL(KC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEZL(KC) = SIGMA*(CMPLBETAEZL(KC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO JC = EMJSTAL,EMJSTOL
              DO IC = EMISTAL,EMISTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO

          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = CPMLNCELLSZL-HALF
          DO KC = CPMLNZL,-1

            CPMLCOUNT = CPMLCOUNT-ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSZL-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAZ)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDZ (WHICH IS INITIALIZED WITH DZ)
            KHDZ(KC) = KAPPA*DELTAZ

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHZL(KC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHZL(KC) = SIGMA*(CMPLBETAHZL(KC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO KC = CPMLNZL,0
            DO JC = EMJSTAL,EMJSTOL
              DO IC = EMISTAL,EMISTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
          ENDDO

        END IF
      END IF


C     Z RIGHT REGION
C     =======================================================
      IF (IZPROC.EQ.NZPRM1) THEN
        IF (EMZR .EQ. 2) THEN

C         ELECTRIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = -ONE
          DO KC = NZSIZE+1,CPMLNZR

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSZR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAZ)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KEDZ (WHICH IS INITIALIZED WITH DZ)
            KEDZ(KC) = KAPPA*DELTAZ

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAEZR(KC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAEZR(KC) = SIGMA*(CMPLBETAEZR(KC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

C           INITIALIZE EMC PARAMETERS
            DO JC = EMJSTAL,EMJSTOL
              DO IC = EMISTAL,EMISTOL

                EMC01(IC,JC,KC) = ONE
                EMC02(IC,JC,KC) = EM_TSTEP/E0
                EMC03(IC,JC,KC) = ONE
                EMC04(IC,JC,KC) = EM_TSTEP/E0
                EMC05(IC,JC,KC) = ONE
                EMC06(IC,JC,KC) = EM_TSTEP/E0

              ENDDO
            ENDDO

          ENDDO


C         MAGNETIC FIELD
C         ------------------------------------------------
          CPMLCOUNT = -HALF
          DO KC = NZSIZE+1,CPMLNZR-1

            CPMLCOUNT = CPMLCOUNT+ONE
            CPMLRATIO = CPMLCOUNT/(CPMLNCELLSZR-ONE)

C           COMPUTE SIGMA
            SIGMAMAX = CPMLSIGMAFACTOR*(CPMLORDER+ONE)/(150D0*PI*DELTAZ)
            SIGMA = SIGMAMAX*CPMLRATIO**CPMLORDER

C           COMPUTE KAPPA
            KAPPA = ONE+(CPMLKAPPAMAX-ONE)*CPMLRATIO**CPMLORDER

C           COMPUTE KHDZ (WHICH IS INITIALIZED WITH DZ)
            KHDZ(KC) = KAPPA*DELTAZ

C           COMPUTE ALPHA
            ALPHADIFF = CPMLALPHAMAX-CPMLALPHAMIN
            ALPHA = CPMLALPHAMIN+ALPHADIFF*(ONE-CPMLRATIO)

            CMPLBETAHZR(KC) = EXP(-(SIGMA/KAPPA+ALPHA)*EM_TSTEP/E0)

            CMPLGAMMAHZR(KC) = SIGMA*(CMPLBETAHZR(KC)-ONE)/(SIGMA*KAPPA
     +                        +ALPHA*KAPPA*KAPPA)

          ENDDO

C         INITIALIZE EMC PARAMETERS
          DO KC = NZSIZE+1,CPMLNZR
            DO JC = EMJSTAL,EMJSTOL
              DO IC = EMISTAL,EMISTOL

                EMC08(IC,JC,KC) = EM_TSTEP/M0
                EMC10(IC,JC,KC) = EM_TSTEP/M0
                EMC12(IC,JC,KC) = EM_TSTEP/M0

              ENDDO
            ENDDO
          ENDDO

        END IF
      END IF


      END SUBROUTINE

C     =========================================================================
C     =========================================================================
