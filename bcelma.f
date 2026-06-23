      SUBROUTINE BCELMA(FARRAY1,FARRAY2,FARRAY3,WAVE_FLAG,DIM_FLAG)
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
C     DNS CODE SENGA2
C     ASSIGNS BOUNDARY CONDITIONS FOR THE ELECTRIC AND MAGNETIC FIELDS
C
C     TODO: GROUP BETTER THE LOOPS IN CPML BC
C     TODO: ONLY CPML ARE PARALLELIZED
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
      DOUBLE PRECISION
     +       FARRAY1(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY2(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY3(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG !0/1 FOR ELECTRIC/MAGNETIC FIELD
      INTEGER DIM_FLAG !2/3 FOR TWO/THREE DIMENSION DOMAIN

      IF (DIM_FLAG .EQ. 2) THEN

        CALL TWOD_BC(FARRAY1,FARRAY2,FARRAY3,WAVE_FLAG)

      ELSE IF (DIM_FLAG .EQ. 3) THEN

        CALL THREED_BC(FARRAY1,FARRAY2,FARRAY3,WAVE_FLAG)

      END IF

      END SUBROUTINE

C     ======================================
C     TWO-DIMENSIONAL BOUNDARY CONDITIONS
C     ======================================
      SUBROUTINE TWOD_BC(FARRAY1,FARRAY2,FARRAY3,WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY1(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY2(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY3(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG !0/1 FOR ELECTRIC/MAGNETIC FIELD

C     X LEFT BOUNDARY
      IF (EMXL .EQ. 0) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL DIRICHLET_BC_XL(FARRAY1)
          CALL DIRICHLET_BC_XL(FARRAY2)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL DIRICHLET_BC_XL(FARRAY3)

        END IF

      END IF

C     X RIGHT BOUNDARY
      IF (EMXR .EQ. 0) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL DIRICHLET_BC_XR(FARRAY1)
          CALL DIRICHLET_BC_XR(FARRAY2)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL DIRICHLET_BC_XR(FARRAY3)

        END IF

      END IF

C     Y LEFT BOUNDARY
      IF (EMYL .EQ. 0) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL DIRICHLET_BC_YL(FARRAY1)
          CALL DIRICHLET_BC_YL(FARRAY2)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL DIRICHLET_BC_YL(FARRAY3)

        END IF

      END IF

C     Y RIGHT BOUNDARY
      IF (EMYR .EQ. 0) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL DIRICHLET_BC_YR(FARRAY1)
          CALL DIRICHLET_BC_YR(FARRAY2)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL DIRICHLET_BC_YR(FARRAY3)

        END IF

      END IF

C     TREATMENT FOR PERIODIC BOUNDARY CONDITIONS
C     X LEFT AND RIGHT BOUNDARIES
      IF (EMXL .EQ. 1) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL PERIODIC_BC_X(FARRAY1,WAVE_FLAG)
          CALL PERIODIC_BC_X(FARRAY2,WAVE_FLAG)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL PERIODIC_BC_X(FARRAY3,WAVE_FLAG)

        END IF

      END IF

C     Y LEFT AND RIGHT BOUNDARIES
      IF (EMYL .EQ. 1) THEN

        IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

          CALL PERIODIC_BC_Y(FARRAY1,WAVE_FLAG)
          CALL PERIODIC_BC_Y(FARRAY2,WAVE_FLAG)

        ELSE IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

          CALL PERIODIC_BC_Y(FARRAY3,WAVE_FLAG)

        END IF

      END IF

      END SUBROUTINE


C     ======================================
C     THREE-DIMENSIONAL BOUNDARY CONDITIONS
C     ======================================
      SUBROUTINE THREED_BC(FARRAY1,FARRAY2,FARRAY3,WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY1(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY2(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAY3(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG !0/1 FOR ELECTRIC/MAGNETIC FIELD

C     TREATMENT FOR DIRICHLET BOUNDARY CONDITIONS
C     X LEFT BOUNDARY
      IF (EMXL .EQ. 0) THEN

        CALL DIRICHLET_BC_XL(FARRAY1)
        CALL DIRICHLET_BC_XL(FARRAY2)
        CALL DIRICHLET_BC_XL(FARRAY3)

      END IF

C     X RIGHT BOUNDARY
      IF (EMXR .EQ. 0) THEN

        CALL DIRICHLET_BC_XR(FARRAY1)
        CALL DIRICHLET_BC_XR(FARRAY2)
        CALL DIRICHLET_BC_XR(FARRAY3)

      END IF

C     Y LEFT BOUNDARY
      IF (EMYL .EQ. 0) THEN

        CALL DIRICHLET_BC_YL(FARRAY1)
        CALL DIRICHLET_BC_YL(FARRAY2)
        CALL DIRICHLET_BC_YL(FARRAY3)

      END IF

C     Y RIGHT BOUNDARY
      IF (EMYR .EQ. 0) THEN

        CALL DIRICHLET_BC_YR(FARRAY1)
        CALL DIRICHLET_BC_YR(FARRAY2)
        CALL DIRICHLET_BC_YR(FARRAY3)

      END IF

C     Z LEFT BOUNDARY
      IF (EMZL .EQ. 0) THEN

        CALL DIRICHLET_BC_ZL(FARRAY1)
        CALL DIRICHLET_BC_ZL(FARRAY2)
        CALL DIRICHLET_BC_ZL(FARRAY3)

      END IF

C     Z RIGHT BOUNDARY
      IF (EMZR .EQ. 0) THEN

        CALL DIRICHLET_BC_ZR(FARRAY1)
        CALL DIRICHLET_BC_ZR(FARRAY2)
        CALL DIRICHLET_BC_ZR(FARRAY3)

      END IF

C     TREATMENT FOR PERIODIC BOUNDARY CONDITIONS
C     X LEFT AND RIGHT BOUNDARIES
      IF (EMXL .EQ. 1) THEN

        CALL PERIODIC_BC_X(FARRAY1,WAVE_FLAG)
        CALL PERIODIC_BC_X(FARRAY2,WAVE_FLAG)
        CALL PERIODIC_BC_X(FARRAY3,WAVE_FLAG)

      END IF

C     Y LEFT AND RIGHT BOUNDARIES
      IF (EMYL .EQ. 1) THEN

        CALL PERIODIC_BC_Y(FARRAY1,WAVE_FLAG)
        CALL PERIODIC_BC_Y(FARRAY2,WAVE_FLAG)
        CALL PERIODIC_BC_Y(FARRAY3,WAVE_FLAG)

      END IF

C     Z LEFT AND RIGHT BOUNDARIES
      IF (EMZL .EQ. 1) THEN

        CALL PERIODIC_BC_Z(FARRAY1,WAVE_FLAG)
        CALL PERIODIC_BC_Z(FARRAY2,WAVE_FLAG)
        CALL PERIODIC_BC_Z(FARRAY3,WAVE_FLAG)

      END IF

C     TREATMENT FOR CPML BOUNDARY CONDITIONS
C     X LEFT BOUNDARY
      IF (EMXL .EQ. 2) THEN
        IF (IXPROC.EQ.0) THEN
          CALL CPML_BC_XL(WAVE_FLAG)
        END IF
      END IF

C     X RIGHT BOUNDARY
      IF (EMXR .EQ. 2) THEN
        IF (IXPROC.EQ.NXPRM1) THEN
          CALL CPML_BC_XR(WAVE_FLAG)
        END IF
      END IF

C     Y LEFT BOUNDARY
      IF (EMYL .EQ. 2) THEN
        IF (IYPROC.EQ.0) THEN
        CALL CPML_BC_YL(WAVE_FLAG)
        END IF
      END IF

C     Y RIGHT BOUNDARY
      IF (EMYR .EQ. 2) THEN
        IF (IYPROC.EQ.NYPRM1) THEN
          CALL CPML_BC_YR(WAVE_FLAG)
        END IF
      END IF

C     Z LEFT BOUNDARY
      IF (EMZL .EQ. 2) THEN
        IF (IZPROC.EQ.0) THEN
          CALL CPML_BC_ZL(WAVE_FLAG)
        END IF
      END IF

C     Z RIGHT BOUNDARY
      IF (EMZR .EQ. 2) THEN
        IF (IZPROC.EQ.NZPRM1) THEN
          CALL CPML_BC_ZR(WAVE_FLAG)
        END IF
      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     ------------------------------------------------------------------
C     ------------------------------------------------------------------
C     SET DIRICHLET BOUNDARY CONDITIONS
C     ------------------------------------------------------------------
C     ------------------------------------------------------------------

C     ======================================
C     BC IN X: ZERO ON LEFT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_XL(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER JC,KC

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          FARRAY(ISTAL,JC,KC) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE

C     ======================================
C     BC IN X: ZERO ON RIGHT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_XR(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER JC,KC

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          FARRAY(ISTOL,JC,KC) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE

C     ======================================
C     BC IN Y: ZERO ON LEFT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_YL(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER IC,KC

      DO KC = KSTAL,KSTOL
        DO IC = ISTAL,ISTOL
          FARRAY(IC,JSTAL,KC) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE


C     ======================================
C     BC IN Y: ZERO ON RIGHT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_YR(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER IC,KC

      DO KC = KSTAL,KSTOL
        DO IC = ISTAL,ISTOL
          FARRAY(IC,JSTOL,KC) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE


C     ======================================
C     BC IN Z: ZERO ON LEFT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_ZL(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER IC,JC

      DO JC = JSTAL,JSTOL
        DO IC = ISTAL,ISTOL
          FARRAY(IC,JC,KSTAL) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE


C     ======================================
C     BC IN Z: ZERO ON RIGHT POINTS
C     ======================================
      SUBROUTINE DIRICHLET_BC_ZR(FARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER IC,JC

      DO JC = JSTAL,JSTOL
        DO IC = ISTAL,ISTOL
          FARRAY(IC,JC,KSTOL) = ZERO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     =========================================================================
C     =========================================================================

C     ------------------------------------------------------------------
C     ------------------------------------------------------------------
C     SET PERIODIC BOUNDARY CONDITIONS
C     ------------------------------------------------------------------
C     ------------------------------------------------------------------

C     ======================================
C     BC IN X: PERIODIC B.C.
C     ======================================
      SUBROUTINE PERIODIC_BC_X(FARRAY,WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG
      INTEGER JC,KC

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            FARRAY(ISTAL,JC,KC) = FARRAY(NXSIZE,JC,KC)
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            FARRAY(ISTOL,JC,KC) = FARRAY(1,JC,KC)
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN Y: PERIODIC B.C.
C     ======================================
      SUBROUTINE PERIODIC_BC_Y(FARRAY,WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG
      INTEGER IC,KC

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

        DO KC = KSTAL,KSTOL
          DO IC = ISTAL,ISTOL
            FARRAY(IC,JSTAL,KC) = FARRAY(IC,NYSIZE,KC)
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

        DO KC = KSTAL,KSTOL
          DO IC = ISTAL,ISTOL
            FARRAY(IC,JSTOL,KC) = FARRAY(IC,1,KC)
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE


C     ======================================
C     BC IN Z: PERIODIC
C     ======================================
      SUBROUTINE PERIODIC_BC_Z(FARRAY,WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAY(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      INTEGER WAVE_FLAG
      INTEGER IC,JC

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL
            FARRAY(IC,JC,KSTAL) = FARRAY(IC,JC,NZSIZE)
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL
            FARRAY(IC,JC,KSTOL) = FARRAY(IC,JC,1)
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     ------------------------------------------------------------------
C     ------------------------------------------------------------------
C     SET CPML BOUNDARY CONDITIONS
C     ------------------------------------------------------------------
C     ------------------------------------------------------------------

C     ======================================
C     BC IN X LEFT POINTS
C     ======================================
      SUBROUTINE CPML_BC_XL(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION XDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEYXL & EY
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = CPMLNXL+1,0

              XDER = (HCZ(IC,JC,KC)-HCZ(IC-1,JC,KC))/DELTAX
              PSIEYXL(IC,JC,KC) = CMPLBETAEXL(IC)*PSIEYXL(IC,JC,KC)
     +                           -CMPLGAMMAEXL(IC)*XDER

              ECY(IC,JC,KC) = ECY(IC,JC,KC)
     +                       +EMC04(IC,JC,KC)*PSIEYXL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEZXL & EZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = CPMLNXL+1,0

              XDER = (HCY(IC,JC,KC)-HCY(IC-1,JC,KC))/DELTAX
              PSIEZXL(IC,JC,KC) = CMPLBETAEXL(IC)*PSIEZXL(IC,JC,KC)
     +                           +CMPLGAMMAEXL(IC)*XDER

              ECZ(IC,JC,KC) = ECZ(IC,JC,KC)
     +                       +EMC06(IC,JC,KC)*PSIEZXL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHYXL & HY
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = CPMLNXL,-1

              XDER = (ECZ(IC+1,JC,KC)-ECZ(IC,JC,KC))/DELTAX
              PSIHYXL(IC,JC,KC) = CMPLBETAHXL(IC)*PSIHYXL(IC,JC,KC)
     +                           +CMPLGAMMAHXL(IC)*XDER

              HCY(IC,JC,KC) = HCY(IC,JC,KC)
     +                       +EMC10(IC,JC,KC)*PSIHYXL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHZXL & HZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = CPMLNXL,-1

              XDER = (ECY(IC+1,JC,KC)-ECY(IC,JC,KC))/DELTAX
              PSIHZXL(IC,JC,KC) = CMPLBETAHXL(IC)*PSIHZXL(IC,JC,KC)
     +                           -CMPLGAMMAHXL(IC)*XDER

              HCZ(IC,JC,KC) = HCZ(IC,JC,KC)
     +                       +EMC12(IC,JC,KC)*PSIHZXL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN X RIGHT POINTS
C     ======================================
      SUBROUTINE CPML_BC_XR(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION XDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEYXR & EY
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = NXSIZE+1,CPMLNXR-1

              XDER = (HCZ(IC,JC,KC)-HCZ(IC-1,JC,KC))/DELTAX
              PSIEYXR(IC,JC,KC) = CMPLBETAEXR(IC)*PSIEYXR(IC,JC,KC)
     +                           -CMPLGAMMAEXR(IC)*XDER

              ECY(IC,JC,KC) = ECY(IC,JC,KC)
     +                       +EMC04(IC,JC,KC)*PSIEYXR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEZXR & EZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = NXSIZE+1,CPMLNXR-1

              XDER = (HCY(IC,JC,KC)-HCY(IC-1,JC,KC))/DELTAX
              PSIEZXR(IC,JC,KC) = CMPLBETAEXR(IC)*PSIEZXR(IC,JC,KC)
     +                           +CMPLGAMMAEXR(IC)*XDER

              ECZ(IC,JC,KC) = ECZ(IC,JC,KC)
     +                       +EMC06(IC,JC,KC)*PSIEZXR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHYXR & HY
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = NXSIZE+1,CPMLNXR-1

              XDER = (ECZ(IC+1,JC,KC)-ECZ(IC,JC,KC))/DELTAX
              PSIHYXR(IC,JC,KC) = CMPLBETAHXR(IC)*PSIHYXR(IC,JC,KC)
     +                           +CMPLGAMMAHXR(IC)*XDER

              HCY(IC,JC,KC) = HCY(IC,JC,KC)
     +                       +EMC10(IC,JC,KC)*PSIHYXR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHZXR & HZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = EMJSTAL,EMJSTOL
            DO IC = NXSIZE+1,CPMLNXR-1

              XDER = (ECY(IC+1,JC,KC)-ECY(IC,JC,KC))/DELTAX
              PSIHZXR(IC,JC,KC) = CMPLBETAHXR(IC)*PSIHZXR(IC,JC,KC)
     +                           -CMPLGAMMAHXR(IC)*XDER

              HCZ(IC,JC,KC) = HCZ(IC,JC,KC)
     +                       +EMC12(IC,JC,KC)*PSIHZXR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN Y LEFT POINTS
C     ======================================
      SUBROUTINE CPML_BC_YL(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION YDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEXYL & EX
        DO KC = EMKSTAL,EMKSTOL
          DO JC = CPMLNYL+1,0
            DO IC = EMISTAL,EMISTOL

              YDER = (HCZ(IC,JC,KC)-HCZ(IC,JC-1,KC))/DELTAY
              PSIEXYL(IC,JC,KC) = CMPLBETAEYL(JC)*PSIEXYL(IC,JC,KC)
     +                           +CMPLGAMMAEYL(JC)*YDER

              ECX(IC,JC,KC) = ECX(IC,JC,KC)
     +                       +EMC02(IC,JC,KC)*PSIEXYL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEZYL & EZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = CPMLNYL+1,0
            DO IC = EMISTAL,EMISTOL

              YDER = (HCX(IC,JC,KC)-HCX(IC,JC-1,KC))/DELTAY
              PSIEZYL(IC,JC,KC) = CMPLBETAEYL(JC)*PSIEZYL(IC,JC,KC)
     +                           -CMPLGAMMAEYL(JC)*YDER

              ECZ(IC,JC,KC) = ECZ(IC,JC,KC)
     +                       +EMC06(IC,JC,KC)*PSIEZYL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHXYL & HX
        DO KC = EMKSTAL,EMKSTOL
          DO JC = CPMLNYL,-1
            DO IC = EMISTAL,EMISTOL

              YDER = (ECZ(IC,JC+1,KC)-ECZ(IC,JC,KC))/DELTAY
              PSIHXYL(IC,JC,KC) = CMPLBETAHYL(JC)*PSIHXYL(IC,JC,KC)
     +                           -CMPLGAMMAHYL(JC)*YDER

              HCX(IC,JC,KC) = HCX(IC,JC,KC)
     +                       +EMC08(IC,JC,KC)*PSIHXYL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHZYL & HZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = CPMLNYL,-1
            DO IC = EMISTAL,EMISTOL

              YDER = (ECX(IC,JC+1,KC)-ECX(IC,JC,KC))/DELTAY
              PSIHZYL(IC,JC,KC) = CMPLBETAHYL(JC)*PSIHZYL(IC,JC,KC)
     +                           +CMPLGAMMAHYL(JC)*YDER

              HCZ(IC,JC,KC) = HCZ(IC,JC,KC)
     +                       +EMC12(IC,JC,KC)*PSIHZYL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN Y RIGHT POINTS
C     ======================================
      SUBROUTINE CPML_BC_YR(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION YDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEXYR & EX
        DO KC = EMKSTAL,EMKSTOL
          DO JC = NYSIZE+1,CPMLNYR-1
            DO IC = EMISTAL,EMISTOL

              YDER = (HCZ(IC,JC,KC)-HCZ(IC,JC-1,KC))/DELTAY
              PSIEXYR(IC,JC,KC) = CMPLBETAEYR(JC)*PSIEXYR(IC,JC,KC)
     +                           +CMPLGAMMAEYR(JC)*YDER

              ECX(IC,JC,KC) = ECX(IC,JC,KC)
     +                       +EMC02(IC,JC,KC)*PSIEXYR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEZYR & EZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = NYSIZE+1,CPMLNYR-1
            DO IC = EMISTAL,EMISTOL

              YDER = (HCX(IC,JC,KC)-HCX(IC,JC-1,KC))/DELTAY
              PSIEZYR(IC,JC,KC) = CMPLBETAEYR(JC)*PSIEZYR(IC,JC,KC)
     +                           -CMPLGAMMAEYR(JC)*YDER

              ECZ(IC,JC,KC) = ECZ(IC,JC,KC)
     +                       +EMC06(IC,JC,KC)*PSIEZYR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHXYR & HX
        DO KC = EMKSTAL,EMKSTOL
          DO JC = NYSIZE+1,CPMLNYR-1
            DO IC = EMISTAL,EMISTOL

              YDER = (ECZ(IC,JC+1,KC)-ECZ(IC,JC,KC))/DELTAY
              PSIHXYR(IC,JC,KC) = CMPLBETAHYR(JC)*PSIHXYR(IC,JC,KC)
     +                           -CMPLGAMMAHYR(JC)*YDER

              HCX(IC,JC,KC) = HCX(IC,JC,KC)
     +                       +EMC08(IC,JC,KC)*PSIHXYR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHZYR & HZ
        DO KC = EMKSTAL,EMKSTOL
          DO JC = NYSIZE+1,CPMLNYR-1
            DO IC = EMISTAL,EMISTOL

              YDER = (ECX(IC,JC+1,KC)-ECX(IC,JC,KC))/DELTAY
              PSIHZYR(IC,JC,KC) = CMPLBETAHYR(JC)*PSIHZYR(IC,JC,KC)
     +                           +CMPLGAMMAHYR(JC)*YDER

              HCZ(IC,JC,KC) = HCZ(IC,JC,KC)
     +                       +EMC12(IC,JC,KC)*PSIHZYR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN Z LEFT POINTS
C     ======================================
      SUBROUTINE CPML_BC_ZL(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION ZDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEXZL & EX
        DO KC = CPMLNZL+1,0
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (HCY(IC,JC,KC)-HCY(IC,JC,KC-1))/DELTAZ
              PSIEXZL(IC,JC,KC) = CMPLBETAEZL(KC)*PSIEXZL(IC,JC,KC)
     +                           -CMPLGAMMAEZL(KC)*ZDER

              ECX(IC,JC,KC) = ECX(IC,JC,KC)
     +                       +EMC02(IC,JC,KC)*PSIEXZL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEYZL & EY
        DO KC = CPMLNZL+1,0
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (HCX(IC,JC,KC)-HCX(IC,JC,KC-1))/DELTAZ
              PSIEYZL(IC,JC,KC) = CMPLBETAEZL(KC)*PSIEYZL(IC,JC,KC)
     +                           +CMPLGAMMAEZL(KC)*ZDER

              ECY(IC,JC,KC) = ECY(IC,JC,KC)
     +                       +EMC04(IC,JC,KC)*PSIEYZL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO


      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHXZL & HX
        DO KC = CPMLNZL,-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (ECY(IC,JC,KC+1)-ECY(IC,JC,KC))/DELTAZ
              PSIHXZL(IC,JC,KC) = CMPLBETAHZL(KC)*PSIHXZL(IC,JC,KC)
     +                           +CMPLGAMMAHZL(KC)*ZDER

              HCX(IC,JC,KC) = HCX(IC,JC,KC)
     +                       +EMC08(IC,JC,KC)*PSIHXZL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHYZL & HY
        DO KC = CPMLNZL,-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (ECX(IC,JC,KC+1)-ECX(IC,JC,KC))/DELTAZ
              PSIHYZL(IC,JC,KC) = CMPLBETAHZL(KC)*PSIHYZL(IC,JC,KC)
     +                           -CMPLGAMMAHZL(KC)*ZDER

              HCY(IC,JC,KC) = HCY(IC,JC,KC)
     +                       +EMC10(IC,JC,KC)*PSIHYZL(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE

C     ======================================
C     BC IN Z RIGHT POINTS
C     ======================================
      SUBROUTINE CPML_BC_ZR(WAVE_FLAG)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,WAVE_FLAG
      DOUBLE PRECISION ZDER

      IF (WAVE_FLAG .EQ. 0) THEN   ! ELECTRIC WAVE

C       UPDATE PSIEXZR & EX
        DO KC = NZSIZE+1,CPMLNZR-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (HCY(IC,JC,KC)-HCY(IC,JC,KC-1))/DELTAZ
              PSIEXZR(IC,JC,KC) = CMPLBETAEZR(KC)*PSIEXZR(IC,JC,KC)
     +                           -CMPLGAMMAEZR(KC)*ZDER

              ECX(IC,JC,KC) = ECX(IC,JC,KC)
     +                       +EMC02(IC,JC,KC)*PSIEXZR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIEYZR & EY
        DO KC = NZSIZE+1,CPMLNZR-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (HCX(IC,JC,KC)-HCX(IC,JC,KC-1))/DELTAZ
              PSIEYZR(IC,JC,KC) = CMPLBETAEZR(KC)*PSIEYZR(IC,JC,KC)
     +                           +CMPLGAMMAEZR(KC)*ZDER

              ECY(IC,JC,KC) = ECY(IC,JC,KC)
     +                       +EMC04(IC,JC,KC)*PSIEYZR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ELSE IF (WAVE_FLAG .EQ. 1) THEN        ! MAGNETIC WAVE

C       UPDATE PSIHXZR & HX
        DO KC = NZSIZE+1,CPMLNZR-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (ECY(IC,JC,KC+1)-ECY(IC,JC,KC))/DELTAZ
              PSIHXZR(IC,JC,KC) = CMPLBETAHZR(KC)*PSIHXZR(IC,JC,KC)
     +                           +CMPLGAMMAHZR(KC)*ZDER

              HCX(IC,JC,KC) = HCX(IC,JC,KC)
     +                       +EMC08(IC,JC,KC)*PSIHXZR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

C       UPDATE PSIHYZR & HY
        DO KC = NZSIZE+1,CPMLNZR-1
          DO JC = EMJSTAL,EMJSTOL
            DO IC = EMISTAL,EMISTOL

              ZDER = (ECX(IC,JC,KC+1)-ECX(IC,JC,KC))/DELTAZ
              PSIHYZR(IC,JC,KC) = CMPLBETAHZR(KC)*PSIHYZR(IC,JC,KC)
     +                           -CMPLGAMMAHZR(KC)*ZDER

              HCY(IC,JC,KC) = HCY(IC,JC,KC)
     +                       +EMC10(IC,JC,KC)*PSIHYZR(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      END IF

      END SUBROUTINE
