      SUBROUTINE EMFINT()

C     *************************************************************************
C
C     ELMAGF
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
C     INTERPOLATE ELECTRIC AND MAGNETIC FIELDS ON DNS SPATIAL NODES AND TIME
C     TWO- OR THREE-DIMENSIONAL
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

C     BEGIN
C     =====

C     =========================================================================

      IF (KSTAL.EQ.KSTOL) THEN       ! TWO-DIMENSIONS

C       INTERPOLATE MAGNETIC FIELD ON TIME
        CALL TIME_INT_H(HCX,HPX)
        CALL TIME_INT_H(HCY,HPY)

C       INTERPOLATE MAGNETIC FIELD ON DNS NODES
        CALL BIL_INTERP_EM_X(HPX,HIX)
        CALL BIL_INTERP_EM_Y(HPY,HIY)

C       COPY ELECTRIC FIELD ON DNS NODES
        CALL LIN_INTERP_EM_Z(ECZ,EIZ)

      ELSE                        ! THREE-DIMENSIONS

C       INTERPOLATE MAGNETIC FIELD ON TIME
        CALL TIME_INT_H(HCX,HPX)
        CALL TIME_INT_H(HCY,HPY)
        CALL TIME_INT_H(HCZ,HPZ)

C       INTERPOLATE MAGNETIC FIELD ON DNS NODES
        CALL BIL_INTERP_EM_X(HPX,HIX)
        CALL BIL_INTERP_EM_Y(HPY,HIY)
        CALL BIL_INTERP_EM_Z(HPZ,HIZ)

C       INTERPOLATE ELECTRIC FIELD ON DNS NODES
        CALL LIN_INTERP_EM_X(ECX,EIX)
        CALL LIN_INTERP_EM_Y(ECY,EIY)
        CALL LIN_INTERP_EM_Z(ECZ,EIZ)

      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     TIME INTERPOLATION IN THREE-DIMENSIONS
C     ------------------
      SUBROUTINE TIME_INT_H(FARRAYC,FARRAYP)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +       FARRAYC(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR),
     +       FARRAYP(CPMLNXL:CPMLNXR,CPMLNYL:CPMLNYR,CPMLNZL:CPMLNZR)
      DOUBLE PRECISION H_SUM
      INTEGER IC,JC,KC

C     X COORDINATE
      DO KC = EMKSTALO,EMKSTARO
        DO JC = EMJSTALO,EMJSTARO
          DO IC = EMISTALO,EMISTARO

            H_SUM = FARRAYC(IC,JC,KC)+FARRAYP(IC,JC,KC)
            FARRAYP(IC,JC,KC) = HALF*H_SUM

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BILINEAR INTERPOLATION IN THREE-DIMENSIONS IN X DIRECTION
C     ------------------
      SUBROUTINE BIL_INTERP_EM_X(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
      SUBROUTINE BIL_INTERP_EM_Y(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
      SUBROUTINE BIL_INTERP_EM_Z(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
      SUBROUTINE LIN_INTERP_EM_X(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
      SUBROUTINE LIN_INTERP_EM_Y(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
      SUBROUTINE LIN_INTERP_EM_Z(FARRAY,FARRAYIN)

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
     +       FARRAYIN(NXSIZE,NYSIZE,NZSIZE)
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
