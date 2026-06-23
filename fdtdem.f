      SUBROUTINE FDTDEM

C     *************************************************************************
C
C     FDTDEM
C     ======
C
C     AUTHOR
C     ------
C     E.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     20-MAY-2021:  CREATED
C
C     DESCRIPTION
C     -----------
C     FINITE-DIFFERENCE TIME-DOMAIN (FDTD) or YEE'S METHOD
C     TWO- OR THREE-DIMENSIONAL SOLVERS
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

C     BEGIN
C     =====

      IF (KSTAL.EQ.KSTOL) THEN

        CALL FDTD2D()

      ELSE

        CALL FDTD3D()

      END IF

      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     FDTD SOLVER - TWO DIMENSIONAL
C     ------------------
      SUBROUTINE FDTD2D()

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC
      DOUBLE PRECISION XDER,YDER

C     SOLVING FOR THE MAGNETIC FIELD
C     ------------------------------
      DO JC = EMJSTAL,EMJSTOL-1
        DO IC = EMISTAL,EMISTOL-1

C         FIND BX NEW
          YDER = (ECZ(IC,JC+1,EMKSTAL)-ECZ(IC,JC,EMKSTAL))
          YDER = YDER/KHDY(JC)
          HCX(IC,JC,EMKSTAL) = EM_TSTEP*(-YDER)+HCX(IC,JC,EMKSTAL)

C         FIND BY NEW
          XDER = (ECZ(IC+1,JC,EMKSTAL)-ECZ(IC,JC,EMKSTAL))
          XDER = XDER/KHDX(IC)
          HCY(IC,JC,EMKSTAL) = EM_TSTEP*XDER+HCY(IC,JC,EMKSTAL)

        ENDDO
      ENDDO

C     HANDLE BOUNDARY CONDITIONS FOR B
      CALL BCELMA(HCX,HCY,HCZ,1,2)

C     HANDLE SOURCE TERMS FOR B
      CALL EXTMAS()

C     COMPUTE H FROM B
      DO JC = EMJSTAL,EMJSTOL-1
        DO IC = EMISTAL,EMISTOL-1

          HCX(IC,JC,EMKSTAL) = HCX(IC,JC,EMKSTAL)/MAP(IC,JC,EMKSTAL)
          HCY(IC,JC,EMKSTAL) = HCY(IC,JC,EMKSTAL)/MAP(IC,JC,EMKSTAL)

        ENDDO
      ENDDO

C     SOLVING FOR THE ELECTRIC FIELD
C     ------------------------------
      DO JC = EMJSTAL+1,EMJSTOL
        DO IC = EMISTAL+1,EMISTOL

C         FIND DZ NEW
          XDER = (HCY(IC,JC,EMKSTAL)-HCY(IC-1,JC,EMKSTAL))
          XDER = XDER/KEDX(IC)
          YDER = (HCX(IC,JC,EMKSTAL)-HCX(IC,JC-1,EMKSTAL))
          YDER = YDER/KEDY(JC)
          ECZ(IC,JC,EMKSTAL) = EM_TSTEP*(XDER-YDER)+ECZ(IC,JC,EMKSTAL)

        ENDDO
      ENDDO

C     COMPUTE E FROM D
      DO JC = EMJSTAL+1,EMJSTOL
        DO IC = EMISTAL+1,EMISTOL

          ECZ(IC,JC,EMKSTAL) = ECZ(IC,JC,EMKSTAL)/EAP(IC,JC,EMKSTAL)

        ENDDO
      ENDDO

C     HANDLE BOUNDARY CONDITIONS FOR E
      CALL BCELMA(ECX,ECY,ECZ,0,2)

C     HANDLE SOURCE TERMS FOR E
      CALL EXTELS()

      EM_ETIME = EM_ETIME + EM_TSTEP

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     FDTD SOLVER - THREE DIMENSIONAL
C     ------------------
      SUBROUTINE FDTD3D()

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION XDER,YDER,ZDER
      INTEGER IC,JC,KC


C     SOLVING FOR THE ELECTRIC FIELD
C     ------------------------------
      DO KC = FDTDEXKSTAL,FDTDEXKSTOL
        DO JC = FDTDEXJSTAL,FDTDEXJSTOL
          DO IC = FDTDEXISTAL,FDTDEXISTOL

C           FIND EX NEW
            YDER = (HCZ(IC,JC,KC)-HCZ(IC,JC-1,KC))/KEDY(JC)
            ZDER = (HCY(IC,JC,KC)-HCY(IC,JC,KC-1))/KEDZ(KC)

            ECX(IC,JC,KC) = EMC01(IC,JC,KC)*ECX(IC,JC,KC)
     +                     +EMC02(IC,JC,KC)*(YDER-ZDER)

          ENDDO
        ENDDO
      ENDDO

      DO KC = FDTDEYKSTAL,FDTDEYKSTOL
        DO JC = FDTDEYJSTAL,FDTDEYJSTOL
          DO IC = FDTDEYISTAL,FDTDEYISTOL

C           FIND EY NEW
            ZDER = (HCX(IC,JC,KC)-HCX(IC,JC,KC-1))/KEDZ(KC)
            XDER = (HCZ(IC,JC,KC)-HCZ(IC-1,JC,KC))/KEDX(IC)

            ECY(IC,JC,KC) = EMC03(IC,JC,KC)*ECY(IC,JC,KC)
     +                     +EMC04(IC,JC,KC)*(ZDER-XDER)

          ENDDO
        ENDDO
      ENDDO

      DO KC = FDTDEZKSTAL,FDTDEZKSTOL
        DO JC = FDTDEZJSTAL,FDTDEZJSTOL
          DO IC = FDTDEZISTAL,FDTDEZISTOL

C           FIND EZ NEW
            XDER = (HCY(IC,JC,KC)-HCY(IC-1,JC,KC))/KEDX(IC)
            YDER = (HCX(IC,JC,KC)-HCX(IC,JC-1,KC))/KEDY(JC)

            ECZ(IC,JC,KC) = EMC05(IC,JC,KC)*ECZ(IC,JC,KC)
     +                     +EMC06(IC,JC,KC)*(XDER-YDER)

          ENDDO
        ENDDO
      ENDDO

C     HANDLE BOUNDARY CONDITIONS FOR E
      CALL BCELMA(ECX,ECY,ECZ,0,3)

C     HANDLE SOURCE TERMS FOR E
      CALL EXTELS

C     PARALLEL TRANSFER FOR E
      CALL ELPFER


C     SOLVING FOR THE MAGNETIC FIELD
C     ------------------------------
      DO KC = FDTDHXKSTAL,FDTDHXKSTOL
        DO JC = FDTDHXJSTAL,FDTDHXJSTOL
          DO IC = FDTDHXISTAL,FDTDHXISTOL

C           FIND HX NEW
            ZDER = (ECY(IC,JC,KC+1)-ECY(IC,JC,KC))/KHDZ(KC)
            YDER = (ECZ(IC,JC+1,KC)-ECZ(IC,JC,KC))/KHDY(JC)

            HCX(IC,JC,KC) = HCX(IC,JC,KC)
     +                     +EMC08(IC,JC,KC)*(ZDER-YDER)

          ENDDO
        ENDDO
      ENDDO

      DO KC = FDTDHYKSTAL,FDTDHYKSTOL
        DO JC = FDTDHYJSTAL,FDTDHYJSTOL
          DO IC = FDTDHYISTAL,FDTDHYISTOL

C           FIND HY NEW
            XDER = (ECZ(IC+1,JC,KC)-ECZ(IC,JC,KC))/KHDX(IC)
            ZDER = (ECX(IC,JC,KC+1)-ECX(IC,JC,KC))/KHDZ(KC)

            HCY(IC,JC,KC) = HCY(IC,JC,KC)
     +                     +EMC10(IC,JC,KC)*(XDER-ZDER)

          ENDDO
        ENDDO
      ENDDO

      DO KC = FDTDHZKSTAL,FDTDHZKSTOL
        DO JC = FDTDHZJSTAL,FDTDHZJSTOL
          DO IC = FDTDHZISTAL,FDTDHZISTOL

C           FIND HZ NEW
            YDER = (ECX(IC,JC+1,KC)-ECX(IC,JC,KC))/KHDY(JC)
            XDER = (ECY(IC+1,JC,KC)-ECY(IC,JC,KC))/KHDX(IC)

            HCZ(IC,JC,KC) = HCZ(IC,JC,KC)
     +                     +EMC12(IC,JC,KC)*(YDER-XDER)

          ENDDO
        ENDDO
      ENDDO

C     HANDLE BOUNDARY CONDITIONS FOR B
      CALL BCELMA(HCX,HCY,HCZ,1,3)

C     HANDLE SOURCE TERMS FOR B
      CALL EXTMAS

C     PARALLEL TRANSFER FOR B
      CALL MAPFER


      EM_ETIME = EM_ETIME + EM_TSTEP

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

