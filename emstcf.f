      SUBROUTINE EMSTCF

C     *************************************************************************
C
C     EMSTCF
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
C     SOLVE POTENTIAL FOR ELECTROSTATIC AND MAGNETOSTATIC FIELDS
C     
C     NOTE: 
C       1) IMPROVEMENTS CAN BE MADE:
C          - MAKE A1,A2 MATRICES BANDED (USEFUL IF NX,NY<<NZ)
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
      DOUBLE PRECISION PHIERRLOCREL,PHIERRLOCABS

C     A MATRIX
      CALL EMINAM


      EMXSITER = 1
      PHIERRREL = ONE
      PHIERRABS = ONE
      DO WHILE (PHIERRREL.GT.PHITOLREL.AND.PHIERRABS.GT.PHITOLABS)

        IF (EMXSITER.GT.EMXSMAXITER) THEN
          IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "EMX: MAX NUMBER OF ITERATIONS REACHED."
            CLOSE(NCERRM)
          ENDIF
          CALL FINISH
          CALL FINISH
          CALL FINISH
        ENDIF        

C       B MATRIX
        CALL EMINBM
      
C       SOLVE A*PHI=B SYSTEM
        IF (EMST_FLAG.EQ.0) CALL EMSDIRECTSOLVER
        IF (EMST_FLAG.EQ.1) CALL EMSGMRESSOLVER
        IF (EMST_FLAG.EQ.2) CALL EMSBICGSTABSOLVER
 
CC       SOLVE A*PHI=B SYSTEM (1st time solve always directly)
C        IF (EMST_FLAG.EQ.0) CALL EMSDIRECTSOLVER
C        IF (EMST_FLAG.EQ.1.AND.ITIME.EQ.NTIME1+1) CALL EMSDIRECTSOLVER
C        IF (EMST_FLAG.EQ.2.AND.ITIME.EQ.NTIME1+1) CALL EMSDIRECTSOLVER
C        IF (EMST_FLAG.EQ.1.AND.ITIME.NE.NTIME1+1) CALL EMSGMRESSOLVER
C        IF (EMST_FLAG.EQ.2.AND.ITIME.NE.NTIME1+1) CALL EMSBICGSTABSOLVER

C       COMMUNICATE EMXSC TO ALL PROCESSORS
        CALL EMSPFR

C       COMPUTE MAXIMUM DIFFERENCE WITH PREVIOUS ITERATION
        CALL EMXSTESTCONV(PHIERRLOCREL,PHIERRLOCABS)

C       FIND MAXIMUM DIFFERENCE AMONG ALL PROCESSORS
        CALL P_GMAX(PHIERRLOCREL,PHIERRREL)
        CALL P_GMAX(PHIERRLOCABS,PHIERRABS)

C       TRANSFER CURRENT SOLUTION TO PREVIOUS
        CALL EMXSCTOEMXSP
        
        EMXSITER = EMXSITER+1

      ENDDO      

C     TRANSLATE SOLUTION TO 3D GRID
      CALL PHI1DTO3D

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     DIRECT SOLVER OF EMS FIELDS
C     ----------------------------
      SUBROUTINE EMSDIRECTSOLVER

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER INFO,IC,JC
      DOUBLE PRECISION EMBTC(EMASIZE)
      EXTERNAL DGESV

C     COPY EMAT TO EMMT (SINCE DGESV CHANGES THE A MATRIX)
      DO JC = 1,EMASIZE

        EMBTC(JC) = EMBT(JC)

        DO IC = 1,EMASIZE

          EMMT(IC,JC) = EMAT(IC,JC)

        ENDDO
      ENDDO

C     SOLVE A*PHI=B SYSTEM
      CALL DGESV(EMASIZE,1,EMMT,EMASIZE,IPIV,EMBTC,EMASIZE,INFO)

      IF (INFO.NE.0) THEN
        OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCERRM,*) "DGESV RETURNED WITH THE FOLLOWING ",
     +                  "INFORMATION:",INFO
        CLOSE(NCERRM)
        CALL FINISH
        CALL FINISH
        CALL FINISH
      END IF

C     COPY EMBTC TO EMXSC
      DO IC = 1,EMASIZE

        EMXSC(IC) = EMBTC(IC)

      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     GMRES SOLVER OF EMS FIELDS
C     ---------------------------
      SUBROUTINE EMSGMRESSOLVER

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER MAXITERIN,INFO
      DOUBLE PRECISION RESIDERRIN
      EXTERNAL GMRES
      EXTERNAL MATVEC
      EXTERNAL PSOLVE

      MAXITERIN = EMSMAXITER
      RESIDERRIN = EMSRESIDERR

      CALL GMRES(EMASIZE,EMBT,EMXSC,EMSRESTRT,WRKGS,EMASIZE,
     +           WRK2GS,EMSRESTRT,MAXITERIN,RESIDERRIN,MATVEC,
     +           PSOLVE,INFO)
     
      IF (INFO.NE.0) THEN
        OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCERRM,*) "GMRES RETURNED WITH THE FOLLOWING ",
     +                  "INFORMATION:",INFO
        WRITE(NCERRM,*) "MAXITER = ",MAXITERIN
        WRITE(NCERRM,*) "RESIDERR = ",RESIDERRIN
        CLOSE(NCERRM)
        CALL FINISH
        CALL FINISH
        CALL FINISH
      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BICGSTAB SOLVER OF EMS FIELDS
C     ------------------------------
      SUBROUTINE EMSBICGSTABSOLVER

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER MAXITERIN,INFO
      DOUBLE PRECISION RESIDERRIN
      EXTERNAL BICGSTAB
      EXTERNAL MATVEC
      EXTERNAL PSOLVE


      MAXITERIN = EMSMAXITER
      RESIDERRIN = EMSRESIDERR

      CALL BICGSTAB(EMASIZE,EMBT,EMXSC,WRKBB,EMASIZE,MAXITERIN,
     +              RESIDERRIN,MATVEC,PSOLVE,INFO)

      IF (INFO.NE.0) THEN
        OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCERRM,*) "BICGSTAB RETURNED WITH THE FOLLOWING ",
     +                  "INFORMATION:",INFO
        WRITE(NCERRM,*) "MAXITER = ",MAXITERIN
        WRITE(NCERRM,*) "RESIDERR = ",RESIDERRIN
        CLOSE(NCERRM)
        CALL FINISH
        CALL FINISH
        CALL FINISH
      END IF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     MATRIX VECTOR MULTIPLICATION 
C     -----------------------------
      SUBROUTINE MATVEC(EMSALPHA,EMSXARRAY,EMSBETA,EMSYARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION EMSALPHA,EMSBETA
      DOUBLE PRECISION EMSXARRAY(*),EMSYARRAY(*)
      EXTERNAL DGEMV
      
      CALL DGEMV('NOTRANSPOSE',EMASIZE,EMASIZE,EMSALPHA,EMAT,EMASIZE,
     +           EMSXARRAY,1,EMSBETA,EMSYARRAY,1)

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     MATRIX VECTOR MULTIPLICATION 
C     -----------------------------
      SUBROUTINE PSOLVE(EMSXARRAY,EMSYARRAY)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION EMSXARRAY(*), EMSYARRAY(*)
      EXTERNAL DGEMV

      CALL DGEMV('NOTRANSPOSE',EMASIZE,EMASIZE,ONE,EMMT,EMASIZE,
     +           EMSYARRAY,1,ZERO,EMSXARRAY,1)

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     COPY CURRENT TO PREVIOUS SOLUTION
C     ---------------------------------
      SUBROUTINE EMXSCTOEMXSP

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC

      DO IC = 1,EMASIZE

        EMXSP(IC) = EMXSC(IC)

      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     FIND RELATIVE ERROR 
C     --------------------
      SUBROUTINE EMXSTESTCONV(PHIERRLOCREL,PHIERRLOCABS)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      DOUBLE PRECISION PHIERRLOCREL,PHIERRLOCABS,CURRDIFFREL,CURRDIFFABS
      INTEGER IC,COUNTER

      PHIERRLOCREL = ZERO
      PHIERRLOCABS = ZERO
      CURRDIFFREL = ZERO
      CURRDIFFABS = ZERO

      COUNTER = 0
      DO IC = 1,EMASIZE
        
        CURRDIFFABS = ABS(EMXSC(IC)-EMXSP(IC))

        IF (EMXSP(IC).NE.ZERO) THEN
        
          CURRDIFFREL = CURRDIFFABS/ABS(EMXSP(IC))
          COUNTER = COUNTER + 1

        ENDIF

        IF (CURRDIFFABS.GT.PHIERRLOCABS) PHIERRLOCABS = CURRDIFFABS
        IF (CURRDIFFREL.GT.PHIERRLOCREL) PHIERRLOCREL = CURRDIFFREL

      ENDDO
      
      IF (PHIERRLOCREL.EQ.ZERO.AND.COUNTER.EQ.0) PHIERRLOCREL=ONE

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     TRANSLATE SOLUTION TO 3D GRID 
C     -----------------------------
      SUBROUTINE PHI1DTO3D

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX

      DO KC = EMSKSTALO,EMSKSTORO
        DO JC = EMSJSTALO,EMSJSTORO
          DO IC = EMSISTALO,EMSISTORO

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMPHI(IC,JC,KC) = EMXSC(INDEX)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================
