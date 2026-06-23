      SUBROUTINE EMINAM

C     *************************************************************************
C
C     EMINAM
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
C     CONSTRUCT MATRICES A1 AND A2 NEEDED TO SOLVE THE ELECTROSTATICS AND
C     MAGNETOSTATICS EQUATIONS (SEE NOTES)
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

      CALL EMINAMCNSTRA2

      CALL EMINAMMRGA1A2X
  
      IF (NYSIZE.NE.1) CALL EMINAMMRGA1A2Y

      IF (NZSIZE.NE.1) CALL EMINAMMRGA1A2Z

      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     CONSTRUCT MATRIX A1
C     --------------------
      SUBROUTINE EMINAMCNSTRA1

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     LOCAL DATA
C     ==========

      IF (NXPROC.EQ.1) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM2DER02X(ISTAL+1,ISTAL+1,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM2DER02X(ISTOL-1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM2DER04X(ISTAL+2,ISTAL+2,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM2DER04X(ISTOL-2,ISTOL-2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM2DER06X(ISTAL+3,ISTAL+3,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM2DER06X(ISTOL-3,ISTOL-3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM2DER08X(ISTAL+4,ISTAL+4,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM2DER08X(ISTOL-4,ISTOL-4,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM2DER10X(ISTAL+5,ISTOL-5,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM2DER10Y(ISTAL+1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM2DER10Z(ISTAL+1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE IF (IXPROC.EQ.0) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM2DER02X(ISTAL+1,ISTAL+1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM2DER04X(ISTAL+2,ISTAL+2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM2DER06X(ISTAL+3,ISTAL+3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM2DER08X(ISTAL+4,ISTAL+4,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM2DER10X(ISTAL+5,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM2DER10Y(ISTAL+1,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM2DER10Z(ISTAL+1,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE IF (IXPROC.EQ.NXPRM1) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM2DER02X(ISTOL-1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM2DER04X(ISTOL-2,ISTOL-2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM2DER06X(ISTOL-3,ISTOL-3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM2DER08X(ISTOL-4,ISTOL-4,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM2DER10X(ISTAL,ISTOL-5,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM2DER10Y(ISTAL,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM2DER10Z(ISTAL,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE 

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM2DER10X(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM2DER10Y(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM2DER10Z(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF
      ENDIF 

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     CONSTRUCT MATRIX A2
C     --------------------
      SUBROUTINE EMINAMCNSTRA2

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
      
C     LOCAL DATA
C     ==========
      INTEGER IC

C     NEEDED SINCE 1ST ORDER CENTRAL DIFFERENCE DOES NOT OVERWRITE 
C     CENTRAL POINTS
      DO IC = 1,EMASIZE 
        EMAT(IC,IC) = ZERO 
      ENDDO

      IF (NXPROC.EQ.1) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM1DER02X(ISTAL+1,ISTAL+1,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM1DER02X(ISTOL-1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM1DER04X(ISTAL+2,ISTAL+2,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM1DER04X(ISTOL-2,ISTOL-2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM1DER06X(ISTAL+3,ISTAL+3,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM1DER06X(ISTOL-3,ISTOL-3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM1DER08X(ISTAL+4,ISTAL+4,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINAM1DER08X(ISTOL-4,ISTOL-4,JSTAL,JSTOL,KSTAL,KSTOL)
        
C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM1DER10X(ISTAL+5,ISTOL-5,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM1DER10Y(ISTAL+1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM1DER10Z(ISTAL+1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE IF (IXPROC.EQ.0) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM1DER02X(ISTAL+1,ISTAL+1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM1DER04X(ISTAL+2,ISTAL+2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM1DER06X(ISTAL+3,ISTAL+3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM1DER08X(ISTAL+4,ISTAL+4,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM1DER10X(ISTAL+5,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM1DER10Y(ISTAL+1,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM1DER10Z(ISTAL+1,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE IF (IXPROC.EQ.NXPRM1) THEN

C       FIRST ROW INTERNAL POINTS (2ND ORDER ACCURACY)
        CALL EMINAM1DER02X(ISTOL-1,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)

C       SECOND ROW INTERNAL POINTS (4TH ORDER ACCURACY)
        CALL EMINAM1DER04X(ISTOL-2,ISTOL-2,JSTAL,JSTOL,KSTAL,KSTOL)

C       THIRD ROW INTERNAL POINTS (6TH ORDER ACCURACY)
        CALL EMINAM1DER06X(ISTOL-3,ISTOL-3,JSTAL,JSTOL,KSTAL,KSTOL)

C       FOURTH ROW INTERNAL POINTS (8TH ORDER ACCURACY)
        CALL EMINAM1DER08X(ISTOL-4,ISTOL-4,JSTAL,JSTOL,KSTAL,KSTOL)

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM1DER10X(ISTAL,ISTOL-5,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM1DER10Y(ISTAL,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM1DER10Z(ISTAL,ISTOL-1,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF

      ELSE 

C       INTERNAL POINTS (10TH ORDER ACCURACY)
        CALL EMINAM1DER10X(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
C       INTERNAL POINTS FOR (10TH ORDER ACCURACY) IN Y,Z DIRECTION
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAM1DER10Y(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAM1DER10Z(ISTAL,ISTOL,JSTAL,JSTOL,KSTAL,KSTOL)
        ENDIF
      ENDIF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     CONSTRUCT PRECONDITIONER
C     -------------------------
      SUBROUTINE EMINAMPRECNDR

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,INFO,LWORK
      PARAMETER(LWORK=EMASIZE)
      DOUBLE PRECISION WORK(LWORK)
      EXTERNAL DGETRF,DGETRI
      CHARACTER*32 INPUTFILE1PROC,AFILE1PROC
      CHARACTER*32 INPUTFILE1XL,AFILE1XL
      CHARACTER*32 INPUTFILE1XR,AFILE1XR
      CHARACTER*32 INPUTFILE1XM,AFILE1XM
      PARAMETER(INPUTFILE1PROC = 'precond1proc.dat')
      PARAMETER(INPUTFILE1XL = 'precondxl.dat')
      PARAMETER(INPUTFILE1XR = 'precondxr.dat')
      PARAMETER(INPUTFILE1XM = 'precondxm.dat')
C     PRINT A MATRIX
      PARAMETER(AFILE1PROC = 'A1proc.dat')
      PARAMETER(AFILE1XL = 'Axl.dat')
      PARAMETER(AFILE1XR = 'Axr.dat')
      PARAMETER(AFILE1XM = 'Axm.dat')

      INTEGER NCINPM
      PARAMETER(NCINPM = 1196)


      IF (EMMIN_FLAG.EQ.0) THEN

C       PRINT A MATRIX
        IF (NXPROC.EQ.1) THEN
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
C           WRITE ONLY ONE FILE
            OPEN(UNIT=NCINPM,FILE=AFILE1PROC,
     +           STATUS='NEW',FORM='FORMATTED')

            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMAT(IC,JC),JC=1,EMASIZE)
            ENDDO

            CLOSE(NCINPM)
          ENDIF

        ELSE IF (IXPROC.EQ.0) THEN
C         WRITE FILE FOR XL BOUNDARY
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=AFILE1XL,
     +           STATUS='NEW',FORM='FORMATTED')
  
            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMAT(IC,JC),JC=1,EMASIZE)
            ENDDO
  
            CLOSE(NCINPM)
          ENDIF

        ELSE IF (IXPROC.EQ.NXPRM1) THEN
C         WRITE FILE FOR XR BOUNDARY
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=AFILE1XR,
     +           STATUS='NEW',FORM='FORMATTED')
  
            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMAT(IC,JC),JC=1,EMASIZE)
            ENDDO
  
            CLOSE(NCINPM)
          ENDIF

        ELSE 
C         WRITE FILE FOR MIDDLE NODES
          IF (IXPROC.EQ.1.AND.IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=AFILE1XM,
     +           STATUS='NEW',FORM='FORMATTED')

            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMAT(IC,JC),JC=1,EMASIZE)
            ENDDO

            CLOSE(NCINPM)
          ENDIF

        ENDIF 

        DO IC = 1,EMASIZE
          DO JC = 1,EMASIZE
  
            EMMT(IC,JC) = EMAT(IC,JC)
  
          ENDDO
        ENDDO

C       FACTORIZE A
        CALL DGETRF(EMASIZE,EMASIZE,EMMT,EMASIZE,IPIV,INFO)

        IF (INFO.NE.0) THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "DGETRF RETURNED WITH THE FOLLOWING ",
     +                    "INFORMATION:",INFO
          CLOSE(NCERRM)
          CALL FINISH
        END IF

C       COMPUTE INVERSE OF A
        CALL DGETRI(EMASIZE,EMMT,EMASIZE,IPIV,WORK,LWORK,INFO)
        WRITE(*,*) "OPTIMAL LWORK = ",WORK(1)
        IF (INFO.NE.0) THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "DGETRI RETURNED WITH THE FOLLOWING ",
     +                    "INFORMATION:",INFO
          CLOSE(NCERRM)
          CALL FINISH
        END IF

C       WRITE PRECONDITIONER
        IF (NXPROC.EQ.1) THEN
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
C           WRITE ONLY ONE FILE
            OPEN(UNIT=NCINPM,FILE=INPUTFILE1PROC,
     +           STATUS='NEW',FORM='FORMATTED')

            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
            ENDDO

            CLOSE(NCINPM)
          ENDIF

        ELSE IF (IXPROC.EQ.0) THEN
C         WRITE FILE FOR XL BOUNDARY
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=INPUTFILE1XL,
     +           STATUS='NEW',FORM='FORMATTED')
  
            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
            ENDDO
  
            CLOSE(NCINPM)
          ENDIF

        ELSE IF (IXPROC.EQ.NXPRM1) THEN
C         WRITE FILE FOR XR BOUNDARY
          IF (IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=INPUTFILE1XR,
     +           STATUS='NEW',FORM='FORMATTED')
  
            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
            ENDDO
  
            CLOSE(NCINPM)
          ENDIF

        ELSE 
C         WRITE FILE FOR MIDDLE NODES
          IF (IXPROC.EQ.1.AND.IYPROC.EQ.0.AND.IZPROC.EQ.0) THEN
            OPEN(UNIT=NCINPM,FILE=INPUTFILE1XM,
     +           STATUS='NEW',FORM='FORMATTED')

            DO IC = 1, EMASIZE
              WRITE(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
            ENDDO

            CLOSE(NCINPM)
          ENDIF

        ENDIF 

      ELSE IF (EMMIN_FLAG.EQ.1) THEN

        IF (NXPROC.EQ.1) THEN
C         READ ONLY ONE FILE
          OPEN(UNIT=NCINPM,FILE=INPUTFILE1PROC,
     +         STATUS='OLD',FORM='FORMATTED')

          DO IC = 1, EMASIZE
            READ(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
          ENDDO

          CLOSE(NCINPM)

        ELSE IF (IXPROC.EQ.0) THEN
C         READ FILE FOR XL BOUNDARY
          OPEN(UNIT=NCINPM,FILE=INPUTFILE1XL,
     +         STATUS='OLD',FORM='FORMATTED')

          DO IC = 1, EMASIZE
            READ(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
          ENDDO

          CLOSE(NCINPM)

        ELSE IF (IXPROC.EQ.NXPRM1) THEN
C         READ FILE FOR XR BOUNDARY
          OPEN(UNIT=NCINPM,FILE=INPUTFILE1XR,
     +         STATUS='OLD',FORM='FORMATTED')

          DO IC = 1, EMASIZE
            READ(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
          ENDDO

          CLOSE(NCINPM)

        ELSE 
C         READ FILE FOR MIDDLE NODES
          OPEN(UNIT=NCINPM,FILE=INPUTFILE1XM,
     +         STATUS='OLD',FORM='FORMATTED')

          DO IC = 1, EMASIZE
            READ(NCINPM,*) (EMMT(IC,JC),JC=1,EMASIZE)
          ENDDO

          CLOSE(NCINPM)

        ENDIF 

      ENDIF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     MERGE A1 AND A2 ARRAYS X-DIRECTION (USE THE 10TH ORDER FORMULATION
C     TO ADD ALL POINTS)
C     -----------------------
      SUBROUTINE EMINAMMRGA1A2X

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

            EMAT(INDEX,INDEX)        = EMA1(INDEX,INDEX)       
     +                                +EMAT(INDEX,INDEX)  

            EMAT(INDEX,INDEX+1)      = EMA1(INDEX,INDEX+1)
     +                                +EMAT(INDEX,INDEX+1) 
            EMAT(INDEX,INDEX-1)      = EMA1(INDEX,INDEX-1)
     +                                +EMAT(INDEX,INDEX-1) 
            EMAT(INDEX,INDEX+2)      = EMA1(INDEX,INDEX+2)
     +                                +EMAT(INDEX,INDEX+2) 
            EMAT(INDEX,INDEX-2)      = EMA1(INDEX,INDEX-2)
     +                                +EMAT(INDEX,INDEX-2) 
            EMAT(INDEX,INDEX+3)      = EMA1(INDEX,INDEX+3)
     +                                +EMAT(INDEX,INDEX+3) 
            EMAT(INDEX,INDEX-3)      = EMA1(INDEX,INDEX-3)
     +                                +EMAT(INDEX,INDEX-3) 
            EMAT(INDEX,INDEX+4)      = EMA1(INDEX,INDEX+4)
     +                                +EMAT(INDEX,INDEX+4) 
            EMAT(INDEX,INDEX-4)      = EMA1(INDEX,INDEX-4)
     +                                +EMAT(INDEX,INDEX-4) 
            EMAT(INDEX,INDEX+5)      = EMA1(INDEX,INDEX+5)
     +                                +EMAT(INDEX,INDEX+5) 
            EMAT(INDEX,INDEX-5)      = EMA1(INDEX,INDEX-5)
     +                                +EMAT(INDEX,INDEX-5)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     MERGE A1 AND A2 ARRAYS Y-DIRECTION (USE THE 10TH ORDER FORMULATION
C     TO ADD ALL POINTS)
C     -----------------------
      SUBROUTINE EMINAMMRGA1A2Y

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
      
            EMAT(INDEX,INDEX+1*EMSNY)   = EMA1(INDEX,INDEX+1*EMSNY)
     +                                   +EMAT(INDEX,INDEX+1*EMSNY) 
            EMAT(INDEX,INDEX-1*EMSNY)   = EMA1(INDEX,INDEX-1*EMSNY)
     +                                   +EMAT(INDEX,INDEX-1*EMSNY) 
            EMAT(INDEX,INDEX+2*EMSNY)   = EMA1(INDEX,INDEX+2*EMSNY)
     +                                   +EMAT(INDEX,INDEX+2*EMSNY) 
            EMAT(INDEX,INDEX-2*EMSNY)   = EMA1(INDEX,INDEX-2*EMSNY)
     +                                   +EMAT(INDEX,INDEX-2*EMSNY) 
            EMAT(INDEX,INDEX+3*EMSNY)   = EMA1(INDEX,INDEX+3*EMSNY)
     +                                   +EMAT(INDEX,INDEX+3*EMSNY) 
            EMAT(INDEX,INDEX-3*EMSNY)   = EMA1(INDEX,INDEX-3*EMSNY)
     +                                   +EMAT(INDEX,INDEX-3*EMSNY) 
            EMAT(INDEX,INDEX+4*EMSNY)   = EMA1(INDEX,INDEX+4*EMSNY)
     +                                   +EMAT(INDEX,INDEX+4*EMSNY) 
            EMAT(INDEX,INDEX-4*EMSNY)   = EMA1(INDEX,INDEX-4*EMSNY)
     +                                   +EMAT(INDEX,INDEX-4*EMSNY) 
            EMAT(INDEX,INDEX+5*EMSNY)   = EMA1(INDEX,INDEX+5*EMSNY)
     +                                   +EMAT(INDEX,INDEX+5*EMSNY) 
            EMAT(INDEX,INDEX-5*EMSNY)   = EMA1(INDEX,INDEX-5*EMSNY)
     +                                   +EMAT(INDEX,INDEX-5*EMSNY) 

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     MERGE A1 AND A2 ARRAYS Z-DIRECTION (USE THE 10TH ORDER FORMULATION
C     TO ADD ALL POINTS)
C     -----------------------
      SUBROUTINE EMINAMMRGA1A2Z

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
      
            EMAT(INDEX,INDEX+1*EMSNYXNZ) = EMA1(INDEX,INDEX+1*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX+1*EMSNYXNZ) 
            EMAT(INDEX,INDEX-1*EMSNYXNZ) = EMA1(INDEX,INDEX-1*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX-1*EMSNYXNZ) 
            EMAT(INDEX,INDEX+2*EMSNYXNZ) = EMA1(INDEX,INDEX+2*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX+2*EMSNYXNZ) 
            EMAT(INDEX,INDEX-2*EMSNYXNZ) = EMA1(INDEX,INDEX-2*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX-2*EMSNYXNZ) 
            EMAT(INDEX,INDEX+3*EMSNYXNZ) = EMA1(INDEX,INDEX+3*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX+3*EMSNYXNZ) 
            EMAT(INDEX,INDEX-3*EMSNYXNZ) = EMA1(INDEX,INDEX-3*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX-3*EMSNYXNZ) 
            EMAT(INDEX,INDEX+4*EMSNYXNZ) = EMA1(INDEX,INDEX+4*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX+4*EMSNYXNZ) 
            EMAT(INDEX,INDEX-4*EMSNYXNZ) = EMA1(INDEX,INDEX-4*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX-4*EMSNYXNZ) 
            EMAT(INDEX,INDEX+5*EMSNYXNZ) = EMA1(INDEX,INDEX+5*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX+5*EMSNYXNZ) 
            EMAT(INDEX,INDEX-5*EMSNYXNZ) = EMA1(INDEX,INDEX-5*EMSNYXNZ)
     +                                    +EMAT(INDEX,INDEX-5*EMSNYXNZ) 

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     APPLY BOUNDARY CONDITIONS FOR BOUNDARY POINTS
C     ----------------------------------------------
      SUBROUTINE EMINAMAPPLYBC

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========

      IF (NXPROC.EQ.1) THEN

        CALL EMINAMBC(EMSISTALO,EMSISTALI,
     +                EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        CALL EMINAMBC(EMSISTORI,EMSISTORO,
     +                EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,
     +                  EMSJSTALO,EMSJSTOLO,EMSKSTALO,EMSKSTORO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,
     +                  EMSJSTARO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,
     +                  EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTOLO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,
     +                  EMSJSTALO,EMSJSTORO,EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE IF (IXPROC.EQ.0) THEN

        CALL EMINAMBC(EMSISTALO,EMSISTALI,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        CALL EMINAMBC(EMSISTARO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTOLO,
     +                  EMSKSTALO,EMSKSTORO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTARO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTORO)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTOLO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE IF (IXPROC.EQ.NXPRM1) THEN

        CALL EMINAMBC(EMSISTALO,EMSISTOLO,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        CALL EMINAMBC(EMSISTORI,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTOLO,
     +                  EMSKSTALO,EMSKSTORO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTARO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTORO)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTOLO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE 

        CALL EMINAMBC(EMSISTALO,EMSISTOLO,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        CALL EMINAMBC(EMSISTARO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTOLO,
     +                  EMSKSTALO,EMSKSTORO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTARO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTORO)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTALO,EMSKSTOLO)
          CALL EMINAMBC(EMSISTALO,EMSISTORO,EMSJSTALO,EMSJSTORO,
     +                  EMSKSTARO,EMSKSTORO)
        ENDIF

      ENDIF 

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BOUNDARY POINTS
C     ------------------
      SUBROUTINE EMINAMBC(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      
      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR
        
            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
     
            EMA1(INDEX,INDEX) = ONE

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================
C
C     2ND ORDER DERIVATIVES
C
C     =========================================================================
C     =========================================================================

C     2ND ORDER ACCURACY FOR FIRST ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER02X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F02NC,F02E1

      F02NC = -2.0D0
      F02E1 = 1.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
            
            EMA1(INDEX,INDEX)   = F02NC*OVDLX2
            EMA1(INDEX,INDEX+1) = F02E1*OVDLX2
            EMA1(INDEX,INDEX-1) = F02E1*OVDLX2

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     4TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER04X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F04NC,F04E1,F04E2

      F04NC = -5.0D0/2.0D0
      F04E1 = 4.0D0/3.0D0
      F04E2 = -1.0D0/12.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX)   = F04NC*OVDLX2
            EMA1(INDEX,INDEX+1) = F04E1*OVDLX2
            EMA1(INDEX,INDEX-1) = F04E1*OVDLX2
            EMA1(INDEX,INDEX+2) = F04E2*OVDLX2
            EMA1(INDEX,INDEX-2) = F04E2*OVDLX2

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     6TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER06X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F06NC,F06E1,F06E2,F06E3

      F06NC = -49.0D0/18.0D0
      F06E1 = 3.0D0/2.0D0
      F06E2 =-3.0D0/20.0D0
      F06E3 = 1.0D0/90.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX)   = F06NC*OVDLX2
            EMA1(INDEX,INDEX+1) = F06E1*OVDLX2
            EMA1(INDEX,INDEX-1) = F06E1*OVDLX2
            EMA1(INDEX,INDEX+2) = F06E2*OVDLX2
            EMA1(INDEX,INDEX-2) = F06E2*OVDLX2
            EMA1(INDEX,INDEX+3) = F06E3*OVDLX2
            EMA1(INDEX,INDEX-3) = F06E3*OVDLX2

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     6TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER08X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F08NC,F08E1,F08E2,F08E3,F08E4

      F08NC = -205.0D0/72.0D0
      F08E1 = 8.0D0/5.0D0
      F08E2 = -1.0D0/5.0D0
      F08E3 = 8.0D0/315.0D0
      F08E4 = -1.0D0/560.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX)   = F08NC*OVDLX2
            EMA1(INDEX,INDEX+1) = F08E1*OVDLX2
            EMA1(INDEX,INDEX-1) = F08E1*OVDLX2
            EMA1(INDEX,INDEX+2) = F08E2*OVDLX2
            EMA1(INDEX,INDEX-2) = F08E2*OVDLX2
            EMA1(INDEX,INDEX+3) = F08E3*OVDLX2
            EMA1(INDEX,INDEX-3) = F08E3*OVDLX2
            EMA1(INDEX,INDEX+4) = F08E4*OVDLX2
            EMA1(INDEX,INDEX-4) = F08E4*OVDLX2

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER10X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10NC,F10E1,F10E2,F10E3,F10E4,F10E5

      F10NC = -5269.0D0/1800.0D0
      F10E1 = 5.0D0/3.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/126.0D0
      F10E4 = -5.0D0/1008.0D0
      F10E5 = 1.0D0/3150.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX)   = F10NC*OVDLX2
            EMA1(INDEX,INDEX+1) = F10E1*OVDLX2
            EMA1(INDEX,INDEX-1) = F10E1*OVDLX2
            EMA1(INDEX,INDEX+2) = F10E2*OVDLX2
            EMA1(INDEX,INDEX-2) = F10E2*OVDLX2
            EMA1(INDEX,INDEX+3) = F10E3*OVDLX2
            EMA1(INDEX,INDEX-3) = F10E3*OVDLX2
            EMA1(INDEX,INDEX+4) = F10E4*OVDLX2
            EMA1(INDEX,INDEX-4) = F10E4*OVDLX2
            EMA1(INDEX,INDEX+5) = F10E5*OVDLX2
            EMA1(INDEX,INDEX-5) = F10E5*OVDLX2

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN Y DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER10Y(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10NC,F10E1,F10E2,F10E3,F10E4,F10E5

      F10NC = -5269.0D0/1800.0D0
      F10E1 = 5.0D0/3.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/126.0D0
      F10E4 = -5.0D0/1008.0D0
      F10E5 = 1.0D0/3150.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX) = EMA1(INDEX,INDEX)+F10NC*OVDLY2
            EMA1(INDEX,INDEX+1*EMSNY) = F10E1*OVDLY2
            EMA1(INDEX,INDEX-1*EMSNY) = F10E1*OVDLY2
            EMA1(INDEX,INDEX+2*EMSNY) = F10E2*OVDLY2
            EMA1(INDEX,INDEX-2*EMSNY) = F10E2*OVDLY2
            EMA1(INDEX,INDEX+3*EMSNY) = F10E3*OVDLY2
            EMA1(INDEX,INDEX-3*EMSNY) = F10E3*OVDLY2
            EMA1(INDEX,INDEX+4*EMSNY) = F10E4*OVDLY2
            EMA1(INDEX,INDEX-4*EMSNY) = F10E4*OVDLY2
            EMA1(INDEX,INDEX+5*EMSNY) = F10E5*OVDLY2
            EMA1(INDEX,INDEX-5*EMSNY) = F10E5*OVDLY2

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN Z DIRECTION
C     ------------------
      SUBROUTINE EMINAM2DER10Z(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10NC,F10E1,F10E2,F10E3,F10E4,F10E5

      F10NC = -5269.0D0/1800.0D0
      F10E1 = 5.0D0/3.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/126.0D0
      F10E4 = -5.0D0/1008.0D0
      F10E5 = 1.0D0/3150.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMA1(INDEX,INDEX) = EMA1(INDEX,INDEX)+F10NC*OVDLZ2
            EMA1(INDEX,INDEX+1*EMSNYXNZ) = F10E1*OVDLZ2
            EMA1(INDEX,INDEX-1*EMSNYXNZ) = F10E1*OVDLZ2
            EMA1(INDEX,INDEX+2*EMSNYXNZ) = F10E2*OVDLZ2
            EMA1(INDEX,INDEX-2*EMSNYXNZ) = F10E2*OVDLZ2
            EMA1(INDEX,INDEX+3*EMSNYXNZ) = F10E3*OVDLZ2
            EMA1(INDEX,INDEX-3*EMSNYXNZ) = F10E3*OVDLZ2
            EMA1(INDEX,INDEX+4*EMSNYXNZ) = F10E4*OVDLZ2
            EMA1(INDEX,INDEX-4*EMSNYXNZ) = F10E4*OVDLZ2
            EMA1(INDEX,INDEX+5*EMSNYXNZ) = F10E5*OVDLZ2
            EMA1(INDEX,INDEX-5*EMSNYXNZ) = F10E5*OVDLZ2

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE

C     =========================================================================
C     =========================================================================
C
C     1ST ORDER DERIVATIVES
C
C     =========================================================================
C     =========================================================================

C     2ND ORDER ACCURACY FOR FIRST ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER02X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F02E1,FORNOW

      F02E1 = 0.5D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
            
            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE1(IC,JC,KC)*OVDELX

            EMAT(INDEX,INDEX+1) = +F02E1*FORNOW
            EMAT(INDEX,INDEX-1) = -F02E1*FORNOW

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     4TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER04X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F04E1,F04E2,FORNOW

      F04E1 = 2.0D0/3.0D0
      F04E2 = -1.0D0/12.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE1(IC,JC,KC)*OVDELX

            EMAT(INDEX,INDEX+1) = +F04E1*FORNOW
            EMAT(INDEX,INDEX-1) = -F04E1*FORNOW
            EMAT(INDEX,INDEX+2) = +F04E2*FORNOW
            EMAT(INDEX,INDEX-2) = -F04E2*FORNOW

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     6TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER06X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F06E1,F06E2,F06E3,FORNOW

      F06E1 = 3.0D0/4.0D0
      F06E2 =-3.0D0/20.0D0
      F06E3 = 1.0D0/60.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE1(IC,JC,KC)*OVDELX

            EMAT(INDEX,INDEX+1) = +F06E1*FORNOW
            EMAT(INDEX,INDEX-1) = -F06E1*FORNOW
            EMAT(INDEX,INDEX+2) = +F06E2*FORNOW
            EMAT(INDEX,INDEX-2) = -F06E2*FORNOW
            EMAT(INDEX,INDEX+3) = +F06E3*FORNOW
            EMAT(INDEX,INDEX-3) = -F06E3*FORNOW

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     8TH ORDER ACCURACY FOR SECOND ROW INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER08X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F08E1,F08E2,F08E3,F08E4,FORNOW

      F08E1 = 4.0D0/5.0D0
      F08E2 = -1.0D0/5.0D0
      F08E3 = 4.0D0/105.0D0
      F08E4 = -1.0D0/280.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE1(IC,JC,KC)*OVDELX

            EMAT(INDEX,INDEX+1) = +F08E1*FORNOW
            EMAT(INDEX,INDEX-1) = -F08E1*FORNOW
            EMAT(INDEX,INDEX+2) = +F08E2*FORNOW
            EMAT(INDEX,INDEX-2) = -F08E2*FORNOW
            EMAT(INDEX,INDEX+3) = +F08E3*FORNOW
            EMAT(INDEX,INDEX-3) = -F08E3*FORNOW
            EMAT(INDEX,INDEX+4) = +F08E4*FORNOW
            EMAT(INDEX,INDEX-4) = -F08E4*FORNOW

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN X DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER10X(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10E1,F10E2,F10E3,F10E4,F10E5,FORNOW

      F10E1 = 5.0D0/6.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/84.0D0
      F10E4 = -5.0D0/504.0D0
      F10E5 = 1.0D0/1260.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE1(IC,JC,KC)*OVDELX

            EMAT(INDEX,INDEX+1) = +F10E1*FORNOW
            EMAT(INDEX,INDEX-1) = -F10E1*FORNOW
            EMAT(INDEX,INDEX+2) = +F10E2*FORNOW
            EMAT(INDEX,INDEX-2) = -F10E2*FORNOW
            EMAT(INDEX,INDEX+3) = +F10E3*FORNOW
            EMAT(INDEX,INDEX-3) = -F10E3*FORNOW
            EMAT(INDEX,INDEX+4) = +F10E4*FORNOW
            EMAT(INDEX,INDEX-4) = -F10E4*FORNOW
            EMAT(INDEX,INDEX+5) = +F10E5*FORNOW
            EMAT(INDEX,INDEX-5) = -F10E5*FORNOW

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN Y DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER10Y(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10E1,F10E2,F10E3,F10E4,F10E5,FORNOW

      F10E1 = 5.0D0/6.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/84.0D0
      F10E4 = -5.0D0/504.0D0
      F10E5 = 1.0D0/1260.0D0
      
      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE2(IC,JC,KC)*OVDELY

            EMAT(INDEX,INDEX+1*EMSNY) = +F10E1*FORNOW
            EMAT(INDEX,INDEX-1*EMSNY) = -F10E1*FORNOW
            EMAT(INDEX,INDEX+2*EMSNY) = +F10E2*FORNOW
            EMAT(INDEX,INDEX-2*EMSNY) = -F10E2*FORNOW
            EMAT(INDEX,INDEX+3*EMSNY) = +F10E3*FORNOW
            EMAT(INDEX,INDEX-3*EMSNY) = -F10E3*FORNOW
            EMAT(INDEX,INDEX+4*EMSNY) = +F10E4*FORNOW
            EMAT(INDEX,INDEX-4*EMSNY) = -F10E4*FORNOW
            EMAT(INDEX,INDEX+5*EMSNY) = +F10E5*FORNOW
            EMAT(INDEX,INDEX-5*EMSNY) = -F10E5*FORNOW

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE


C     =========================================================================
C     =========================================================================

C     10TH ORDER ACCURACY FOR INTERNAL POINTS IN Z DIRECTION
C     ------------------
      SUBROUTINE EMINAM1DER10Z(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
      DOUBLE PRECISION F10E1,F10E2,F10E3,F10E4,F10E5,FORNOW

      F10E1 = 5.0D0/6.0D0
      F10E2 = -5.0D0/21.0D0
      F10E3 = 5.0D0/84.0D0
      F10E4 = -5.0D0/504.0D0
      F10E5 = 1.0D0/1260.0D0

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            FORNOW = EMSTORE4(IC,JC,KC)*EMSTORE3(IC,JC,KC)*OVDELZ

            EMAT(INDEX,INDEX+1*EMSNYXNZ) = +F10E1*FORNOW
            EMAT(INDEX,INDEX-1*EMSNYXNZ) = -F10E1*FORNOW
            EMAT(INDEX,INDEX+2*EMSNYXNZ) = +F10E2*FORNOW
            EMAT(INDEX,INDEX-2*EMSNYXNZ) = -F10E2*FORNOW
            EMAT(INDEX,INDEX+3*EMSNYXNZ) = +F10E3*FORNOW
            EMAT(INDEX,INDEX-3*EMSNYXNZ) = -F10E3*FORNOW
            EMAT(INDEX,INDEX+4*EMSNYXNZ) = +F10E4*FORNOW
            EMAT(INDEX,INDEX-4*EMSNYXNZ) = -F10E4*FORNOW
            EMAT(INDEX,INDEX+5*EMSNYXNZ) = +F10E5*FORNOW
            EMAT(INDEX,INDEX-5*EMSNYXNZ) = -F10E5*FORNOW

          ENDDO
        ENDDO
      ENDDO


      END SUBROUTINE
