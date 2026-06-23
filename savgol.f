      SUBROUTINE SAVGOL

C     *************************************************************************
C
C     SAVGOL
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
C     IMPLEMENTS THE SAVITZKY-GOLAY FILTER
C     BASED ON THE BOOK:
C     Press, William H. "Numerical recipes in Fortran 77: 
C     the art of scientific computing: 
C     volume 1 of fortran numerical recipes." (1992).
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
      INTEGER IC,JC,KC
      INTEGER SGNL,SGNR,SGLD,SGM
      DOUBLE PRECISION FORNOW
      PARAMETER(SGNL=50)   !NUMBER OF LEFT POINTS TO BE USED
      PARAMETER(SGNR=50)   !NUMBER OF RIGHT POINTS TO BE USED
      PARAMETER(SGLD=0)    !ORDER OF THE DERIVATIVE
      PARAMETER(SGM=2)     !ORDER OF THE SMOOTHING POLYNOMIAL


      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            FORNOW = YRHS(IC,JC,KC,25)
            IF (FORNOW .GT. ZERO) STORE7(IC,JC,KC) = FORNOW
            IF (FORNOW .LT. ZERO) STORE7(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

      CALL SAVGOLPROCESS(STORE7,SGNL,SGNR,SGLD,SGM)

      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            YRHS(IC,JC,KC,25) = STORE7(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

      END 

C     =========================================================================
C     =========================================================================

      SUBROUTINE SAVGOLPROCESS(FARRAY,SGNL,SGNR,SGLD,SGM)
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     LOCAL DATA
C     ==========
      INTEGER SGNL,SGNR,SGLD,SGM
      DOUBLE PRECISION 
     +                FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR),
     +                FARRAY0(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)      
      INTEGER IC,JC,KC,SGJ
      INTEGER SGXL(SGNL+SGNR+1)
      DOUBLE PRECISION SGCOEF(SGNL+SGNR+1)


      CALL SAVGOLCOEFF(SGCOEF,SGNL,SGNR,SGLD,SGM)

      SGXL(1) = 0

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            FARRAY0(IC,JC,KC) = FARRAY(IC,JC,KC)

          ENDDO

          SGXL(1) = 0
          DO IC=1,SGNL
              SGXL(IC+1) = -IC
          END DO
    
          DO IC=1,SGNR
              SGXL(1+SGNL+IC) = SGNR-IC+1
          END DO
    
          DO IC=1,NXSIZE-SGNR
    
            FARRAY(IC,JC,KC) = ZERO
    
            DO SGJ=1,SGNL+SGNR+1
    
              IF (IC+SGXL(SGJ).GT.0) THEN
    
                FARRAY(IC,JC,KC) = FARRAY(IC,JC,KC) 
     +                          +SGCOEF(SGJ)*FARRAY0(IC+SGXL(SGJ),JC,KC)
    
              END IF
    
            END DO
    
          END DO
    
          IF (SGLD.EQ.0) THEN
    
            DO IC=1,SGNL
              FARRAY(IC,JC,KC) = FARRAY0(IC,JC,KC)
            ENDDO

            DO IC = NXSIZE-SGNR+1,NXSIZE
              FARRAY(IC,JC,KC) = FARRAY0(IC,JC,KC)
            ENDDO

          ELSE 
    
            DO IC=1,SGNL    
              FARRAY(IC,JC,KC) = FARRAY(SGNL+1,JC,KC)
            ENDDO

            DO IC= NXSIZE-SGNR+1,NXSIZE
              FARRAY(IC,JC,KC) = FARRAY(NXSIZE-SGNR,JC,KC)
            ENDDO

          END IF

        ENDDO
      ENDDO
      END 

C     =========================================================================
C     =========================================================================

      SUBROUTINE SAVGOLCOEFF(SGCOEF,SGNL,SGNR,SGLD,SGM)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     LOCAL DATA
C     ==========
      INTEGER SGNL,SGNR,SGLD,SGM,SGJ,SGNP
      INTEGER SGIMJ,SGIPJ,SGK,SGKK,SGMM,SGMMAX
      PARAMETER (SGMMAX=6)
      INTEGER SGINDX(SGMMAX+1)
      DOUBLE PRECISION SGD,SGFAC,SGSUM
      DOUBLE PRECISION SGCOEF(SGNL+SGNR+1)
      DOUBLE PRECISION SGA(SGMMAX+1,SGMMAX+1),SGB(SGMMAX+1)

      SGNP = SGNL+SGNR+1

      IF(SGNP.LT.SGNL+SGNR+1.OR.SGNL.LT.0.OR.SGNR.LT.0.OR.SGLD.GT.SGM
     +.OR.SGM.GT.SGMMAX.OR.SGNL+SGNR.LT.SGM) THEN 
        OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCERRM,*) "SAVGOL: BAD ARGUMENTS"
        CLOSE(NCERRM)
        CALL FINISH
        CALL FINISH
        CALL FINISH
      ENDIF 

      DO SGIPJ=0,2*SGM
      SGSUM=ZERO
        IF(SGIPJ.EQ.0) SGSUM=ONE
        DO SGK=1,SGNR
          SGSUM=SGSUM+FLOAT(SGK)**SGIPJ
        ENDDO 
        DO SGK=1,SGNL
          SGSUM=SGSUM+FLOAT(-SGK)**SGIPJ
        ENDDO
        SGMM=MIN(SGIPJ,2*SGM-SGIPJ)
        DO SGIMJ=-SGMM,SGMM,2
          SGA(1+(SGIPJ+SGIMJ)/2,1+(SGIPJ-SGIMJ)/2)=SGSUM
        ENDDO 
      ENDDO 
      
      CALL LUDCMP(SGA,SGM+1,SGMMAX+1,SGINDX,SGD)

      DO SGJ=1,SGM+1
        SGB(SGJ)=ZERO
      ENDDO 
      SGB(SGLD+1)=ONE

      CALL LUBKSB(SGA,SGM+1,SGMMAX+1,SGINDX,SGB) 

      DO SGKK=1,SGNP
        SGCOEF(SGKK)=ZERO
      ENDDO 

      DO SGK=-SGNL,SGNR
        SGSUM=SGB(1)
        SGFAC=ONE
        DO SGMM=1,SGM
          SGFAC=SGFAC*SGK
          SGSUM=SGSUM+SGB(SGMM+1)*SGFAC
        ENDDO 
        SGKK=MOD(SGNP-SGK,SGNP)+1
        SGCOEF(SGKK)=SGSUM
      ENDDO 
      
      END

C     =========================================================================
C     =========================================================================

      SUBROUTINE LUDCMP(SGA,SGN,SGNP,SGINDX,SGD)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER SGN,SGNP,SGINDX(SGN),SGNMAX
      DOUBLE PRECISION SGD,SGA(SGNP,SGNP),SGTINY
      PARAMETER (SGNMAX=500,SGTINY=1.0E-20) 
      INTEGER SGI,SGIMAX,SGJ,SGK
      DOUBLE PRECISION SGAAMAX,SGDUM,SGSUM,SGVV(SGNMAX)

      SGD=ONE

      DO SGI=1,SGN
        SGAAMAX=0.
        DO SGJ=1,SGN
          IF (ABS(SGA(SGI,SGJ)).GT.SGAAMAX) SGAAMAX=ABS(SGA(SGI,SGJ))
        ENDDO 
        IF (SGAAMAX.EQ.0.) THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "SAVGOL: ’SINGULAR MATRIX IN LUDCMP"
          CLOSE(NCERRM)
          CALL FINISH
          CALL FINISH
          CALL FINISH 
        ENDIF

        SGVV(SGI)=ONE/SGAAMAX
      ENDDO 

      DO SGJ=1,SGN
        DO SGI=1,SGJ-1
          SGSUM=SGA(SGI,SGJ)
          DO SGK=1,SGI-1
            SGSUM=SGSUM-SGA(SGI,SGK)*SGA(SGK,SGJ)
          ENDDO 
          SGA(SGI,SGJ)=SGSUM
        ENDDO 
        SGAAMAX=ZERO

        DO SGI=SGJ,SGN
          SGSUM=SGA(SGI,SGJ)
          DO SGK=1,SGJ-1
            SGSUM=SGSUM-SGA(SGI,SGK)*SGA(SGK,SGJ)
          ENDDO 
          SGA(SGI,SGJ)=SGSUM
          SGDUM=SGVV(SGI)*ABS(SGSUM)

          IF (SGDUM.GE.SGAAMAX) THEN
            SGIMAX=SGI
            SGAAMAX=SGDUM
          ENDIF
        ENDDO 

        IF (SGJ.NE.SGIMAX)THEN

          DO SGK=1,SGN
            SGDUM=SGA(SGIMAX,SGK)
            SGA(SGIMAX,SGK)=SGA(SGJ,SGK)
            SGA(SGJ,SGK)=SGDUM
          ENDDO 
          SGD=-SGD

          SGVV(SGIMAX)=SGVV(SGJ)

        ENDIF
        SGINDX(SGJ)=SGIMAX
        IF(SGA(SGJ,SGJ).EQ.0.)SGA(SGJ,SGJ)=SGTINY

        IF(SGJ.NE.SGN)THEN
          SGDUM=ONE/SGA(SGJ,SGJ)

          DO SGI=SGJ+1,SGN
            SGA(SGI,SGJ)=SGA(SGI,SGJ)*SGDUM
          ENDDO 
        ENDIF
      ENDDO 
      END

C     =========================================================================
C     =========================================================================

      SUBROUTINE LUBKSB(SGA,SGN,SGNP,SGINDX,SGB)
      INTEGER SGN,SGNP,SGINDX(SGN)
      DOUBLE PRECISION SGA(SGNP,SGNP),SGB(SGN)
      INTEGER SGI,SGII,SGJ,SGLL
      DOUBLE PRECISION SGSUM

      SGII=0

      DO SGI=1,SGN
        SGLL=SGINDX(SGI)
        SGSUM=SGB(SGLL)
        SGB(SGLL)=SGB(SGI)
        IF (SGII.NE.0)THEN
          DO SGJ=SGII,SGI-1
            SGSUM=SGSUM-SGA(SGI,SGJ)*SGB(SGJ)
          ENDDO 

        ELSE IF (SGSUM.NE.0.0D0) THEN
          SGII=SGI
        ENDIF

        SGB(SGI)=SGSUM
      ENDDO 

      DO SGI=SGN,1,-1
        SGSUM=SGB(SGI)
        DO SGJ=SGI+1,SGN
          SGSUM=SGSUM-SGA(SGI,SGJ)*SGB(SGJ)
        ENDDO 
        SGB(SGI)=SGSUM/SGA(SGI,SGI)

      ENDDO 
      END