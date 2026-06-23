      SUBROUTINE DGNSTC(FARRAY,FLAG)

C     *************************************************************************
C
C     DGNSTC
C     ======
C
C     AUTHOR
C     ------
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------

C     DESCRIPTION
C     -----------
C     PRINT THE GIVEN FUNCTION TO A FILE
C     USEFUL FOR DEBUGGING
C
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     DIMENSION FLAG (1 FOR 1D AND 2 FOR 2D)
      INTEGER DIMFlAG
      PARAMETER(DIMFLAG = 1) 

C     LOCAL PARAMETERS
C     ================
      CHARACTER*4 PNXRES
      PARAMETER(PNXRES = '.res')
      CHARACTER*4 PNXRYF
      PARAMETER(PNXRYF = 'dgns')
      INTEGER NCDIAG
      PARAMETER(NCDIAG = 11)


C     LOCAL DATA
C     ==========
      DOUBLE PRECISION FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
C      DOUBLE PRECISION FARRAY(NXSIZE,NYSIZE,NZSIZE)
C      DOUBLE PRECISION 
C     + FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR,NSPCMX)
C      DOUBLE PRECISION FARRAY(NXSIZE,NYSIZE,NZSIZE,NSPCMX)
      INTEGER FLAG 
      INTEGER ISPEC
      INTEGER IC,JC,KC
      INTEGER IGOFST,IXOFST,IYOFST,IX,JY
      DOUBLE PRECISION DELTAG,DELTAGX,DELTAGY
      CHARACTER*6 PNPROC
      CHARACTER*2 PNFLAG
      CHARACTER*16 FNDIAG


C     BEGIN
C     =====

C     =========================================================================

      WRITE(PNPROC,'(I6.6)')IPROC
      WRITE(PNFLAG,'(I2.2)')FLAG

      IF (DIMFlAG .EQ. 1) THEN

        JC = MAX(NYSIZE/2,1) !<-----------------------
        KC = MAX(NZSIZE/2,1) !<-----------------------
        ISPEC = 25 !<-----------------------

        DELTAG = XGDLEN/(REAL(NXGLBL))

        IGOFST = 0
        DO IC = 0, IXPROC-1
            IGOFST = IGOFST + NPMAPX(IC)
        ENDDO


        FNDIAG = PNXRYF//PNFLAG//PNPROC//PNXRES

        OPEN(UNIT=NCDIAG,FILE=FNDIAG,
     +       STATUS="UNKNOWN",POSITION="APPEND",FORM='FORMATTED')
!        DO IC = ISTAB,ISTOB
        DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,*)REAL(IX-1)*DELTAG,FARRAY(IC,JC,KC)
!     +      (FARRAY(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)


      ELSE IF (DIMFlAG .EQ. 2) THEN

        KC = MAX(NZSIZE/2,1) !<-----------------------
        ISPEC = 21 !<-----------------------

        DELTAGX = XGDLEN/(REAL(NXGLBL))
        DELTAGY = YGDLEN/(REAL(NYGLBL))

        IXOFST = 0
        DO IC = 0, IXPROC-1
          IXOFST = IXOFST + NPMAPX(IC)
        ENDDO

        IYOFST = 0
        DO JC = 0, IYPROC-1
          IYOFST = IYOFST + NPMAPY(JC)
        ENDDO


        FNDIAG = PNXRYF//PNFLAG//PNPROC//PNXRES

        OPEN(UNIT=NCDIAG,FILE=FNDIAG,
     +       STATUS="UNKNOWN",POSITION="APPEND",FORM='FORMATTED')

        DO JC = JSTAB,JSTOB
C        DO JC = JSTAL,JSTOL
          JY = IYOFST + JC
          DO IC = ISTAB,ISTOB
C          DO IC = ISTAL,ISTOL
            IX = IXOFST + IC
!            WRITE(NCDIAG,*) REAL(JY-1)*DELTAGY,REAL(IX-1)*DELTAGX,
 !    +                      FARRAY(IC,JC,KC)
          ENDDO
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)


      ENDIF 

      END
