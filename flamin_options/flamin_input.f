      SUBROUTINE FLAMIN 
 
C     *************************************************************************
C
C     FLAMIN
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     28-DEC-2003:  CREATED
C     08-JAN-2005:  RSC INITIAL 1D LAMINAR FLAME PROFILE
C 
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     SETS INITIAL THERMOCHEMICAL FIELD
C     1D LAMINAR FLAME PROFILE 
C     SPECIAL FOR DIRENZO MECHANISM
C
C     NOTES:
C     1) FIRST LINE: NUMBER OF POINTS 
C     2) SECOND LINE: HEADER (NOT READ BY SENGA)
C     3) REST OF LINES: DATA SEPARATED BY SPACE
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
C     -------------------------------------------------------------------------


C     PARAMETERS
C     ==========
      CHARACTER*32 INPUTFILE
      PARAMETER(INPUTFILE = 'input_log.dat')
      INTEGER NCINPT
      PARAMETER(NCINPT = 1996)

C     LOCAL DATA
C     ==========
      INTEGER NPOINTS
      INTEGER IC,JC,KC,POINTS
      DOUBLE PRECISION IN1,IN2,IN3,IN4,IN5,IN6,IN7,IN8,IN9,IN10,
     +        IN11,IN12,IN13,IN14,IN15,IN16,IN17,IN18,IN19,IN20,
     +        IN21,IN22,IN23,IN24,IN25,IN26,IN27,IN28,IN29,IN30,
     +        IN31,IN32,UINLET

      OPEN(UNIT=NCINPT,FILE=INPUTFILE,STATUS='OLD',FORM='FORMATTED')

C     BEGIN
C     =====

C     READ NUMBER OF POINTS
      READ(NCINPT,*) NPOINTS
      
C     SKIP HEADER FILE
      READ(NCINPT,*) 

C     READ DATA
      IC = 1
      DO POINTS = 1,NPOINTS
        READ(NCINPT,*) IN1,IN2,IN3,IN4,IN5,IN6,IN7,IN8,IN9,IN10,
     +        IN11,IN12,IN13,IN14,IN15,IN16,IN17,IN18,IN19,IN20,
     +        IN21,IN22,IN23,IN24,IN25,IN26,IN27,IN28,IN29,IN30,
     +        IN31,IN32 

        IF(POINTS .EQ. 1) UINLET = IN6

        IF (IN1 .LT. 2.0D-30) IN1 = 0.0D0
        IF (IN2 .LT. 2.0D-30) IN2 = 0.0D0
        IF (IN3 .LT. 2.0D-30) IN3 = 0.0D0
        IF (IN4 .LT. 2.0D-30) IN4 = 0.0D0
        IF (IN5 .LT. 2.0D-30) IN5 = 0.0D0
        IF (IN6 .LT. 2.0D-30) IN6 = 0.0D0
        IF (IN7 .LT. 2.0D-30) IN7 = 0.0D0
        IF (IN8 .LT. 2.0D-30) IN8 = 0.0D0
        IF (IN9 .LT. 2.0D-30) IN9 = 0.0D0
        IF (IN10 .LT. 2.0D-30) IN10 = 0.0D0
        IF (IN11 .LT. 2.0D-30) IN11 = 0.0D0
        IF (IN12 .LT. 2.0D-30) IN12 = 0.0D0
        IF (IN13 .LT. 2.0D-30) IN13 = 0.0D0
        IF (IN14 .LT. 2.0D-30) IN14 = 0.0D0
        IF (IN15 .LT. 2.0D-30) IN15 = 0.0D0
        IF (IN16 .LT. 2.0D-30) IN16 = 0.0D0
        IF (IN17 .LT. 2.0D-30) IN17 = 0.0D0
        IF (IN18 .LT. 2.0D-30) IN18 = 0.0D0
        IF (IN19 .LT. 2.0D-30) IN19 = 0.0D0
        IF (IN20 .LT. 2.0D-30) IN20 = 0.0D0
        IF (IN21 .LT. 2.0D-30) IN21 = 0.0D0
        IF (IN22 .LT. 2.0D-30) IN22 = 0.0D0
        IF (IN23 .LT. 2.0D-30) IN23 = 0.0D0
        IF (IN24 .LT. 2.0D-30) IN24 = 0.0D0
        IF (IN25 .LT. 2.0D-30) IN25 = 0.0D0
        IF (IN26 .LT. 2.0D-30) IN26 = 0.0D0
        IF (IN27 .LT. 2.0D-30) IN27 = 0.0D0
        IF (IN28 .LT. 2.0D-30) IN28 = 0.0D0
        IF (IN29 .LT. 2.0D-30) IN29 = 0.0D0
        IF (IN30 .LT. 2.0D-30) IN30 = 0.0D0
        IF (IN31 .LT. 2.0D-30) IN31 = 0.0D0
        IF (IN32 .LT. 2.0D-30) IN32 = 0.0D0

        IF (IN1.GE.IXPROC*XGDLEN/NXPROC.AND.IC.LE.NXSIZE) THEN
        
          DO KC = KSTAL,KSTOL
            DO JC = JSTAL,JSTOL

              DRUN(IC,JC,KC)     = IN2
              ERUN(IC,JC,KC)     = IN3
              PRUN(IC,JC,KC)     = IN4
              TRUN(IC,JC,KC)     = IN5
              URUN(IC,JC,KC)     = URUN(IC,JC,KC) + (IN6 - UINLET)
              YRUN(IC,JC,KC,1)   = IN7
              YRUN(IC,JC,KC,2)   = IN8
              YRUN(IC,JC,KC,3)   = IN9
              YRUN(IC,JC,KC,4)   = IN10
              YRUN(IC,JC,KC,5)   = IN11
              YRUN(IC,JC,KC,6)   = IN12
              YRUN(IC,JC,KC,7)   = IN13
              YRUN(IC,JC,KC,8)   = IN14
              YRUN(IC,JC,KC,9)   = IN15
              YRUN(IC,JC,KC,10)  = IN16
              YRUN(IC,JC,KC,11)  = IN17
              YRUN(IC,JC,KC,12)  = IN18
              YRUN(IC,JC,KC,13)  = IN19
              YRUN(IC,JC,KC,14)  = IN20
              YRUN(IC,JC,KC,15)  = IN21
              YRUN(IC,JC,KC,16)  = IN22
              YRUN(IC,JC,KC,17)  = IN23
              YRUN(IC,JC,KC,18)  = IN24
              YRUN(IC,JC,KC,19)  = IN25
              YRUN(IC,JC,KC,20)  = IN26
              YRUN(IC,JC,KC,21)  = IN27
              YRUN(IC,JC,KC,22)  = IN28
              YRUN(IC,JC,KC,23)  = IN29
              YRUN(IC,JC,KC,24)  = IN30
              YRUN(IC,JC,KC,25)  = IN31
              YRUN(IC,JC,KC,26)  = IN32

            ENDDO
          ENDDO

          IC = IC+1
        ENDIF
      ENDDO
      
C     =========================================================================

      CLOSE(NCINPT)

      END
