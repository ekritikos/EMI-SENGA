      SUBROUTINE EMSPFR
 
C     *************************************************************************
C
C     EMSPFR
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     11-MAY-2003:  CREATED
C     04-JAN-2007:  RSC REVISE PARALLEL RECEIVES
C     26-OCT-2008:  RSC/TDD BUG FIX EMSJSTAB
C
C     DESCRIPTION
C     -----------
C     CARRIES OUT TRANSFER OF PARALLEL DATA 
C     FOR ELECTROSTATICS & MAGNETOSTATICS SOLVER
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
      INTEGER NCOUNT


C     BEGIN
C     =====
     
C     =========================================================================

C     X-WISE PARALLEL TRANSFER
C     ------------------------
      IF(PRODDX)THEN
        
C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN
        
        
C         RECEIVE FROM THE LEFT
        
          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTALO,EMSISTOLO,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN
        
C         SEND TO THE RIGHT

          NCOUNT = NHALOX*NYNODE*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTARI,EMSISTORI,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTARO,EMSISTORO,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN
        
C         SEND TO THE LEFT

          NCOUNT = NHALOX*NYNODE*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTALI,EMSISTOLI,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE
        
C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOX*NYNODE*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTARI,EMSISTORI,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTALO,EMSISTOLO,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOX*NYNODE*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTALI,EMSISTOLI,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTARO,EMSISTORO,
     +                                          JSTAL,JSTOL,KSTAL,KSTOL)

        ENDIF

      ENDIF

C     =========================================================================

C     Y-WISE PARALLEL TRANSFER
C     ------------------------
C     NOTE EXTENDED X-LIMITS FOR Y TRANSFERS

      IF(PRODDY)THEN
      
C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOY*NXNBIG*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTARI,EMSJSTORI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         SEND TO THE LEFT

          NCOUNT = NHALOY*NXNBIG*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTALI,EMSJSTOLI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE
      
C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOY*NXNBIG*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTARI,EMSJSTORI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOY*NXNBIG*NZNODE

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTALI,EMSJSTOLI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                                  EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)

        ENDIF

      ENDIF

C     =========================================================================

C     Z-WISE PARALLEL TRANSFER
C     ------------------------
C     NOTE EXTENDED X- AND Y-LIMITS FOR Y AND Z TRANSFERS

      IF(PRODDZ)THEN
      
C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTALO,EMSKSTOLO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTARI,EMSKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTARO,EMSKSTORO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         SEND TO THE LEFT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTALI,EMSKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE
      
C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,EMSJSTAB,
     +                                     EMSJSTOB,EMSKSTARI,EMSKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,EMSJSTAB,
     +                                     EMSJSTOB,EMSKSTALO,EMSKSTOLO)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

          CALL EXHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTALI,EMSKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL INHALOEMSTAT(EMXSC,PARRAY,EMSISTAB,EMSISTOB,
     +                            EMSJSTAB,EMSJSTOB,EMSKSTARO,EMSKSTORO)

        ENDIF

      ENDIF

C     =========================================================================

C     SPECIAL CASE OF PERIODIC TRANSFER ON SINGLE PROCESSOR
C     -----------------------------------------------------


C     =========================================================================
      

      RETURN
      END

C     =========================================================================
C     =========================================================================

C     INHALOEMSTAT
C     ---------------------------------------
      SUBROUTINE INHALOEMSTAT(BIGARR,BUFFER,INDEXL,INDEXR,
     +                                      JNDEXL,JNDEXR,
     +                                      KNDEXL,KNDEXR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
C     ARGUMENTS
C     =========
      DOUBLE PRECISION BIGARR(EMASIZE)
      DOUBLE PRECISION BUFFER(NPARAY)
      INTEGER INDEXL,INDEXR,JNDEXL,JNDEXR,KNDEXL,KNDEXR


C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX
      INTEGER ICOUNT


C     BEGIN
C     =====

C     =========================================================================
      
      ICOUNT = 0
      DO KC = KNDEXL,KNDEXR
        DO JC = JNDEXL,JNDEXR
          DO IC = INDEXL,INDEXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            ICOUNT = ICOUNT + 1
            BIGARR(INDEX) = BUFFER(ICOUNT)

          ENDDO
        ENDDO
      ENDDO

C     =========================================================================


      RETURN
      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     EXHALOEMSTAT
C     ---------------------------------------
      SUBROUTINE EXHALOEMSTAT(BIGARR,BUFFER,INDEXL,INDEXR,
     +                                      JNDEXL,JNDEXR,
     +                                      KNDEXL,KNDEXR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
C     ARGUMENTS
C     =========
      DOUBLE PRECISION BIGARR(EMASIZE)
      DOUBLE PRECISION BUFFER(NPARAY)
      INTEGER INDEXL,INDEXR,JNDEXL,JNDEXR,KNDEXL,KNDEXR

C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX
      INTEGER ICOUNT


C     BEGIN
C     =====

C     =========================================================================
      
      ICOUNT = 0
      DO KC = KNDEXL,KNDEXR
        DO JC = JNDEXL,JNDEXR
          DO IC = INDEXL,INDEXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            ICOUNT = ICOUNT + 1
            BUFFER(ICOUNT) = BIGARR(INDEX)

          ENDDO
        ENDDO
      ENDDO

C     =========================================================================


      RETURN
      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     CYHALOEMSTAT
C     ---------------------------------------
      SUBROUTINE CYHALOEMSTAT(BIGARR,INDEXL,INDEXR,KNDEXL,KNDEXR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     ARGUMENTS
C     =========
      DOUBLE PRECISION BIGARR(EMASIZE)
      INTEGER INDEXL,INDEXR,KNDEXL,KNDEXR

C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX1,INDEX2
      INTEGER JS

C     BEGIN
C     =====

C     =========================================================================

C     RIGHT OUTER HALO SET EQUAL TO LEFT INNER HALO
      DO KC = KNDEXL,KNDEXR

        JS = EMJSTALI - 1
        DO JC = EMJSTARO,EMJSTORO

          JS = JS + 1

          DO IC = INDEXL,INDEXR

            INDEX1 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            INDEX2 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JS-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            BIGARR(INDEX1) = BIGARR(INDEX2)

          ENDDO

        ENDDO

      ENDDO

C     =========================================================================

C     LEFT OUTER HALO SET EQUAL TO RIGHT INNER HALO
      DO KC = KNDEXL,KNDEXR

        JS = EMJSTARI - 1
        DO JC = EMJSTALO,EMJSTOLO

          JS = JS + 1

          DO IC = INDEXL,INDEXR

            INDEX1 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            INDEX2 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JS-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            BIGARR(INDEX1) = BIGARR(INDEX2)

          ENDDO

        ENDDO

      ENDDO

C     =========================================================================


      RETURN
      END
C     =========================================================================
C     =========================================================================

C     CZHALOEMSTAT
C     ---------------------------------------

      SUBROUTINE CZHALOEMSTAT(BIGARR,INDEXL,INDEXR,JNDEXL,JNDEXR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     ARGUMENTS
C     =========
      DOUBLE PRECISION BIGARR(EMASIZE)
      INTEGER INDEXL,INDEXR,JNDEXL,JNDEXR
      

C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX1,INDEX2
      INTEGER KS


C     BEGIN
C     =====

C     =========================================================================

C     RIGHT OUTER HALO SET EQUAL TO LEFT INNER HALO
      KS = EMKSTALI - 1
      DO KC = EMKSTARO,EMKSTORO

        KS = KS + 1

        DO JC = JNDEXL,JNDEXR
          DO IC = INDEXL,INDEXR

            INDEX1 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            INDEX2 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KS-1)

            BIGARR(INDEX1) = BIGARR(INDEX2)

          ENDDO
        ENDDO

      ENDDO

C     =========================================================================

C     LEFT OUTER HALO SET EQUAL TO RIGHT INNER HALO
      KS = EMKSTARI - 1
      DO KC = EMKSTALO,EMKSTOLO

        KS = KS + 1

        DO JC = JNDEXL,JNDEXR
          DO IC = INDEXL,INDEXR

            INDEX1 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            INDEX2 = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +              +EMSNYXNZ*(CPMLNCELLSZL+KS-1)

            BIGARR(INDEX1) = BIGARR(INDEX2)

          ENDDO
        ENDDO

      ENDDO

C     =========================================================================


      RETURN
      END
