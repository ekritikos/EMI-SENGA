      SUBROUTINE PARFRF(FARRAY)
 
C     *************************************************************************
C
C     PARFRF
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     11-MAY-2003:  CREATED
C     04-JAN-2007:  RSC REVISE PARALLEL RECEIVES
C     26-OCT-2008:  RSC/TDD BUG FIX JSTAB
C
C     DESCRIPTION
C     -----------
C     CARRIES OUT TRANSFER OF PARALLEL DATA (FOR A PARTICULAR ARRAY)
C
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
C     -------------------------------------------------------------------------


C     LOCAL DATA
C     ==========
      INTEGER NCOUNT
      DOUBLE PRECISION FARRAY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)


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
        CALL INHALO(FARRAY,PARRAY,ISTALO,ISTOLO,JSTAL,JSTOL,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOX*NYNODE*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTARI,ISTORI,JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
        CALL INHALO(FARRAY,PARRAY,ISTARO,ISTORO,JSTAL,JSTOL,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         SEND TO THE LEFT

          NCOUNT = NHALOX*NYNODE*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTALI,ISTOLI,JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOX*NYNODE*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTARI,ISTORI,JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
        CALL INHALO(FARRAY,PARRAY,ISTALO,ISTOLO,JSTAL,JSTOL,KSTAL,KSTOL)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOX*NYNODE*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTALI,ISTOLI,JSTAL,JSTOL,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
        CALL INHALO(FARRAY,PARRAY,ISTARO,ISTORO,JSTAL,JSTOL,KSTAL,KSTOL)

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
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTALO,JSTOLO,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOY*NXNBIG*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTARI,JSTORI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTARO,JSTORO,KSTAL,KSTOL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         SEND TO THE LEFT

          NCOUNT = NHALOY*NXNBIG*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTALI,JSTOLI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOY*NXNBIG*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTARI,JSTORI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTALO,JSTOLO,KSTAL,KSTOL)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOY*NXNBIG*NZNODE

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTALI,JSTOLI,KSTAL,KSTOL)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTARO,JSTORO,KSTAL,KSTOL)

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
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTALO,KSTOLO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTARI,KSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTARO,KSTORO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         SEND TO THE LEFT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTALI,KSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTARI,KSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTALO,KSTOLO)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = NHALOZ*NXNBIG*NYNBIG

        CALL EXHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTALI,KSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)


        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
        CALL INHALO(FARRAY,PARRAY,ISTAB,ISTOB,JSTAB,JSTOB,KSTARO,KSTORO)

        ENDIF

      ENDIF

C     =========================================================================

C     SPECIAL CASE OF PERIODIC TRANSFER ON SINGLE PROCESSOR
C     -----------------------------------------------------

C     X-DIRECTION
C     ONLY NEED TO CHECK ONE END
      IF(NENDXL.EQ.NPERI)THEN

        CALL CXHALO(FARRAY,JSTAL,JSTOL,KSTAL,KSTOL)

      ENDIF

C     Y-DIRECTION
C     ONLY NEED TO CHECK ONE END
C     NOTE EXTENDED X-LIMITS FOR Y TRANSFERS
      IF(NENDYL.EQ.NPERI)THEN

        CALL CYHALO(FARRAY,ISTAB,ISTOB,KSTAL,KSTOL)

      ENDIF

C     Z-DIRECTION
C     ONLY NEED TO CHECK ONE END
C     NOTE EXTENDED X- AND Y-LIMITS FOR Z TRANSFERS
      IF(NENDZL.EQ.NPERI)THEN

        CALL CZHALO(FARRAY,ISTAB,ISTOB,JSTAB,JSTOB)

      ENDIF

C     =========================================================================


      RETURN
      END
