! THIS VERSION: CUTEST 2.7 - 2026-12-19 AT 15:30 GMT.

#include "cutest_modules.h"
#include "cutest_routines.h"

!-*-*-*-*-*-  C U T E S T    C V A R O R D E R    S U B R O U T I N E  -*-*-*-*-

!  Copyright reserved, Gould/Orban/Toint, for GALAHAD productions
!  Principal author: Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_cvarorder_r( status, n, X_order )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( n ) :: X_order

!  --------------------------------------------------------------------------
!  determine the internal order, X_order( i ) of variable i, for i = 1, ... n
!  --------------------------------------------------------------------------

      CALL CUTEST_cvarorder_threadsafe_r( CUTEST_data_global, status, n,       &
                                          X_order )
      RETURN

!  end of subroutine CUTEST_cvarorder_r

      END SUBROUTINE CUTEST_cvarorder_r

! - C U T E S T   C V A R O R D E R _ t h r e a d s a f e   S U B R O U T I N E 

!  Copyright reserved, Gould/Orban/Toint, for GALAHAD productions
!  Principal author: Nick Gould

!  History -
!   fortran 77 version originally released in CUTEr, December 1999
!   fortran 2003 version released in CUTEst, 20th November 2012

      SUBROUTINE CUTEST_cvarorder_threadsafe_r( data, status, n, X_order )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      TYPE ( CUTEST_data_type ), INTENT( IN ) :: data
      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( n ) :: X_order

!  --------------------------------------------------------------------------
!  determine the internal order, X_order( i ) of variable i, for i = 1, ... n
!  --------------------------------------------------------------------------

      X_order( : n ) = data%XORDER( : n )
      status = 0
      RETURN

!  end of subroutine CUTEST_cvarorder_threadsafe_r

      END SUBROUTINE CUTEST_cvarorder_threadsafe_r
