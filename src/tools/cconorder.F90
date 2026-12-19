! THIS VERSION: CUTEST 2.7 - 2026-12-19 AT 15:30 GMT.

#include "cutest_modules.h"
#include "cutest_routines.h"

!-*-*-*-*-*-  C U T E S T    C C O N O R D E R    S U B R O U T I N E  -*-*-*-*-

!  Copyright reserved, Gould/Orban/Toint, for GALAHAD productions
!  Principal author: Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_cconorder_r( status, m, C_order )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: m
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( m ) :: C_order

!  --------------------------------------------------------------------------
!  determine the internal order, c_order( i ) of constraint i, for i = 1, ... m
!  --------------------------------------------------------------------------

      CALL CUTEST_cconorder_threadsafe_r( CUTEST_data_global, status, m,       &
                                          C_order )
      RETURN

!  end of subroutine CUTEST_cconorder_r

      END SUBROUTINE CUTEST_cconorder_r

! - C U T E S T   C C O N O R D E R _ t h r e a d s a f e   S U B R O U T I N E 

!  Copyright reserved, Gould/Orban/Toint, for GALAHAD productions
!  Principal author: Nick Gould

!  History -
!   fortran 77 version originally released in CUTEr, December 1999
!   fortran 2003 version released in CUTEst, 20th November 2012

      SUBROUTINE CUTEST_cconorder_threadsafe_r( data, status, m, C_order )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      TYPE ( CUTEST_data_type ), INTENT( IN ) :: data
      INTEGER ( KIND = ip_ ), INTENT( IN ) :: m
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( m ) :: C_order

!  ----------------------------------------------------------------------------
!  determine the internal order, c_order( i ) of constraint i, for i = 1, ... m
!  ----------------------------------------------------------------------------

      C_order( : m ) = data%CORDER( : m )
      status = 0
      RETURN

!  end of subroutine CUTEST_cconorder_threadsafe_r

      END SUBROUTINE CUTEST_cconorder_threadsafe_r
