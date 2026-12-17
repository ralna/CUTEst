! THIS VERSION: CUTEST 2.7 - 2026-12-17 AT 12:00 GMT.

#include "cutest_modules.h"
#include "cutest_routines.h"

!-*-*-*-*-  C U T E S T   C S J N L N V A L _ C   S U B R O U T I N E  -*-*-*-

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjval by Nick Gould

!  History -
!   modern fortran version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnval_c_r( status, n, X, nnzj, lj, J_val )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n, lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      REAL ( KIND = rp_ ), INTENT( IN ), DIMENSION( n ) :: X
      REAL ( KIND = rp_ ), INTENT( OUT ), DIMENSION( lj ) :: J_val

!  ----------------------------------------------------------------------
!  compute the values of the Jacobian of the nonlinear general constraints
!  evaluated at X; linear constraints are ignored. The Jacobian is stored
!  in a sparse co-ordinate format.

!  J_val  is an array which gives the values of the nonzeros of the
!         Jacobian of the nonlinear constraints evaluated at X. The values
!         correspond, entry by entry, to the sparsity pattern returned by
!         CUTEST_csjnlnp_c
!  ----------------------------------------------------------------------

      CALL CUTEST_csjnlnval_r( status, n, X, nnzj, lj, J_val )
      RETURN

!  end of subroutine CUTEST_csjnlnval_c_r

      END SUBROUTINE CUTEST_csjnlnval_c_r

!-*-*-*-*-*-  C U T E S T    C S J N L N V A L   S U B R O U T I N E  -*-*-*-*-

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjval by Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnval_r( status, n, X, nnzj, lj, J_val )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n, lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      REAL ( KIND = rp_ ), INTENT( IN ), DIMENSION( n ) :: X
      REAL ( KIND = rp_ ), INTENT( OUT ), DIMENSION( lj ) :: J_val

!  ----------------------------------------------------------------------
!  compute the values of the Jacobian of the nonlinear general constraints
!  evaluated at X; linear constraints are ignored. The Jacobian is stored
!  in a sparse co-ordinate format.

!  J_val  is an array which gives the values of the nonzeros of the
!         Jacobian of the nonlinear constraints evaluated at X. The values
!         correspond, entry by entry, to the sparsity pattern returned by
!         CUTEST_csjnlnp
!  ----------------------------------------------------------------------

      CALL CUTEST_csjnlnval_threadsafe_r( CUTEST_data_global,                  &
                                          CUTEST_work_global( 1 ), status,     &
                                          n, X, nnzj, lj, J_val )
      RETURN

!  end of subroutine CUTEST_csjnlnval_r

      END SUBROUTINE CUTEST_csjnlnval_r

!-*-  C U T E S T    C S J N L N V A L _ t h r e a d e d   S U B R O U T I N E

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjval by Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnval_threaded_r( status, n, X, nnzj, lj,          &
                                              J_val, thread )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n, lj, thread
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      REAL ( KIND = rp_ ), INTENT( IN ), DIMENSION( n ) :: X
      REAL ( KIND = rp_ ), INTENT( OUT ), DIMENSION( lj ) :: J_val

!  ----------------------------------------------------------------------
!  compute the values of the Jacobian of the nonlinear general constraints
!  evaluated at X; linear constraints are ignored. The Jacobian is stored
!  in a sparse co-ordinate format.

!  J_val  is an array which gives the values of the nonzeros of the
!         Jacobian of the nonlinear constraints evaluated at X. The values
!         correspond, entry by entry, to the sparsity pattern returned by
!         CUTEST_csjnlnp
!  ----------------------------------------------------------------------

!  check that the specified thread is within range

      IF ( thread < 1 .OR. thread > CUTEST_data_global%threads ) THEN
        IF ( CUTEST_data_global%out > 0 )                                      &
          WRITE( CUTEST_data_global%out, "( ' ** CUTEST error: thread ', I0,   &
         &  ' out of range [1,', I0, ']' )" ) thread, CUTEST_data_global%threads
        status = 4 ; RETURN
      END IF

!  evaluate using specified thread

      CALL CUTEST_csjnlnval_threadsafe_r( CUTEST_data_global,                  &
                                          CUTEST_work_global( thread ),        &
                                          status, n, X, nnzj, lj, J_val )
      RETURN

!  end of subroutine CUTEST_csjnlnval_threaded_r

      END SUBROUTINE CUTEST_csjnlnval_threaded_r

!-  C U T E S T    C S J N L N V A L _ t h r e a d s a f e   S U B R O U T I N E

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjval by Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnval_threadsafe_r( data, work, status, n, X,      &
                                                nnzj, lj, J_val )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      TYPE ( CUTEST_data_type ), INTENT( IN ) :: data
      TYPE ( CUTEST_work_type ), INTENT( INOUT ) :: work
      INTEGER ( KIND = ip_ ), INTENT( IN ) :: n, lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      REAL ( KIND = rp_ ), INTENT( IN ), DIMENSION( n ) :: X
      REAL ( KIND = rp_ ), INTENT( OUT ), DIMENSION( lj ) :: J_val

!  ----------------------------------------------------------------------
!  compute the values of the Jacobian of the nonlinear general constraints
!  evaluated at X; linear constraints are ignored. The Jacobian is stored
!  in a sparse co-ordinate format.

!  J_val  is an array which gives the values of the nonzeros of the
!         Jacobian of the nonlinear constraints evaluated at X. The values
!         correspond, entry by entry, to the sparsity pattern returned by
!         CUTEST_csjnlnp: the entries are ordered by nonlinear constraint,
!         the nonlinear constraints being taken in the order in which they
!         appear among all m constraints
!  ----------------------------------------------------------------------

!  local variables

      INTEGER ( KIND = ip_ ) :: i, j, iel, k, ig, ii, ig1, l, ll, icon
      INTEGER ( KIND = ip_ ) :: istrgv, iendgv, ifstat, igstat, icnt
      INTEGER ( KIND = ip_ ) :: nin, nvarel, nelow, nelup
      REAL ( KIND = rp_ ) :: ftt, gi, scalee
      REAL :: time_in, time_out

      IF ( work%record_times ) CALL CPU_TIME( time_in )

!  there are no constraints, so the Jacobian has no nonzeros

      nnzj = 0
      IF ( data%numcon == 0 ) THEN
        status = 0 ; GO TO 990
      END IF

!  identify which elements are included in the nonlinear constraints. Use
!  the logical work vector to keep track of elements already included

      work%LOGIC( : data%nel ) = .FALSE.

      icnt = 0
      DO icon = 1, data%numcon
        ig = data%CGROUP( icon )
        IF ( LINEAR_GROUP( ig ) ) CYCLE
        DO ii = data%ISTADG( ig ), data%ISTADG( ig + 1 ) - 1
          iel = data%IELING( ii )
          IF ( .NOT. work%LOGIC( iel ) ) THEN
            work%LOGIC( iel ) = .TRUE.
            icnt = icnt + 1
            work%ICALCF( icnt ) = iel
          END IF
        END DO
      END DO

!  evaluate the element function values

      CALL ELFUN_r( work%FUVALS, X, data%EPVALU, icnt, data%ITYPEE,            &
                    data%ISTAEV, data%IELVAR, data%INTVAR, data%ISTADH,        &
                    data%ISTEP, work%ICALCF, data%ltypee, data%lstaev,         &
                    data%lelvar, data%lntvar, data%lstadh, data%lstep,         &
                    data%lcalcf, data%lfuval, data%lvscal, data%lepvlu,        &
                    1, ifstat )
      IF ( ifstat /= 0 ) GO TO 930

!  evaluate the element function derivatives

      CALL ELFUN_r( work%FUVALS, X, data%EPVALU, icnt, data%ITYPEE,            &
                    data%ISTAEV, data%IELVAR, data%INTVAR, data%ISTADH,        &
                    data%ISTEP, work%ICALCF, data%ltypee, data%lstaev,         &
                    data%lelvar, data%lntvar, data%lstadh, data%lstep,         &
                    data%lcalcf, data%lfuval, data%lvscal, data%lepvlu,        &
                    2, ifstat )
      IF ( ifstat /= 0 ) GO TO 930

!  compute the group argument values ft for the nonlinear constraints, and
!  record the list of their groups

      icnt = 0
      DO icon = 1, data%numcon
        ig = data%CGROUP( icon )
        IF ( LINEAR_GROUP( ig ) ) CYCLE
        icnt = icnt + 1
        work%ICALCF( icnt ) = ig
        ftt = - data%B( ig )

!  include contributions from the linear element only if the variable belongs
!  to the first n variables

        DO i = data%ISTADA( ig ), data%ISTADA( ig + 1 ) - 1
          j = data%ICNA( i )
          IF ( j <= n ) ftt = ftt + data%A( i ) * X( j )
        END DO

!  include the contributions from the nonlinear elements

        DO i = data%ISTADG( ig ), data%ISTADG( ig + 1 ) - 1
          ftt = ftt + data%ESCALE( i ) * work%FUVALS( data%IELING( i ) )
        END DO
        work%FT( ig ) = ftt

!  record derivatives of trivial groups

        IF ( data%GXEQX( ig ) ) work%GVALS( ig, 2 ) = 1.0_rp_
      END DO

!  evaluate the group derivative values of the nonlinear constraints

      IF ( .NOT. data%altriv .AND. icnt > 0 ) THEN
        CALL GROUP_r( work%GVALS, data%ng, work%FT, data%GPVALU, icnt,         &
                      data%ITYPEG, data%ISTGP, work%ICALCF, data%ltypeg,       &
                      data%lstgp, data%lcalcf, data%lcalcg, data%lgpvlu,       &
                      .TRUE., igstat )
        IF ( igstat /= 0 ) GO TO 930
      END IF

!  compute the gradient values, considering the nonlinear constraints in order

      DO icon = 1, data%numcon
        ig = data%CGROUP( icon )
        IF ( LINEAR_GROUP( ig ) ) CYCLE
        ig1 = ig + 1
        istrgv = data%ISTAGV( ig )
        iendgv = data%ISTAGV( ig1 ) - 1
        nelow = data%ISTADG( ig )
        nelup = data%ISTADG( ig1 ) - 1

!  compute the first derivative of the group

        gi = data%GSCALE( ig )
        IF ( .NOT. data%GXEQX( ig ) ) gi = gi  * work%GVALS( ig, 2 )
        work%W_ws( data%ISVGRP( istrgv : iendgv ) ) = 0.0_rp_

!  loop over the group's nonlinear elements

        DO ii = nelow, nelup
          iel = data%IELING( ii )
          k = data%INTVAR( iel )
          l = data%ISTAEV( iel )
          nvarel = data%ISTAEV( iel + 1 ) - l
          scalee = data%ESCALE( ii )

!  the iel-th element has an internal representation

          IF ( data%INTREP( iel ) ) THEN
            nin = data%INTVAR( iel + 1 ) - k
            CALL RANGE_r( iel, .TRUE., work%FUVALS( k ), work%W_el,            &
                          nvarel, nin, data%ITYPEE( iel ), nin, nvarel )
!DIR$ IVDEP
            DO i = 1, nvarel
              j = data%IELVAR( l )
              work%W_ws( j ) = work%W_ws( j ) + scalee * work%W_el( i )
              l = l + 1
            END DO

!  the iel-th element has no internal representation

          ELSE
!DIR$ IVDEP
            DO i = 1, nvarel
              j = data%IELVAR( l )
              work%W_ws( j ) = work%W_ws( j ) + scalee * work%FUVALS( k )
              k = k + 1 ; l = l + 1
            END DO
          END IF
        END DO

!  include the contribution from the linear element

!DIR$ IVDEP
        DO k = data%ISTADA( ig ), data%ISTADA( ig1 ) - 1
          j = data%ICNA( k )
          work%W_ws( j ) = work%W_ws( j ) + data%A( k )
        END DO

!  record the gradient, including contributions from the first n variables
!  only

        DO i = istrgv, iendgv
          ll = data%ISVGRP( i )
          IF ( ll <= n ) THEN
            nnzj = nnzj + 1
            IF ( nnzj <= lj ) J_val( nnzj ) = gi * work%W_ws( ll )
          END IF
        END DO
      END DO

!  verify that the Jacobian can fit in the allotted space

      IF ( nnzj > lj ) THEN
        IF ( data%out > 0 ) WRITE( data%out,                                   &
          "( /,  ' ** SUBROUTINE CSJNLNVAL: array length lj too small', /,     &
         &   ' -- Increase the parameter lj to at least ', I0 )" ) nnzj
        status = 2 ; GO TO 990
      END IF

!  update the counters for the report tool

      work%nc2cg = work%nc2cg + work%pnc
      status = 0
      GO TO 990

!  unsuccessful returns

  930 CONTINUE
      IF ( data%out > 0 ) WRITE( data%out,                                     &
        "( ' ** SUBROUTINE CSJNLNVAL: error flag raised during SIF',           &
       &   ' evaluation' )" )
      status = 3

!  update elapsed CPU time if required

  990 CONTINUE
      IF ( work%record_times ) THEN
        CALL CPU_TIME( time_out )
        work%time_csj = work%time_csj + time_out - time_in
      END IF
      RETURN

!  internal function

      CONTAINS

!  a constraint is linear if its group is trivial and has no nonlinear
!  elements

        LOGICAL FUNCTION LINEAR_GROUP( ig )
        INTEGER ( KIND = ip_ ), INTENT( IN ) :: ig
        LINEAR_GROUP = data%GXEQX( ig ) .AND.                                  &
                       data%ISTADG( ig ) >= data%ISTADG( ig + 1 )
        END FUNCTION LINEAR_GROUP

!  end of subroutine CUTEST_csjnlnval_threadsafe_r

      END SUBROUTINE CUTEST_csjnlnval_threadsafe_r
