! THIS VERSION: CUTEST 2.7 - 2026-12-17 AT 12:00 GMT.

#include "cutest_modules.h"
#include "cutest_routines.h"

!-*-*-*-*-*-  C U T E S T    C S J N L N P _ C   S U B R O U T I N E  -*-*-*-*-

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjp by Nick Gould

!  History -
!   modern fortran version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnp_c_r( status, nnzj, lj, J_var, J_con )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( lj ) :: J_var, J_con

!  ----------------------------------------------------------------------
!  compute the sparsity pattern of the Jacobian matrix of gradients of
!  the nonlinear general constraints of a group partially separable
!  function; linear constraints are ignored.

!  The Jacobian is stored as a sparse matrix in 0-based coordinate form.
!  The i-th entry of this matrix represents the derivative of nonlinear
!  constraint J_con(i) with respect to variable J_var(i) for i = 1,...,nnzj.
!  The nonlinear constraints are numbered 0, ..., m_nln - 1 in the order
!  in which they appear among all m constraints, where m_nln is the number
!  of nonlinear constraints
!  ----------------------------------------------------------------------

      CALL CUTEST_csjnlnp_threadsafe_r( CUTEST_data_global,                    &
                                        CUTEST_work_global( 1 ),               &
                                        status, nnzj, lj, J_var, J_con )

      IF ( status == 0 ) THEN
        J_var( : nnzj ) = J_var( : nnzj ) - 1
        J_con( : nnzj ) = J_con( : nnzj ) - 1
      END IF

      RETURN

!  end of subroutine CUTEST_csjnlnp_c_r

      END SUBROUTINE CUTEST_csjnlnp_c_r

!-*-*-*-*-*-*-  C U T E S T    C S J N L N P   S U B R O U T I N E  -*-*-*-*-*-

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjp by Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnp_r( status, nnzj, lj, J_var, J_con )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      INTEGER ( KIND = ip_ ), INTENT( IN ) :: lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( lj ) :: J_var, J_con

!  ----------------------------------------------------------------------
!  compute the sparsity pattern of the Jacobian matrix of gradients of
!  the nonlinear general constraints of a group partially separable
!  function; linear constraints are ignored.

!  The Jacobian is stored as a sparse matrix in coordinate form.
!  The i-th entry of this matrix represents the derivative of nonlinear
!  constraint J_con(i) with respect to variable J_var(i) for i = 1,...,nnzj.
!  The nonlinear constraints are numbered 1, ..., m_nln in the order in
!  which they appear among all m constraints, where m_nln is the number
!  of nonlinear constraints
!  ----------------------------------------------------------------------

      CALL CUTEST_csjnlnp_threadsafe_r( CUTEST_data_global,                    &
                                        CUTEST_work_global( 1 ),               &
                                        status, nnzj, lj, J_var, J_con )
      RETURN

!  end of subroutine CUTEST_csjnlnp_r

      END SUBROUTINE CUTEST_csjnlnp_r

!-*-  C U T E S T    C S J N L N P _ t h r e a d s a f e  S U B R O U T I N E  -

!  Copyright reserved, Fowkes/Gould/Montoison/Orban, for GALAHAD productions
!  Principal author: Dominique Orban, based on csjp by Nick Gould

!  History -
!   fortran 2003 version released in CUTEst, 17th December 2026

      SUBROUTINE CUTEST_csjnlnp_threadsafe_r( data, work, status,              &
                                              nnzj, lj, J_var, J_con )
      USE CUTEST_KINDS_precision
      USE CUTEST_precision

!  dummy arguments

      TYPE ( CUTEST_data_type ), INTENT( IN ) :: data
      TYPE ( CUTEST_work_type ), INTENT( INOUT ) :: work
      INTEGER ( KIND = ip_ ), INTENT( IN ) :: lj
      INTEGER ( KIND = ip_ ), INTENT( OUT ) :: nnzj, status
      INTEGER ( KIND = ip_ ), INTENT( OUT ), DIMENSION( lj ) :: J_var, J_con

!  ----------------------------------------------------------------------
!  compute the sparsity pattern of the Jacobian matrix of gradients of
!  the nonlinear general constraints of a group partially separable
!  function; linear constraints are ignored.

!  The Jacobian is stored as a sparse matrix in coordinate form.
!  The i-th entry of this matrix represents the derivative of nonlinear
!  constraint J_con(i) with respect to variable J_var(i) for i = 1,...,nnzj.
!  The nonlinear constraints are numbered 1, ..., m_nln in the order in
!  which they appear among all m constraints, where m_nln is the number
!  of nonlinear constraints. The entries are ordered by nonlinear
!  constraint, and this order is that used by CUTEST_csjnlnval
!  ----------------------------------------------------------------------

!  local variables

      INTEGER ( KIND = ip_ ) :: i, ig, icon, inl
      REAL :: time_in, time_out

      IF ( work%record_times ) CALL CPU_TIME( time_in )

!  determine the Jacobian pattern

      nnzj = 0

!  consider the icon-th constraint, whose group is ig. inl counts the
!  nonlinear constraints considered so far

      IF ( data%numcon > 0 ) THEN
        inl = 0
        DO icon = 1, data%numcon
          ig = data%CGROUP( icon )

!  ignore linear constraints, i.e., trivial groups without nonlinear elements

          IF ( data%GXEQX( ig ) .AND.                                          &
               data%ISTADG( ig ) >= data%ISTADG( ig + 1 ) ) CYCLE
          inl = inl + 1

!  record the variables that occur in the constraint

          DO i = data%ISTAGV( ig ), data%ISTAGV( ig + 1 ) - 1
            nnzj = nnzj + 1
            IF ( nnzj <= lj ) THEN
              J_con( nnzj ) = inl
              J_var( nnzj ) = data%ISVGRP( i )
            END IF
          END DO
        END DO
      END IF

!  exit if the space provided was insufficient

      IF ( nnzj > lj ) THEN
        IF ( data%out > 0 ) WRITE( data%out,                                   &
          "( /, ' ** SUBROUTINE CSJNLNP: array length lj too small.',          &
         &    /, ' -- Increase the parameter lj to at least ', I0 )" ) nnzj
        status = 2 ; GO TO 990
      END IF

!  update the counters for the report tool

      work%nc2cg = work%nc2cg + work%pnc
      status = 0

!  update elapsed CPU time if required

  990 CONTINUE
      IF ( work%record_times ) THEN
        CALL CPU_TIME( time_out )
        work%time_csjp = work%time_csjp + time_out - time_in
      END IF
      RETURN

!  end of subroutine CUTEST_csjnlnp_threadsafe_r

      END SUBROUTINE CUTEST_csjnlnp_threadsafe_r
