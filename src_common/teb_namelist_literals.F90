!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  *TEB_NAMELIST_LITERALS*
!!
!!    PURPOSE
!!    -------
!     Convert individual namelist tokens for both TEB source trees.
!     The caller extracts the token and checks the physical range.
!     Each parser returns a status so the caller can report the error
!     with the original key, value and source location.
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Share strict scalar and town length parsing across both trees.
!-------------------------------------------------------------------------------
MODULE TEB_NAMELIST_LITERALS
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
IMPLICIT NONE
PRIVATE
PUBLIC :: parse_integer_literal, parse_real_literal, parse_logical_literal, parse_town_length_literal, lower

!*    Conversion results. Only literal_ok guarantees a usable number.
!
INTEGER, PARAMETER, PUBLIC  :: literal_ok=0         ! Conversion succeeded
INTEGER, PARAMETER, PUBLIC  :: literal_syntax=1     ! Invalid literal for the requested type
INTEGER, PARAMETER, PUBLIC  :: literal_overflow=2   ! Conversion failed or exceeded the type range
INTEGER, PARAMETER, PUBLIC  :: literal_underflow=3  ! Nonzero mantissa rounded to zero
INTEGER, PARAMETER, PUBLIC  :: literal_nonfinite=4  ! Explicit NaN or infinity
CHARACTER(LEN=*), PARAMETER :: digits='0123456789'  ! Decimal digits allowed in a number

CONTAINS

!-------------------------------------------------------------------------------
PURE FUNCTION lower(s) RESULT(out)
! Fold ASCII letters for case-insensitive comparisons.
!
CHARACTER(LEN=*), INTENT(IN) :: s    ! Original identifier or token
CHARACTER(LEN=LEN(s))        :: out  ! Lowercase text with original length
INTEGER                      :: j    ! Character position in s
INTEGER                      :: k    ! ASCII code at position j

out=s
DO j=1,LEN(s)
  k=IACHAR(s(j:j))
  IF (k>=65 .AND. k<=90) out(j:j)=ACHAR(k+32)
END DO
END FUNCTION lower

!-------------------------------------------------------------------------------
PURE LOGICAL FUNCTION signed_digits(s) RESULT(valid)
! Return true for a nonempty string of digits with an optional leading sign.
!
CHARACTER(LEN=*), INTENT(IN) :: s      ! Integer or exponent, without blanks
INTEGER                      :: first  ! First digit position after the sign

valid=.FALSE.
IF (LEN(s)==0) RETURN
first=1
IF (INDEX('+-',s(1:1))>0) first=2
valid=first<=LEN(s) .AND. VERIFY(s(first:),digits)==0
END FUNCTION signed_digits

!-------------------------------------------------------------------------------
SUBROUTINE parse_integer_literal(token,value,status)
! Check the spelling before READ so a range error can be reported separately.
!
CHARACTER(LEN=*), INTENT(IN) :: token   ! Complete signed or unsigned integer
INTEGER, INTENT(OUT)         :: value   ! Converted integer on success
INTEGER, INTENT(OUT)         :: status  ! literal_ok, literal_syntax or literal_overflow
INTEGER                      :: rc      ! I/O status of the internal READ

status=literal_syntax
IF (.NOT.signed_digits(token)) RETURN
READ(token,*,IOSTAT=rc) value
status=MERGE(literal_ok,literal_overflow,rc==0)
END SUBROUTINE parse_integer_literal

!-------------------------------------------------------------------------------
SUBROUTINE parse_real_literal(token,value,status)
!
!!    PURPOSE
!!    -------
!     Read one decimal literal, optionally with an E or D exponent.
!
!!**  METHOD
!!    ------
!     Validate the complete spelling before conversion. A list-directed
!     READ can consume a prefix or treat a sign without E/D as an exponent.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN) :: token   ! Complete numeric token without separators
REAL, INTENT(OUT)            :: value   ! Converted real on success
INTEGER, INTENT(OUT)         :: status  ! Conversion result from the literal_* set
!
!*    0.2   Local variables
!
INTEGER :: first    ! First mantissa character after the sign
INTEGER :: last     ! Last mantissa character before the exponent
INTEGER :: exp_pos  ! Position of E or D, zero if absent
INTEGER :: point    ! Decimal point position relative to the mantissa
INTEGER :: rc       ! I/O status of the internal READ
LOGICAL :: nonzero  ! At least one mantissa digit differs from zero

!*    1.    Isolate the unsigned mantissa and check the exponent.
!
status=literal_syntax
IF (LEN(token)==0) RETURN
first=1
IF (INDEX('+-',token(1:1))>0) first=2
last=LEN(token)
IF (first>last) RETURN
exp_pos=SCAN(token,'eEdD')
IF (exp_pos>0) THEN
  IF (.NOT.signed_digits(token(exp_pos+1:))) RETURN
  last=exp_pos-1
END IF
IF (first>last) RETURN

!*    2.    Check the mantissa and distinguish named nonfinite inputs.
!
ASSOCIATE (mantissa=>token(first:last))
  IF (VERIFY(mantissa,digits//'.')/=0) THEN
    SELECT CASE (lower(mantissa))
    CASE ('nan','inf','infinity')
      status=literal_nonfinite
    END SELECT
    RETURN
  END IF
  point=INDEX(mantissa,'.')
  IF (point>0) THEN
    IF (LEN(mantissa)==1 .OR. INDEX(mantissa(point+1:),'.')>0) RETURN
  END IF
  nonzero=SCAN(mantissa,'123456789')>0
END ASSOCIATE

!*    3.    Accept representable subnormal values. A nonzero exponent
!           alone does not make a zero mantissa an underflow.
!
READ(token,*,IOSTAT=rc) value
status=literal_overflow
IF (rc/=0) RETURN
IF (.NOT.IEEE_IS_FINITE(value)) RETURN
status=literal_ok
IF (nonzero .AND. value==0.) status=literal_underflow
END SUBROUTINE parse_real_literal

!-------------------------------------------------------------------------------
PURE SUBROUTINE parse_logical_literal(token,value,status)
! Match whole tokens to avoid accepting arbitrary words starting with T or F.
!
CHARACTER(LEN=*), INTENT(IN) :: token   ! Logical literal in the original case
LOGICAL, INTENT(OUT)         :: value   ! Logical value on success
INTEGER, INTENT(OUT)         :: status  ! literal_ok or literal_syntax

status=literal_ok
SELECT CASE (lower(token))
CASE ('.true.','.t.','true','t')
  value=.TRUE.
CASE ('.false.','.f.','false','f')
  value=.FALSE.
CASE DEFAULT
  status=literal_syntax
END SELECT
END SUBROUTINE parse_logical_literal

!-------------------------------------------------------------------------------
SUBROUTINE parse_town_length_literal(spec,value,form,scheme,status)
!
!!    PURPOSE
!!    -------
!     Separate a town roughness or displacement rule from its numeric part.
!
!!**  METHOD
!!    ------
!     Preserve H/n as division by n. A possible scheme name returns form S
!     with status literal_syntax. The caller checks the name against the
!     schemes available in its source tree.
!
!*    0.1   Arguments
!
CHARACTER(LEN=*), INTENT(IN)  :: spec    ! Rule after removal of namelist quotes
REAL, INTENT(OUT)             :: value   ! Metres, multiplier or divisor on success
CHARACTER, INTENT(OUT)        :: form    ! M for metres, H for nH, / for H/n
                                         ! S for a name or an empty/overlong input
CHARACTER(LEN=*), INTENT(OUT) :: scheme  ! Uppercase token for scheme lookup
INTEGER, INTENT(OUT)          :: status  ! Status of the numeric conversion
!
!*    0.2   Local variables
!
CHARACTER(LEN=16) :: token   ! Left-adjusted rule in the accepted field width
CHARACTER(LEN=16) :: number  ! Numeric part without the length notation
INTEGER           :: j       ! Character position in token
INTEGER           :: n       ! Length excluding surrounding blanks
INTEGER           :: code    ! ASCII code used for conversion to uppercase

!*    1.    Prepare the name for the caller before testing numeric forms.
!
value=0.
form='S'
scheme=''
status=literal_syntax
n=LEN_TRIM(ADJUSTL(spec))
IF (n==0 .OR. n>LEN(token)) RETURN
token=ADJUSTL(spec)
DO j=1,n
  code=IACHAR(token(j:j))
  IF (code>=IACHAR('a') .AND. code<=IACHAR('z')) token(j:j)=ACHAR(code-32)
END DO
scheme=token
IF (INDEX('0123456789+-.',token(1:1))==0 .AND. token(1:2)/='H/') RETURN

!*    2.    Interpret a bare number as metres and retain the operation on H.
!
form='M'
number=token
IF (token(1:2)=='H/') THEN
  form='/'
  number=token(3:)
ELSE IF (token(n:n)=='H') THEN
  form='H'
  number=token(:n-1)
ELSE IF (token(n:n)=='M') THEN
  number=token(:n-1)
END IF
CALL parse_real_literal(TRIM(ADJUSTL(number)),value,status)
END SUBROUTINE parse_town_length_literal

END MODULE TEB_NAMELIST_LITERALS
