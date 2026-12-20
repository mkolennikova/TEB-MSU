!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- OpenAI Codex
!!        Share strict scalar and town length parsing across both trees.
!-------------------------------------------------------------------------------
MODULE TEB_NAMELIST_LITERALS
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
IMPLICIT NONE
PRIVATE
PUBLIC :: parse_integer_literal, parse_real_literal, parse_logical_literal, parse_town_length_literal, lower
INTEGER, PARAMETER, PUBLIC :: literal_ok=0, literal_syntax=1, literal_overflow=2, literal_underflow=3, literal_nonfinite=4
CHARACTER(LEN=*), PARAMETER :: digits='0123456789'

CONTAINS

PURE FUNCTION lower(s) RESULT(out)
CHARACTER(LEN=*), INTENT(IN) :: s
CHARACTER(LEN=LEN(s)) :: out
INTEGER :: j,k
out=s
DO j=1,LEN(s)
  k=IACHAR(s(j:j))
  IF (k>=65 .AND. k<=90) out(j:j)=ACHAR(k+32)
END DO
END FUNCTION lower

PURE LOGICAL FUNCTION signed_digits(s) RESULT(valid)
CHARACTER(LEN=*), INTENT(IN) :: s
INTEGER :: first

valid=.FALSE.
IF (LEN(s)==0) RETURN
first=1
IF (INDEX('+-',s(1:1))>0) first=2
valid=first<=LEN(s) .AND. VERIFY(s(first:),digits)==0
END FUNCTION signed_digits

SUBROUTINE parse_integer_literal(token,value,status)
CHARACTER(LEN=*), INTENT(IN) :: token
INTEGER, INTENT(OUT) :: value,status
INTEGER :: rc

status=literal_syntax
IF (.NOT.signed_digits(token)) RETURN
READ(token,*,IOSTAT=rc) value
status=MERGE(literal_ok,literal_overflow,rc==0)
END SUBROUTINE parse_integer_literal

SUBROUTINE parse_real_literal(token,value,status)
! Validate the complete spelling before conversion. A list-directed READ
! can consume a prefix or treat a sign without E/D as an exponent.
CHARACTER(LEN=*), INTENT(IN) :: token
REAL, INTENT(OUT) :: value
INTEGER, INTENT(OUT) :: status
INTEGER :: first,last,exp_pos,point,rc
LOGICAL :: nonzero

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
READ(token,*,IOSTAT=rc) value
status=literal_overflow
IF (rc/=0) RETURN
IF (.NOT.IEEE_IS_FINITE(value)) RETURN
status=literal_ok
IF (nonzero .AND. value==0.) status=literal_underflow
END SUBROUTINE parse_real_literal

PURE SUBROUTINE parse_logical_literal(token,value,status)
CHARACTER(LEN=*), INTENT(IN) :: token
LOGICAL, INTENT(OUT) :: value
INTEGER, INTENT(OUT) :: status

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

SUBROUTINE parse_town_length_literal(spec,value,form,scheme,status)
! Preserve H/n as division. Leave named schemes to the tree-specific rules.
CHARACTER(LEN=*), INTENT(IN) :: spec
REAL, INTENT(OUT) :: value
CHARACTER, INTENT(OUT) :: form
CHARACTER(LEN=*), INTENT(OUT) :: scheme
INTEGER, INTENT(OUT) :: status
CHARACTER(LEN=16) :: token,number
INTEGER :: j,n,code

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
