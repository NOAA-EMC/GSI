module dupcheckmod
!$$$  module documentation block
!                .      .    .                                       .
! module:    dupcheckmod
!   prgmmr: pondeca/morris   org: ncep/emc           date: 2026-09-16
!
! abstract: module containing duplicate observation check code for
!           conventional observations
!
! program history log:
!   2026-09-16  pondeca/morris - original code, extracted from setup routines
!
! subroutines included:
!   def dupcheck - perform duplicate observation check
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$

  implicit none
  private
  public :: dupcheck

contains

subroutine dupcheck(nobs, nele, data, muse, dup, &
                    ier, itime, ilate, ilone, id, &
                    ikxx, setupname,        &
                    l_closeobs, min_offset, &
                    ipres, skip_pres_check)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    dupcheck  perform duplicate observation check
!   prgmmr: pondeca/morris  org: ncep/emc           date: 2026-09-16
!
! abstract: In the input data, check for duplicate observations at same location
!           using true lat/lon values (ilate/ilone) and an optional combination
!           of station id matching and lat/lon values (ilate/ilone).
!           duplicate stations can have lat/lon specs differing by as
!           much as epsdup (~0.005 deg). a station can also be reported as
!           a TAC station and BUFR station with lat/lon specs differing
!           by as much as epsdup_2 (~0.1 deg); the station id match
!           option handles this situation while allowing a smaller lat/lon
!           tolerance to be used in the check based solely on lat/lon values.
!           an optional pressure-level matching check can be applied
!           per observation via the skip_pres_check argument.
!           with l_closeobs, only the observation closest to the analysis time
!           is retained; otherwise a duplicate weighting scheme is applied.
!
! program history log:
!   2026-09-16  pondeca/morris - original code extracted from setup routines
!
!   input argument list:
!     nobs     - number of observations
!     nele     - number of data elements per observation
!     data     - observation data array (nele,nobs)
!     muse     - logical array indicating if obs is used (intent inout)
!     dup      - duplicate weight array (intent inout)
!     ier      - index of observation error in data array
!     itime    - index of observation time in data array
!     ilate    - index of observation latitude (degrees) in data array
!     ilone    - index of observation longitude (degrees) in data array
!     id       - index of station id in data array
!     l_closeobs - if .true., retain only obs closest to analysis time
!     min_offset - offset of analysis time from reference time (minutes)
!     ipres    - (optional) index of pressure in data array
!     skip_pres_check - (optional) logical array of length nobs;
!                       if element k is .true., skip pressure check
!                       for obs k; defaults to .true. for all obs
!                       (i.e., no pressure check applied by default)
!
!   output argument list:
!     muse     - updated logical array indicating if obs is used
!     dup      - updated duplicate weight array
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$

  use kinds, only: r_kind, i_kind, r_double
  use constants, only: one, r1000
  use qcmod, only: dfact, dfact1, epsdup, epsdup_2
  use qcmod, only: i_dupobschk_enhanced, l_print_obsqc
  use convinfo, only: ictype, icsubtype
! epsdup and epsdup_2 are initialized to zero in qcmod and may be set via
! the OBSQC namelist group (e.g., epsdup~0.005 deg, epsdup_2~0.1 deg)

  integer(i_kind), intent(in)    :: nobs, nele
  integer(i_kind), intent(in)    :: ier, itime, ilate, ilone, id
  integer(i_kind), intent(in)    :: ikxx
  character(len=*),intent(in)    :: setupname
  integer(i_kind), intent(in)    :: min_offset
  real(r_kind),    intent(in)    :: data(nele,nobs)
  logical,         intent(inout) :: muse(nobs)
  real(r_kind),    intent(inout) :: dup(nobs)
  logical,         intent(in)    :: l_closeobs
  integer(i_kind), optional, intent(in) :: ipres
  logical,         optional, intent(in) :: skip_pres_check(:)

! Declare local parameters
  character(len=1), parameter       :: cblank = ' '
  character(len=*), parameter       :: thisname = 'dupcheck'

  integer(i_kind)            :: i, k, l, nlen, nlen2, ipres_loc
  integer(i_kind)            :: ikx, itype
  real(r_kind)               :: hr_offset, tfact
  real(r_double),   dimension(nobs) :: rstn
  character(len=8), dimension(nobs) :: cstn
  character(len=8), dimension(nobs) :: stnid_main
  character(len=10)                 :: obsname
  logical :: duplogic, duplogic_1, duplogic_2, apply_pres_k
  logical :: l_print_loc
  logical,          dimension(nobs) :: l_dupchk_2
  real(r_kind)                      :: diff_late, diff_lone
  real(r_kind),     dimension(nobs) :: obtime_offset

! equivalence(rstn, cstn)           ! equivalence is obsolete in modern FORTRAN 

  if (present(ipres)) then
     ipres_loc = ipres
  else
     ipres_loc = 0
  end if
  l_print_loc = l_print_obsqc

  obsname = trim(adjustl(setupname(6:len(setupname))))  ! removal of leading sub-string "setup"

  hr_offset = real(min_offset/60.0_r_kind,r_kind)
  dup = one
  obtime_offset(1:nobs) = abs(data(itime,1:nobs)-hr_offset)

! Get the main station ID (the string prededing the first blank in original station ID string)  
! Purpose: for mesonet station ids of the form "STNIxxxa", the trailing character "a" 
!          in position 8 (preceded by blanks) is intentionally excluded from the comparison.
  rstn(1:nobs) = data(id, 1:nobs)
  cstn = transfer(rstn, cstn)
! stnid_main = adjustl(cstn)      ! removing the leading space(s)

  if ( i_dupobschk_enhanced > 0 ) then    ! dup obs matching with station ID and location

!    set up the arrays used in duplicate obs matching with station ID
     l_dupchk_2(1:nobs) = .true.          ! dup obs matching with station ID and location

     stn_kloop: do k=1,nobs
        ikx=nint(data(ikxx,k))
        itype=ictype(ikx)
        if ( i_dupobschk_enhanced == 1 ) then ! For T/Q/W, restrict station ID matching to surface obs only
           if ( trim(adjustl(obsname)) == 't' .or.                              &
                trim(adjustl(obsname)) == 'q' .or.                              &
                trim(adjustl(obsname)) == 'w' )  then
              l_dupchk_2(k) = (itype >= 180 .and. itype <= 199) .or. (itype >= 280 .and. itype <= 299)
           end if     
        end if
        stnid_main(k) = adjustl(cstn(k))      ! removing the leading space(s)
!       if first blank was detected, set the following element(s) to space(s)
        stn_iloop: do i=1,7
           if (stnid_main(k)(i:i) == cblank) then
              stnid_main(k)(i+1:8) = cblank
              exit stn_iloop
           end if
        end do stn_iloop
        if (l_print_loc) then
           write(6,'(1x,A8,A1,A15,A10,A8,A4,A8,4x,I8.8,4x,I3,4x,L1)')              &
                adjustl(thisname), ':', 'setup'//adjustl(obsname),':ID Check:',        &
                adjustl(cstn(k)), '===>', stnid_main(k), k, itype, l_dupchk_2(k)
        end if
     end do stn_kloop

  else if ( i_dupobschk_enhanced <= 0 ) then
     l_dupchk_2(1:nobs) = .false.         ! No dup obs matching with station ID, only with location
  end if

  kloop: do k=1,nobs

!   Determine if pressure values must match for duplicate obs to be flagged in duplogic.
!   Not all variables have associated ipres values (e.g., cldch, vis).
!   (requires both ipres and skip_pres_check to be present)
!   if skip_pres_check=.true., then set apply_pres_k=.false. (and vice versa)
    if (present(skip_pres_check) .and. present(ipres)) then
       apply_pres_k = .not. skip_pres_check(k)
    else
       apply_pres_k = .false.
    end if

    lloop: do l=k+1,nobs

       diff_late = abs(data(ilate,k)-data(ilate,l))
       diff_lone = abs(data(ilone,k)-data(ilone,l))
       duplogic_1=diff_late<=epsdup .and.  &   !duplicate stations can have lat/lon specs
                  diff_lone<=epsdup            !differing by as much as epsdup (~0.005 deg)

       duplogic_2 = .false.                    ! initialised as no matching with station ID
       if (l_dupchk_2(k) .and. l_dupchk_2(l)) then
          duplogic_2=diff_late<=epsdup_2 .and.  & !station can appear as TAC station and BUFR station
                     diff_lone<=epsdup_2 .and.  & !with lat/lon specs differing by as much as epsdup_2 (~0.1 deg)
                     stnid_main(k)==stnid_main(l) !this logic addresses this situation, but only when the station ids
                                                  !are the same. when they are different, the duplicate obs will slip in
       end if

       if (apply_pres_k) then
          duplogic=(duplogic_1.or.duplogic_2).and.&
          data(ipres_loc,k) == data(ipres_loc,l) .and. &
          data(ier,k) < r1000 .and. data(ier,l) < r1000 .and. &
          muse(k) .and. muse(l)
       else
          duplogic=(duplogic_1.or.duplogic_2).and.&
          data(ier,k) < r1000 .and. data(ier,l) < r1000 .and. &
          muse(k) .and. muse(l)
       end if

       if (duplogic) then
          if(l_closeobs) then
!            if(abs(data(itime,k)-hr_offset)<abs(data(itime,l)-hr_offset)) then
             if(obtime_offset(k) < obtime_offset(l)) then
                 muse(l)=.false.
             else
                 muse(k)=.false.
                 exit lloop
             endif
          else
             tfact=min(one,abs(data(itime,k)-data(itime,l))/dfact1)
             dup(k)=dup(k)+one-tfact*tfact*(one-dfact)
             dup(l)=dup(l)+one-tfact*tfact*(one-dfact)
          endif
       end if
    end do lloop
  end do kloop

end subroutine dupcheck

end module dupcheckmod
