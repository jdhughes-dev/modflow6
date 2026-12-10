!> @brief Detect outer (nonlinear) iterations that will not converge
!!
!! The rate of convergence is estimated from the largest dependent-variable
!! change over the last few outer iterations, and used to predict the change
!! at the maximum number of outer iterations (Hairer and Wanner, 1996,
!! section IV.8).
!<
module OuterStallModule

  use KindModule, only: DP, I4B, LGP
  use ConstantsModule, only: DZERO, DONE

  implicit none
  private

  public :: outer_rate
  public :: outer_stalled

contains

  !> @brief Mean rate of convergence over the last nwindow outer iterations
  !!
  !! Returns zero when there are too few iterations or the earlier change is
  !! zero.
  !<
  pure function outer_rate(dvmax, kiter, nwindow) result(rate)
    real(DP), dimension(:), intent(in) :: dvmax !< largest change for each outer iteration
    integer(I4B), intent(in) :: kiter !< current outer iteration
    integer(I4B), intent(in) :: nwindow !< number of outer iterations in the window
    real(DP) :: rate
    real(DP) :: d0
    real(DP) :: d1

    rate = DZERO
    if (nwindow < 1 .or. kiter <= nwindow) return
    d0 = abs(dvmax(kiter - nwindow))
    d1 = abs(dvmax(kiter))
    if (d0 > DZERO) then
      rate = (d1 / d0)**(DONE / real(nwindow, DP))
    end if
  end function outer_rate

  !> @brief Determine if the outer iterations will not converge
  !!
  !! The iterations have stalled when the rate is one or more, or when the
  !! change predicted at outer iteration kmax exceeds the closure criterion.
  !<
  pure function outer_stalled(dvmax, kiter, nwindow, kmax, dvclose) &
    result(stalled)
    real(DP), dimension(:), intent(in) :: dvmax !< largest change for each outer iteration
    integer(I4B), intent(in) :: kiter !< current outer iteration
    integer(I4B), intent(in) :: nwindow !< number of outer iterations in the window
    integer(I4B), intent(in) :: kmax !< maximum number of outer iterations
    real(DP), intent(in) :: dvclose !< dependent-variable closure criterion
    logical(LGP) :: stalled
    real(DP) :: rate
    real(DP) :: dpred

    stalled = .false.
    if (nwindow < 1 .or. kiter <= nwindow) return
    if (abs(dvmax(kiter)) <= dvclose) return
    rate = outer_rate(dvmax, kiter, nwindow)
    if (rate >= DONE) then
      stalled = .true.
    else if (rate > DZERO) then
      dpred = abs(dvmax(kiter)) * rate**(kmax - kiter) / (DONE - rate)
      stalled = dpred > dvclose
    end if
  end function outer_stalled

end module OuterStallModule
