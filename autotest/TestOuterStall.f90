module TestOuterStall
  use KindModule, only: I4B, DP
  use testdrive, only: check, error_type, new_unittest, test_failed, &
                       to_string, unittest_type
  use OuterStallModule, only: outer_rate, outer_stalled
  implicit none
  private
  public :: collect_outerstall

  integer(I4B), parameter :: nwindow = 3
  integer(I4B), parameter :: kmax = 100
  real(DP), parameter :: dvclose = 0.01_DP

contains

  subroutine collect_outerstall(testsuite)
    type(unittest_type), allocatable, intent(out) :: testsuite(:)
    testsuite = [ &
                new_unittest("rate", test_rate), &
                new_unittest("converging_fast", test_converging_fast), &
                new_unittest("converging_slow", test_converging_slow), &
                new_unittest("too_slow", test_too_slow), &
                new_unittest("flat", test_flat), &
                new_unittest("diverging", test_diverging), &
                new_unittest("short_history", test_short_history), &
                new_unittest("off", test_off), &
                new_unittest("converged", test_converged), &
                new_unittest("zero_change", test_zero_change), &
                new_unittest("near_limit", test_near_limit), &
                new_unittest("sign", test_sign) &
                ]
  end subroutine collect_outerstall

  !> @brief Fill a history that falls by a constant rate from 1
  !<
  subroutine geometric(dvmax, rate)
    real(DP), dimension(:), intent(inout) :: dvmax
    real(DP), intent(in) :: rate
    integer(I4B) :: k
    do k = 1, size(dvmax)
      dvmax(k) = rate**(k - 1)
    end do
  end subroutine geometric

  !> @brief The rate is the mean reduction per iteration over the window
  !<
  subroutine test_rate(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(4) :: dvmax
    real(DP) :: rate
    dvmax = [1.0_DP, 5.0_DP, 0.1_DP, 0.125_DP]
    rate = outer_rate(dvmax, 4, nwindow)
    call check(error, abs(rate - 0.5_DP) < 1.0e-12_DP, &
               'rate '//to_string(rate))
    if (allocated(error)) return
    call check(error, outer_rate(dvmax, 3, nwindow) == 0.0_DP, &
               'rate without a full window')
  end subroutine test_rate

  !> @brief Newton-like convergence has not stalled
  !<
  subroutine test_converging_fast(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(6) :: dvmax
    integer(I4B) :: k
    call geometric(dvmax, 0.1_DP)
    do k = 1, size(dvmax)
      call check(error,.not. outer_stalled(dvmax, k, nwindow, kmax, dvclose), &
                 'fast convergence stalled at '//to_string(k))
      if (allocated(error)) return
    end do
  end subroutine test_converging_fast

  !> @brief A rate of 0.9 reaches the criterion well before kmax
  !<
  subroutine test_converging_slow(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(20) :: dvmax
    integer(I4B) :: k
    call geometric(dvmax, 0.9_DP)
    do k = 1, size(dvmax)
      call check(error,.not. outer_stalled(dvmax, k, nwindow, kmax, dvclose), &
                 'slow convergence stalled at '//to_string(k))
      if (allocated(error)) return
    end do
  end subroutine test_converging_slow

  !> @brief A rate of 0.99 cannot reach the criterion by kmax
  !<
  subroutine test_too_slow(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(5) :: dvmax
    call geometric(dvmax, 0.99_DP)
    call check(error, outer_stalled(dvmax, 4, nwindow, kmax, dvclose), &
               'rate of 0.99 not stalled')
  end subroutine test_too_slow

  !> @brief A change that does not fall has stalled once the window is full
  !<
  subroutine test_flat(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(5) :: dvmax
    integer(I4B) :: k
    do k = 1, size(dvmax)
      dvmax(k) = 1.0_DP
    end do
    do k = 1, nwindow
      call check(error,.not. outer_stalled(dvmax, k, nwindow, kmax, dvclose), &
                 'stalled before the window is full')
      if (allocated(error)) return
    end do
    call check(error, outer_stalled(dvmax, nwindow + 1, nwindow, kmax, &
                                    dvclose), 'flat change not stalled')
  end subroutine test_flat

  !> @brief A growing change has stalled
  !<
  subroutine test_diverging(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(5) :: dvmax
    dvmax = [1.0_DP, 0.5_DP, 2.0_DP, 4.0_DP, 8.0_DP]
    call check(error, outer_stalled(dvmax, 5, nwindow, kmax, dvclose), &
               'growing change not stalled')
  end subroutine test_diverging

  !> @brief Values after the current iteration are not used
  !<
  subroutine test_short_history(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(10) :: dvmax
    integer(I4B) :: k
    call geometric(dvmax, 0.1_DP)
    do k = 6, size(dvmax)
      dvmax(k) = 1.0e3_DP
    end do
    call check(error,.not. outer_stalled(dvmax, 5, nwindow, kmax, dvclose), &
               'later values used')
  end subroutine test_short_history

  !> @brief A window of zero turns the check off
  !<
  subroutine test_off(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(5) :: dvmax
    dvmax = [1.0_DP, 2.0_DP, 4.0_DP, 8.0_DP, 16.0_DP]
    call check(error,.not. outer_stalled(dvmax, 5, 0, kmax, dvclose), &
               'stalled with the check off')
  end subroutine test_off

  !> @brief A change at the criterion has not stalled, whatever the rate
  !<
  subroutine test_converged(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(4) :: dvmax
    dvmax = [0.001_DP, 0.002_DP, 0.004_DP, 0.008_DP]
    call check(error,.not. outer_stalled(dvmax, 4, nwindow, kmax, dvclose), &
               'converged change stalled')
  end subroutine test_converged

  !> @brief A zero change at the start of the window gives no rate
  !<
  subroutine test_zero_change(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(4) :: dvmax
    dvmax = [0.0_DP, 1.0_DP, 1.0_DP, 1.0_DP]
    call check(error,.not. outer_stalled(dvmax, 4, nwindow, kmax, dvclose), &
               'zero earlier change stalled')
  end subroutine test_zero_change

  !> @brief The same rate stalls only when few iterations are left
  !<
  subroutine test_near_limit(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(10) :: dvmax
    call geometric(dvmax, 0.5_DP)
    ! change 0.0078 at iteration 8 predicts 3.8e-6 at kmax = 20, 0.0078 at 9
    call check(error,.not. outer_stalled(dvmax, 8, nwindow, 20, 0.001_DP), &
               'stalled with 12 iterations left')
    if (allocated(error)) return
    call check(error, outer_stalled(dvmax, 8, nwindow, 9, 0.001_DP), &
               'not stalled with 1 iteration left')
  end subroutine test_near_limit

  !> @brief The sign of the change does not matter
  !<
  subroutine test_sign(error)
    type(error_type), allocatable, intent(out) :: error
    real(DP), dimension(4) :: dvmax
    dvmax = [-1.0_DP, 1.0_DP, -1.0_DP, 1.0_DP]
    call check(error, outer_stalled(dvmax, 4, nwindow, kmax, dvclose), &
               'oscillating sign not stalled')
  end subroutine test_sign

end module TestOuterStall
