module shock_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_shock_generator

contains

   function make_shock_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_shock_actions
   end function make_shock_generator

   subroutine generate_shock_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      real(dp) :: rnd, jump, direction
      integer :: i, n

      call random_number(rnd)
      if (rnd > 0.05_dp) then
         allocate(actions(0))
         return
      end if

      call random_number(rnd)
      direction = merge(1.0_dp, -1.0_dp, rnd < 0.5_dp)
      call random_number(rnd)
      jump = 0.01_dp + rnd*0.03_dp
      price_anchor = price_anchor * (1.0_dp + direction*jump)

      n = 4
      allocate(actions(n))
      do i = 1, n
         actions(i)%kind = "add"
         if (direction > 0.0_dp) then
            actions(i)%side = "buy"
         else
            actions(i)%side = "sell"
         end if
         actions(i)%order_type = "market"
         actions(i)%quantity = 5
         actions(i)%timestamp = real(current_time_ms, dp)
      end do
   end subroutine generate_shock_actions

end module shock_generator_mod
