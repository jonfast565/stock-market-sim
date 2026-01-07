module hft_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_hft_generator

contains

   function make_hft_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_hft_actions
   end function make_hft_generator

   subroutine generate_hft_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      integer :: n, i, quantity
      character(len=6) :: side
      real(dp) :: temp

      call random_number(temp)
      if (temp >= params%hft_burst_probability) then
         allocate(actions(0))
         return
      end if

      call random_number(temp)
      n = params%hft_burst_min_orders + int(temp*(params%hft_burst_max_orders - params%hft_burst_min_orders))
      if (n <= 0) then
         allocate(actions(0))
         return
      end if

      allocate(actions(n))
      do i = 1, n
         if (random_number_dp() < 0.5_dp) then
            side = "buy"
         else
            side = "sell"
         end if
         call random_number(temp)
         quantity = params%hft_burst_min_qty + int(temp*params%hft_burst_qty_range)

         actions(i)%kind = "add"
         actions(i)%side = side
         actions(i)%order_type = "market"
         actions(i)%quantity = quantity
         actions(i)%timestamp = real(current_time_ms, dp)
      end do
   end subroutine generate_hft_actions

   function random_number_dp() result(r)
      real(dp) :: r
      call random_number(r)
   end function random_number_dp

end module hft_generator_mod
