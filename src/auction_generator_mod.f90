module auction_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_auction_generator

contains

   function make_auction_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_auction_actions
   end function make_auction_generator

   subroutine generate_auction_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      integer :: minute_of_day, total_minutes, window
      real(dp) :: rnd, price_spread, base_qty, price
      integer :: i, n, idx
      logical :: active

      total_minutes = params%market_close_min - params%market_open_min
      total_minutes = params%market_close_min - params%market_open_min
      minute_of_day = params%market_open_min + mod(int((current_time_ms - params%start_time) / &
         int(params%sim_step_seconds*1000.0_dp, int64)), total_minutes)
      window = 5
      active = (minute_of_day - params%market_open_min < window) .or. (params%market_close_min - minute_of_day <= window)
      if (.not. active) then
         allocate(actions(0))
         return
      end if

      n = 6
      allocate(actions(n))
      price_spread = params%tick_size * 3.0_dp
      base_qty = 10.0_dp
      idx = 0
      do i = 1, n/2
         idx = idx + 1
         price = price_anchor * (1.0_dp - price_spread * real(i,dp))
         actions(idx)%kind = "add"
         actions(idx)%side = "buy"
         actions(idx)%order_type = "limit"
         actions(idx)%quantity = max(1,int(base_qty))
         actions(idx)%price = price
         actions(idx)%timestamp = real(current_time_ms, dp)
      end do
      do i = 1, n/2
         idx = idx + 1
         price = price_anchor * (1.0_dp + price_spread * real(i,dp))
         actions(idx)%kind = "add"
         actions(idx)%side = "sell"
         actions(idx)%order_type = "limit"
         actions(idx)%quantity = max(1,int(base_qty))
         actions(idx)%price = price
         actions(idx)%timestamp = real(current_time_ms, dp)
      end do
   end subroutine generate_auction_actions

end module auction_generator_mod
