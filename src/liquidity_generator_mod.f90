module liquidity_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_liquidity_generator

contains

   function make_liquidity_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_liquidity_actions
   end function make_liquidity_generator

   subroutine generate_liquidity_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      integer :: n, i, quantity, idx
      real(dp) :: price_deviation, price, temp

      call random_number(temp)
      if (temp >= params%liquidity_shock_probability) then
         allocate(actions(0))
         return
      end if

      call random_number(temp)
      n = params%liquidity_shock_min_orders + int(temp*(params%liquidity_shock_max_orders - params%liquidity_shock_min_orders))
      if (n <= 0) then
         allocate(actions(0))
         return
      end if

      allocate(actions(2*n))
      idx = 0
      do i = 1, n
         call random_number(temp)
         quantity = params%liquidity_shock_min_qty + int(temp*params%liquidity_shock_qty_range)
         call random_number(temp)
         price_deviation = params%liquidity_shock_price_deviation_min + temp*params%liquidity_shock_price_deviation_range
         price = price_anchor * (1.0_dp + price_deviation)

         idx = idx + 1
         actions(idx)%kind = "add"
         actions(idx)%side = "buy"
         actions(idx)%order_type = "limit"
         actions(idx)%quantity = quantity
         actions(idx)%price = price
         actions(idx)%timestamp = real(current_time_ms, dp)

         idx = idx + 1
         actions(idx)%kind = "add"
         actions(idx)%side = "sell"
         actions(idx)%order_type = "limit"
         actions(idx)%quantity = quantity
         actions(idx)%price = price
         actions(idx)%timestamp = real(current_time_ms, dp)
      end do
   end subroutine generate_liquidity_actions

end module liquidity_generator_mod
