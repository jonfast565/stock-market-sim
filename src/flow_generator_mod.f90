module flow_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_flow_generator

contains

   function make_flow_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_flow_actions
   end function make_flow_generator

   subroutine generate_flow_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      character(len=7) :: order_type
      character(len=6) :: side
      integer :: quantity
      real(dp) :: price, price_deviation, rnd

      allocate(actions(1))

      call random_number(rnd)
      if (rnd < params%p_limit) then
         order_type = "limit"
      else if (rnd < params%p_limit + params%p_market) then
         order_type = "market"
      else if (rnd < params%p_limit + params%p_market + params%p_stop) then
         order_type = "stop"
      else
         order_type = "iceberg"
      end if

      if (random_number_dp() < (params%side_bias_base + sentiment * params%side_bias_sentiment_factor)) then
         side = "buy"
      else
         side = "sell"
      end if

      call random_number(rnd)
      quantity = 5 + int(rnd*16)

      actions(1)%kind = "add"
      actions(1)%side = side
      actions(1)%order_type = order_type
      actions(1)%quantity = quantity
      actions(1)%timestamp = real(current_time_ms, dp)

      if (order_type == "limit" .or. order_type == "iceberg") then
         call random_number(rnd)
         price_deviation = params%limit_price_deviation_min + rnd * &
            (params%limit_price_deviation_max - params%limit_price_deviation_min)
         price_deviation = price_deviation * vol_multiplier
         price = price_anchor * (1.0_dp + price_deviation)
         actions(1)%price = price
         if (order_type == "iceberg") then
            call random_number(rnd)
            actions(1)%peak = 1 + int(rnd*real(quantity,dp))
         end if
      else if (order_type == "stop") then
         if (side == "buy") then
            actions(1)%stop_price = ob%last_trade_price * params%stop_order_multiplier_buy
         else
            actions(1)%stop_price = ob%last_trade_price * params%stop_order_multiplier_sell
         end if
      end if
   end subroutine generate_flow_actions

   function random_number_dp() result(r)
      real(dp) :: r
      call random_number(r)
   end function random_number_dp

end module flow_generator_mod
