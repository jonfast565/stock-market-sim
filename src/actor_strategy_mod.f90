module actor_strategy_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use book_action_types_mod
   use actor_types_mod
   implicit none
   private
   public :: generate_strategy_actions

contains

   subroutine generate_strategy_actions(strategy_id, actor_id, ob, params, current_time_ms, price_anchor, &
      sentiment, vol_multiplier, actions)
      integer, intent(in) :: strategy_id
      integer, intent(in) :: actor_id
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)

      select case (strategy_id)
      case (STRATEGY_FLOW)
         call generate_flow_like_actions(actor_id, ob, params, current_time_ms, price_anchor, sentiment, &
            vol_multiplier, actions)
      case (STRATEGY_HFT)
         call generate_hft_like_actions(actor_id, params, current_time_ms, actions)
      case (STRATEGY_LIQUIDITY)
         call generate_liquidity_like_actions(actor_id, params, current_time_ms, price_anchor, vol_multiplier, actions)
      case default
         allocate(actions(0))
      end select
   end subroutine generate_strategy_actions

   subroutine generate_flow_like_actions(actor_id, ob, params, current_time_ms, price_anchor, sentiment, &
      vol_multiplier, actions)
      integer, intent(in) :: actor_id
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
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
      actions(1)%actor_id = actor_id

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
   end subroutine generate_flow_like_actions

   subroutine generate_hft_like_actions(actor_id, params, current_time_ms, actions)
      integer, intent(in) :: actor_id
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      type(BookAction), allocatable, intent(out) :: actions(:)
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
         actions(i)%actor_id = actor_id
      end do
   end subroutine generate_hft_like_actions

   subroutine generate_liquidity_like_actions(actor_id, params, current_time_ms, price_anchor, vol_multiplier, actions)
      integer, intent(in) :: actor_id
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      character(len=6) :: side
      integer :: quantity
      real(dp) :: price_deviation, price, rnd

      allocate(actions(1))
      call random_number(rnd)
      if (rnd < 0.5_dp) then
         side = "buy"
      else
         side = "sell"
      end if

      call random_number(rnd)
      quantity = 1 + int(rnd*20)
      call random_number(rnd)
      price_deviation = params%limit_price_deviation_min + rnd * &
         (params%limit_price_deviation_max - params%limit_price_deviation_min)
      price_deviation = price_deviation * vol_multiplier
      price = price_anchor * (1.0_dp + price_deviation)

      actions(1)%kind = "add"
      actions(1)%side = side
      actions(1)%order_type = "limit"
      actions(1)%quantity = quantity
      actions(1)%price = price
      actions(1)%timestamp = real(current_time_ms, dp)
      actions(1)%actor_id = actor_id
   end subroutine generate_liquidity_like_actions

   function random_number_dp() result(r)
      real(dp) :: r
      call random_number(r)
   end function random_number_dp

end module actor_strategy_mod
