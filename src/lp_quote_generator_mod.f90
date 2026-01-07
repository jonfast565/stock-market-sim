module lp_quote_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_lp_quote_generator

contains

   function make_lp_quote_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_lp_actions
      allocate(gen%state(2))
      gen%state%order_id = -1
      gen%state%quantity = 0   ! use as counter
   end function make_lp_quote_generator

   subroutine generate_lp_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      real(dp) :: spread, bid_px, ask_px, size_scale
      integer :: next_id

      spread = params%tick_size * 5.0_dp * vol_multiplier
      size_scale = 5.0_dp
      bid_px = price_anchor * (1.0_dp - spread)
      ask_px = price_anchor * (1.0_dp + spread)

      if (.not. allocated(state) .or. size(state) < 2) then
         if (allocated(state)) deallocate(state)
         allocate(state(2))
         state%order_id = -1
         state%quantity = 0
      end if

      allocate(actions(4))
      actions(1)%kind = "cancel"
      actions(1)%order_id = state(1)%order_id
      actions(1)%timestamp = real(current_time_ms, dp)

      actions(2)%kind = "cancel"
      actions(2)%order_id = state(2)%order_id
      actions(2)%timestamp = real(current_time_ms, dp)

      next_id = 1000000 + state(1)%quantity*2
      state(1)%quantity = state(1)%quantity + 1
      actions(1)%kind = "add"
      actions(1)%side = "buy"
      actions(1)%order_type = "limit"
      actions(1)%quantity = max(1, int(size_scale))
      actions(1)%price = bid_px
      actions(1)%timestamp = real(current_time_ms, dp)
      actions(1)%order_id = next_id
      state(1)%order_id = next_id

      actions(2)%kind = "add"
      actions(2)%side = "sell"
      actions(2)%order_type = "limit"
      actions(2)%quantity = max(1, int(size_scale))
      actions(2)%price = ask_px
      actions(2)%timestamp = real(current_time_ms, dp)
      actions(2)%order_id = next_id + 1
      state(2)%order_id = next_id + 1
   end subroutine generate_lp_actions

end module lp_quote_generator_mod
