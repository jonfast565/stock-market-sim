module peg_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use orderbook_action_mod
   use book_action_types_mod
   implicit none
   private
   public :: make_peg_generator

contains

   function make_peg_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_peg_actions
      allocate(gen%state(1))
      gen%state%order_id = -1
      gen%state%quantity = 0   ! counter
   end function make_peg_generator

   subroutine generate_peg_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      real(dp) :: peg_px

      peg_px = ob%last_trade_price
      if (.not. allocated(state) .or. size(state) < 1) then
         if (allocated(state)) deallocate(state)
         allocate(state(1))
         state%order_id = -1
         state%quantity = 0
      end if

      allocate(actions(2))
      actions(1)%kind = "cancel"
      actions(1)%order_id = state(1)%order_id
      actions(1)%timestamp = real(current_time_ms, dp)

      actions(2)%kind = "add"
      if (peg_px < price_anchor) then
         actions(2)%side = "buy"
      else
         actions(2)%side = "sell"
      end if
      actions(2)%order_type = "limit"
      actions(2)%quantity = 5
      actions(2)%price = peg_px
      actions(2)%timestamp = real(current_time_ms, dp)
      actions(2)%order_id = 2000000 + state(1)%quantity
      state(1)%order_id = actions(2)%order_id
      state(1)%quantity = state(1)%quantity + 1
   end subroutine generate_peg_actions

end module peg_generator_mod
