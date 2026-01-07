module stop_trigger_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use orderbook_mod
   use parameters_mod
   use book_action_types_mod
   use orderbook_action_mod
   implicit none
   private
   public :: make_stop_trigger_generator

contains

   function make_stop_trigger_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_stop_actions
   end function make_stop_trigger_generator

   subroutine generate_stop_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      integer :: i, n, idx
      logical :: triggered

      n = ob%stop_orders%count
      if (n <= 0) then
         allocate(actions(0))
         return
      end if

      allocate(actions(2*n))
      idx = 0
      do i = 1, n
         triggered = .false.
         if (trim(ob%stop_orders%orders(i)%side) == 'buy') then
            triggered = ob%last_trade_price >= ob%stop_orders%orders(i)%stop_price
         else
            triggered = ob%last_trade_price <= ob%stop_orders%orders(i)%stop_price
         end if
         if (.not. triggered) cycle
         idx = idx + 1
         actions(idx)%kind = "add"
         actions(idx)%side = ob%stop_orders%orders(i)%side
         actions(idx)%order_type = "market"
         actions(idx)%quantity = ob%stop_orders%orders(i)%remaining_quantity
         actions(idx)%timestamp = real(current_time_ms, dp)

         idx = idx + 1
         actions(idx)%kind = "cancel"
         actions(idx)%order_id = ob%stop_orders%orders(i)%order_id
         actions(idx)%timestamp = real(current_time_ms, dp)
      end do

      if (idx < size(actions)) actions = actions(1:idx)
   end subroutine generate_stop_actions

end module stop_trigger_generator_mod
