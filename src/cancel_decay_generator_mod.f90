module cancel_decay_generator_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use orderbook_mod
   use parameters_mod
   use book_action_types_mod
   use orderbook_action_mod
   implicit none
   private
   public :: make_cancel_decay_generator

contains

   function make_cancel_decay_generator() result(gen)
      type(BookActionGenerator) :: gen
      gen%generate => generate_cancel_actions
   end function make_cancel_decay_generator

   subroutine generate_cancel_actions(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable, intent(inout) :: state(:)
      integer :: max_cancels, i, idx
      real(dp) :: rnd

      call random_number(rnd)
      if (rnd > 0.3_dp) then
         allocate(actions(0))
         return
      end if

      max_cancels = 2
      allocate(actions(2 + 2*max_cancels))
      idx = 0

      if (ob%buy_limit_orders%count > 0) then
         idx = idx + 1
         actions(idx)%kind = "cancel"
         actions(idx)%order_id = ob%buy_limit_orders%orders(1)%order_id
         actions(idx)%timestamp = real(current_time_ms, dp)
      end if

      if (ob%sell_limit_orders%count > 0) then
         idx = idx + 1
         actions(idx)%kind = "cancel"
         actions(idx)%order_id = ob%sell_limit_orders%orders(1)%order_id
         actions(idx)%timestamp = real(current_time_ms, dp)
      end if

      do i = 1, max_cancels
         call random_number(rnd)
         if (rnd < 0.5_dp .and. ob%buy_limit_orders%count >= i) then
            idx = idx + 1
            actions(idx)%kind = "cancel"
            actions(idx)%order_id = ob%buy_limit_orders%orders(i)%order_id
            actions(idx)%timestamp = real(current_time_ms, dp)
         end if
         call random_number(rnd)
         if (rnd < 0.5_dp .and. ob%sell_limit_orders%count >= i) then
            idx = idx + 1
            actions(idx)%kind = "cancel"
            actions(idx)%order_id = ob%sell_limit_orders%orders(i)%order_id
            actions(idx)%timestamp = real(current_time_ms, dp)
         end if
      end do

      if (idx <= 0) then
         deallocate(actions)
         allocate(actions(0))
      else if (idx < size(actions)) then
         actions = actions(1:idx)
      end if
   end subroutine generate_cancel_actions

end module cancel_decay_generator_mod
