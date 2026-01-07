module orderbook_action_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use orderbook_mod
   use parameters_mod
   use book_action_types_mod
   implicit none
   private
   public :: BookActionGenerator, generate_actions_iface

   abstract interface
      subroutine generate_actions_iface(ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions, state)
         import :: OrderBook, MarketParams, BookAction, dp, int64
         type(OrderBook), intent(in) :: ob
         type(MarketParams), intent(in) :: params
         integer(int64), intent(in) :: current_time_ms
         real(dp), intent(inout) :: price_anchor
         real(dp), intent(in) :: sentiment
         real(dp), intent(in) :: vol_multiplier
         type(BookAction), allocatable, intent(out) :: actions(:)
         type(BookAction), allocatable, intent(inout) :: state(:)
      end subroutine generate_actions_iface
   end interface

   type :: BookActionGenerator
      procedure(generate_actions_iface), pointer, nopass :: generate => null()
      type(BookAction), allocatable :: state(:)
   end type BookActionGenerator

end module orderbook_action_mod
