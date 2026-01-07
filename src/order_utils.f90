module order_utils
   use order_mod, only: Order
   use, intrinsic :: iso_fortran_env, only: dp => real64
   implicit none
   private
   public :: fill_order, cancel_order, modify_order, order_matches

contains

   subroutine fill_order(order_fill, fill_quantity)
      type(Order), intent(inout) :: order_fill
      integer, intent(in) :: fill_quantity

      if (fill_quantity <= 0) then
         error stop "Fill quantity must be positive."
      end if

      if (fill_quantity > order_fill%remaining_quantity) then
         error stop "Fill quantity exceeds remaining quantity."
      end if

      order_fill%remaining_quantity = order_fill%remaining_quantity - fill_quantity
      call order_fill%update_visibility()
   end subroutine fill_order

   subroutine cancel_order(order_cancel)
      type(Order), intent(inout) :: order_cancel

      order_cancel%remaining_quantity = 0
      call order_cancel%update_visibility()
   end subroutine cancel_order

   subroutine modify_order(order_modify, new_price, new_quantity, new_stop_price, new_peak)
      type(Order), intent(inout) :: order_modify
      real(dp), intent(in), optional :: new_price, new_stop_price
      integer, intent(in), optional :: new_quantity, new_peak

      if (present(new_price)) then
         if (trim(order_modify%order_type) == 'market') then
            error stop "Cannot set price for market orders."
         end if
         order_modify%price = new_price
      end if

      if (present(new_stop_price)) then
         if (trim(order_modify%order_type) /= 'stop') then
            error stop "Stop price can only be set for stop orders."
         end if
         order_modify%stop_price = new_stop_price
      end if

      if (present(new_quantity)) then
         if (new_quantity <= 0) then
            error stop "New quantity must be positive."
         end if
         if (new_quantity < order_modify%total_quantity - order_modify%remaining_quantity) then
            error stop "New quantity cannot be less than already filled quantity."
         end if

         order_modify%remaining_quantity = new_quantity - (order_modify%total_quantity - order_modify%remaining_quantity)
         order_modify%total_quantity = new_quantity
      end if

      if (present(new_peak)) then
         if (trim(order_modify%order_type) /= 'iceberg') then
            error stop "Peak can only be set for iceberg orders."
         end if
         if (new_peak <= 0) then
            error stop "Peak must be positive."
         end if
         order_modify%peak = new_peak
      end if

      call order_modify%update_visibility()
   end subroutine modify_order

   logical function order_matches(order_match, price_threshold, side_filter)
      type(Order), intent(in) :: order_match
      real(dp), intent(in) :: price_threshold
      character(len=*), intent(in), optional :: side_filter

      order_matches = .false.

      if (present(side_filter)) then
         if (trim(order_match%side) /= trim(side_filter)) return
      end if

      select case (trim(order_match%order_type))
       case ('market')
         order_matches = .true.
       case ('limit')
         if (trim(order_match%side) == 'buy') then
            order_matches = order_match%price >= price_threshold
         else
            order_matches = order_match%price <= price_threshold
         end if
       case ('stop')
         if (trim(order_match%side) == 'buy') then
            order_matches = price_threshold >= order_match%stop_price
         else
            order_matches = price_threshold <= order_match%stop_price
         end if
       case ('iceberg')
         if (trim(order_match%side) == 'buy') then
            order_matches = order_match%price >= price_threshold .and. order_match%visible_quantity > 0
         else
            order_matches = order_match%price <= price_threshold .and. order_match%visible_quantity > 0
         end if
      end select
   end function order_matches

end module order_utils
