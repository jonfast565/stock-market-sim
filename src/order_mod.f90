module order_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64
   implicit none
   private
   public :: Order, create_order, is_valid_order_type, is_valid_side

   type :: Order
      integer         :: order_id
      character(len=6):: side
      character(len=7):: order_type
      real(dp)        :: timestamp
      integer         :: total_quantity
      integer         :: remaining_quantity
      real(dp)        :: price
      real(dp)        :: stop_price
      integer         :: peak
      integer         :: visible_quantity
      integer         :: hidden_quantity
      integer         :: actor_id = -1
   contains
      procedure :: update_visibility => update_order_visibility
   end type Order

   character(len=*), parameter :: VALID_SIDES(2) = [character(len=4) :: "buy", "sell"]
   character(len=*), parameter :: VALID_ORDER_TYPES(4) = [character(len=7) :: "market", "limit", "stop", "iceberg"]

contains

   logical function is_valid_side(side)
      character(len=*), intent(in) :: side
      integer :: i

      is_valid_side = .false.
      do i = 1, size(VALID_SIDES)
         if (trim(side) == trim(VALID_SIDES(i))) then
            is_valid_side = .true.
            exit
         end if
      end do
   end function is_valid_side

   logical function is_valid_order_type(order_type)
      character(len=*), intent(in) :: order_type
      integer :: i

      is_valid_order_type = .false.
      do i = 1, size(VALID_ORDER_TYPES)
         if (trim(order_type) == trim(VALID_ORDER_TYPES(i))) then
            is_valid_order_type = .true.
            exit
         end if
      end do
   end function is_valid_order_type

   subroutine update_order_visibility(this)
      class(Order), intent(inout) :: this

      if (trim(this%order_type) == 'iceberg' .and. this%peak > 0) then
         if (this%remaining_quantity <= this%peak) then
            this%visible_quantity = this%remaining_quantity
            this%hidden_quantity = 0
         else
            this%visible_quantity = this%peak
            this%hidden_quantity = this%remaining_quantity - this%peak
         end if
      else
         this%visible_quantity = this%remaining_quantity
         this%hidden_quantity = 0
      end if
   end subroutine update_order_visibility

   function create_order(order_id, side, order_type, quantity, timestamp, price, stop_price, peak, actor_id) result(new_order)
      integer, intent(in)         :: order_id
      character(len=*), intent(in):: side
      character(len=*), intent(in):: order_type
      integer, intent(in)         :: quantity
      real(dp), intent(in)        :: timestamp
      real(dp), intent(in), optional :: price
      real(dp), intent(in), optional :: stop_price
      integer, intent(in), optional :: peak
      integer, intent(in), optional :: actor_id
      type(Order) :: new_order

      if (.not. is_valid_side(side)) then
         error stop "Invalid order side. Must be 'buy' or 'sell'."
      end if

      if (.not. is_valid_order_type(order_type)) then
         error stop "Invalid order type. Must be 'market', 'limit', 'stop', or 'iceberg'."
      end if

      if (quantity <= 0) then
         error stop "Order quantity must be positive."
      end if

      if ((trim(order_type) == 'limit' .or. trim(order_type) == 'iceberg') .and. .not. present(price)) then
         error stop "Price must be provided for limit and iceberg orders."
      end if

      if (trim(order_type) == 'stop' .and. .not. present(stop_price)) then
         error stop "Stop price must be provided for stop orders."
      end if

      if (trim(order_type) == 'iceberg') then
         if (.not. present(peak)) then
            error stop "Valid peak value must be provided for iceberg orders."
         else if (peak <= 0) then
            error stop "Valid peak value must be provided for iceberg orders."
         end if
      end if

      new_order%order_id = order_id
      new_order%side = trim(side)
      new_order%order_type = trim(order_type)
      new_order%timestamp = timestamp
      new_order%total_quantity = quantity
      new_order%remaining_quantity = quantity
      new_order%price = 0.0_dp
      if (present(price)) new_order%price = price
      new_order%stop_price = 0.0_dp
      if (present(stop_price)) new_order%stop_price = stop_price
      new_order%peak = 0
      if (present(peak)) new_order%peak = peak
      new_order%actor_id = -1
      if (present(actor_id)) new_order%actor_id = actor_id
      call new_order%update_visibility()
   end function create_order

end module order_mod
