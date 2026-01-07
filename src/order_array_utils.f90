module order_array_utils
   use, intrinsic :: iso_fortran_env, only: dp => real64
   use order_mod
   use utils
   implicit none
   private

   public :: append_order, merge_arrays, max_value, min_value, sum_quantities, &
      resize_array, remove_element, remove_order, sort_orders, append_order_generic, &
      insert_order_sorted

   interface append_order
      module procedure append_order_generic
   end interface

contains
   subroutine append_order_generic(order_array, count, capacity, new_order, max_capacity)
      type(Order), allocatable, intent(inout) :: order_array(:)
      integer, intent(inout) :: count, capacity
      type(Order), intent(in) :: new_order
      integer, intent(in) :: max_capacity

      if (.not. allocated(order_array)) then
         capacity = 1
         allocate(order_array(capacity))
         count = 0
      end if

      if (count >= capacity) then
         call resize_with_growth(order_array, capacity, max_capacity)
         if (capacity <= count) then
            error stop "Cannot expand order array beyond max_capacity."
         end if
      end if

      count = count + 1
      order_array(count) = new_order
   end subroutine append_order_generic

   subroutine insert_order_sorted(order_array, count, capacity, new_order, max_capacity, descending)
      type(Order), allocatable, intent(inout) :: order_array(:)
      integer, intent(inout) :: count, capacity
      type(Order), intent(in) :: new_order
      integer, intent(in) :: max_capacity
      logical, intent(in) :: descending
      integer :: i, insert_pos

      call append_order_generic(order_array, count, capacity, new_order, max_capacity)

      insert_pos = count
      i = count - 1
      do while (i >= 1)
         if (descending) then
            if (order_array(i)%price >= new_order%price) exit
         else
            if (order_array(i)%price <= new_order%price) exit
         end if
         order_array(i+1) = order_array(i)
         insert_pos = i
         i = i - 1
      end do
      order_array(insert_pos) = new_order
   end subroutine insert_order_sorted

   subroutine resize_with_growth(array, capacity, max_capacity)
      type(Order), allocatable, intent(inout) :: array(:)
      integer, intent(inout) :: capacity
      integer, intent(in) :: max_capacity
      type(Order), allocatable :: temp(:)
      integer :: new_capacity, current_size

      current_size = size(array)
      new_capacity = min(2 * current_size, max_capacity)

      if (new_capacity <= current_size) return

      allocate(temp(new_capacity))
      temp(1:current_size) = array(1:current_size)
      call move_alloc(temp, array)
      capacity = new_capacity
   end subroutine resize_with_growth

   function merge_arrays(arr1, arr2) result(merged)
      type(Order), intent(in) :: arr1(:), arr2(:)
      type(Order), allocatable :: merged(:)
      integer :: n1, n2

      n1 = size(arr1)
      n2 = size(arr2)

      allocate(merged(n1 + n2))

      if (n1 > 0) merged(1:n1) = arr1
      if (n2 > 0) merged(n1+1:n1+n2) = arr2
   end function merge_arrays

   function max_value(orders) result(max_val)
      type(Order), intent(in) :: orders(:)
      real(dp) :: max_val
      integer :: i

      if (size(orders) == 0) then
         max_val = 0.0_dp
         return
      end if

      max_val = orders(1)%price
      do i = 2, size(orders)
         max_val = max(max_val, orders(i)%price)
      end do
   end function max_value

   function min_value(orders) result(min_val)
      type(Order), intent(in) :: orders(:)
      real(dp) :: min_val
      integer :: i

      if (size(orders) == 0) then
         min_val = 0.0_dp
         return
      end if

      min_val = orders(1)%price
      do i = 2, size(orders)
         min_val = min(min_val, orders(i)%price)
      end do
   end function min_value

   function sum_quantities(orders) result(total)
      type(Order), intent(in) :: orders(:)
      integer :: total

      total = sum(orders%remaining_quantity)
   end function sum_quantities

   subroutine resize_array(arr, new_size)
      type(Order), allocatable, intent(inout) :: arr(:)
      integer, intent(in) :: new_size
      type(Order), allocatable :: temp(:)
      integer :: copy_size

      allocate(temp(new_size))

      if (allocated(arr)) then
         copy_size = min(size(arr), new_size)
         if (copy_size > 0) temp(1:copy_size) = arr(1:copy_size)
      end if

      call move_alloc(temp, arr)
   end subroutine resize_array

   subroutine remove_element(arr, count, pos)
      type(Order), intent(inout) :: arr(:)
      integer, intent(inout) :: count
      integer, intent(in) :: pos

      if (pos < 1 .or. pos > count) return

      if (pos < count) arr(pos:count-1) = arr(pos+1:count)
      count = count - 1
   end subroutine remove_element

   function find_order_index(order_array, count, order_id) result(idx)
      type(Order), intent(in) :: order_array(:)
      integer, intent(in) :: count, order_id
      integer :: idx, i

      idx = 0
      do i = 1, count
         if (order_array(i)%order_id == order_id) then
            idx = i
            exit
         end if
      end do
   end function find_order_index

   subroutine remove_order(order_array, count, order_id, found)
      type(Order), intent(inout) :: order_array(:)
      integer, intent(inout) :: count
      integer, intent(in) :: order_id
      logical, intent(out) :: found
      integer :: pos

      found = .false.
      pos = find_order_index(order_array, count, order_id)

      if (pos > 0) then
         found = .true.
         call remove_element(order_array, count, pos)
      end if
   end subroutine remove_order

   subroutine sort_orders(order_array, count, descending)
      type(Order), intent(inout) :: order_array(:)
      integer, intent(in) :: count
      logical, intent(in) :: descending
      integer :: i, j
      type(Order) :: temp

      if (count <= 1) return

      do i = 1, count-1
         do j = i+1, count
            if ((descending .and. order_array(i)%price < order_array(j)%price) .or. &
               (.not. descending .and. order_array(i)%price > order_array(j)%price)) then
               temp = order_array(i)
               order_array(i) = order_array(j)
               order_array(j) = temp
            end if
         end do
      end do
   end subroutine sort_orders

end module order_array_utils
