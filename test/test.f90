program test_main
   use, intrinsic :: iso_fortran_env, only: error_unit, dp => real64, int64
   use parameters_mod
   use tick_data_mod
   use order_mod
   use order_array_utils
   use orderbook_mod
   implicit none

   integer :: failures

   failures = 0
   call run_test("parameters_init", test_parameters_init, failures)
   call run_test("tick_recorder", test_tick_recorder, failures)
   call run_test("order_visibility", test_order_visibility, failures)
   call run_test("sorted_inserts", test_sorted_inserts, failures)
   call run_test("orderbook_matching", test_orderbook_matching, failures)

   if (failures > 0) then
      write(error_unit,'(A,I0)') "Tests failed: ", failures
      stop 1
   end if

contains

   subroutine run_test(name, proc, failures)
      character(len=*), intent(in) :: name
      interface
         subroutine proc(ok)
            logical, intent(out) :: ok
         end subroutine proc
      end interface
      integer, intent(inout) :: failures
      logical :: ok

      call proc(ok)
      if (.not. ok) then
         failures = failures + 1
         write(error_unit,'(A)') "FAILED: "//trim(name)
      end if
   end subroutine run_test

   subroutine test_parameters_init(ok)
      logical, intent(out) :: ok
      type(MarketParams) :: p
      call p%initialize()
      ok = (p%ticker == "STKTST") .and. &
           (p%simulation_steps == 10000) .and. &
           (p%order_initial_capacity > 0) .and. &
           (p%order_expiration_ms > 0_int64)
   end subroutine test_parameters_init

   subroutine test_tick_recorder(ok)
      logical, intent(out) :: ok
      type(TickRecorder) :: rec
      call rec%record_tick(1_int64, 10.0_dp)
      call rec%record_tick(2_int64, 11.0_dp)
      ok = (rec%count == 2) .and. &
           (rec%ticks(1)%timestamp_ms == 1_int64) .and. &
           (rec%ticks(2)%price == 11.0_dp)
      call rec%cleanup()
      ok = ok .and. rec%count == 0 .and. rec%capacity == 0
   end subroutine test_tick_recorder

   subroutine test_order_visibility(ok)
      logical, intent(out) :: ok
      type(Order) :: o
      o = create_order(1, "buy", "iceberg", 10, 0.0_dp, price=100.0_dp, peak=3)
      ok = (o%visible_quantity == 3) .and. (o%hidden_quantity == 7)
      call o%update_visibility()
      ok = ok .and. (o%visible_quantity == 3)
   end subroutine test_order_visibility

   subroutine test_sorted_inserts(ok)
      logical, intent(out) :: ok
      type(Order), allocatable :: arr(:)
      integer :: count, capacity
      type(Order) :: o1, o2, o3

      count = 0
      capacity = 0
      o1 = create_order(1, "buy", "limit", 10, 0.0_dp, price=100.0_dp)
      o2 = create_order(2, "buy", "limit", 10, 0.0_dp, price=105.0_dp)
      o3 = create_order(3, "buy", "limit", 10, 0.0_dp, price=101.0_dp)
      call insert_order_sorted(arr, count, capacity, o1, 10, .true.)
      call insert_order_sorted(arr, count, capacity, o2, 10, .true.)
      call insert_order_sorted(arr, count, capacity, o3, 10, .true.)
      ok = (count == 3) .and. (arr(1)%price == 105.0_dp) .and. &
           (arr(2)%price == 101.0_dp) .and. (arr(3)%price == 100.0_dp)
   end subroutine test_sorted_inserts

   subroutine test_orderbook_matching(ok)
      logical, intent(out) :: ok
      type(MarketParams) :: params
      type(OrderBook) :: ob

      call params%initialize()
      call ob%initialize(params)

      call ob%add_order("buy", "limit", 10, params, price=101.0_dp)
      call ob%add_order("sell", "limit", 5, params, price=100.0_dp)

      ok = (ob%sell_limit_orders%count == 0) .and. &
           (ob%buy_limit_orders%count == 1) .and. &
           (ob%buy_limit_orders%orders(1)%remaining_quantity == 5) .and. &
           (abs(ob%last_trade_price - 100.0_dp) < 1.0e-6_dp)
   end subroutine test_orderbook_matching

end program test_main
