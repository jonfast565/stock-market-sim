module orderbook_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use book_action_types_mod
   use order_mod
   use order_utils
   use order_array_utils
   use utils
   implicit none
   private
   public :: OrderBook, OrderCollection, Trade

   type :: OrderCollection
      type(Order), allocatable :: orders(:)
      integer :: count = 0
      integer :: capacity = 0
   end type OrderCollection

   type :: Trade
      integer(int64) :: timestamp_ms = 0
      integer :: quantity = 0
      real(dp) :: price = 0.0_dp
      integer :: buy_order_id = -1
      integer :: sell_order_id = -1
      integer :: buy_actor_id = -1
      integer :: sell_actor_id = -1
   end type Trade

   type :: OrderBook
      type(OrderCollection) :: buy_limit_orders
      type(OrderCollection) :: sell_limit_orders
      type(OrderCollection) :: buy_market_orders
      type(OrderCollection) :: sell_market_orders
      type(OrderCollection) :: stop_orders

      real(dp) :: last_trade_price = 100.0_dp
      integer  :: order_count = 0
   contains
      procedure :: initialize         => initialize_orderbook
      procedure :: add_order          => add_order_proc
      procedure :: cancel_order       => cancel_order_proc
      procedure :: trigger_stop_orders=> trigger_stop_orders_proc
      procedure :: pro_rata_allocation=> pro_rata_allocation_proc
      procedure :: match_market_orders=> match_market_orders_proc
      procedure :: match_limit_orders => match_limit_orders_proc
      procedure :: run_auction        => run_auction_proc
      procedure :: display_book       => display_book_proc
      procedure :: cleanup            => cleanup_orderbook
      procedure :: cleanup_expired_orders => cleanup_expired_orders
      procedure :: get_depth_snapshot => get_depth_snapshot_proc
      procedure :: apply_actions      => apply_actions_proc
      procedure :: cancel_orders_by_actor => cancel_orders_by_actor_proc
   end type OrderBook

contains
   subroutine initialize_collection(collection, initial_capacity)
      type(OrderCollection), intent(inout) :: collection
      integer, intent(in) :: initial_capacity

      allocate(collection%orders(initial_capacity))
      collection%count = 0
      collection%capacity = initial_capacity
   end subroutine initialize_collection

   subroutine initialize_orderbook(this, params)
      class(OrderBook), intent(inout) :: this
      type(MarketParams), intent(in) :: params

      call initialize_collection(this%buy_limit_orders, params%order_initial_capacity)
      call initialize_collection(this%sell_limit_orders, params%order_initial_capacity)
      call initialize_collection(this%buy_market_orders, params%order_initial_capacity)
      call initialize_collection(this%sell_market_orders, params%order_initial_capacity)
      call initialize_collection(this%stop_orders, params%order_initial_capacity)

      this%last_trade_price = 100.0_dp
      this%order_count = 0
   end subroutine initialize_orderbook

   subroutine append_to_collection(collection, new_order, max_capacity)
      type(OrderCollection), intent(inout) :: collection
      type(Order), intent(in) :: new_order
      integer, intent(in) :: max_capacity

      call append_order_generic(collection%orders, collection%count, collection%capacity, &
         new_order, max_capacity)
   end subroutine append_to_collection

   subroutine append_sorted_to_collection(collection, new_order, max_capacity, descending)
      type(OrderCollection), intent(inout) :: collection
      type(Order), intent(in) :: new_order
      integer, intent(in) :: max_capacity
      logical, intent(in) :: descending

      call insert_order_sorted(collection%orders, collection%count, collection%capacity, &
         new_order, max_capacity, descending)
   end subroutine append_sorted_to_collection

   subroutine add_order_proc(this, side, order_type, quantity, params, price, stop_price, peak, order_time, actor_id)
      class(OrderBook), intent(inout) :: this
      character(len=*), intent(in) :: side, order_type
      integer, intent(in) :: quantity
      type(MarketParams), intent(in) :: params
      real(dp), intent(in), optional :: price
      real(dp), intent(in), optional :: stop_price
      integer, intent(in), optional :: peak
      real(dp), intent(in), optional :: order_time
      integer, intent(in), optional :: actor_id
      if (present(actor_id)) then
         call add_order_with_id(this, side, order_type, quantity, params, price, stop_price, peak, order_time, &
            actor_id=actor_id)
      else
         call add_order_with_id(this, side, order_type, quantity, params, price, stop_price, peak, order_time)
      end if
   end subroutine add_order_proc

   subroutine add_order_with_id(this, side, order_type, quantity, params, price, stop_price, peak, order_time, &
      assigned_id, actor_id, trades)
      class(OrderBook), intent(inout) :: this
      character(len=*), intent(in) :: side, order_type
      integer, intent(in) :: quantity
      type(MarketParams), intent(in) :: params
      real(dp), intent(in), optional :: price
      real(dp), intent(in), optional :: stop_price
      integer, intent(in), optional :: peak
      real(dp), intent(in), optional :: order_time
      integer, intent(in), optional :: assigned_id
      integer, intent(in), optional :: actor_id
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      type(Order) :: new_order
      real(dp) :: order_price
      real(dp) :: current_time
      integer :: local_id
      integer :: local_actor_id
      integer(int64) :: timestamp_ms

      if (.not. is_valid_side(side)) return
      if (.not. is_valid_order_type(order_type)) return

      current_time = real(this%order_count, dp)
      if (present(order_time)) current_time = order_time
      timestamp_ms = int(current_time, int64)
      local_actor_id = -1
      if (present(actor_id)) local_actor_id = actor_id
      if (present(assigned_id)) then
         local_id = assigned_id
      else
         local_id = this%order_count
      end if
      if (local_id + 1 > this%order_count) this%order_count = local_id + 1

      if ((trim(order_type) == 'limit' .or. trim(order_type) == 'iceberg') .and. present(price)) then
         order_price = nint(price / params%tick_size) * params%tick_size
      else
         order_price = 0.0_dp
         if (present(price)) order_price = price
      end if

      if (present(peak)) then
         if (present(stop_price)) then
            new_order = create_order(local_id, side, order_type, quantity, current_time, &
               order_price, stop_price, peak, actor_id=local_actor_id)
         else
            new_order = create_order(local_id, side, order_type, quantity, current_time, &
               order_price, peak=peak, actor_id=local_actor_id)
         end if
      else
         if (present(stop_price)) then
            new_order = create_order(local_id, side, order_type, quantity, current_time, &
               order_price, stop_price, actor_id=local_actor_id)
         else
            new_order = create_order(local_id, side, order_type, quantity, current_time, &
               order_price, actor_id=local_actor_id)
         end if
      endif

      if (trim(order_type) == 'market') then
         if (trim(side) == 'buy') then
            call append_to_collection(this%buy_market_orders, new_order, params%order_max_capacity)
         else
            call append_to_collection(this%sell_market_orders, new_order, params%order_max_capacity)
         end if
         if (present(trades)) then
            call this%match_market_orders(trades=trades, timestamp_ms=timestamp_ms)
         else
            call this%match_market_orders()
         end if

      else if (trim(order_type) == 'limit' .or. trim(order_type) == 'iceberg') then
         if (trim(side) == 'buy') then
            call append_sorted_to_collection(this%buy_limit_orders, new_order, params%order_max_capacity, .true.)
         else
            call append_sorted_to_collection(this%sell_limit_orders, new_order, params%order_max_capacity, .false.)
         end if
         if (present(trades)) then
            call this%match_limit_orders(trades=trades, timestamp_ms=timestamp_ms)
         else
            call this%match_limit_orders()
         end if

      else if (trim(order_type) == 'stop') then
         call append_to_collection(this%stop_orders, new_order, params%order_max_capacity)
      end if

      call this%trigger_stop_orders()
   end subroutine add_order_with_id

   subroutine remove_from_collection(collection, order_id, found)
      type(OrderCollection), intent(inout) :: collection
      integer, intent(in) :: order_id
      logical, intent(inout) :: found

      call remove_order(collection%orders, collection%count, order_id, found)
   end subroutine remove_from_collection

   subroutine cancel_order_proc(this, order_id)
      class(OrderBook), intent(inout) :: this
      integer, intent(in) :: order_id
      logical :: found_flag

      if (order_id < 0) return
      found_flag = .false.

      call remove_from_collection(this%buy_limit_orders, order_id, found_flag)
      if (.not. found_flag) call remove_from_collection(this%sell_limit_orders, order_id, found_flag)
      if (.not. found_flag) call remove_from_collection(this%buy_market_orders, order_id, found_flag)
      if (.not. found_flag) call remove_from_collection(this%sell_market_orders, order_id, found_flag)
      if (.not. found_flag) call remove_from_collection(this%stop_orders, order_id, found_flag)
   end subroutine cancel_order_proc

   subroutine cancel_orders_by_actor_proc(this, actor_id)
      class(OrderBook), intent(inout) :: this
      integer, intent(in) :: actor_id

      call remove_orders_by_actor(this%buy_limit_orders, actor_id)
      call remove_orders_by_actor(this%sell_limit_orders, actor_id)
      call remove_orders_by_actor(this%buy_market_orders, actor_id)
      call remove_orders_by_actor(this%sell_market_orders, actor_id)
      call remove_orders_by_actor(this%stop_orders, actor_id)
   end subroutine cancel_orders_by_actor_proc

   subroutine remove_orders_by_actor(collection, actor_id)
      type(OrderCollection), intent(inout) :: collection
      integer, intent(in) :: actor_id
      integer :: i

      i = 1
      do while (i <= collection%count)
         if (collection%orders(i)%actor_id == actor_id) then
            call remove_element(collection%orders, collection%count, i)
         else
            i = i + 1
         end if
      end do
   end subroutine remove_orders_by_actor

   subroutine trigger_stop_orders_proc(this)
      class(OrderBook), intent(inout) :: this
      integer :: i
      i = 1

      do while (i <= this%stop_orders%count)
         if (trim(this%stop_orders%orders(i)%side) == 'buy' .and. &
            this%last_trade_price >= this%stop_orders%orders(i)%stop_price) then

            call append_to_collection(this%buy_market_orders, this%stop_orders%orders(i), huge(0))
            call remove_element(this%stop_orders%orders, this%stop_orders%count, i)

         else if (trim(this%stop_orders%orders(i)%side) == 'sell' .and. &
            this%last_trade_price <= this%stop_orders%orders(i)%stop_price) then

            call append_to_collection(this%sell_market_orders, this%stop_orders%orders(i), huge(0))
            call remove_element(this%stop_orders%orders, this%stop_orders%count, i)

         else
            i = i + 1
         end if
      end do
   end subroutine trigger_stop_orders_proc

   function pro_rata_allocation_proc(this, total_qty, orders, count) result(allocations)
      class(OrderBook), intent(in) :: this
      integer, intent(in) :: total_qty
      type(Order), allocatable, intent(in) :: orders(:)
      integer, intent(in) :: count
      integer, allocatable :: allocations(:,:)
      integer :: i, n
      real(dp) :: total_available, ratio
      integer :: allocated, remaining_qty

      n = count
      if (n == 0) then
         allocate(allocations(0,0))
         return
      end if

      allocate(allocations(n,2))
      total_available = 0.0_dp

      do i = 1, n
         total_available = total_available + real(orders(i)%visible_quantity, dp)
      end do

      remaining_qty = total_qty

      do i = 1, n
         if (total_available > 0.0_dp) then
            ratio = real(orders(i)%visible_quantity, dp) / total_available
         else
            ratio = 0.0_dp
         end if

         allocated = int(total_qty * ratio)
         if (allocated > orders(i)%visible_quantity) allocated = orders(i)%visible_quantity

         allocations(i,1) = orders(i)%order_id
         allocations(i,2) = allocated
         remaining_qty = remaining_qty - allocated
      end do

      i = 1
      do while (remaining_qty > 0 .and. i <= n)
         if (allocations(i,2) < orders(i)%visible_quantity) then
            allocations(i,2) = allocations(i,2) + 1
            remaining_qty = remaining_qty - 1
         end if
         i = i + 1
         if (i > n) i = 1
      end do
   end function pro_rata_allocation_proc

   subroutine match_market_side(market_orders, limit_orders, last_trade_price, progressed, trades, timestamp_ms)
      type(OrderCollection), intent(inout) :: market_orders
      type(OrderCollection), intent(inout) :: limit_orders
      real(dp), intent(inout) :: last_trade_price
      logical, intent(out) :: progressed
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer(int64), intent(in), optional :: timestamp_ms
      real(dp) :: best_price
      integer :: trade_qty, i
      logical :: did_trade

      progressed = .false.
      if (market_orders%count == 0 .or. limit_orders%count == 0) return

      do while (market_orders%count > 0 .and. limit_orders%count > 0)
         best_price = limit_orders%orders(1)%price
         i = 1
         did_trade = .false.

         do while (market_orders%count > 0 .and. i <= limit_orders%count)
            if (limit_orders%orders(i)%price /= best_price) exit
            trade_qty = min(market_orders%orders(1)%remaining_quantity, limit_orders%orders(i)%visible_quantity)
            if (trade_qty <= 0) then
               i = i + 1
               cycle
            end if

            call record_trade_if_present(market_orders%orders(1), limit_orders%orders(i), trade_qty, best_price, &
               trades, timestamp_ms)
            did_trade = .true.
            last_trade_price = best_price

            market_orders%orders(1)%remaining_quantity = market_orders%orders(1)%remaining_quantity - trade_qty
            call market_orders%orders(1)%update_visibility()
            limit_orders%orders(i)%remaining_quantity = limit_orders%orders(i)%remaining_quantity - trade_qty
            call limit_orders%orders(i)%update_visibility()

            if (limit_orders%orders(i)%remaining_quantity <= 0) then
               call remove_element(limit_orders%orders, limit_orders%count, i)
            else
               i = i + 1
            end if

            if (market_orders%orders(1)%remaining_quantity <= 0) then
               call remove_element(market_orders%orders, market_orders%count, 1)
               exit
            end if
         end do

         if (.not. did_trade) exit
         progressed = .true.
      end do
   end subroutine match_market_side

   subroutine match_limit_once(buys, sells, last_trade_price, progressed, trades, timestamp_ms)
      type(OrderCollection), intent(inout) :: buys
      type(OrderCollection), intent(inout) :: sells
      real(dp), intent(inout) :: last_trade_price
      logical, intent(out) :: progressed
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer(int64), intent(in), optional :: timestamp_ms
      integer :: trade_qty
      real(dp) :: execution_price

      progressed = .false.
      if (buys%count == 0 .or. sells%count == 0) return
      if (buys%orders(1)%price < sells%orders(1)%price) return

      execution_price = sells%orders(1)%price
      trade_qty = min(buys%orders(1)%visible_quantity, sells%orders(1)%visible_quantity)
      if (trade_qty <= 0) return

      call record_trade_if_present(buys%orders(1), sells%orders(1), trade_qty, execution_price, &
         trades, timestamp_ms)
      last_trade_price = execution_price
      buys%orders(1)%remaining_quantity = buys%orders(1)%remaining_quantity - trade_qty
      sells%orders(1)%remaining_quantity = sells%orders(1)%remaining_quantity - trade_qty

      call buys%orders(1)%update_visibility()
      call sells%orders(1)%update_visibility()

      if (buys%orders(1)%remaining_quantity <= 0) then
         call remove_element(buys%orders, buys%count, 1)
      end if

      if (sells%orders(1)%remaining_quantity <= 0) then
         call remove_element(sells%orders, sells%count, 1)
      end if

      progressed = .true.
   end subroutine match_limit_once

   subroutine record_trade_if_present(order_a, order_b, trade_qty, trade_price, trades, timestamp_ms)
      type(Order), intent(in) :: order_a
      type(Order), intent(in) :: order_b
      integer, intent(in) :: trade_qty
      real(dp), intent(in) :: trade_price
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer(int64), intent(in), optional :: timestamp_ms
      type(Trade) :: new_trade
      type(Order) :: buy_order, sell_order

      if (.not. present(trades)) return

      if (trim(order_a%side) == "buy") then
         buy_order = order_a
         sell_order = order_b
      else
         buy_order = order_b
         sell_order = order_a
      end if

      new_trade%timestamp_ms = 0_int64
      if (present(timestamp_ms)) new_trade%timestamp_ms = timestamp_ms
      new_trade%quantity = trade_qty
      new_trade%price = trade_price
      new_trade%buy_order_id = buy_order%order_id
      new_trade%sell_order_id = sell_order%order_id
      new_trade%buy_actor_id = buy_order%actor_id
      new_trade%sell_actor_id = sell_order%actor_id
      call append_trade(trades, new_trade)
   end subroutine record_trade_if_present

   subroutine append_trade(trades, new_trade)
      type(Trade), allocatable, intent(inout) :: trades(:)
      type(Trade), intent(in) :: new_trade
      type(Trade), allocatable :: tmp(:)
      integer :: n_old

      if (.not. allocated(trades)) then
         allocate(trades(1))
         trades(1) = new_trade
         return
      end if

      n_old = size(trades)
      allocate(tmp(n_old + 1))
      tmp(1:n_old) = trades
      tmp(n_old + 1) = new_trade
      call move_alloc(tmp, trades)
   end subroutine append_trade

   subroutine match_market_orders_proc(this, trades, timestamp_ms)
      class(OrderBook), intent(inout) :: this
      logical :: progressed
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer(int64), intent(in), optional :: timestamp_ms

      do while (this%buy_market_orders%count > 0 .and. this%sell_limit_orders%count > 0)
         if (present(trades)) then
            call match_market_side(this%buy_market_orders, this%sell_limit_orders, this%last_trade_price, progressed, &
               trades, timestamp_ms)
         else
            call match_market_side(this%buy_market_orders, this%sell_limit_orders, this%last_trade_price, progressed)
         end if
         if (.not. progressed) exit
      end do

      do while (this%sell_market_orders%count > 0 .and. this%buy_limit_orders%count > 0)
         if (present(trades)) then
            call match_market_side(this%sell_market_orders, this%buy_limit_orders, this%last_trade_price, progressed, &
               trades, timestamp_ms)
         else
            call match_market_side(this%sell_market_orders, this%buy_limit_orders, this%last_trade_price, progressed)
         end if
         if (.not. progressed) exit
      end do
   end subroutine match_market_orders_proc

   subroutine match_limit_orders_proc(this, trades, timestamp_ms)
      class(OrderBook), intent(inout) :: this
      logical :: progressed
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer(int64), intent(in), optional :: timestamp_ms

      do while (this%buy_limit_orders%count > 0 .and. this%sell_limit_orders%count > 0)
         if (present(trades)) then
            call match_limit_once(this%buy_limit_orders, this%sell_limit_orders, this%last_trade_price, progressed, &
               trades, timestamp_ms)
         else
            call match_limit_once(this%buy_limit_orders, this%sell_limit_orders, this%last_trade_price, progressed)
         end if
         if (.not. progressed) exit
         if (present(trades)) then
            call this%match_market_orders(trades=trades, timestamp_ms=timestamp_ms)
         else
            call this%match_market_orders()
         end if
      end do
   end subroutine match_limit_orders_proc

   subroutine run_auction_proc(this)
      class(OrderBook), intent(inout) :: this
      integer :: volume
      real(dp) :: clearing_price, demand, supply, max_volume
      type(Order), allocatable :: bids(:), asks(:)

      if (this%buy_limit_orders%count > 0) then
         bids = this%buy_limit_orders%orders(1:this%buy_limit_orders%count)
      else
         allocate(bids(0))
      end if

      if (this%sell_limit_orders%count > 0) then
         asks = this%sell_limit_orders%orders(1:this%sell_limit_orders%count)
      else
         allocate(asks(0))
      end if

      if (size(bids) == 0 .or. size(asks) == 0) then
         if (allocated(bids)) deallocate(bids)
         if (allocated(asks)) deallocate(asks)
         return
      end if

      clearing_price = (max_value(bids) + min_value(asks)) / 2.0_dp
      demand = sum_quantities(bids)
      supply = sum_quantities(asks)
      volume = int(min(demand, supply))
      max_volume = volume

      call execute_auction_trades(bids, clearing_price, volume)
      call execute_auction_trades(asks, clearing_price, volume)
      this%last_trade_price = clearing_price

      if (allocated(bids)) deallocate(bids)
      if (allocated(asks)) deallocate(asks)
   end subroutine run_auction_proc

   subroutine display_book_proc(this)
      class(OrderBook), intent(in) :: this
      call print_limit_side("Buy Limit Orders:", this%buy_limit_orders)
      call print_limit_side("Sell Limit Orders:", this%sell_limit_orders)
      call print_simple_side("Buy Market Orders:", this%buy_market_orders)
      call print_simple_side("Sell Market Orders:", this%sell_market_orders)
      call print_stop_side("Stop Orders:", this%stop_orders)
      print *, "Last Trade Price: ", this%last_trade_price
   end subroutine display_book_proc

   subroutine print_limit_side(title, collection)
      character(len=*), intent(in) :: title
      type(OrderCollection), intent(in) :: collection
      integer :: i

      print *, trim(title)
      do i = 1, collection%count
         print *, "  ID ", collection%orders(i)%order_id, ": ", &
            collection%orders(i)%remaining_quantity, &
            " (visible: ", collection%orders(i)%visible_quantity, ") @ ", &
            collection%orders(i)%price
      end do
   end subroutine print_limit_side

   subroutine print_simple_side(title, collection)
      character(len=*), intent(in) :: title
      type(OrderCollection), intent(in) :: collection
      integer :: i

      print *, trim(title)
      do i = 1, collection%count
         print *, "  ID ", collection%orders(i)%order_id, ": ", &
            collection%orders(i)%remaining_quantity
      end do
   end subroutine print_simple_side

   subroutine print_stop_side(title, collection)
      character(len=*), intent(in) :: title
      type(OrderCollection), intent(in) :: collection
      integer :: i

      print *, trim(title)
      do i = 1, collection%count
         print *, "  ID ", collection%orders(i)%order_id, ": ", &
            collection%orders(i)%remaining_quantity, &
            " stop at ", collection%orders(i)%stop_price
      end do
   end subroutine print_stop_side

   subroutine execute_auction_trades(orders, price_level, volume)
      type(Order), allocatable, intent(inout) :: orders(:)
      real(dp), intent(in) :: price_level
      integer, intent(in) :: volume
      integer :: i, vol_each

      if (size(orders) == 0) return

      vol_each = volume / size(orders)

      do i = 1, size(orders)
         orders(i)%remaining_quantity = max(0, orders(i)%remaining_quantity - vol_each)
      end do
   end subroutine execute_auction_trades

   subroutine cleanup_collection(collection)
      type(OrderCollection), intent(inout) :: collection

      if (allocated(collection%orders)) then
         deallocate(collection%orders)
      end if
      collection%count = 0
      collection%capacity = 0
   end subroutine cleanup_collection

   subroutine cleanup_orderbook(this)
      class(OrderBook), intent(inout) :: this

      call cleanup_collection(this%buy_limit_orders)
      call cleanup_collection(this%sell_limit_orders)
      call cleanup_collection(this%buy_market_orders)
      call cleanup_collection(this%sell_market_orders)
      call cleanup_collection(this%stop_orders)
   end subroutine cleanup_orderbook

   subroutine cleanup_collection_expired(collection, current_time, expiration_ms, max_capacity)
      type(OrderCollection), intent(inout) :: collection
      integer(int64), intent(in) :: current_time, expiration_ms
      integer, intent(in) :: max_capacity

      call cleanup_array(collection%orders, collection%count, current_time, expiration_ms, max_capacity)
      collection%capacity = size(collection%orders)
   end subroutine cleanup_collection_expired

   subroutine cleanup_expired_orders(this, current_time, expiration_ms, max_capacity)
      class(OrderBook), intent(inout) :: this
      integer(int64), intent(in) :: current_time, expiration_ms
      integer, intent(in) :: max_capacity

      call cleanup_collection_expired(this%buy_limit_orders, current_time, expiration_ms, max_capacity)
      call cleanup_collection_expired(this%sell_limit_orders, current_time, expiration_ms, max_capacity)
      call cleanup_collection_expired(this%buy_market_orders, current_time, expiration_ms, max_capacity)
      call cleanup_collection_expired(this%sell_market_orders, current_time, expiration_ms, max_capacity)
      call cleanup_collection_expired(this%stop_orders, current_time, expiration_ms, max_capacity)
   end subroutine cleanup_expired_orders

   subroutine cleanup_array(orders, count, current_time, expiration_ms, max_capacity)
      type(Order), allocatable, intent(inout) :: orders(:)
      integer, intent(inout) :: count
      integer(int64), intent(in) :: current_time, expiration_ms
      integer, intent(in) :: max_capacity
      type(Order), allocatable :: new_orders(:)
      integer :: i, new_count

      new_count = 0
      allocate(new_orders(size(orders)))

      do i = 1, count
         if (orders(i)%timestamp >= current_time - expiration_ms) then
            new_count = new_count + 1
            new_orders(new_count) = orders(i)
         end if
      end do

      if (new_count > max_capacity) then
         new_orders(1:max_capacity) = new_orders(new_count - max_capacity + 1:new_count)
         new_count = max_capacity
      end if

      if (new_count > 0) then
         call resize_array(new_orders, new_count)
         call move_alloc(new_orders, orders)
         count = new_count
      else
         if (allocated(orders)) deallocate(orders)
         allocate(orders(0))
         count = 0
      end if
   end subroutine cleanup_array

   subroutine get_depth_snapshot_proc(this, depth, bid_px, bid_sz, ask_px, ask_sz)
      class(OrderBook), intent(in) :: this
      integer, intent(in) :: depth
      real(dp), intent(out) :: bid_px(depth), ask_px(depth)
      integer, intent(out) :: bid_sz(depth), ask_sz(depth)
      integer :: i, level_count

      bid_px = 0.0_dp
      ask_px = 0.0_dp
      bid_sz = 0
      ask_sz = 0

      level_count = 0
      do i = 1, this%buy_limit_orders%count
         if (level_count >= depth) exit
         if (level_count == 0) then
            level_count = 1
            bid_px(level_count) = this%buy_limit_orders%orders(i)%price
            bid_sz(level_count) = this%buy_limit_orders%orders(i)%visible_quantity
         else if (this%buy_limit_orders%orders(i)%price == bid_px(level_count)) then
            bid_sz(level_count) = bid_sz(level_count) + this%buy_limit_orders%orders(i)%visible_quantity
         else
            if (level_count + 1 > depth) exit
            level_count = level_count + 1
            bid_px(level_count) = this%buy_limit_orders%orders(i)%price
            bid_sz(level_count) = this%buy_limit_orders%orders(i)%visible_quantity
         end if
      end do

      level_count = 0
      do i = 1, this%sell_limit_orders%count
         if (level_count >= depth) exit
         if (level_count == 0) then
            level_count = 1
            ask_px(level_count) = this%sell_limit_orders%orders(i)%price
            ask_sz(level_count) = this%sell_limit_orders%orders(i)%visible_quantity
         else if (this%sell_limit_orders%orders(i)%price == ask_px(level_count)) then
            ask_sz(level_count) = ask_sz(level_count) + this%sell_limit_orders%orders(i)%visible_quantity
         else
            if (level_count + 1 > depth) exit
            level_count = level_count + 1
            ask_px(level_count) = this%sell_limit_orders%orders(i)%price
            ask_sz(level_count) = this%sell_limit_orders%orders(i)%visible_quantity
         end if
      end do
   end subroutine get_depth_snapshot_proc

   subroutine apply_actions_proc(this, actions, params, trades)
      class(OrderBook), intent(inout) :: this
      type(BookAction), intent(in) :: actions(:)
      type(MarketParams), intent(in) :: params
      type(Trade), allocatable, intent(inout), optional :: trades(:)
      integer :: i
      character(len=8) :: k

      do i = 1, size(actions)
         k = trim(actions(i)%kind)
         select case (k)
         case ("add")
            if (present(trades)) then
               if (actions(i)%order_id >= 0) then
                  call add_order_with_id(this, actions(i)%side, actions(i)%order_type, actions(i)%quantity, params, &
                     price=actions(i)%price, stop_price=actions(i)%stop_price, peak=actions(i)%peak, &
                     order_time=actions(i)%timestamp, assigned_id=actions(i)%order_id, actor_id=actions(i)%actor_id, &
                     trades=trades)
               else
                  call add_order_with_id(this, actions(i)%side, actions(i)%order_type, actions(i)%quantity, params, &
                     price=actions(i)%price, stop_price=actions(i)%stop_price, peak=actions(i)%peak, &
                     order_time=actions(i)%timestamp, actor_id=actions(i)%actor_id, trades=trades)
               end if
            else
               if (actions(i)%order_id >= 0) then
                  call add_order_with_id(this, actions(i)%side, actions(i)%order_type, actions(i)%quantity, params, &
                     price=actions(i)%price, stop_price=actions(i)%stop_price, peak=actions(i)%peak, &
                     order_time=actions(i)%timestamp, assigned_id=actions(i)%order_id, actor_id=actions(i)%actor_id)
               else
                  call add_order_with_id(this, actions(i)%side, actions(i)%order_type, actions(i)%quantity, params, &
                     price=actions(i)%price, stop_price=actions(i)%stop_price, peak=actions(i)%peak, &
                     order_time=actions(i)%timestamp, actor_id=actions(i)%actor_id)
               end if
            end if
         case ("cancel")
            if (actions(i)%order_id >= 0) call this%cancel_order(actions(i)%order_id)
         case ("modify")
            call modify_order_by_id(this, actions(i))
         case default
            cycle
         end select
      end do
   end subroutine apply_actions_proc

   subroutine modify_order_by_id(this, action)
      class(OrderBook), intent(inout) :: this
      type(BookAction), intent(in) :: action
      logical :: found

      found = modify_in_collection(this%buy_limit_orders, action)
      if (.not. found) found = modify_in_collection(this%sell_limit_orders, action)
      if (.not. found) found = modify_in_collection(this%buy_market_orders, action)
      if (.not. found) found = modify_in_collection(this%sell_market_orders, action)
      if (.not. found) found = modify_in_collection(this%stop_orders, action)
   end subroutine modify_order_by_id

   logical function modify_in_collection(collection, action) result(found)
      type(OrderCollection), intent(inout) :: collection
      type(BookAction), intent(in) :: action
      integer :: idx, i
      found = .false.
      if (.not. allocated(collection%orders)) return
      if (collection%count <= 0) return
      idx = 0
      do i = 1, collection%count
         if (collection%orders(i)%order_id == action%order_id) then
            idx = i
            exit
         end if
      end do
      if (idx <= 0) return
      found = .true.
      select case (trim(collection%orders(idx)%order_type))
      case ("limit","iceberg")
         call modify_order(collection%orders(idx), new_price=action%price, new_quantity=action%quantity, &
            new_stop_price=action%stop_price, new_peak=action%peak)
         call sort_orders(collection%orders, collection%count, descending = (collection%orders(idx)%side == 'buy'))
      case ("stop")
         call modify_order(collection%orders(idx), new_stop_price=action%stop_price, new_quantity=action%quantity)
      case default
         if (action%quantity > 0) then
            call modify_order(collection%orders(idx), new_quantity=action%quantity)
         end if
      end select
   end function modify_in_collection

end module orderbook_mod
