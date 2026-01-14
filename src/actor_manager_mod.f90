module actor_manager_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use book_action_types_mod
   use actor_types_mod
   use actor_strategy_mod
   implicit none
   private
   public :: ActorManager

   type :: ActorManager
      integer :: max_count = 0
      integer :: active_count = 0
      logical, allocatable :: active(:)
      integer, allocatable :: class_id(:)
      real(dp), allocatable :: cash(:)
      integer, allocatable :: position(:)
      real(dp), allocatable :: strategy_weights(:,:)
   contains
      procedure :: initialize => initialize_actor_manager
      procedure :: update_population => update_population_proc
      procedure :: generate_actions => generate_actions_proc
      procedure :: apply_trades => apply_trades_proc
      procedure :: cleanup => cleanup_actor_manager
   end type ActorManager

contains

   subroutine initialize_actor_manager(this, params)
      class(ActorManager), intent(inout) :: this
      type(MarketParams), intent(in) :: params
      integer :: i

      this%max_count = params%actor_max_count
      this%active_count = 0

      if (allocated(this%active)) deallocate(this%active)
      if (allocated(this%class_id)) deallocate(this%class_id)
      if (allocated(this%cash)) deallocate(this%cash)
      if (allocated(this%position)) deallocate(this%position)
      if (allocated(this%strategy_weights)) deallocate(this%strategy_weights)

      allocate(this%active(this%max_count))
      allocate(this%class_id(this%max_count))
      allocate(this%cash(this%max_count))
      allocate(this%position(this%max_count))
      allocate(this%strategy_weights(STRATEGY_COUNT, this%max_count))

      this%active = .false.
      this%class_id = ACTOR_CLASS_RETAIL
      this%cash = 0.0_dp
      this%position = 0
      this%strategy_weights = 0.0_dp

      do i = 1, params%actor_initial_count
         call add_actor(this, params)
      end do
   end subroutine initialize_actor_manager

   subroutine update_population_proc(this, ob, params)
      class(ActorManager), intent(inout) :: this
      type(OrderBook), intent(inout) :: ob
      type(MarketParams), intent(in) :: params
      integer :: i
      real(dp) :: rnd, exit_prob

      do i = 1, this%max_count
         if (.not. this%active(i)) cycle
         call random_number(rnd)
         exit_prob = params%actor_exit_probability
         if (this%class_id(i) == ACTOR_CLASS_INSTITUTIONAL) exit_prob = exit_prob * 0.05_dp
         if (this%class_id(i) == ACTOR_CLASS_HFT) exit_prob = exit_prob * 0.5_dp
         if (rnd < exit_prob) then
            call ob%cancel_orders_by_actor(i)
            this%active(i) = .false.
            this%active_count = this%active_count - 1
         end if
      end do

      call random_number(rnd)
      if (rnd < params%actor_entry_probability) then
         call add_actor(this, params)
      end if
   end subroutine update_population_proc

   subroutine generate_actions_proc(this, ob, params, current_time_ms, price_anchor, sentiment, vol_multiplier, actions)
      class(ActorManager), intent(inout) :: this
      type(OrderBook), intent(in) :: ob
      type(MarketParams), intent(in) :: params
      integer(int64), intent(in) :: current_time_ms
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(in) :: sentiment
      real(dp), intent(in) :: vol_multiplier
      type(BookAction), allocatable, intent(out) :: actions(:)
      type(BookAction), allocatable :: tmp_actions(:)
      integer :: i, s
      real(dp) :: rnd

      call clear_actions(actions)

      do i = 1, this%max_count
         if (.not. this%active(i)) cycle
         call random_number(rnd)
         if (rnd > params%actor_action_probability) cycle

         s = choose_strategy(this%strategy_weights(:, i))
         if (allocated(tmp_actions)) deallocate(tmp_actions)
         call generate_strategy_actions(s, i, ob, params, current_time_ms, price_anchor, sentiment, &
            vol_multiplier, tmp_actions)
         call filter_actions_for_actor(this, i, ob, tmp_actions)
         call append_actions(actions, tmp_actions)
      end do
   end subroutine generate_actions_proc

   subroutine apply_trades_proc(this, trades, params)
      class(ActorManager), intent(inout) :: this
      type(Trade), allocatable, intent(in) :: trades(:)
      type(MarketParams), intent(in) :: params
      integer :: i, qty, buy_id, sell_id
      real(dp) :: price, fee

      if (.not. allocated(trades)) return
      if (size(trades) == 0) return

      do i = 1, size(trades)
         qty = trades(i)%quantity
         price = trades(i)%price
         fee = params%transaction_cost * real(qty, dp)

         buy_id = trades(i)%buy_actor_id
         if (buy_id > 0 .and. buy_id <= this%max_count) then
            if (this%active(buy_id)) then
               this%cash(buy_id) = this%cash(buy_id) - price * real(qty, dp) - fee
               this%position(buy_id) = this%position(buy_id) + qty
            end if
         end if

         sell_id = trades(i)%sell_actor_id
         if (sell_id > 0 .and. sell_id <= this%max_count) then
            if (this%active(sell_id)) then
               this%cash(sell_id) = this%cash(sell_id) + price * real(qty, dp) - fee
               this%position(sell_id) = this%position(sell_id) - qty
            end if
         end if
      end do
   end subroutine apply_trades_proc

   subroutine cleanup_actor_manager(this)
      class(ActorManager), intent(inout) :: this
      if (allocated(this%active)) deallocate(this%active)
      if (allocated(this%class_id)) deallocate(this%class_id)
      if (allocated(this%cash)) deallocate(this%cash)
      if (allocated(this%position)) deallocate(this%position)
      if (allocated(this%strategy_weights)) deallocate(this%strategy_weights)
      this%max_count = 0
      this%active_count = 0
   end subroutine cleanup_actor_manager

   subroutine add_actor(this, params)
      class(ActorManager), intent(inout) :: this
      type(MarketParams), intent(in) :: params
      integer :: idx
      real(dp) :: rnd, cash_val

      idx = find_inactive_slot(this)
      if (idx <= 0) return

      this%class_id(idx) = assign_actor_class(params)
      call random_number(rnd)
      cash_val = params%actor_initial_cash_min + rnd * (params%actor_initial_cash_max - params%actor_initial_cash_min)

      this%cash(idx) = cash_val
      this%position(idx) = 0
      this%active(idx) = .true.
      this%active_count = this%active_count + 1

      call assign_strategy_weights(this, idx)
   end subroutine add_actor

   integer function find_inactive_slot(this) result(idx)
      class(ActorManager), intent(in) :: this
      integer :: i

      idx = -1
      do i = 1, this%max_count
         if (.not. this%active(i)) then
            idx = i
            exit
         end if
      end do
   end function find_inactive_slot

   integer function assign_actor_class(params) result(class_id)
      type(MarketParams), intent(in) :: params
      real(dp) :: rnd

      call random_number(rnd)
      if (rnd < params%actor_hft_fraction) then
         class_id = ACTOR_CLASS_HFT
      else if (rnd < params%actor_hft_fraction + params%actor_institutional_fraction) then
         class_id = ACTOR_CLASS_INSTITUTIONAL
      else
         class_id = ACTOR_CLASS_RETAIL
      end if
   end function assign_actor_class

   subroutine assign_strategy_weights(this, idx)
      class(ActorManager), intent(inout) :: this
      integer, intent(in) :: idx

      select case (this%class_id(idx))
      case (ACTOR_CLASS_RETAIL)
         this%strategy_weights(:, idx) = [0.8_dp, 0.0_dp, 0.2_dp]
      case (ACTOR_CLASS_INSTITUTIONAL)
         this%strategy_weights(:, idx) = [0.3_dp, 0.0_dp, 0.7_dp]
      case (ACTOR_CLASS_HFT)
         this%strategy_weights(:, idx) = [0.2_dp, 0.8_dp, 0.0_dp]
      case default
         this%strategy_weights(:, idx) = [1.0_dp, 0.0_dp, 0.0_dp]
      end select
   end subroutine assign_strategy_weights

   integer function choose_strategy(weights) result(choice)
      real(dp), intent(in) :: weights(:)
      real(dp) :: rnd, accum
      integer :: i

      call random_number(rnd)
      accum = 0.0_dp
      choice = 1
      do i = 1, size(weights)
         accum = accum + weights(i)
         if (rnd <= accum) then
            choice = i
            return
         end if
      end do
      choice = size(weights)
   end function choose_strategy

   subroutine filter_actions_for_actor(this, actor_id, ob, actions)
      class(ActorManager), intent(inout) :: this
      integer, intent(in) :: actor_id
      type(OrderBook), intent(in) :: ob
      type(BookAction), allocatable, intent(inout) :: actions(:)
      type(BookAction), allocatable :: tmp(:)
      integer :: i, keep_count, max_qty
      real(dp) :: est_price, available_cash

      if (.not. allocated(actions)) return
      if (size(actions) == 0) return

      allocate(tmp(size(actions)))
      keep_count = 0

      do i = 1, size(actions)
         if (trim(actions(i)%kind) /= "add") cycle
         if (trim(actions(i)%side) == "buy") then
            est_price = estimate_price(ob, actions(i))
            available_cash = this%cash(actor_id)
            if (est_price <= 0.0_dp) cycle
            max_qty = int(available_cash / est_price)
            if (max_qty <= 0) cycle
            if (actions(i)%quantity > max_qty) actions(i)%quantity = max_qty
         else if (trim(actions(i)%side) == "sell") then
            if (this%position(actor_id) <= 0) cycle
            if (actions(i)%quantity > this%position(actor_id)) actions(i)%quantity = this%position(actor_id)
         end if
         keep_count = keep_count + 1
         tmp(keep_count) = actions(i)
      end do

      if (keep_count <= 0) then
         deallocate(actions)
         allocate(actions(0))
      else
         actions = tmp(1:keep_count)
      end if
   end subroutine filter_actions_for_actor

   real(dp) function estimate_price(ob, action) result(px)
      type(OrderBook), intent(in) :: ob
      type(BookAction), intent(in) :: action

      select case (trim(action%order_type))
      case ("limit", "iceberg")
         px = action%price
      case default
         px = ob%last_trade_price
      end select
      if (px <= 0.0_dp) px = ob%last_trade_price
   end function estimate_price

end module actor_manager_mod
