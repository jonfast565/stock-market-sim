module simulation_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use parameters_mod
   use orderbook_mod
   use tick_data_mod
   use orderbook_output_mod
   use csv_output_mod
   use orderbook_action_mod
   use book_action_types_mod
   use liquidity_generator_mod
   use stop_trigger_generator_mod
   use cancel_decay_generator_mod
   use lp_quote_generator_mod
   use peg_generator_mod
   use shock_generator_mod
   use auction_generator_mod
   use actor_manager_mod
   use actor_output_mod
   use actor_snapshot_output_mod
   implicit none
   private
   public :: run_simulation
contains

   function update_market_sentiment(sentiment, params) result(new_sentiment)
      real(dp), intent(in) :: sentiment
      type(MarketParams), intent(in) :: params
      real(dp) :: new_sentiment, noise
      call random_number(noise)
      noise = noise * params%sentiment_noise_scale + params%sentiment_noise_shift
      new_sentiment = (1.0_dp - params%sentiment_reversion_rate)*sentiment + noise
      if (new_sentiment > 1.0_dp) new_sentiment = 1.0_dp
      if (new_sentiment < -1.0_dp) new_sentiment = -1.0_dp
   end function update_market_sentiment

   function random_number_dp() result(r)
      real(dp) :: r
      call random_number(r)
   end function random_number_dp

   subroutine simulate_news_event(ob, sentiment, params, price_anchor, new_sentiment)
      type(OrderBook), intent(inout) :: ob
      real(dp), intent(in) :: sentiment
      type(MarketParams), intent(in) :: params
      real(dp), intent(inout) :: price_anchor
      real(dp), intent(out) :: new_sentiment
      real(dp) :: news_impact, temp
      integer :: direction
      call random_number(temp)
      news_impact = params%news_impact_min + temp*(params%news_impact_max - params%news_impact_min)
      if (random_number_dp() < 0.5_dp) then
         direction = 1
      else
         direction = -1
      end if
      price_anchor = price_anchor * (1.0_dp + direction * news_impact)
      new_sentiment = sentiment + direction * (params%news_sentiment_base + random_number_dp() * params%news_sentiment_noise_range)
      if (new_sentiment > 1.0_dp) new_sentiment = 1.0_dp
      if (new_sentiment < -1.0_dp) new_sentiment = -1.0_dp
   end subroutine simulate_news_event

   function time_of_day_volatility(simulated_minute, params) result(vol_multiplier)
      integer, intent(in) :: simulated_minute
      type(MarketParams), intent(in) :: params
      real(dp) :: vol_multiplier
      integer :: total_minutes, minute_in_day
      total_minutes = params%market_close_min - params%market_open_min
      minute_in_day = mod(simulated_minute, total_minutes)
      if ( (real(minute_in_day,dp)/real(total_minutes,dp) < params%vol_threshold_low) .or. &
         (real(minute_in_day,dp)/real(total_minutes,dp) > params%vol_threshold_high) ) then
         vol_multiplier = params%vol_multiplier_high
      else
         vol_multiplier = params%vol_multiplier_low
      end if
   end function time_of_day_volatility

   subroutine sleep_seconds(seconds)
      real(dp), intent(in) :: seconds
      integer :: i, n
      n = int(seconds * 1000000)
      do i = 1, n
         ! Busy loop to simulate delay.
      end do
   end subroutine sleep_seconds

   function check_circuit_breaker(prev_price, current_price, params) result(trigger)
      real(dp), intent(in) :: prev_price, current_price
      type(MarketParams), intent(in) :: params
      logical :: trigger
      if (abs(current_price - prev_price)/prev_price >= params%circuit_breaker_threshold) then
         trigger = .true.
      else
         trigger = .false.
      end if
   end function check_circuit_breaker

   subroutine run_simulation(ob, params, recorder, book_recorder, actor_output_path, actor_snapshot_path)
      type(OrderBook), intent(inout) :: ob
      type(MarketParams), intent(inout) :: params
      type(TickRecorder), intent(inout) :: recorder
      type(BookSnapshotRecorder), intent(inout) :: book_recorder
      character(len=*), intent(in), optional :: actor_output_path
      character(len=*), intent(in), optional :: actor_snapshot_path
      integer :: step, simulated_minute
      real(dp) :: sentiment, vol_multiplier, prev_price, progress
      logical :: circuit_breaker_triggered
      integer(int64) :: tick_timestamp, current_time
      real(dp) :: random_tweak
      logical :: verbose
      real(dp) :: price_anchor
      integer :: breaker_cooldown
      type(BookActionGenerator), allocatable :: generators(:)
      type(BookAction), allocatable :: actions(:), tmp_actions(:), actor_actions(:)
      type(Trade), allocatable :: trades(:)
      integer :: g
      type(ActorManager) :: actor_mgr
      type(ActorSnapshotWriter) :: actor_snapshot_writer

      sentiment = 0.0_dp
      simulated_minute = params%market_open_min
      prev_price = ob%last_trade_price
      circuit_breaker_triggered = .false.
      verbose = .false.
      price_anchor = ob%last_trade_price
      breaker_cooldown = 0
      allocate(generators(7))
      generators(1) = make_liquidity_generator()
      generators(2) = make_stop_trigger_generator()
      generators(3) = make_cancel_decay_generator()
      generators(4) = make_lp_quote_generator()
      generators(5) = make_peg_generator()
      generators(6) = make_shock_generator()
      generators(7) = make_auction_generator()
      call clear_actions(actions)
      call actor_mgr%initialize(params)
      if (present(actor_snapshot_path) .and. params%actor_snapshot_frequency > 0) then
         call actor_snapshot_writer%open_writer(actor_snapshot_path)
      end if

      do step = 1, params%simulation_steps
         progress = 100.0_dp * real(step) / real(params%simulation_steps)
         if (verbose) then
            print '(A,I0,A,I0,A,F6.2,A)', "----- Simulation Step #", step, &
               " at simulated minute ", simulated_minute, " [", progress, "%] -----"
         end if
         current_time = params%start_time + int(real(step-1, int64)*params%sim_step_seconds*1000.0_dp)
         sentiment = update_market_sentiment(sentiment, params)
         vol_multiplier = time_of_day_volatility(simulated_minute, params)
         if (random_number_dp() < params%news_probability) then
            call simulate_news_event(ob, sentiment, params, price_anchor, sentiment)
         end if

         call clear_actions(actions)
         call actor_mgr%update_population(ob, params)

         if (breaker_cooldown > 0) then
            breaker_cooldown = breaker_cooldown - 1
         else
            if (allocated(actor_actions)) deallocate(actor_actions)
            call actor_mgr%generate_actions(ob, params, current_time, price_anchor, sentiment, vol_multiplier, &
               actor_actions)
            call append_actions(actions, actor_actions)
            do g = 1, size(generators)
               if (allocated(tmp_actions)) deallocate(tmp_actions)
               call generators(g)%generate(ob, params, current_time, price_anchor, sentiment, vol_multiplier, &
                  tmp_actions, generators(g)%state)
               call append_actions(actions, tmp_actions)
            end do
         end if

         if (allocated(trades)) deallocate(trades)
         allocate(trades(0))
         if (allocated(actions)) call ob%apply_actions(actions, params, trades)
         call actor_mgr%apply_trades(trades, params)

         if (check_circuit_breaker(prev_price, ob%last_trade_price, params)) then
            circuit_breaker_triggered = .true.
            breaker_cooldown = params%circuit_breaker_duration
         else
            circuit_breaker_triggered = .false.
         end if
         prev_price = ob%last_trade_price
         tick_timestamp = current_time
         call recorder%record_tick(tick_timestamp, ob%last_trade_price)
         call book_recorder%record_snapshot(ob, tick_timestamp)
         if (actor_snapshot_writer%is_open) then
            if (mod(step, params%actor_snapshot_frequency) == 0) then
               call actor_snapshot_writer%record_snapshot(actor_mgr, tick_timestamp)
            end if
         end if
         simulated_minute = simulated_minute + 1

         ! Periodic cleanup of expired orders:
         if (mod(step, params%order_cleanup_frequency) == 0) then
            call ob%cleanup_expired_orders(current_time, params%order_expiration_ms, params%order_max_capacity)
         end if

         ! (Optional: you can tweak parameters at runtime, e.g., using a random tweak factor)
         call random_number(random_tweak)
         random_tweak = 0.05_dp + random_tweak * (0.11_dp - 0.05_dp)
         call params%tweak_params(random_tweak)

         ! call sleep_seconds(params%sim_step_seconds)
      end do
      if (present(actor_output_path)) then
         call output_actor_ledger(actor_mgr, actor_output_path, include_inactive=.true.)
      end if
      call actor_snapshot_writer%close_writer()
      call actor_mgr%cleanup()
   end subroutine run_simulation

end module simulation_mod
