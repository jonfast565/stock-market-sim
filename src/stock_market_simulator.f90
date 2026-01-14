module stock_market_simulator
   use parameters_mod
   use orderbook_mod
   use tick_data_mod
   use simulation_mod
   use csv_output_mod
   use fix_output_mod
   use itch_output_mod
   use orderbook_output_mod

   use, intrinsic :: iso_fortran_env, only: dp => real64, i64 => int64
   implicit none

contains

   subroutine main_routine()
      character(len=*), parameter :: results_dir = "results"
      type(MarketParams) :: params, base_params
      type(OrderBook) :: ob
      type(TickRecorder) :: recorder
      type(BookSnapshotRecorder) :: book_recorder
      type(Bar), allocatable :: bars(:)
      integer(i64) :: one_min_ms, five_min_ms, ten_min_ms, fifteen_min_ms
      integer(i64) :: daily_ms, monthly_ms, yearly_ms, five_year_ms
      integer(i64) :: final_timestamp_ms
      integer :: t

      call base_params%initialize()
      call ensure_results_dir(results_dir)

      one_min_ms     = 60000_i64
      five_min_ms    = 5 * one_min_ms
      ten_min_ms     = 10 * one_min_ms
      fifteen_min_ms = 15 * one_min_ms
      daily_ms       = 86400000_i64
      monthly_ms     = 2592000000_i64
      yearly_ms      = 31536000000_i64
      five_year_ms   = 5 * yearly_ms

      do t = 1, base_params%ticker_count
         params = base_params
         if (allocated(base_params%ticker_list)) params%ticker = base_params%ticker_list(t)
         print *, "Ticker: ", params%ticker
         print *, "Start Time (ms since epoch): ", params%start_time

         call ob%initialize(params)
         call initialize_book_recorder(book_recorder, DEFAULT_BOOK_DEPTH)
         call run_simulation(ob, params, recorder, book_recorder, results_dir // "/" // params%ticker // "_actors.csv", &
            results_dir // "/" // params%ticker // "_actor_snapshots.csv")

         call output_tick_csv(recorder, results_dir // "/" // params%ticker // "_ticks.csv")
         call output_fix_ticks(recorder, params%ticker, results_dir // "/" // params%ticker // "_ticks.fix")
         call output_itch_ticks(recorder, params%ticker, results_dir // "/" // params%ticker // "_ticks.itch")
         if (recorder%count > 0) then
            bars = aggregate_ticks(recorder, one_min_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_1min.csv")
            bars = aggregate_ticks(recorder, five_min_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_5min.csv")
            bars = aggregate_ticks(recorder, ten_min_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_10min.csv")
            bars = aggregate_ticks(recorder, fifteen_min_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_15min.csv")
            bars = aggregate_ticks(recorder, daily_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_daily.csv")
            bars = aggregate_ticks(recorder, monthly_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_monthly.csv")
            bars = aggregate_ticks(recorder, yearly_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_yearly.csv")
            bars = aggregate_ticks(recorder, five_year_ms, params%start_time)
            call output_bar_csv(bars, results_dir // "/" // params%ticker // "_5year.csv")
         end if

         final_timestamp_ms = params%start_time + int(real(params%simulation_steps - 1, i64) * params%sim_step_seconds * 1000.0_dp)
         call output_book_snapshots(book_recorder, results_dir // "/" // params%ticker // "_book_snapshots.csv")
         call output_full_order_depth(ob, final_timestamp_ms, results_dir // "/" // params%ticker // "_book_full_depth.csv")

         call ob%cleanup()
         call recorder%cleanup()
         call book_recorder%cleanup()
      end do

      print *, "Simulation complete. Files written to ", results_dir
   end subroutine main_routine

   subroutine ensure_results_dir(dir)
      character(len=*), intent(in) :: dir
      integer :: cmdstat

      call execute_command_line("mkdir -p " // trim(dir), cmdstat=cmdstat)
      if (cmdstat /= 0) then
         print *, "Warning: could not create results directory: ", trim(dir)
      end if
   end subroutine ensure_results_dir

end module stock_market_simulator
