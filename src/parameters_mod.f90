module parameters_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   implicit none
   private
   public :: MarketParams

   type :: MarketParams
      real(dp)    :: tick_size
      real(dp)    :: sim_step_seconds
      integer     :: market_open_min
      integer     :: market_close_min
      real(dp)    :: circuit_breaker_threshold
      integer     :: circuit_breaker_duration
      real(dp)    :: transaction_cost
      integer     :: simulation_steps
      character(len=10) :: ticker
      character(len=10), allocatable :: ticker_list(:)
      integer        :: ticker_count
      integer(int64)    :: start_time

      real(dp)    :: news_probability
      real(dp)    :: liquidity_shock_probability
      real(dp)    :: hft_burst_probability
      real(dp)    :: initial_trade_price

      real(dp)    :: sentiment_noise_scale
      real(dp)    :: sentiment_noise_shift
      real(dp)    :: sentiment_reversion_rate

      real(dp)    :: news_impact_min
      real(dp)    :: news_impact_max
      real(dp)    :: news_sentiment_base
      real(dp)    :: news_sentiment_noise_range

      integer     :: liquidity_shock_min_orders
      integer     :: liquidity_shock_max_orders
      integer     :: liquidity_shock_min_qty
      integer     :: liquidity_shock_qty_range
      real(dp)    :: liquidity_shock_price_deviation_min
      real(dp)    :: liquidity_shock_price_deviation_range

      integer     :: hft_burst_min_orders
      integer     :: hft_burst_max_orders
      integer     :: hft_burst_min_qty
      integer     :: hft_burst_qty_range

      real(dp)    :: p_limit
      real(dp)    :: p_market
      real(dp)    :: p_stop
      real(dp)    :: p_iceberg

      real(dp)    :: side_bias_base
      real(dp)    :: side_bias_sentiment_factor

      real(dp)    :: limit_price_deviation_min
      real(dp)    :: limit_price_deviation_max

      real(dp)    :: stop_order_multiplier_buy
      real(dp)    :: stop_order_multiplier_sell

      real(dp)    :: vol_multiplier_low
      real(dp)    :: vol_multiplier_high
      real(dp)    :: vol_threshold_low
      real(dp)    :: vol_threshold_high

      integer(int64) :: order_expiration_ms
      integer        :: order_cleanup_frequency
      integer        :: order_max_capacity
      integer        :: order_initial_capacity

      integer     :: actor_max_count
      integer     :: actor_initial_count
      real(dp)    :: actor_entry_probability
      real(dp)    :: actor_exit_probability
      real(dp)    :: actor_action_probability
      real(dp)    :: actor_institutional_fraction
      real(dp)    :: actor_hft_fraction
      real(dp)    :: actor_initial_cash_min
      real(dp)    :: actor_initial_cash_max
      integer     :: actor_snapshot_frequency
   contains
      procedure :: initialize   => initialize_params
      procedure :: tweak_params => tweak_params_impl
   end type MarketParams

contains

   subroutine initialize_params(this)
      class(MarketParams), intent(inout) :: this
      this%tick_size                 = 0.01_dp
      this%sim_step_seconds          = 60_dp
      this%market_open_min           = 570
      this%market_close_min          = 960
      this%circuit_breaker_threshold = 0.05_dp
      this%circuit_breaker_duration  = 3
      this%transaction_cost          = 0.01_dp
      this%simulation_steps          = 10000
      this%ticker                    = "STKTST"
      this%ticker_count              = 1
      if (allocated(this%ticker_list)) deallocate(this%ticker_list)
      allocate(this%ticker_list(this%ticker_count))
      this%ticker_list(1)            = this%ticker
      this%start_time                = 1609459200000_int64

      this%news_probability          = 0.1_dp
      this%liquidity_shock_probability = 0.1_dp
      this%hft_burst_probability     = 0.1_dp
      this%initial_trade_price       = 100.0_dp

      this%sentiment_noise_scale     = 0.1_dp
      this%sentiment_noise_shift     = -0.05_dp
      this%sentiment_reversion_rate  = 0.02_dp

      this%news_impact_min           = 0.03_dp
      this%news_impact_max           = 0.10_dp
      this%news_sentiment_base       = 0.3_dp
      this%news_sentiment_noise_range= 0.3_dp

      this%liquidity_shock_min_orders = 3
      this%liquidity_shock_max_orders = 6
      this%liquidity_shock_min_qty    = 5
      this%liquidity_shock_qty_range  = 11
      this%liquidity_shock_price_deviation_min = -0.02_dp
      this%liquidity_shock_price_deviation_range = 0.04_dp

      this%hft_burst_min_orders = 5
      this%hft_burst_max_orders = 10
      this%hft_burst_min_qty    = 1
      this%hft_burst_qty_range  = 5

      this%p_limit    = 0.25_dp
      this%p_market   = 0.25_dp
      this%p_stop     = 0.25_dp
      this%p_iceberg  = 0.25_dp

      this%side_bias_base = 0.5_dp
      this%side_bias_sentiment_factor = 0.3_dp

      this%limit_price_deviation_min = -0.005_dp
      this%limit_price_deviation_max =  0.005_dp

      this%stop_order_multiplier_buy  = 1.01_dp
      this%stop_order_multiplier_sell = 0.99_dp

      this%vol_multiplier_low  = 1.0_dp
      this%vol_multiplier_high = 1.5_dp
      this%vol_threshold_low   = 0.2_dp
      this%vol_threshold_high  = 0.8_dp

      this%order_expiration_ms = 2592000000_int64
      this%order_cleanup_frequency = 10000
      this%order_max_capacity = 10000000
      this%order_initial_capacity = 1000

      this%actor_max_count = 200000
      this%actor_initial_count = 10000
      this%actor_entry_probability = 0.02_dp
      this%actor_exit_probability = 0.01_dp
      this%actor_action_probability = 0.02_dp
      this%actor_institutional_fraction = 0.10_dp
      this%actor_hft_fraction = 0.05_dp
      this%actor_initial_cash_min = 10000.0_dp
      this%actor_initial_cash_max = 1000000.0_dp
      this%actor_snapshot_frequency = 1000
   end subroutine initialize_params

   subroutine tweak_params_impl(this, tweak_factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in), optional :: tweak_factor
      real(dp) :: factor
      if (present(tweak_factor)) then
         factor = tweak_factor
      else
         factor = 0.05_dp
      end if
      call tweak_news_params_impl(this, factor)
      call tweak_liquidity_params_impl(this, factor)
      call tweak_hft_params_impl(this, factor)
      call tweak_order_params_impl(this, factor)
      call tweak_sentiment_params_impl(this, factor)
      call tweak_volatility_params_impl(this, factor)
   end subroutine tweak_params_impl

   subroutine tweak_news_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd

      call random_number(rnd)
      this%news_probability = this%news_probability * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      if (this%news_probability > 1.0_dp) this%news_probability = 1.0_dp
      if (this%news_probability < 0.0_dp) this%news_probability = 0.0_dp

      call random_number(rnd)
      this%news_impact_min = this%news_impact_min * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%news_impact_max = this%news_impact_max * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%news_sentiment_base = this%news_sentiment_base * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%news_sentiment_noise_range = this%news_sentiment_noise_range * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
   end subroutine tweak_news_params_impl

   subroutine tweak_liquidity_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd
      integer :: tmp_int

      call random_number(rnd)
      this%liquidity_shock_probability = this%liquidity_shock_probability * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      if (this%liquidity_shock_probability > 1.0_dp) this%liquidity_shock_probability = 1.0_dp
      if (this%liquidity_shock_probability < 0.0_dp) this%liquidity_shock_probability = 0.0_dp

      call random_number(rnd)
      this%liquidity_shock_price_deviation_min = this%liquidity_shock_price_deviation_min * &
         (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%liquidity_shock_price_deviation_range = this%liquidity_shock_price_deviation_range * &
         (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)

      call random_number(rnd)
      tmp_int = max(1, int(real(this%liquidity_shock_min_orders,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%liquidity_shock_min_orders = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%liquidity_shock_max_orders,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%liquidity_shock_max_orders = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%liquidity_shock_min_qty,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%liquidity_shock_min_qty = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%liquidity_shock_qty_range,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%liquidity_shock_qty_range = tmp_int
   end subroutine tweak_liquidity_params_impl

   subroutine tweak_hft_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd
      integer :: tmp_int

      call random_number(rnd)
      this%hft_burst_probability = this%hft_burst_probability * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      if (this%hft_burst_probability > 1.0_dp) this%hft_burst_probability = 1.0_dp
      if (this%hft_burst_probability < 0.0_dp) this%hft_burst_probability = 0.0_dp

      call random_number(rnd)
      tmp_int = max(1, int(real(this%hft_burst_min_orders,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%hft_burst_min_orders = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%hft_burst_max_orders,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%hft_burst_max_orders = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%hft_burst_min_qty,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%hft_burst_min_qty = tmp_int
      call random_number(rnd)
      tmp_int = max(1, int(real(this%hft_burst_qty_range,dp) * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)))
      this%hft_burst_qty_range = tmp_int
   end subroutine tweak_hft_params_impl

   subroutine tweak_order_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd, sum_probs

      call random_number(rnd)
      this%p_limit = this%p_limit * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%p_market = this%p_market * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%p_stop = this%p_stop * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%p_iceberg = this%p_iceberg * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)

      sum_probs = this%p_limit + this%p_market + this%p_stop + this%p_iceberg
      if (sum_probs > 0.0_dp) then
         this%p_limit    = this%p_limit / sum_probs
         this%p_market   = this%p_market / sum_probs
         this%p_stop     = this%p_stop / sum_probs
         this%p_iceberg  = this%p_iceberg / sum_probs
      end if

      call random_number(rnd)
      this%side_bias_sentiment_factor = this%side_bias_sentiment_factor * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%limit_price_deviation_min = this%limit_price_deviation_min * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%limit_price_deviation_max = this%limit_price_deviation_max * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%stop_order_multiplier_buy = this%stop_order_multiplier_buy * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%stop_order_multiplier_sell = this%stop_order_multiplier_sell * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
   end subroutine tweak_order_params_impl

   subroutine tweak_sentiment_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd

      call random_number(rnd)
      this%sentiment_noise_scale = this%sentiment_noise_scale * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%sentiment_noise_shift = this%sentiment_noise_shift * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%sentiment_reversion_rate = this%sentiment_reversion_rate * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
   end subroutine tweak_sentiment_params_impl

   subroutine tweak_volatility_params_impl(this, factor)
      class(MarketParams), intent(inout) :: this
      real(dp), intent(in) :: factor
      real(dp) :: rnd

      call random_number(rnd)
      this%vol_multiplier_low = this%vol_multiplier_low * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%vol_multiplier_high = this%vol_multiplier_high * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      call random_number(rnd)
      this%vol_threshold_low = this%vol_threshold_low * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      if (this%vol_threshold_low < 0.0_dp) this%vol_threshold_low = 0.0_dp
      if (this%vol_threshold_low > 1.0_dp) this%vol_threshold_low = 1.0_dp
      call random_number(rnd)
      this%vol_threshold_high = this%vol_threshold_high * (1.0_dp + (2.0_dp*rnd - 1.0_dp)*factor)
      if (this%vol_threshold_high < 0.0_dp) this%vol_threshold_high = 0.0_dp
      if (this%vol_threshold_high > 1.0_dp) this%vol_threshold_high = 1.0_dp
   end subroutine tweak_volatility_params_impl

end module parameters_mod
