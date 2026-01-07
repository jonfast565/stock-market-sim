module csv_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use tick_data_mod
   implicit none
   private
   public :: Bar, aggregate_ticks, output_bar_csv, output_tick_csv

   type :: Bar
      integer(int64) :: start_timestamp_ms
      real(dp)       :: open
      real(dp)       :: high
      real(dp)       :: low
      real(dp)       :: close
   end type Bar

contains

   function aggregate_ticks(recorder, interval_ms, start_time) result(bars)
      type(TickRecorder), intent(in) :: recorder
      integer(int64), intent(in) :: interval_ms, start_time
      type(Bar), allocatable :: bars(:)
      integer :: i, bar_index, n
      integer(int64) :: current_bar_start, tick_time
      real(dp) :: price
      real(dp) :: open_price, high_price, low_price, close_price

      if (.not. allocated(recorder%ticks) .or. recorder%count == 0) then
         allocate (bars(0))
         return
      end if

      n = recorder%count
      bar_index = 0
      current_bar_start = ((recorder%ticks(1)%timestamp_ms - start_time)/interval_ms)*interval_ms + start_time
      open_price = recorder%ticks(1)%price
      high_price = open_price
      low_price = open_price
      close_price = open_price

      allocate (bars(1))
      bars(1)%start_timestamp_ms = current_bar_start
      bars(1)%open = open_price
      bars(1)%high = high_price
      bars(1)%low = low_price
      bars(1)%close = close_price

      do i = 2, n
         tick_time = recorder%ticks(i)%timestamp_ms
         price = recorder%ticks(i)%price
         if (tick_time < current_bar_start + interval_ms) then
            if (price > high_price) high_price = price
            if (price < low_price) low_price = price
            close_price = price
            bars(bar_index + 1)%high = high_price
            bars(bar_index + 1)%low = low_price
            bars(bar_index + 1)%close = close_price
         else
            bar_index = bar_index + 1
            current_bar_start = ((tick_time - start_time)/interval_ms)*interval_ms + start_time
            open_price = price
            high_price = price
            low_price = price
            close_price = price
            if (bar_index + 1 > size(bars)) then
               call extend_bars(bars, bar_index + 1)
            end if
            bars(bar_index + 1)%start_timestamp_ms = current_bar_start
            bars(bar_index + 1)%open = open_price
            bars(bar_index + 1)%high = high_price
            bars(bar_index + 1)%low = low_price
            bars(bar_index + 1)%close = close_price
         end if
      end do

   end function aggregate_ticks

   subroutine extend_bars(bars, new_size)
      type(Bar), allocatable, intent(inout) :: bars(:)
      integer, intent(in) :: new_size
      type(Bar), allocatable :: temp(:)
      integer :: old_size, i
      old_size = size(bars)
      allocate (temp(new_size))
      temp(1:old_size) = bars
      call move_alloc(temp, bars)
   end subroutine extend_bars

   subroutine output_bar_csv(bars, filename)
      type(Bar), intent(in) :: bars(:)
      character(len=*), intent(in) :: filename
      integer :: i, unit
      open (newunit=unit, file=filename, action="write", status="replace")
      write (unit, '(A)') "timestamp_ms,open,high,low,close"
      do i = 1, size(bars)
         write (unit, '(I20,1X,F8.2,1X,F8.2,1X,F8.2,1X,F8.2)') bars(i)%start_timestamp_ms, &
            bars(i)%open, bars(i)%high, bars(i)%low, bars(i)%close
      end do
      close (unit)
   end subroutine output_bar_csv

   subroutine output_tick_csv(recorder, filename)
      type(TickRecorder), intent(in) :: recorder
      character(len=*), intent(in) :: filename
      integer :: i, unit, n
      open (newunit=unit, file=filename, action="write", status="replace")
      write (unit, '(A)') "timestamp_ms,price"
      n = recorder%count
      do i = 1, n
         write (unit, '(I20,1X,F8.2)') recorder%ticks(i)%timestamp_ms, recorder%ticks(i)%price
      end do
      close (unit)
   end subroutine output_tick_csv

end module csv_output_mod
