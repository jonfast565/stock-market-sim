module itch_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use tick_data_mod
   implicit none
   private
   public :: output_itch_ticks

contains

   subroutine output_itch_ticks(recorder, ticker, filename)
      type(TickRecorder), intent(in) :: recorder
      character(len=*), intent(in) :: ticker
      character(len=*), intent(in) :: filename
      integer :: unit, i, n

      if (.not. allocated(recorder%ticks)) return
      n = recorder%count
      if (n <= 0) return

      open(newunit=unit, file=filename, action="write", status="replace")
      do i = 1, n
         write(unit,'(A,"|",I0,"|",F12.4)') trim(ticker), &
            recorder%ticks(i)%timestamp_ms, recorder%ticks(i)%price
      end do
      close(unit)
   end subroutine output_itch_ticks

end module itch_output_mod
