module fix_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use tick_data_mod
   implicit none
   private
   public :: output_fix_ticks

contains

   subroutine output_fix_ticks(recorder, ticker, filename)
      type(TickRecorder), intent(in) :: recorder
      character(len=*), intent(in) :: ticker
      character(len=*), intent(in) :: filename
      integer :: i, unit, n
      character(len=256) :: msg

      if (.not. allocated(recorder%ticks)) return
      n = recorder%count
      if (n <= 0) return

      open(newunit=unit, file=filename, action="write", status="replace")
      do i = 1, n
         write(msg, '("8=FIX.4.2|35=X|55=",A,"|60=",I0,"|44=",F12.2,"|10=000")') trim(ticker), &
            recorder%ticks(i)%timestamp_ms, recorder%ticks(i)%price
         write(unit,'(A)') trim(msg)
      end do
      close(unit)
   end subroutine output_fix_ticks

end module fix_output_mod
