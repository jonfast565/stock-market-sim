module tick_data_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   implicit none
   private
   public :: Tick, TickRecorder, INITIAL_TICK_CAPACITY

   integer, parameter :: INITIAL_TICK_CAPACITY = 10000

   type :: Tick
      integer(int64) :: timestamp_ms
      real(dp)       :: price
   end type Tick

   type :: TickRecorder
      type(Tick), allocatable :: ticks(:)
      integer :: count = 0
      integer :: capacity = 0
   contains
      procedure :: record_tick => record_tick_proc
      procedure :: cleanup     => cleanup_tickrecorder
   end type TickRecorder

contains

   subroutine record_tick_proc(this, timestamp_ms, price)
      class(TickRecorder), intent(inout) :: this
      integer(int64), intent(in) :: timestamp_ms
      real(dp), intent(in) :: price

      if (.not. allocated(this%ticks)) then
         allocate(this%ticks(INITIAL_TICK_CAPACITY))
         this%capacity = INITIAL_TICK_CAPACITY
      end if

      if (this%count == this%capacity) then
         call expand_ticks(this)
      end if

      this%count = this%count + 1
      this%ticks(this%count)%timestamp_ms = timestamp_ms
      this%ticks(this%count)%price = price
   end subroutine record_tick_proc

   subroutine expand_ticks(this)
      class(TickRecorder), intent(inout) :: this
      type(Tick), allocatable :: new_ticks(:)
      integer :: new_capacity

      if (this%capacity == 0) then
         new_capacity = INITIAL_TICK_CAPACITY
      else
         new_capacity = 2 * this%capacity
      end if

      allocate(new_ticks(new_capacity))
      if (this%count > 0) then
         new_ticks(1:this%count) = this%ticks(1:this%count)
      end if

      if (allocated(this%ticks)) then
         deallocate(this%ticks)
      end if

      call move_alloc(new_ticks, this%ticks)
      this%capacity = new_capacity
   end subroutine expand_ticks

   subroutine cleanup_tickrecorder(this)
      class(TickRecorder), intent(inout) :: this
      if (allocated(this%ticks)) then
         deallocate(this%ticks)
      end if
      this%count = 0
      this%capacity = 0
   end subroutine cleanup_tickrecorder

end module tick_data_mod
