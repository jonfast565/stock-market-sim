module orderbook_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use orderbook_mod
   implicit none
   private
   public :: BookSnapshot, BookSnapshotRecorder, initialize_book_recorder, output_book_snapshots, &
      output_full_order_depth, DEFAULT_BOOK_DEPTH

   integer, parameter :: INITIAL_BOOK_SNAPSHOT_CAPACITY = 1000
   integer, parameter :: DEFAULT_BOOK_DEPTH = 5

   type :: BookSnapshot
      integer(int64) :: timestamp_ms = 0
      integer :: depth = DEFAULT_BOOK_DEPTH
      real(dp), allocatable :: bid_px(:)
      integer, allocatable :: bid_sz(:)
      real(dp), allocatable :: ask_px(:)
      integer, allocatable :: ask_sz(:)
   end type BookSnapshot

   type :: BookSnapshotRecorder
      type(BookSnapshot), allocatable :: snapshots(:)
      integer :: count = 0
      integer :: capacity = 0
      integer :: depth = DEFAULT_BOOK_DEPTH
   contains
      procedure :: record_snapshot => record_snapshot_proc
      procedure :: cleanup         => cleanup_snapshot_recorder
   end type BookSnapshotRecorder

contains

   subroutine initialize_book_recorder(recorder, depth)
      type(BookSnapshotRecorder), intent(inout) :: recorder
      integer, intent(in), optional :: depth

      if (allocated(recorder%snapshots)) deallocate(recorder%snapshots)
      recorder%count = 0
      recorder%capacity = 0
      recorder%depth = DEFAULT_BOOK_DEPTH
      if (present(depth)) recorder%depth = depth
   end subroutine initialize_book_recorder

   subroutine ensure_snapshot_capacity(recorder)
      type(BookSnapshotRecorder), intent(inout) :: recorder
      type(BookSnapshot), allocatable :: temp(:)
      integer :: new_capacity

      if (.not. allocated(recorder%snapshots)) then
         allocate(recorder%snapshots(INITIAL_BOOK_SNAPSHOT_CAPACITY))
         recorder%capacity = INITIAL_BOOK_SNAPSHOT_CAPACITY
         return
      end if

      if (recorder%count < recorder%capacity) return

      new_capacity = max(2*recorder%capacity, recorder%capacity + 1)
      allocate(temp(new_capacity))
      temp(1:recorder%count) = recorder%snapshots(1:recorder%count)
      call move_alloc(temp, recorder%snapshots)
      recorder%capacity = new_capacity
   end subroutine ensure_snapshot_capacity

   subroutine allocate_snapshot_arrays(snap, depth)
      type(BookSnapshot), intent(inout) :: snap
      integer, intent(in) :: depth
      snap%depth = depth
      if (.not. allocated(snap%bid_px)) allocate(snap%bid_px(depth))
      if (.not. allocated(snap%bid_sz)) allocate(snap%bid_sz(depth))
      if (.not. allocated(snap%ask_px)) allocate(snap%ask_px(depth))
      if (.not. allocated(snap%ask_sz)) allocate(snap%ask_sz(depth))
   end subroutine allocate_snapshot_arrays

   subroutine record_snapshot_proc(this, ob, timestamp_ms)
      class(BookSnapshotRecorder), intent(inout) :: this
      type(OrderBook), intent(in) :: ob
      integer(int64), intent(in) :: timestamp_ms
      integer :: idx

      call ensure_snapshot_capacity(this)
      this%count = this%count + 1
      idx = this%count

      call allocate_snapshot_arrays(this%snapshots(idx), this%depth)
      this%snapshots(idx)%timestamp_ms = timestamp_ms

      call ob%get_depth_snapshot(this%depth, this%snapshots(idx)%bid_px, this%snapshots(idx)%bid_sz, &
         this%snapshots(idx)%ask_px, this%snapshots(idx)%ask_sz)
   end subroutine record_snapshot_proc

   subroutine output_book_snapshots(recorder, filename)
      type(BookSnapshotRecorder), intent(in) :: recorder
      character(len=*), intent(in) :: filename
      integer :: unit, i, d

      if (.not. allocated(recorder%snapshots)) return
      if (recorder%count == 0) return

      open(newunit=unit, file=filename, action="write", status="replace")
      write(unit,'(A)', advance='no') "timestamp_ms"
      do d = 1, recorder%depth
         write(unit,'(A)', advance='no') ",bid_px"//trim(adjustl(to_string(d)))//",bid_sz"//trim(adjustl(to_string(d)))
      end do
      do d = 1, recorder%depth
         write(unit,'(A)', advance='no') ",ask_px"//trim(adjustl(to_string(d)))//",ask_sz"//trim(adjustl(to_string(d)))
      end do
      write(unit,'(A)') ""

      do i = 1, recorder%count
         write(unit,'(I20)', advance='no') recorder%snapshots(i)%timestamp_ms
         do d = 1, recorder%depth
            write(unit,'(A,F12.4,A,I0)', advance='no') ",", recorder%snapshots(i)%bid_px(d), ",", recorder%snapshots(i)%bid_sz(d)
         end do
         do d = 1, recorder%depth
            write(unit,'(A,F12.4,A,I0)', advance='no') ",", recorder%snapshots(i)%ask_px(d), ",", recorder%snapshots(i)%ask_sz(d)
         end do
         write(unit,'(A)') ""
      end do
      close(unit)
   end subroutine output_book_snapshots

   subroutine output_full_order_depth(ob, timestamp_ms, filename)
      type(OrderBook), intent(in) :: ob
      integer(int64), intent(in) :: timestamp_ms
      character(len=*), intent(in) :: filename
      integer :: unit

      open(newunit=unit, file=filename, action="write", status="replace")
      write(unit,'(A)') "timestamp_ms,event,order_id,actor_id,side,order_type,price,remaining_qty,visible_qty,stop_price"
      call write_collection(unit, timestamp_ms, "snapshot", ob%buy_limit_orders)
      call write_collection(unit, timestamp_ms, "snapshot", ob%sell_limit_orders)
      call write_collection(unit, timestamp_ms, "snapshot", ob%buy_market_orders)
      call write_collection(unit, timestamp_ms, "snapshot", ob%sell_market_orders)
      call write_collection(unit, timestamp_ms, "snapshot", ob%stop_orders)
      close(unit)
   end subroutine output_full_order_depth

   subroutine write_collection(unit, timestamp_ms, event, collection)
      integer, intent(in) :: unit
      integer(int64), intent(in) :: timestamp_ms
      character(len=*), intent(in) :: event
      type(OrderCollection), intent(in) :: collection
      integer :: i

      do i = 1, collection%count
         write(unit,'(I0,"," ,A,"," ,I0,"," ,I0,"," ,A,"," ,A,"," ,F12.4,"," ,I0,"," ,I0,"," ,F12.4)') &
            timestamp_ms, trim(event), collection%orders(i)%order_id, collection%orders(i)%actor_id, &
            trim(collection%orders(i)%side), &
            trim(collection%orders(i)%order_type), collection%orders(i)%price, collection%orders(i)%remaining_quantity, &
            collection%orders(i)%visible_quantity, collection%orders(i)%stop_price
      end do
   end subroutine write_collection

   pure function to_string(i) result(str)
      integer, intent(in) :: i
      character(len=12) :: str
      write(str,'(I0)') i
   end function to_string

   subroutine cleanup_snapshot_recorder(this)
      class(BookSnapshotRecorder), intent(inout) :: this
      if (allocated(this%snapshots)) then
         deallocate(this%snapshots)
      end if
      this%count = 0
      this%capacity = 0
   end subroutine cleanup_snapshot_recorder

end module orderbook_output_mod
