module utils

   public :: str

contains

   character(len=20) function str(k)
      integer, intent(in) :: k
      write (str, *) k
      str = adjustl(str)
   end function str

end module utils
