module ftask
  implicit none
  private

  public :: say_hello
contains
  subroutine say_hello
    print *, "Hello, ftask!"
  end subroutine say_hello
end module ftask
