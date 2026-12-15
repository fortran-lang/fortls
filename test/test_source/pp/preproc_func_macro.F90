#define PREFIX(name) lib_##name

module preproc_func_macro
  implicit none
contains
  subroutine PREFIX(init)()
  end subroutine PREFIX(init)
  subroutine PREFIX(finalize)()
  end subroutine PREFIX(finalize)
end module preproc_func_macro

program preproc_func_macro_user
  use preproc_func_macro, only: PREFIX(init), PREFIX(finalize)
  implicit none
  call lib_init()
  call lib_finalize()
end program preproc_func_macro_user
