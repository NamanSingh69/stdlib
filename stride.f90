program stride
  use stdlib_sorting, only: radix_sort, sort
  use stdlib_kinds, only: sp, dp, int32
  real(sp) :: x(6)=[5.,100.,3.,200.,1.,300.]; real(dp) :: d(6)=[5.,100.,3.,200.,1.,300.]; integer(int32) :: i(6)=[5,100,3,200,1,300]
  real(dp) :: w(6), e(3)=[3.,2.,1.]; type t; real(sp) :: a, b; end type; type(t) :: p(3)=[t(3.,30.),t(2.,20.),t(1.,10.)]
  call radix_sort(x(::2)); print '(a,6f7.1)','RES sp stride',x
  call radix_sort(d(::2)); print '(a,6f7.1)','RES dp stride',d
  call radix_sort(i(::2)); print '(a,6i7)','RES int stride',i
  call radix_sort(p%a); print '(a,6f7.1)','RES component',p
  w=0; call radix_sort(e, work=w(::2)); print '(a,9f7.1)','RES work stride',e,w
end program
