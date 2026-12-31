module h
  use stdlib_kinds, only: dp, sp, int8, int16, int32, int64
  implicit none
  character(60) :: names(400)=''; integer :: cnt(400)=0, nn=0
contains
  subroutine bad(n, info)
    character(*), intent(in) :: n, info
    integer :: i
    do i=1,nn
      if (names(i)==n) exit
    end do
    if (i>nn) then; nn=i; names(i)=n; end if
    cnt(i)=cnt(i)+1
    if (cnt(i)<=2) print '(a)', 'RES BAD '//trim(n)//' | '//info(1:min(len(info),400))
  end subroutine
  integer function ri(a,b)
    integer, intent(in) :: a,b
    real(dp) :: r
    call random_number(r); ri=a+int(r*(b-a+1)); ri=min(ri,b)
  end function
  function is(x) result(s)
    integer, intent(in) :: x(:)
    character(:), allocatable :: s
    character(2000) :: b
    write(b,'(*(i0,1x))') x; s=trim(b)
  end function
  function rs(x) result(s)
    real(dp), intent(in) :: x(:)
    character(:), allocatable :: s
    character(4000) :: b
    write(b,'(*(g0.8,1x))') x; s=trim(b)
  end function
  function ls(x) result(s)
    logical, intent(in) :: x(:)
    character(:), allocatable :: s
    integer :: i
    allocate(character(size(x)) :: s)
    do i=1,size(x); s(i:i)=merge('1','0',x(i)); end do
  end function
end module
module t
  use h
  implicit none
contains
  subroutine bs64(n)
    use stdlib_bitsets
    integer, intent(in) :: n
    type(bitset_64) :: a, b, c
    logical, allocatable :: la(:), lb(:), lc(:)
    integer :: i, p, q, st, op
    character(:), allocatable :: s
    real :: r(n)
    allocate(la(0:n-1), lb(0:n-1))
    call random_number(r); la=r>0.5; call random_number(r); lb=r>0.7
    if (ri(0,3)==0) lb=la
    call a%init(n); call b%init(n)
    do i=0,n-1; if (la(i)) call a%set(i); if (lb(i)) call b%set(i); end do
    do op=1,12
      p=ri(0,n-1); q=ri(0,n-1)
      select case(ri(1,14))
      case(1); call a%set(p,q); if (q>=p) la(p:q)=.true.
      case(2); call a%clear(p,q); if (q>=p) la(p:q)=.false.
      case(3); call a%flip(p,q); if (q>=p) la(p:q)=.not.la(p:q)
      case(4); call a%not(); la=.not.la
      case(5); call and(a,b); la=la.and.lb
      case(6); call or(a,b); la=la.or.lb
      case(7); call xor(a,b); la=la.neqv.lb
      case(8); call and_not(a,b); la=la.and..not.lb
      case(9); call a%flip(p); la(p)=.not.la(p)
      case(10); call a%to_string(s); call a%from_string(s)
      case(11); call a%write_bitset(s); call a%read_bitset(s,st); if (st/=0) then; call bad('bs read'//'bs64',s); call a%from_string(s(index(s,'B')+1:)); end if
      case(12); call a%set(p); la(p)=.true.
      case(13); call a%clear(p); la(p)=.false.
      case(14); if (q>=p) then; call extract(c,a,p,q); lc=la(p:q); if (c%bits()/=q-p+1) call bad('bs extract bits',is([n,p,q]))
         do i=0,q-p; if (c%test(i).neqv.la(p+i)) then; call bad('bs extract'//'bs64',is([n,p,q,i])); exit; end if; end do
         if (c%bit_count()/=count(la(p:q))) call bad('bs extract count'//'bs64',is([n,p,q])); end if
      end select
      do i=0,n-1; if (a%test(i).neqv.la(i)) then; call bad('bs op'//'bs64',is([n,p,q,i])//ls(la)); return; end if; end do
      if (a%bit_count()/=count(la)) call bad('bs count'//'bs64',is([n,p,q,int(a%bit_count()),count(la)]))
      if (a%all().neqv.all(la)) call bad('bs all'//'bs64',is([n])//ls(la))
      if (a%any().neqv.any(la)) call bad('bs any'//'bs64',is([n])//ls(la))
      if (a%none().neqv..not.any(la)) call bad('bs none'//'bs64',is([n]))
      if ((a==b).neqv.all(la.eqv.lb)) call bad('bs eq'//'bs64',is([n]))
      do i=n-1,0,-1; if (la(i).neqv.lb(i)) exit; end do
      if (i>=0) then; if ((a>b).neqv.la(i)) call bad('bs gt'//'bs64',is([n,i])); if ((a<b).neqv.lb(i)) call bad('bs lt'//'bs64',is([n,i]))
        if ((a>=b).neqv.la(i)) call bad('bs ge'//'bs64',is([n,i])); if ((a<=b).neqv.lb(i)) call bad('bs le'//'bs64',is([n,i]))
      else; if ((a>b).or.(a<b).or..not.(a>=b).or..not.(a<=b)) call bad('bs eqcmp'//'bs64',is([n])); end if
    end do
  end subroutine
  subroutine bslarge(n)
    use stdlib_bitsets
    integer, intent(in) :: n
    type(bitset_large) :: a, b, c
    logical, allocatable :: la(:), lb(:), lc(:)
    integer :: i, p, q, st, op
    character(:), allocatable :: s
    real :: r(n)
    allocate(la(0:n-1), lb(0:n-1))
    call random_number(r); la=r>0.5; call random_number(r); lb=r>0.7
    if (ri(0,3)==0) lb=la
    call a%init(n); call b%init(n)
    do i=0,n-1; if (la(i)) call a%set(i); if (lb(i)) call b%set(i); end do
    do op=1,12
      p=ri(0,n-1); q=ri(0,n-1)
      select case(ri(1,14))
      case(1); call a%set(p,q); if (q>=p) la(p:q)=.true.
      case(2); call a%clear(p,q); if (q>=p) la(p:q)=.false.
      case(3); call a%flip(p,q); if (q>=p) la(p:q)=.not.la(p:q)
      case(4); call a%not(); la=.not.la
      case(5); call and(a,b); la=la.and.lb
      case(6); call or(a,b); la=la.or.lb
      case(7); call xor(a,b); la=la.neqv.lb
      case(8); call and_not(a,b); la=la.and..not.lb
      case(9); call a%flip(p); la(p)=.not.la(p)
      case(10); call a%to_string(s); call a%from_string(s)
      case(11); call a%write_bitset(s); call a%read_bitset(s,st); if (st/=0) then; call bad('bs read'//'bslarge',s); call a%from_string(s(index(s,'B')+1:)); end if
      case(12); call a%set(p); la(p)=.true.
      case(13); call a%clear(p); la(p)=.false.
      case(14); if (q>=p) then; call extract(c,a,p,q); lc=la(p:q); if (c%bits()/=q-p+1) call bad('bs extract bits',is([n,p,q]))
         do i=0,q-p; if (c%test(i).neqv.la(p+i)) then; call bad('bs extract'//'bslarge',is([n,p,q,i])); exit; end if; end do
         if (c%bit_count()/=count(la(p:q))) call bad('bs extract count'//'bslarge',is([n,p,q])); end if
      end select
      do i=0,n-1; if (a%test(i).neqv.la(i)) then; call bad('bs op'//'bslarge',is([n,p,q,i])//ls(la)); return; end if; end do
      if (a%bit_count()/=count(la)) call bad('bs count'//'bslarge',is([n,p,q,int(a%bit_count()),count(la)]))
      if (a%all().neqv.all(la)) call bad('bs all'//'bslarge',is([n])//ls(la))
      if (a%any().neqv.any(la)) call bad('bs any'//'bslarge',is([n])//ls(la))
      if (a%none().neqv..not.any(la)) call bad('bs none'//'bslarge',is([n]))
      if ((a==b).neqv.all(la.eqv.lb)) call bad('bs eq'//'bslarge',is([n]))
      do i=n-1,0,-1; if (la(i).neqv.lb(i)) exit; end do
      if (i>=0) then; if ((a>b).neqv.la(i)) call bad('bs gt'//'bslarge',is([n,i])); if ((a<b).neqv.lb(i)) call bad('bs lt'//'bslarge',is([n,i]))
        if ((a>=b).neqv.la(i)) call bad('bs ge'//'bslarge',is([n,i])); if ((a<=b).neqv.lb(i)) call bad('bs le'//'bslarge',is([n,i]))
      else; if ((a>b).or.(a<b).or..not.(a>=b).or..not.(a<=b)) call bad('bs eqcmp'//'bslarge',is([n])); end if
    end do
  end subroutine
  subroutine s_int8(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    integer(int8) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=int(merge(ri(-3,3),ri(-120,120),ri(0,1)==0),int8)*int(1,int8); if (ri(0,9)==0) x(i)=-huge(x)-1_int8; if (ri(0,9)==0) x(i)=huge(x)
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort int8',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort int8',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index int8',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx int8',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable int8',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low int8',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint int8',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix int8',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select int8',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select int8',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_int16(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    integer(int16) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=int(merge(ri(-3,3),ri(-120,120),ri(0,1)==0),int16)*int(250,int16); if (ri(0,9)==0) x(i)=-huge(x)-1_int16; if (ri(0,9)==0) x(i)=huge(x)
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort int16',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort int16',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index int16',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx int16',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable int16',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low int16',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint int16',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix int16',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select int16',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select int16',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_int32(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    integer(int32) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=int(merge(ri(-3,3),ri(-120,120),ri(0,1)==0),int32)*int(17000000,int32); if (ri(0,9)==0) x(i)=-huge(x)-1_int32; if (ri(0,9)==0) x(i)=huge(x)
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort int32',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort int32',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index int32',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx int32',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable int32',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low int32',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint int32',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix int32',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select int32',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select int32',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_int64(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    integer(int64) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=int(merge(ri(-3,3),ri(-120,120),ri(0,1)==0),int64)*int(17000000,int64); if (ri(0,9)==0) x(i)=-huge(x)-1_int64; if (ri(0,9)==0) x(i)=huge(x)
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort int64',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort int64',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index int64',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx int64',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable int64',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low int64',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint int64',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix int64',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select int64',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select int64',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_sp(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    real(sp) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=real(ri(-50,50),sp)/7; if (ri(0,9)==0) x(i)=x(i)*1e30_sp; if (ri(0,9)==0) x(i)=0
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort sp',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort sp',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index sp',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx sp',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable sp',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low sp',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint sp',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix sp',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select sp',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select sp',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_dp(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    real(dp) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=real(ri(-50,50),dp)/7; if (ri(0,9)==0) x(i)=x(i)*1e30_dp; if (ri(0,9)==0) x(i)=0
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort dp',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort dp',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index dp',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx dp',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable dp',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low dp',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint dp',is([n]))
    z=x; call radix_sort(z,reverse=rev); if (any(z/=y)) call bad('radix dp',is([n]))
    if (n>0) then
      k=ri(1,n); z=x; call select(z,k,v); if (v/=merge(y(n+1-k),y(k),rev)) call bad('select dp',is([n,int(k)]))
      z=x; idx=[(i,i=1,n)]; call arg_select(z,idx,k,kk); if (x(kk)/=merge(y(n+1-k),y(k),rev)) call bad('arg_select dp',is([n,int(k)]))
    end if
  end subroutine

  subroutine s_char(n)
    use stdlib_sorting
    use stdlib_selection
    integer, intent(in) :: n
    character(3) :: x(n), y(n), z(n), v
    integer(int64) :: idx(n), i, j, k, kk
    integer(int32) :: idl(n), adj(n)
    logical :: rev
    do i=1,n
      x(i)=achar(ri(65,68))//achar(ri(65,70))//achar(ri(32,34))
    end do
    rev=ri(0,1)==1
    y=x
    do i=2,n
      v=y(i); j=i-1
      do while (j>=1)
        if (rev) then; if (.not.(y(j)<v)) exit; else; if (.not.(y(j)>v)) exit; end if
        y(j+1)=y(j); j=j-1
      end do
      y(j+1)=v
    end do
    z=x; call sort(z,reverse=rev); if (any(z/=y)) call bad('sort char',is([n]))
    z=x; call ord_sort(z,reverse=rev); if (any(z/=y)) call bad('ord_sort char',is([n]))
    z=x; call sort_index(z,idx,reverse=rev); if (any(z/=y)) call bad('sort_index char',is([n])); if (any(x(idx)/=y)) call bad('sort_index idx char',is([n,merge(1,0,rev)]))
    do i=2,n; if (y(i)==y(i-1).and.idx(i)<idx(i-1)) then; call bad('sort_index unstable char',is([n,merge(1,0,rev)])); exit; end if; end do
    z=x; call sort_index(z,idl,reverse=rev); if (any(x(idl)/=y)) call bad('sort_index low char',is([n]))
    adj=[(int(i),i=1,n)]; z=x; call sort_adjoint(z,adj,reverse=rev); if (any(z/=y).or.any(x(adj)/=y)) call bad('sort_adjoint char',is([n]))
    
  end subroutine

  subroutine strs()
    use stdlib_strings
    use stdlib_string_type, only: string_type, char_=>char, assignment(=)
    character(:), allocatable :: s, p, r, w, g
    integer :: i, n, m, k, first, last, str, occ, e, c
    logical :: ov
    n=ri(0,12); m=ri(1,3); allocate(character(n)::s); allocate(character(m)::p); 
    do i=1,n; s(i:i)=achar(ri(97,98)); if (ri(0,5)==0) s(i:i)=' '; end do
    do i=1,m; p(i:i)=achar(ri(97,98)); end do
    r=repeat('x',ri(0,3))
    ov=ri(0,1)==1; occ=ri(1,4); c=0; k=0; e=0; i=1
    do while (i+m-1<=n)
      if (s(i:i+m-1)==p) then; c=c+1; if (c==occ) k=i; i=merge(i+1,i+m,ov); else; i=i+1; end if
    end do
    if (find(s,p,occ,ov)/=k) call bad('find',s//'|'//p//'|'//is([occ,merge(1,0,ov),find(s,p,occ,ov),k]))
    if (count(s,p,ov)/=c) call bad('count',s//'|'//p//'|'//is([merge(1,0,ov),count(s,p,ov),c]))
    w=''; i=1
    do while (i<=n)
      if (i+m-1<=n) then; if (s(i:i+m-1)==p) then; w=w//r; i=i+m; cycle; end if; end if
      w=w//s(i:i); i=i+1
    end do
    g=replace_all(s,p,r); if (g/=w.or.len(g)/=len(w)) call bad('replace_all',s//'|'//p//'|'//r//'|'//g//'|'//w)
    ! python like slice, 1 based inclusive
    first=ri(-3,16); last=ri(-3,16); str=ri(-4,4)
    w=''; if (str==0) str=1
    if (str>0) then; do i=first,last,str; if (i>=1.and.i<=n) w=w//s(i:i); end do
    else; do i=first,last,str; if (i>=1.and.i<=n) w=w//s(i:i); end do; end if
    g=slice(s,first,last,str); if (len(g)/=len(w).or.g/=w) call bad('slice',s//'|'//is([first,last,str])//'|'//g//'|'//w)
    w=''; do i=merge(1,n,str>0),merge(n,1,str>0),str; w=w//s(i:i); end do
    g=slice(s,stride=str); if (len(g)/=len(w).or.g/=w) call bad('slice stride only',s//'|'//is([str])//'|'//g//'|'//w)
    w=''; do i=first,merge(n,1,str>0),str; if (i>=1.and.i<=n) w=w//s(i:i); end do
    g=slice(s,first=first,stride=str); if (len(g)/=len(w).or.g/=w) call bad('slice first',s//'|'//is([first,str])//'|'//g//'|'//w)
    w=''; do i=merge(1,n,str>0),last,str; if (i>=1.and.i<=n) w=w//s(i:i); end do
    g=slice(s,last=last,stride=str); if (len(g)/=len(w).or.g/=w) call bad('slice last',s//'|'//is([last,str])//'|'//g//'|'//w)
    k=ri(0,15); g=padl(s,k,'*'); w=repeat('*',max(0,k-n))//s; if (g/=w.or.len(g)/=len(w)) call bad('padl',s)
    g=padr(s,k,'*'); w=s//repeat('*',max(0,k-n)); if (g/=w.or.len(g)/=len(w)) call bad('padr',s)
    g=strip(s); w=trim(adjustl(s)); if (g/=w.or.len(g)/=len(w)) call bad('strip',s//'|'//g)
    g=chomp(s,substring=p); w=s; do while (len(w)>=m); if (w(len(w)-m+1:)/=p) exit; w=w(1:len(w)-m); end do
    if (g/=w.or.len(g)/=len(w)) call bad('chomp sub',s//'|'//p//'|'//g//'|'//w)
    if (starts_with(s,p).neqv.(index(s,p)==1)) call bad('starts',s//'|'//p)
    k=n-m+1; ov=.false.; if (k>=1) ov=s(k:)==p; if (ends_with(s,p).neqv.ov) call bad('ends',s//'|'//p)
    k=ri(-huge(1),huge(1)); if (ri(0,1)==0) k=ri(-200,200)
    w=to_string(k); read(w,*) i; if (i/=k) call bad('to_string int',to_string(k)//is([k]))
    g=zfill(to_string(k),8); if (len(g)/=max(8,len(to_string(k)))) call bad('zfill',g)
    if (k>=0) then; read(g,*) i; if (i/=k) call bad('zfill value',g); end if
  end subroutine
  subroutine num()
    use stdlib_str2num
    use stdlib_strings, only: to_string
    character(40) :: b; real(dp) :: r, q; integer :: k; real(sp) :: f, f2; integer(int64) :: l; integer(int8) :: i8
    call random_number(r); r=(r-0.5)*10._dp**ri(-30,30)
    select case(ri(1,5))
    case(1); write(b,'(es25.16e3)') r
    case(2); write(b,'(g0)') r
    case(3); write(b,'(f0.6)') r/10._dp**10
    case(4); write(b,'(i0)') ri(-huge(1),huge(1))
    case(5); write(b,'(i0,a,i0)') ri(-999,999),'e',ri(-25,25)
    end select
    b=adjustl(b); read(b,*) q; r=to_num(trim(b),r); if (abs(r-q)>4*spacing(abs(q))) call bad('to_num dp',trim(b)//' '//rs([r,q]))
    read(b,*) f; f2=to_num(trim(b),f2); if (abs(f-f2)>4*spacing(abs(f)).and.abs(q)<1d37.and.abs(q)>1d-36) call bad('to_num sp',trim(b)//' '//rs([real(f,dp),real(f2,dp)]))
    k=ri(-huge(1),huge(1)); if (to_num(to_string(k),k)/=k) call bad('to_num int',to_string(k))
  end subroutine
  subroutine mathy()
    use stdlib_math
    integer :: a,b,g,i,n,s,m; integer, allocatable :: v(:), w(:), e(:,:), c(:,:); real(dp), allocatable :: x(:), y(:)
    a=ri(-60,60); b=ri(-60,60); g=0; do i=1,60; if (mod(a,i)==0.and.mod(b,i)==0) g=i; end do; if (a==0.and.b==0) g=0
    if (gcd(a,b)/=g) call bad('gcd',is([a,b,gcd(a,b),g]))
    a=ri(-10,10); b=ri(-10,10); s=ri(-4,4)
    v=arange(a,b,s); if (s==0) s=1; s=sign(s,b-a); if (b==a) s=abs(s); w=[(i,i=a,b,s)]; if (size(v)/=size(w)) then; call bad('arange int',is([a,b,s,-99,v,-99,w])); else if (any(v/=w)) then; call bad('arange int v',is([a,b,s,-99,v,-99,w])); end if
    x=arange(real(a,dp),real(b,dp),real(s,dp)); if (size(x)/=size(w)) then; call bad('arange dp',is([a,b,s])//rs(x)); else if (any(abs(x-w)>1d-12)) then; call bad('arange dp v',is([a,b,s])//rs(x)); end if
    n=ri(0,9); x=linspace(real(a,dp),real(b,dp),n); y=[(a+(b-a)*real(i,dp)/max(1,n-1),i=0,n-1)]; if (n==1) y=[real(b,dp)]; if (size(x)/=size(y)) then; call bad('linspace',is([n])); else if (any(abs(x-y)>1d-12)) then; call bad('linspace v',is([a,b,n])//rs(x)); end if
    if (n>0) then; if (x(n)/=b) call bad('linspace end',is([a,b,n])); end if
    n=ri(1,9); m=ri(0,4); v=[(ri(-9,9),i=1,n)]; w=v; do i=1,min(m,n); w=w(2:)-w(:size(w)-1); end do; if (m>=n) w=[integer::]
    if (size(diff(v,m))/=size(w)) then; call bad('diff size',is([n,m,-99,diff(v,m)])); else if (any(diff(v,m)/=w)) then; call bad('diff',is([n,m,-99,diff(v,m),-99,w])); end if
    w=[(ri(-9,9),i=1,ri(0,3))]; block; integer, allocatable :: z(:), u(:); z=[w,v,w]; do i=1,m; if (size(z)==0) exit; z=z(2:)-z(:size(z)-1); end do; u=diff(v,m,w,w)
      if (size(u)/=size(z)) then; call bad('diff pp size',is([n,m,size(w),-99,u,-99,z])); else if (any(u/=z)) then; call bad('diff pp',is([n,m,size(w),-99,u,-99,z])); end if; end block
    n=ri(1,4); b=ri(1,4); e=reshape([(ri(-9,9),i=1,n*b)],[n,b]); do i=1,2; m=ri(1,3); if (i==1) then; c=e; do g=1,min(m,n-1); c=c(2:,:)-c(:size(c,1)-1,:); end do; else; c=e; do g=1,min(m,b-1); c=c(:,2:)-c(:,:size(c,2)-1); end do; end if
      if (m<size(e,i)) then; if (any(shape(diff(e,m,i))/=shape(c))) then; call bad('diff2 shape',is([shape(e),m,i,shape(diff(e,m,i))])); else if (any(diff(e,m,i)/=c)) then; call bad('diff2',is([shape(e),m,i])); end if; end if; end do
  end subroutine
  subroutine statsy()
    use stdlib_stats
    use, intrinsic :: ieee_arithmetic
    integer :: n,m,i,j,d,o; real(dp), allocatable :: x(:,:), r(:), w(:), v(:), c(:,:), cw(:,:), u1(:), u2(:); logical, allocatable :: k(:,:), kk(:); real(dp) :: a,b,s; logical :: corr_; integer, allocatable :: xi(:,:)
    real(dp), allocatable :: x3(:,:,:), r3(:,:), cen(:); logical, allocatable :: k3(:,:,:); integer :: p, q
    n=ri(1,7); m=ri(1,5); allocate(x(n,m),k(n,m)); do j=1,m; do i=1,n; x(i,j)=ri(-20,20); k(i,j)=ri(0,3)>0; end do; end do; xi=nint(x); corr_=ri(0,1)==1
    do d=1,2
      w=[real(dp)::]; r=w; u1=w; u2=w
      do i=1,size(x,3-d)
        if (d==1) then; v=pack(x(:,i),k(:,i)); else; v=pack(x(i,:),k(i,:)); end if
        a=sum(v)/size(v); w=[w,a]; b=sum((v-a)**2)/(size(v)-merge(1,0,corr_)); if (size(v)==1.and.corr_) b=ieee_value(b,ieee_quiet_nan); r=[r,b]; u1=[u1,med(v)]
      end do
      call cmp('mean dim mask',mean(x,d,k),w,[n,m,d]); call cmp('var dim mask',var(x,d,k,corr_),r,[n,m,d,merge(1,0,corr_)]); call cmp('median dim mask',median(x,d,k),u1,[n,m,d]); call cmp('median int dim mask',median(xi,d,k),u1,[n,m,d]); call cmp('mean int dim mask',mean(xi,d,k),w,[n,m,d]); call cmp('var int dim mask',var(xi,d,k,corr_),r,[n,m,d])
      w=[real(dp)::]; r=w; u1=w; u2=w; o=ri(1,4)
      do i=1,size(x,3-d)
        if (d==1) then; v=x(:,i); else; v=x(i,:); end if
        a=sum(v)/size(v); w=[w,a]; b=sum((v-a)**2)/(size(v)-merge(1,0,corr_)); if (size(v)==1.and.corr_) b=ieee_value(b,ieee_quiet_nan); r=[r,b]; u1=[u1,med(v)]; u2=[u2,sum((v-a)**o)/size(v)]
      end do
      call cmp('mean dim',mean(x,d),w,[n,m,d]); call cmp('var dim',var(x,d,corrected=corr_),r,[n,m,d]); call cmp('median dim',median(x,d),u1,[n,m,d]); call cmp('moment dim',moment(x,o,d),u2,[n,m,d,o]); call cmp('moment int dim',moment(xi,o,d),u2,[n,m,d,o])
      u2=[(sum(merge(pick(x,d,i)-w(i),0._dp,.true.)**o)/size(x,d),i=1,size(x,3-d))]
      cen=[(real(ri(-3,3),dp),i=1,size(x,3-d))]; u2=[(sum((pick(x,d,i)-cen(i))**o)/size(x,d),i=1,size(x,3-d))]; call cmp('moment dim center',moment(x,o,d,cen),u2,[n,m,d,o])
      ! covariance: variables along the other dimension
      p=size(x,3-d); q=size(x,d); allocate(cw(p,p)); do i=1,p; do j=1,p; cw(i,j)=sum((pick(x,d,i)-w(i))*(pick(x,d,j)-w(j)))/(q-merge(1,0,corr_)); end do; end do
      if (q>1) then; c=cov(x,d,corrected=corr_); if (any(shape(c)/=[p,p])) then; call bad('cov shape',is([n,m,d])); else; call cmp('cov',[c],[cw],[n,m,d]); end if; c=cov(xi,d,corrected=corr_); call cmp('cov int',[c],[cw],[n,m,d]); end if
      deallocate(cw)
      allocate(cw(p,p)); do i=1,p; do j=1,p; kk=pickl(k,d,i).and.pickl(k,d,j); u1=pack(pick(x,d,i),kk); u2=pack(pick(x,d,j),kk); a=sum(u1)/size(u1); b=sum(u2)/size(u2); cw(i,j)=sum((u1-a)*(u2-b))/(size(u1)-merge(1,0,corr_)); end do; end do
      c=cov(x,d,k,corr_); call cmp('cov mask',[c],[cw],[n,m,d,merge(1,0,corr_)]); c=cov(xi,d,k,corr_); call cmp('cov mask int',[c],[cw],[n,m,d,merge(1,0,corr_)])
      do i=1,p; do j=1,p; kk=pickl(k,d,i).and.pickl(k,d,j); u1=pack(pick(x,d,i),kk); u2=pack(pick(x,d,j),kk); a=sum(u1)/size(u1); b=sum(u2)/size(u2); cw(i,j)=sum((u1-a)*(u2-b))/sqrt(sum((u1-a)**2)*sum((u2-b)**2)); end do; end do
      c=corr(x,d,k); call cmp('corr mask',[c],[cw],[n,m,d]); deallocate(cw)
    end do
    v=pack(x,k); a=sum(v)/size(v); call cmp('mean all mask',[mean(x,k)],[a],[n,m]); call cmp('median all mask',[median(x,k)],[med(v)],[n,m]); call cmp('median all',[median(x)],[med([x])],[n,m])
    b=sum((v-a)**2)/(size(v)-merge(1,0,corr_)); if (size(v)==1.and.corr_) b=ieee_value(b,ieee_quiet_nan); call cmp('var all mask',[var(x,k,corr_)],[b],[n,m,merge(1,0,corr_)])
    p=ri(1,3); q=ri(1,4); allocate(x3(n,p,q),k3(n,p,q)); do d=1,q; do j=1,p; do i=1,n; x3(i,j,d)=ri(-9,9); k3(i,j,d)=ri(0,3)>0; end do; end do; end do
    allocate(r3(n,p)); do i=1,n; do j=1,p; v=pack(x3(i,j,:),k3(i,j,:)); r3(i,j)=med(v); end do; end do; call cmp('median3 3 mask',[median(x3,3,k3)],[r3],[n,p,q]); do i=1,n; do j=1,p; r3(i,j)=med(x3(i,j,:)); end do; end do; call cmp('median3 3',[median(x3,3)],[r3],[n,p,q])
    deallocate(r3); allocate(r3(n,q)); do i=1,n; do j=1,q; v=pack(x3(i,:,j),k3(i,:,j)); a=sum(v)/size(v); r3(i,j)=sum((v-a)**3)/size(v); end do; end do; call cmp('moment3 2 mask',[moment(x3,3,2,mask=k3)],[r3],[n,p,q])
    do i=1,n; do j=1,q; v=pack(x3(i,:,j),k3(i,:,j)); a=sum(v)/size(v); b=sum((v-a)**2)/size(v); r3(i,j)=b; end do; end do; call cmp('var3 2 mask',[var(x3,2,k3,.false.)],[r3],[n,p,q])
  end subroutine
  function pick(x,d,i) result(v)
    real(dp), intent(in) :: x(:,:); integer, intent(in) :: d,i; real(dp), allocatable :: v(:)
    if (d==1) then; v=x(:,i); else; v=x(i,:); end if
  end function
  function pickl(x,d,i) result(v)
    logical, intent(in) :: x(:,:); integer, intent(in) :: d,i; logical, allocatable :: v(:)
    if (d==1) then; v=x(:,i); else; v=x(i,:); end if
  end function
  real(dp) function med(v)
    use, intrinsic :: ieee_arithmetic
    real(dp), intent(in) :: v(:); real(dp) :: y(size(v)), t; integer :: i,j,n
    n=size(v); med=ieee_value(med,ieee_quiet_nan); if (n==0) return
    y=v; do i=1,n; do j=i+1,n; if (y(j)<y(i)) then; t=y(i); y(i)=y(j); y(j)=t; end if; end do; end do
    med=(y((n+1)/2)+y(n/2+1))/2
  end function
  subroutine cmp(n,a,b,k)
    character(*), intent(in) :: n; real(dp), intent(in) :: a(:), b(:); integer, intent(in) :: k(:); integer :: i
    if (size(a)/=size(b)) then; call bad(n//' size',is([k,size(a),size(b)])); return; end if
    do i=1,size(a); if (a(i)/=a(i).and.b(i)/=b(i)) cycle; if (.not.abs(a(i)-b(i))<=1d-9*(1+abs(b(i)))) then; call bad(n,is([k,i])//'| got '//rs(a)//'| want '//rs(b)); return; end if; end do
  end subroutine
end module

program hunt
  use h; use t
  implicit none
  integer :: i, n
  integer, allocatable :: sd(:)
  call random_seed(size=n); allocate(sd(n)); sd=[(17*i+1,i=1,n)]; call random_seed(put=sd)
  do i=1,3000
    call bs64(ri(1,64)); call bslarge(ri(1,200)); call bslarge(64*ri(1,3)+ri(-1,1))
  end do
  do i=1,1500
    n=ri(0,60); if (mod(i,50)==0) n=ri(500,2000)
    call s_int8(n); call s_int16(n); call s_int32(n); call s_int64(n); call s_sp(n); call s_dp(n); call s_char(n)
  end do
  do i=1,60000; call strs(); call num(); end do
  do i=1,20000; call mathy(); call statsy(); end do
  do i=1,nn; print '(a,i0,2a)','RES SUM ',cnt(i),' x ',trim(names(i)); end do
  print '(a)','RES done'
end program
