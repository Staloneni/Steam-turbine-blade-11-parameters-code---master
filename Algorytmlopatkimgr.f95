! Funkcja do obliczania powierzchni łopatki
function A(x_1,y_1,x_2,y_2,x_3,y_3) 
  
 ! Zmienne liczbowe potrzebne do wyliczenia powierzchni
 real :: x_1, y_1, x_2, y_2, x_3, y_3, A 
  
  ! Składowa funkcji do obliczenia powierzchni
  A = abs(x_1*y_2+y_1*x_3+y_3*x_2-y_2*x_3-y_1*x_2-x_1*y_3)/2 
 
end function

program Algorytmlopatki
  implicit none
   
   ! Zmienne liczbowe do prowadzenia obliczeń w pętlach
    integer i, ierror, j, m
   
   ! Definiowanie tablic do współrzędnych po stronie ssącej (S) i ciśnieniowej (P)
    real, dimension(152) :: XS, YS, XP, YP

   ! Definicja zmiennych liczbowych 
    real :: D, R, Pi, z, t, R_TE, R_LE,  o, c_x, c_t
    real :: po, k, x, y, yo, yw, xw
    real :: B_in, Bout, B_out, e_in, e_out,S_dzeta, B_1, B_2, B_3, B_4, B_5
    real :: x_1, y_1, x_2, y_2, x_3, y_3, x_4, y_4, x_5, y_5
    real :: x_6, y_6, x_7, y_7, x_8, y_8, x_9, y_9, x_0, y_0, x_01, x_02
    real ::  R_0, YY2, s,x_cg, y_cg, A1, A2, A, Area, Tmax, Tm, n, Fk, Sigma, Zapis
    real :: DS, CS, BS, AS, DP, CP, BP, AP, DXP, DXS
    real :: Stagger, Zweifel, Sol, Pcti, Pcte, Thetac, CL, Xinfl
    character(len=50) :: typ, PrzeliczPro, CieciwaZada, Nazwastopnia, Nazwaparamtery

   ! Definiowanie wartości zmiennych liczbowych
    Pi = 3.14 ! Liczba Pi
    D = 600 ! Średnica wirnika w mm
    R = D/2 ! Promień wirnika w mm
    PrzeliczPro = "N" ! Zmienna określająca czy program ma przeliczyć promienie krawędzi spływowej i natarcia lub zostawić podaną wartość (T - tak, N - nie)
    CieciwaZada = "T" ! Wartość T - tak oznacza, że cięciwa zostałą zadana i na niej podstawie porgram ma oprzetć model łopatki, przy wartości N - nie, cięicwa zostanie wyliczona na końcu algorytmu
   
    c_x = 0 ! Cięciwa osiowa łopatki w mm (podanie wartości 0 sprawi, że program wyznaczy ją za pomocą wzoru)
    o = 0 ! Szerokość gardła w mm (podanie wartości 0 sprawi, że program wyznaczy ją za pomocą wzoru)
    c_t = 0 ! Cięciwa styczna/obwodowa łopatki w mm (podanie wartości 0 sprawi, że program wyznaczy ją za pomocą wzoru) 
    
   ! Wartość przesunięcia profili na wykresie dla lepszego zobrazowania kanału między łopatkowego
    po = 30 ! Poprawka odsunięcia punktów od osi y dla stopnia kierowniczego
    yw = 50 ! Poprawka odsunięcia punktów od osi y dla stopnia wirnikowego
    xw = 75 ! Poprawka odsunięcia punktów od osi y dla stopnia wirnikowego

   ! Określenie profilu do generowanie, wymagana jest ręczna zmiana tej wartości bo fortran 95 nie zezwalana na zamianę zmiennych w pętli
    m = 1 ! Liczba 1 określia obliczenia dla kieronicy, liczba 2 obliczenia dla wirnika
    
    ! Akutlanie badany czynnik - toulen

    ! Deifiniowanie nazwy poszczególnych plików do zapisu współrzędnych i parametrów łopatki
    if (m == 1) then
      typ = "kierowniczy"
      Nazwastopnia = "Model stopnia kierowniczego dla ethane duze.txt"
      Nazwaparamtery = "Parametry lopatki kierowniczej ethane duze.txt"
      Zapis = 1
    end if 

    if (m == 2) then
       typ = "wirnikowy"
       Nazwastopnia = "Model stopnia wirnikowego dla ethane duze.txt"
       Nazwaparamtery = "Parametry lopatki wirnikowej dla ethane duze.txt"
       Zapis = 2
    end if

 do while (m < 3) 
  do while (n < 1)
    
    if (m == 1) then ! Dane dla pofilu kierowniczego
      s = 72 ! Cięciwa łopatki, przy wartości 0 algortym wyznnaczy jej wartość na podstawie wzoru
      B_in = 0 ! Kąt profilu łopatkowego na wlocie w stopniach
      Bout = 24.2 ! Kąt profilu łopatkowego na wylocie w stopniach
      B_out = Bout-90 ! Kąt wylotowy osiowy łopatki w stopniach (wartość ujemna potrzebna ze względów przyjętego algorytmu)
      z = 42 ! Liczba łopatek
      R_LE = 0.8 ! Promień koła krawędzi wiodącej/natarcia (the trailing edge circle) w mm 
      R_TE = 0.7 ! Promień koła krawędzi spływowej (the leading edge circle) w mm 
      S_dzeta = 8 ! Dzeta, kąt zakrętu profilu łopatki (unguided turning) w stopniach
      e_in = 32 ! Kąt półklinowy na wlocie/na krawędzi natarcia (half wedge angle) w stopniach, dobierna wartość maksymalna jaką pozwala program
      Fk = 2741.00 ! Siła oddziałująca na łopatkę kierowniczą w N
      yo = 65 ! Kąta obortu profilu łopatkowego w stopniach w kieurnku osiowym

    else if (m == 2) then ! Dane dla pofilu wirnikowego
      s = 31 ! Cięciwa łopatki, przy wartości 0 algortym wyznnaczy jej wartość na podstawie wzoru
      B_in = 24.2 ! Kąt profilu łopatkowego na wlocie w stopniach
      Bout = 21.2 ! Kąt profilu łopatkowego na wylocie w stopniach
      B_out = Bout-90 ! Kąt wylotowy osiowy łopatki w stopniach (wartość ujemna potrzebna ze względów przyjętego algorytmu)
      B_in = 90-B_in
      z = 116 ! Liczba łopatek
      R_LE = 0.3 ! Promień koła krawędzi wiodącej/natarcia (the trailing edge circle) w mm 
      R_TE = 0.3 ! Promień koła krawędzi spływowej (the leading edge circle) w mm 
      S_dzeta = 12 ! Dzeta, kąt zakrętu profilu łopatki (unguided turning) w stopniach
      e_in = 10 ! Kąt półklinowy na wlocie/na krawędzi natarcia (half wedge angle) w stopniach, dobierna wartość ....?
      Fk = 381.00 ! Siła oddziałująca na łopatkę wirnikową w N
          
    end if 
    
    ! Stałe wynikowe/obliczeniowe
    e_out = 0.5*S_dzeta ! Kąt półklinowy wylotowy/na krawędzi spływowej (exit wedge angle) w stopniach
    B_1 = B_out - e_out ! Kąt w punkcie 1, w stponiach
    B_2 = B_out - e_out + S_dzeta ! Kąt w punkcie 2, w stponiach
    B_3 = B_in + e_in ! Kąt w punkcie 3, w stponiach   
    B_4 = B_in - e_in ! Kąt w punkcie 4, w stponiach
    B_5 = B_out + e_out ! Kąt w punkcie 5, w stponiach
    t = 2*Pi*R/z ! Podziałka

   ! Funkcje/wozry do wyznaczenia wartości które nie zostały podane
    if ( S_dzeta <= 0 ) then
      S_dzeta = 0.01
    end if

    if (PrzeliczPro == "T") then
      if ( R_TE >= 2.0 ) then
        R_TE = R_TE/100*2*Pi*R/z*cos(B_out*Pi/180)/2
      end if

      if ( R_LE >= 2.0 ) then
        R_LE = R_LE/100*2*Pi*R/z*cos(B_in*Pi/180)/2
      end if
    else if (PrzeliczPro == "N") then 
      R_LE = R_LE
      R_TE = R_TE
    end if
    
    if ( o <= 0 ) then
      o = t*cos(B_out*Pi/180)-2*R_TE
    end if
    
    if ( c_x <= 0 ) then
      c_x = 4*Pi*R/0.8/z*sin((B_in-B_out)*Pi/180)*cos(B_out*Pi/180)/cos(B_in*Pi/180)
    end if

   ! Wyznczanie punktów chaakterystycznych łopatki
    x_1 = c_x - R_TE*(1+sin(B_1*Pi/180)) ! Współrzędna x punktu nr 1
    y_1 =  R_TE*cos(B_1*Pi/180) ! Współrzędna y punktu nr 1

    x_2 = c_x - R_TE + ((o+R_TE)*sin(B_2*Pi/180)) ! Współrzędna x punktu nr 2 
    y_2 = t - ((o+R_TE)*cos(B_2*Pi/180)) ! Współrzędna y punktu nr 2 

    x_3 = R_LE*(1-sin(B_3*Pi/180)) ! Współrzędna x punktu nr 3    
       
   ! Funkcje/wozry do wyznaczenia wartości które nie zostały podane
    if (CieciwaZada == "T") then
        
     c_t =  sqrt(s*s - c_x*c_x) ! Wyznaczenie cięciwy stycznej/obwodowej dla zadanej cięciwy łopatki 

    else if (CieciwaZada == "N") then ! Wzór do wyznaczenia cięciwy łopatki jeśli nie została zadana 
     if ( c_t <= 0 ) then
      c_t = y_2+180/Pi*(x_2-x_3)/(B_2-B_3)*log(cos(B_2*Pi/180)/cos(B_3*Pi/180))-R_LE*cos(B_3*Pi/180)
     end if
 
     if ( c_t < 20.0 ) then
      c_t = c_x*tan(c_t*Pi/180)
     end if

    end if

    y_3 = c_t + R_LE*cos(B_3*Pi/180) ! Współrzędna y punktu nr 3
  
    x_4 = R_LE*(1+sin(B_4*Pi/180)) ! Współrzędne x punktu 4
    y_4 = c_t - R_LE*cos(B_4*Pi/180) ! Współrzędne y punktu 4 

    x_5 = c_x - R_TE*(1-sin(B_5*Pi/180)) ! Współrzędne x punktu 5 
    y_5 = -R_TE*cos(B_5*Pi/180) ! Współrzędne y punktu 5 

   ! Współrzędne pomocnicze łopatki
    x_6 = c_x ! Współrzędne x punktu 6
    y_6 = 0 ! Współrzędne y punktu 6

    x_7 = c_x - R_TE ! Współrzędne x punktu 7
    y_7 = 0 ! Współrzędne y punktu 7
    
    x_8 = 0 ! Współrzędne x punktu 8
    y_8 = c_t ! Współrzędne y punktu 8
    
    x_9 = R_LE ! Współrzędne x punktu 9
    y_9 = c_t ! Współrzędne y punktu 9

   ! Wyznaczanie współrzędnych centralnych okręgu i promienia odkrytego skrętu (uncovered turn circle) po stronie ssącej między punktami 2 i 1 
    x_01 = (y_1-y_2)*tan(B_1*Pi/180)*tan(B_2*Pi/180)+x_1*tan(B_2*Pi/180)-x_2*tan(B_1*Pi/180) ! Pomocnicza funkcja do obliczeń
    x_02 = (tan(B_2*Pi/180)-tan(B_1*Pi/180)) ! Pomocnicza funkcja do obliczeń
    x_0 = x_01/x_02 ! Współrzędna centralna x koła osadzonego na łuku między punktami 2 i 1
    y_0 = -(x_0-x_1)/tan(B_1*Pi/180)+y_1 ! Współrzędna centrlana y koła osadzonego na łuku między punktami 2 i 1
    R_0 = sqrt((x_1-x_0)**2+(y_1-y_0)**2) ! Promień koła/łuku osadzonego między punktami 2 i 1

    ! Przeprowadzenie obliczeń iteracyjnych dla kąta klina wyjściowego celem usunięcia nieciągłosci w gardle, jeśli się pojawi
    YY2 = y_0 + sqrt(R_0*R_0-(x_2-x_0)**2) ! Współrzędna y porównacza mająca na celu porówanie przesunięcia łuku względem punktu y_2

    ! Przyjeto, że nieciagłość w gardle pojawi się jeśli wartość wyrażenia będzie większa od 0.5, można ją dowolnie ustawić w zależności od prezyzji obliczeń
    do while ( abs(y_2 - YY2) > 0.5 ) 
      
      ! Nieciagosc w gardle usunięta jeśli zostanie spełnione rówanie powyżej
      e_out = e_out*(y_2/YY2)**4 
    
     ! Jeśli wartość kąta klina wyjściowego po kolejnych iteracjach osiagnie wartość 0.01 to oznaczać będzie, że kąta zmierza do wartości ujemnych co jest błędną wartością
     if ( e_out < 0.01 ) then
      write (*,'(A)') "Iteracja kata klina wyjsciowego sie nie powiodla!"
      write (*,'(A)') "Kat klina wyjsciowego dazy do wartosci ujemnych lub nieskonczenie malych!"
      write (*,'(A)') "Zmniejsz kat klina wyjsciowego lub gardlo!"
      write (*,'(A,F8.2,A)') "Kat klina wyjsciowego e_out = ", e_out, " stopnie"
      write (*,'(A,F8.2,A)') "Gardlo o = ", o, " mm"
      call exit(123)

     else if ( e_out > 360 ) then
      write (*,'(A)') "Iteracja kata klina wyjsciowego sie nie powiodla!"
      write (*,'(A)') "Kat klina wyjsciowego dazy do wartosciu nieskonczenie duzych!"
      write (*,'(A)') "Zmniejsz kat klina wyjsciowego lub gardlo!"
      write (*,'(A,F8.2,A)') "Kat klina wyjsciowego e_out = ", e_out, " stopnie"
      write (*,'(A,F8.2,A)') "Gardlo o = ", o, " mm"
      call exit(123)
     end if

    end do
    
    ! Nie pojawi w łopatce nieciągłości jeśli wartość bezwzględna z różnica między punktami y_2 i YY2 będzie mniejsza niż 0.5
    if ( abs(y_2 - YY2) < 0.5 ) then 
      write (*,'(A)') "Nie pojawila sie nieciaglosc w gardle!"
      n = 1
    end if 
    
  end do
     
    ! Stałe do rówania wielomianowego 3 stopnia, które będą wyznaczać łuk między punktami 2 i 3 po stronie ssącej
    DS = ((tan(B_3*Pi/180)+tan(B_2*Pi/180))/(x_3-x_2)**2)-((2*(y_3-y_2))/(x_3-x_2)**3)
    CS = ((y_3-y_2)/(x_3-x_2)**2)-(tan(B_2*Pi/180)/(x_3-x_2))-DS*(x_3+2*x_2) 
    BS = tan(B_2*Pi/180)-2*CS*x_2-3*DS*x_2**2 
    AS = y_2-BS*x_2-CS*x_2**2-DS*x_2**3 

    ! Stałe do rówania wielomianowego 3 stopnia, które będą wyznaczać łuk między punktami 4 i 5 po stronie ciśnieniowej
    DP = ((tan(B_4*Pi/180)+tan(B_5*Pi/180))/(x_4-x_5)**2)-((2*(y_4-y_5))/(x_4-x_5)**3) 
    CP = ((y_4-y_5)/(x_4-x_5)**2)-(tan(B_5*Pi/180)/(x_4-x_5))-DP*(x_4+2*x_5) 
    BP = tan(B_5*Pi/180)-2*CP*x_5-3*DP*x_5**2  
    AP = y_5-BP*x_5-CP*x_5**2-DP*x_5**3 

    !Sprawdzenie czy występuje punkt przegięcia na powierzchni naciskowej
    Xinfl = -CP/3/DP

   if (m == 1) then
    if ( Xinfl > x_4 .and. Xinfl < x_5 ) then
      write (*,'(A)') "W powierzchni naciskowej znajduje sie punkt przegiecia!"
      write (*,'(A)') "Zmniejsz kat zakretu profilu lopatki,cieciwe styczna lub kat polklinowy"
      write (*,'(A,F8.2,A)') "Kat zakretu profilu lopatki, S_dzeta =  ", S_dzeta, " stopnie" 
      write (*,'(A,F8.2,A)') "Cieciwa styczna, c_t = ", c_t, " mm"
      write (*,'(A,F8.2,A)') "Kat polklinowy, e_in = ", e_in, " stopnie"
      call exit(123)
    end if 
  end if

    ! Wyznaczanie punktów początkowych po stronie ssawnej i ciśnieniowej
    XS(1)= x_8
    YS(1)= y_8
    XP(1)= x_8
    YP(1)= y_8

    ! Wyznaczenie łuku po stronie natarcia łopatki (między punktami 3 i 4)
    do i = 2, 20
      ! Stałe służące do wyznaczania kolejnych punktów x dla konkretnych wartości y
      DXP = (x_4-x_8)/19 
      DXS = (x_3-x_8)/19

      XP(i) = XP(i-1)+DXP
      YP(i) = y_9 - sqrt(R_LE*R_LE-(XP(i)-x_9)**2)

      XS(i) = XS(i-1)+DXS
      YS(i) = y_9 + sqrt(R_LE*R_LE-(XS(i)-x_9)**2)
    end do
    
    ! Wyznaczenie łuków z równiania wielomianu 3 stopnia po stronie ssącej i ciśnieniowej (między punktami 3 - 2 i 4 - 5)
    do i = 21, 40
      DXP = (x_5-x_4)/30
      DXS = (x_2-x_3)/20

      XP(i) = XP(i-1)+DXP
      YP(i) = AP+XP(i)*(BP+XP(i)*(CP+XP(i)*DP))

      XS(i) = XS(i-1)+DXS
      YS(i) = AS+XS(i)*(BS+XS(i)*(CS+XS(i)*DS))
    end do
    
    ! Wyznaczenie łuku z równiania wielomianu 3 stopnia po stronie ciśnieniowej (ciąg dalszy między punktami 4 i 5) i łuku z rówania koła po stronie ssącej (między punktami 2 i 1)
    do i = 41, 50 
      DXP = (x_5-x_4)/30
      DXS = (x_1-x_2)/10
 
      XP(i) = XP(i-1)+DXP
      YP(i) = AP+XP(i)*(BP+XP(i)*(CP+XP(i)*DP))
      
      XS(i) = XS(i-1)+DXS
      YS(i) = y_0+sqrt(R_0*R_0-(XS(i)-x_0)**2)
    end do

        ! Wyznaczenie łuku po stronie spływu łopatki (między punktami 1 i 5)
    do i = 51, 60
      DXP = (x_6-x_5)/10 
      DXS = (x_6-x_1)/10
  
      XP(i) = XP(i-1)+DXP
      
      ! Żeby punkty końcowe nie przekorczyły wartości cięciwy osiowej łopatki
      if ( XP(i) > c_x ) then 
        XP(i) = c_x
      end if

      YP(i) = y_7 - sqrt(R_TE*R_TE-(XP(i)-x_7)**2)
    
      XS(i) = XS(i-1)+DXS

      if ( XS(i) > c_x ) then
        XS(i) = c_x
      end if
      
      YS(i) = y_7+sqrt(R_TE*R_TE-(XS(i)-x_7)**2)
    end do

    ! Wyznaczanie własności profilu
    ! Obliczanie maksymalnej grubości łopatki 
    Tmax = 0
      do i = 1, 49
       Tm = 999
       do j = 1, 49
        Tm = min(Tm,sqrt((XS(i)-XP(j))**2+(YS(i)-YP(j))**2))
       end do
       Tmax = max(Tmax,Tm)
      end do

    ! Wyznaczaenie szerokość łopatki od krawędzi natarcia do krawędzi spływu (cięciwa)
    s = sqrt(c_t*c_t+c_x*c_x)

    ! 0bliczanie powierzchni i środka ciężkości łopatki (metoda dzielenia łopatki na trójkąty)
    Area = A(XS(1),YS(1),XS(2),YS(2),XP(2),YP(2))
    x_cg = (XS(1)+XS(2)+XP(2))/3*Area
    y_cg = (YS(1)+YS(2)+YP(2))/3*Area
 
    do i=2,48

      A1 = A(XS(i),YS(i),XS(i+1),YS(i+1),XP(i),YP(i))
      Area = Area + A1

      x_cg = x_cg + (XS(i)+XS(i+1)+XP(i))/3*A1
      y_cg = y_cg + (YS(i)+YS(i+1)+YP(i))/3*A1

      A2 = A(XS(i),YS(i),XP(i),YP(i),XP(i+1),YP(i+1))
      Area = Area + A2

      x_cg = x_cg + (XS(i)+XP(i)+XP(i+1))/3*A2
      y_cg = y_cg + (YS(i)+YP(i)+YP(i+1))/3*A2

    end do

    ! Końcowe wyniki powierzchni i środka ciężkości łopatki
    x_cg = x_cg/Area
    y_cg = y_cg/Area 
    ! Obliczanie kątu obrotu łopatki względem kierunku osiowego
    Stagger = atan(c_t/c_x)*180/Pi

    Sigma = Fk/Area !Obliczanie naprężeń w łopatce kierowniczej/wirnikowej w MPa

    ! Sprawdzenie czy naprężenia w łopatce nie przekraczają wartości dopuszczalnej
    if ( Sigma > 35 ) then
      write (*,'(A)') "Zbyt duze naprezenia w lopatce! Wartosc dopuszczalna to 35 MPa!"
      write (*,'(A,F10.2,A)') "Sila oddzialujaca na lopatke kierownicza", Fk," N"
      write (*,'(A,F8.2,A)') "Powierzchnia lopatki", Area, " mm^2"
      write (*,'(A,F8.2,A)') "Naprezenia w lopatce", Sigma, " MPa"
      call exit(123)
     else 
      print *, "Naprezenia w lopatce w zakresie dopuszczalnym!"
      write (*,'(A,F8.2,A)') "Naprezenia w lopatce", Sigma, " MPa"
     end if

    ! Obliczanie liczby zweifel, która opisuje siłę styczną aerodynamiczną generowną przez łopatkę
    Zweifel = 4*Pi*R/c_x/z*sin((B_in-Bout)*Pi/180)*cos(B_out*Pi/180)/cos(B_in*Pi/180)

    ! Solidność łopatki (parametrem konstrukcyjny wirnika o przepływie osiowym i jest definiowana jako stosunek długości cięciwy łopatek do rozstawu, solidity)
    Sol = s/t

    ! Procenotwa bloka na wlocie
    Pcti = 2*R_LE/cos(B_in*Pi/180)/t*100
    
    ! Procenotwa bloka na wylocie 
    Pcte = 2*R_TE/cos(B_out*Pi/180)/t*100

    ! Kąt kanału łopatkowego (camber angle)
    Thetac = B_in - B_out

    ! Współczynnik siły nośnej (lift coefficient)
    CL = t/s*(cos(B_in*Pi/180)+cos(B_out*Pi/180))*(tan(B_in*Pi/180)-tan(B_out*Pi/180))
    
    ! Zapisanie współrzędnych stopnia kierowniczego do pliktu txt
     open(unit=1,file=Nazwastopnia, status='unknown', action='write', iostat=ierror)
    if(Zapis==1) then ! Zapisanie współrzędnych stopnia kierowniczego do pliku txt
      k = (Stagger-yo)*Pi/180 ! Kąt obrotu profilu łopatkowego
      x = 1
      y = 1
  
      do i = 0, 49
        write (1, "(F8.2,F8.2)") x*(XS(50-i)*cos(k)-YS(50-i)*sin(k))+po, (y*(XS(50-i)*sin(k)+YS(50-i)*cos(k)))+po
      end do
      
      do i = 1, 60
        write (1, "(F8.2,F8.2)") x*(XP(i)*cos(k)-YP(i)*sin(k))+po, (y*(XP(i)*sin(k)+YP(i)*cos(k)))+po
      end do
  
      do i = 0, 49
        write (1, "(F8.2,F8.2)") x*(XS(50-i)*cos(k)-YS(50-i)*sin(k))+po, (y*(XS(50-i)*sin(k)+YS(50-i)*cos(k)))+po+t
      end do
      
      do i = 1, 60
        write (1, "(F8.2,F8.2)") x*(XP(i)*cos(k)-YP(i)*sin(k))+po, (y*(XP(i)*sin(k)+YP(i)*cos(k)))+po+t
      end do
    end if 
    
    if(Zapis==2) then !Zapisanie współrzędnych stopnia wirnikowego do pliku txt
      k = 360*Pi/180 ! Kąt obrotu profilu łopatkowego
      x = 1
      y = -1
  
      do i = 0, 49
        write (1, "(F8.2,F8.2)") x*(XS(50-i)*cos(k)-YS(50-i)*sin(k))+xw, (y*(XS(50-i)*sin(k)+YS(50-i)*cos(k)))+yw
      end do
      
      do i = 1, 60
        write (1, "(F8.2,F8.2)") x*(XP(i)*cos(k)-YP(i)*sin(k))+xw, (y*(XP(i)*sin(k)+YP(i)*cos(k)))+yw
      end do
  
      do i = 0, 49
        write (1, "(F8.2,F8.2)") x*(XS(50-i)*cos(k)-YS(50-i)*sin(k))+xw, (y*(XS(50-i)*sin(k)+YS(50-i)*cos(k)))+t+yw
      end do
      
      do i = 1, 60
        write (1, "(F8.2,F8.2)") x*(XP(i)*cos(k)-YP(i)*sin(k))+xw, (y*(XP(i)*sin(k)+YP(i)*cos(k)))+t+yw
      end do
    end if 
    
      m = m+1
 end do

    ! Zapisanie podstawowych danych łopatki do pliku txt
    open(unit=1,file= Nazwaparamtery, status='unknown', action='write', iostat=ierror)

    write (1,'(A)') "Parametry wygenerowanego profilu łopatkowego"
    write (1,'(A)') ""
    write (1,'(A,A)') "Typ profilu łopatkowego: ",typ
    write (1,'(A,F8.2,A)') "Średnica wirnika D =", D, " mm"
    write (1,'(A,F8.2,A)') "Liczba łopatek z =", z
    write (1,'(A,F8.2,A)') "Podziałka stopnia łopatkowego t =", t, " mm"    
    write (1,'(A)') ""
    write (1,'(A,F8.2,A)') "Szerokość łopatki od krawędzi natarcia do krawędzi spływu (cięciwa) s =", s, " mm"
    write (1,'(A,F8.2,A)') "Długość cięciwy osiowej łopatki c_x =", c_x, " mm"
    write (1,'(A,F8.2,A)') "Długość cięciwy stycznej łopatki c_t =", c_t, " mm"
    write (1,'(A,F8.2,A)') "Długość gardła w kanale międzyłopakotwym o =", o, " mm"
    write (1,'(A,F8.2,A)') "Kąt na wolcie do łopatki B_in =", B_in, " stopnie"
    write (1,'(A,F8.2,A)') "Kąt na wylocie z łopatki B_out =", Bout," stopnie"
    write (1,'(A,F8.2,A)') "Dzeta, kąt zakrętu profilu łopatki (unguided turning) s_dzeta =",  S_dzeta, " stopnie"
    write (1,'(A,F8.2,A)') "Kąt półklinowy na wlocie/na krawędzi natarcia (half wedge angle) e_in =",  e_in, " stopnie"
    write (1,'(A,F8.2,A)') "Promień koła krawędzi spływowej (the trailing edge circle) R_TE =",  R_TE, " mm"
    write (1,'(A,F8.2,A)') "Promień koła krawędzi wiodącej/natarcia (the leading edge circle) R_LE =",  R_LE, " mm"
    write (1,'(A,F8.2,A)') ""    
    write (1,'(A,F8.2,A)') "Powierzchnia łopatki Area =", Area, " mm^2"
    write (1,'(A,F8.2,A)') "Naprężenia w łopatce", Sigma, " MPa"
    write (1,'(A,F8.2,A)') "Maksymalna grubość łopatki Tmax =", Tmax, " mm"
    write (1,'(A,F8.2,A)') "Współrzędna x środka ciężkości łopatki x_cg =", x_cg, " mm"
    write (1,'(A,F8.2,A)') "Współrzędna y środka ciężkości łopatki y_cg =", y_cg, " mm"
    write (1,'(A,F8.2,A)') ""
    write (1,'(A,F8.2,A)') "Kąt obrotu łopatki względem kierunku osiowego Stagger =", Stagger, " stopnie"
    write (1,'(A,F8.2,A)') "Współczynnik Zweifel =", Zweifel
    write (1,'(A,F8.2,A)') "Solidność łopatki Solidity =", Sol
    write (1,'(A,F8.2,A)') "Procentowa bloka przepływu na wlocie Intel Block =", Pcti, " %"
    write (1,'(A,F8.2,A)') "Procentowa bloka przepływu na wylocie Exit Block =", Pcte, " %"
    write (1,'(A,F8.2,A)') "Kąt komory Camber angle =", Thetac, " stopnie"
    write (1,'(A,F8.2,A)') "Współczynnik siły nośnej Lift coefficient =",CL
   
    call system('gnuplot -p plotting.gnu')

  end program Algorytmlopatki