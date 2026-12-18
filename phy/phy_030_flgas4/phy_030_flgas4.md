# Sıvı ve Gaz Mekaniği - 4

Euler Denklemleri

Amacımız üç boyutlu Euler denklemlerini türetmek, bu formüller gaz
mekaniğini hesaplayabilir. Bu formülasyon için yapılan bazı
faraziyeler: gazın çalkantılı (unsteady), sıkıştırılabilir, ideal
akışkan / ağdasız (inviscid), sıcaklık iletmeyen, birörnek maddeden
oluşan, kimyasal reaksion içermeyen ve gövde kuvvetlerine maruz
olmayan (yerçekimi gibi) bir ortam olduğu. Bu faraziye bizi tam
tekmilli Navier-Stokes denklemlerinden daha basitleştirilmiş Euler
denklemlerine getiriyor.

Gövde kuvvetlerini yok saydık, eğer yerçekimi ya da dışarıdan başka
bir kuvvet mevcut olsaydı bu terimlerin formülün sağ tarafına eklenmesi
gerekirdi, fakat onları yok sayınca tek hesaba katılması gereken
basınç kuvvetidir. Bu önemli bir basitleştirmedir ve formülün nihai
yalın formuna ulaşılması için önemli bir tekniktir.

Formülasyonu gerçekleştirmek için kullanacağımız önemli bir kavram
ufak kontrol hacmi kavramı. Uzayda sabitleştirilmiş boyutları $\ud x,
\ud y, \ud z$ olan kenarları dikdörtgensel olan bir kutu (box) hayal
edelim, bu kutunun hacmi tabii ki $dV=\ud x \ud y \ud z$ olur. Dikkat,
burada anahtar kelime *sabitlenmiş*. Sıvı bu sabit kutunun içinden
akıyor, kutunun kendisi hareket etmiyor.

Sıvının (gazın) her noktasındaki büyüklükler şunlar,

* yoğunluk $\rho(x,y,z,t)$;
* basınç $p(x,y,z,t)$;
* hız $V=(u,v,w)$
* spesifik iç enerji $e$.

Ulaşmak istediğimiz bir muhafaza kanunu olacak, bu sebeple içinden
sıvının geçtiği sabitlenmiş bir hacim seçtik, ve bu hacim içinde
muhafazasını garanti edeceğimiz büyüklükler $\rho,\rho u,\rho v,\rho
w,\rho E$ olacak. Bunlar nedir,

* $\rho$: birim hacimdeki kütle
* $\rho u$: birim hacimdeki $x$-momentum
* $\rho v:$ birim hacimdeki $y$-momentum 
* $\rho u$: birim hacimdeki $z$-momentum 
* $\rho E$: birim hacimdeki toplam enerji

Dikkat $E$ büyüklüğü toplam spesifik enerji, birimi birim kütledeki
(mass) toplam enerji, $E=\frac{\text{energy}}{\text{mass}}$,

$$
E=\frac{J}{kg}
=\frac{kg \cdot m^2}{s^2 \cdot kg}
=\frac{m^2}{s^2}.
$$

Metre ve saniye ile enerji bağlantısı ne olabilir diye düşünülürse
kinetik enerji hatırlanabilir, birim kütledeki kinetik enerji
terimleri şöyle olurdu,

$$
\frac{1}{2}v^2 \implies \left(\frac{\text{m}}{\text{s}}\right)^2 =
\frac{\text{m}^2}{\text{s}^2}
$$

$\rho E$:, $\rho$ birim hacimdeki kütle olduğuna göre yani
$\rho=\frac{\mathrm{kg}}{\mathrm{m^3}}$, o zaman $\rho$ ve $E$
çarpılınca

$$
\rho E
=
\frac{\mathrm{kg}}{\mathrm{m^3}}
\frac{\mathrm{J}}{\mathrm{kg}}
=
\frac{\mathrm{J}}{\mathrm{m^3}}
$$

Peki mesela $\rho u$ nasıl birim hacimdeki momentum oluyor? $u$ birimi
$m/sec$, $\rho$ birimi $kg / m^3$, o zaman $\rho u$ hesabı
$\frac{kg}{m^3} \frac{m}{sec}$ -> $\frac{1}{m^3} \underbrace{\frac{kg
\cdot m}{sec}}_{momentum}$, yani birim hacimdeki momentum.

"Birim hacimdeki momentum" kavramı küçükten büyüğe giderken, ve
"momentumları toplarken" kavram karışıklığı yaşanabilir. Momentumlar
nasıl toplanıyor? Bunun kavramsal olarak kütle hesabından pek farkı
yok, yoğunluğu $\rho$ olan bir sıvının ufak bir $\ud V$ içindeki
kütlesi $dm = \rho \ud V$. İstediğimiz büyüklükteki bir $V$ haciminin
kütlesi için $m = \int_V \rho \ud V$ hesabını yapıyoruz. Bu hesapta
her küçük hacim bir kütle katkısında bulunuyor, bunlar toplanıyor, ve
sonuç nihai kütle oluyor.

Aynı şekilde bir $V$ hacimindeki $x$-momentum hesabı için şöyle
düşünebiliriz, hızı $u$, kütlesi $\ud m$ olan ufak bir sıvının $x$
yönündeki momentumu

$$
\ud P_x = u \ud m
$$

$\ud m = \rho \ud V$ eşitliğini yerine koyalım,

$$
\ud P_x = \rho u \ud V
$$

Şimdi $V$ hacmindeki momentum için üsttekinin entegralini alabiliriz,

$$
P_x = \int_V \rho u \ud V
$$

Bu işler, çünkü dikkat, entegral her $x,y,z$ noktasındaki $\rho$'nun
ve $u$'nun değisebileceğini hesaba katıyor, ve tüm bu ufak momentum
hesaplarını "toplayarak" nihai sonuca varıyor.

Kütle Muhafazası

Fiziksel prensibi hatırlayalım, evrende kütle yeniden yaratılmaz ve
kaybolmaz. Bu prensip sebebiyle ufak kutumuza giren çıkan kütleleri
hesaba katmamız gerekir (dikkat kutu *içindeki* kütlenin
muhafazasından bahsedilmiyor), kutu sınırlarından giren ve çıkan kütle
o kutudaki kütle miktarını artırır ya da azaltır. Yani artan, azalan,
giren, her miktarların muhasebesi yapılmalıdır.

$$
\text{kutu içindeki kütle değişimi} = \text{kutuya giren kütle oranı} - \text{çıkan kütle oranı}.
$$

Tabii soldaki formül artı ise bu kütle artışı, eğer eksi ise azalması
demektir. Bu durum eşitliğin sağına yansımış durumda, eğer giren kütle
çıkandan fazla ise sonuç pozitif olurdu, bu da solda "artış" ile
uyumludur.

Ufak kutumuzun içindeki kütle,

$$
\ud m=\rho \ud x \ud y \ud z
$$

Bu kütlenin artış oranı için eşitliğin sağ tarafının zamana göre kısmi
türevini alabiliriz,

$$
\frac{\partial\rho}{\partial t} \ud x \ud y \ud z.
\tag{1}
$$

Şimdi üsttekinin neye eşit olduğuna / onun tanımına gelelim. Bu tanım
daha önce belirttiğimiz gibi kutuya giren ve çıkan kütle oranlarının
farkını kullanacak. Hesabı şöyle yapabiliriz. Önce $x$ tarafına bakan
dikdörtgeni alalım, alanı $\ud y \ud z$ olsun, oradan akan kütle
oranını hesaplayabiliriz, ki bu akış bir içeri giriş anlamina gelir,
çünkü o yöne doğru hareket pozitif işaretli. Bu yüzeye dikgen / normal
olan akış $u$ ile gösteriliyor, çünkü akış hız vektörünün
bileşenlerini daha önce göstermiştik, $V=(u,v,w)$, işte $u$ buradaki
$u$. Bu hızı temel alalım, $\ud t$ zamanı sonunda $u \ud t$ kadar
kütle akmıştır diyebiliriz.

O akmış olan kütlenin hacmini de hesaplayabiliriz, $\ud V = u \ud t
\ud y \ud z$, kütlesi $\ud m = \rho \ud V$, yani $dm = \rho u \ud t
\ud y \ud z$. Simdi her seyi $\ud t$ ile bölersek, $\frac{\ud m}{\ud
t} = \rho u \ud y \ud z$ elde ederiz, işte bu $\ud y \ud z$ alanından
akan kütle akış oranıdır. Bu yüzdeki akışa, sola bakan yüz diyebiliriz,

$$
(\rho u)_x \ud y \ud z
\tag{2}
$$

ismi verelim. Şimdi kutunun diğer yüzeyinden olan akışa bakalım,
üstteki $x$ noktasındaydı, şimdi $x+\ud x$ noktasındaki yüzeye
bakalım, bu da sağdaki yüz olabilir, oradaki akış için $(\rho u)_x$
ifadesini kullanarak Taylor açılımı yapabiliriz,

$$
(\rho u)_{x+\ud x} = (\rho u)_x + \frac{\partial(\rho u)}{\partial x}\ud x.
$$

Yani $f(x+dx)$ gibi bir ifade kullanmak yerine $f(x)$ içeren ve onun
yersel (spatial) türevini içeren bir formül kullanmak daha iyi oldu,
cebiri basitleştirdi. Matematiksel olarak Taylor açılımı kullanmak
uydundur çünkü $\ud x \to 0$ olduğu bir ortamda işleyecek bir
diferansiyel denklem türetiyorum, ve bu sebeple Taylor açılımındaki
daha yüksek dereceli terimleri yok sayabiliyorum.

Devam edelim, o zaman sağ yüzde akış,

$$
\left[
(\rho u)_x + \frac{\partial(\rho u)}{\partial x}\ud x
\right]
\ud y \ud z
\tag{3}
$$

Demek ki $x$ yönündeki içeri net akış (2) eksi (3) ile hesaplanabilir,

$$
(\rho u)_x \ud y \ud z -
\left[
    (\rho u)_x \ud y \ud z + \frac{\partial(\rho u)}{\partial x} \ud x \ud y \ud z
\right] 
$$

$$
= -\frac{\partial(\rho u)}{\partial x} \ud x \ud y \ud z.
$$

Benzer mantığı $y$ yönü için kullanırsak,

$$
- \frac{\partial(\rho v)}{\partial y} \ud x \ud y \ud z
$$

$z$ yönü için de

$$
- \frac{\partial(\rho w)}{\partial z} \ud x \ud y \ud z
$$

Şimdi nihai formüle gelelim, 

$$
\frac{\partial\rho}{\partial t}\ud x \ud y \ud z
=
- \frac{\partial(\rho u)}{\partial x}\ud x \ud y \ud z
- \frac{\partial(\rho v)}{\partial y}\ud x \ud y \ud z
- \frac{\partial(\rho w)}{\partial z}\ud x \ud y \ud z
$$

$\ud x \ud y \ud z$ ile bölersek, ve tüm terimleri bir tarafa alırsak,

$$
\frac{\partial\rho}{\partial t}
+
\frac{\partial(\rho u)}{\partial x}
+
\frac{\partial(\rho v)}{\partial y}
+
\frac{\partial(\rho w)}{\partial z}
=0.
$$

Üstteki ifadeyi uzaklaşım (divergence) operatörü ile göstermek daha
yalın formül verebilir,

$$
\textrm{div} (\rho\mathbf V) =
\nabla\cdot(\rho\mathbf V) =
\frac{\partial(\rho u)}{\partial x}
+
\frac{\partial(\rho v)}{\partial y}
+
\frac{\partial(\rho w)}{\partial z},
$$

Yani

$$
\frac{\partial\rho}{\partial t} + \nabla\cdot(\rho\mathbf V) =0.
$$

Momentum Muhafazası

Burada kullanılacak mantık kütle müfahazasına benziyor, sadece taşınan
kütle yerine taşınan momentum var. Fakat iki farktan bahsetmemiz
gerekiyor, hız üç vektör öğesinden oluştuğu için üç tane momentum
taşınım denklemi gerekecek, ve bir diğer fark ufak kutumuzdaki
momentum değişiminin tek sebebi taşınım değil, dışarıdan uygulanan
basınç ta formülizasyon dahil edilmeli.

Taşınım denklemleri için aşağı yukarı önceki şablonu takip ediyoruz,
kütle için taşınan $\rho$ idi, şimdi x yönündeki taşınım için $\rho u$
var. O zaman $x$ yönü için formül,

$$
\frac{\partial(\rho u)}{\partial t} =
-
\frac{\partial(\rho u^2)}{\partial x}
-
\frac{\partial(\rho uv)}{\partial y}
-
\frac{\partial(\rho uw)}{\partial z} -
\dots
$$

Noktalı olan bir yer var, orayı boş bıraktık çünkü bir ek yapmamız
lazım. Basınç faktörü işte burada devreye giriyor. Bildiğimiz gibi
basınç, kuvvet bölü yüzey alanı olarak hesaplanır, kuvvet matematiksel
olarak momentumun türevidir, onun değişimine eşittir [2]. İşte kutumuz
içindeki tüm momentum değişimini hesaplamak istiyorsak dışarıdan bu
kuvvet uygulamasını hesaba dahil etmemiz gerekir. Bu durum momentum
taşınımından nasıl farklı? Taşınım kütle hareketiyle ortaya çıkar,
sıvı molekülleri dışarıdan içeri girer. Basınç ise kütle eki olmadan,
içeri giriş olmadan moleküllerin dışarıdan uyguladığı kuvvetle
alakalıdır. Kutunun hayali sınırındaki molekülleri düşünelim,
dışarıdaki bazı moleküller mesela o sınırdaki moleküllere çarpıyorlar,
sonra sekiyorlar diyelim, içeri girmiyorlar fakat bu çarpış bir kuvvet
uygulamasıdır ve kutu içindeki momentumu değiştirir.

Basınç hesabı için $x$ eksenine dik olan iki yüzey düşünelim, bu
yüzeyler $\ud x, \ud y, \ud z$ kenarları olan bir hacimde, diyelim ki
$x$ eksenine dik olan iki yüzeyden biri $x$ noktasında diğeri $x + \ud
x$ noktasında. Bu hacmin solundaki yüzeye sıvı $+x$ yönüne doğru bir
basınç uyguluyor, bu kuvvet

$$
p(x) \ud y \ud z
$$

çünkü kuvvet eşittir basınç çarpı alan. Hacmin sağındaki yüzeye ise
basınç $-x$ yönüne doğru bir basınç var, oradaki kuvvet

$$
p(x + \ud x) \ud y \ud z
$$

O zaman $x$ yönündeki net basınç kuvveti

$$
p(x) \ud y \ud z - p(x+\ud x) \ud y \ud z
\tag{4}
$$

Daha önce uyguladığımız Taylor numarasını yine kullanıyoruz, $p(x+\ud x)$'in
Taylor açılımını yapıyoruz,

$$
p(x+\ud x) = p(x)+\frac{\partial p}{\partial x}\ud x
$$

Üsttekini (4)'e koyarsak

$$
p(x) \ud y \ud z - \left[ p(x)+\frac{\partial p}{\partial x}\ud x \right] \ud y \ud z
$$

$$
= p(x) \ud y \ud z - p(x) \ud y \ud z - \frac{\partial p}{\partial x}\ud x \ud y \ud z 
$$

Yani

$$
F_x = - \frac{\partial p}{\partial x}\ud x \ud y \ud z 
$$

Ekşi işaret çıkması iyi oldu, bu önemli, sıvının yüksek basınçtan
alçak basınca doğru ivmelendiğini söylüyor.

İşte eksik olan basınç kuvvetini bulduk, şimdi onu momentum değişimi
formülümüze dahil edebiliriz,

$$
\frac{\partial(\rho u)}{\partial t}
=
\frac{\partial(\rho u^2)}{\partial x}
-
\frac{\partial(\rho uv)}{\partial y}
-
\frac{\partial(\rho uw)}{\partial z}
-
\frac{\partial p}{\partial x}
$$

Tüm terimleri tek bir tarafta toplarsak,

$$
\frac{\partial(\rho u)}{\partial t}
+
\frac{\partial(\rho u^2)}{\partial x}
+
\frac{\partial(\rho uv)}{\partial y}
+
\frac{\partial(\rho uw)}{\partial z}
+
\frac{\partial p}{\partial x}
= 0
$$

$y$ ve $z$ yönündeki momentumlar için benzer kalıp takip edilecek,

$$
\frac{\partial(\rho v)}{\partial t}
+
\frac{\partial(\rho uv)}{\partial x}
+
\frac{\partial(\rho v^2)}{\partial y}
+
\frac{\partial(\rho vw)}{\partial z}
+
\frac{\partial p}{\partial y}
=0
$$

$$
\frac{\partial(\rho w)}{\partial t}
+
\frac{\partial(\rho uw)}{\partial x}
+
\frac{\partial(\rho vw)}{\partial y}
+
\frac{\partial(\rho w^2)}{\partial z}
+
\frac{\partial p}{\partial z}
=0
$$

Üç denklemi tek denklem olarak göstermek istersek, matris formu
kullanabiliriz.

$$
\mathbf V=
\begin{bmatrix}
u \\ v \\ w
\end{bmatrix}
$$

tanımını yapalım. O zaman

$$
\mathbf V\mathbf V^T
=
\begin{bmatrix}
u^2 & uv & uw\\
uv & v^2 & vw\\
uw & vw & w^2
\end{bmatrix}
$$

elde edebiliriz. Matris içindeki terimlerin üç denklemimizdeki
terimlere tekabül ettiğini görüyoruz. O zaman nihai diferansiyel
denklem

$$
\frac{\partial(\rho\mathbf V)}{\partial t}
+
\nabla\cdot(\rho\mathbf V\mathbf V^T)
+
\nabla p
=0
\tag{5}
$$

olarak gösterilebilir.

Dikkat edersek $\tau_{xx}$n, $\tau_{xy}$, $\tau_{xz}$, vs. gibi
materyel mekaniğinde olan büyüklükler üstteki denklemde yok, çünkü
Euler denklemleri akışkanlık faraziyesi ile bunları yok sayıyor,
böylece daha sade bir formülasyona erisebiliyor. Tam tekmilli
Navier–Stokes denkleminde bu büyüklükler mevcuttur.

Enerji Muhafazasi

Birim hacimdeki toplam enerjinin $\rho E$ olduğunu söylemiştik, x
yönündeki kütle akışı $\rho u$, o zaman x yönündeki enerji akışının
$\rho E u$ olduğunu söyleyebiliriz. Benzer şekilde y,z yönleri için
$\rho E v$, $\rho E w$ olacaktır. Şimdi yine ufak hacimimizdeki net
enerji durumuna bakalım, net akış daha önce kullandığımız teknikler
ile

$$
- \frac{\partial(\rho Eu)}{\partial x}
- \frac{\partial(\rho Ev)}{\partial y}
- \frac{\partial(\rho Ew)}{\partial z}
$$

ile gösterilebilir.

Fakat bir enerji değiştirme yöntemi daha var. Aynen momentum
durumundaki kontrol hacimi içindeki momentumu kütle yer değişimi
olmadan değiştirmek mümkün olduğu gibi, içeri doğru kütle akışı
olmadan enerji değişimi yapmak ta mümkündür. Bunun mekanizması yine
basınç ile, dışarıdan basınç içeride iş (work) yapabilir ve bu enerji
değişimine eşittir [1]. İş hesabı kuvvet çarpı mesafe, birim zamandaki
yapılan iş enerji değişimine eşittir. Yine ufak hacime bakalım, x
üzerideki sola bakan yüzeyde $p$ basıncı var, demek ki orada etki eden
kuvvet $p \ud x \ud y$. O noktadaki sıvı hızı $u$ o zaman sıvının
yarattığı güç etkisi

$$
(pu)_x \ud y \ud z .
$$

Hacim sağ yüzünde

$$
-(pu)_{x+\ud x} \ud y \ud z .
$$

Taylor açılım tekniğini uygulayıp farkı hesaplıyoruz,

$$
(pu)_x \ud y \ud z -
\left[(pu)_x + \frac{\partial(pu)}{\partial x}\ud x\right] \ud y \ud z 
$$

$$
= -\frac{\partial(pu)}{\partial x} \ud x \ud y \ud z
$$

y,z yüzleri aynı tekniği kullanıyor,

$$
-\frac{\partial(pv)}{\partial y} \ud x \ud y \ud z,
\qquad
-\frac{\partial(pw)}{\partial z} \ud x \ud y \ud z .
$$

Hepsini bir araya koyup $\ud x \ud y \ud z$ ile bölüyoruz,

$$
\frac{\partial(\rho E)}{\partial t} =
-\left[
   \frac{\partial(\rho Eu)}{\partial x} +
   \frac{\partial(\rho Ev)}{\partial y}+
   \frac{\partial(\rho Ew)}{\partial z}
\right]
-\left[
   \frac{\partial(pu)}{\partial x} +
   \frac{\partial(pv)}{\partial y} +
   \frac{\partial(pw)}{\partial z}
\right]
$$

Her şeyi eşitliğin sol tarafına geçirip benzer türev terimlerini gruplarsak,

$$
\frac{\partial(\rho E)}{\partial t}
+\frac{\partial[(\rho E+p)u]}{\partial x}
+\frac{\partial[(\rho E+p)v]}{\partial y}
+\frac{\partial[(\rho E+p)w]}{\partial z}=0
$$

Daha kısa şekilde yazmak için farklı notasyon kullanımı ile,

$$
\dfrac{\partial(\rho E)}{\partial t} +
\nabla \cdot \left[(\rho E+p)\mathbf V \right] = 0
$$

Not: Üstteki türetim için lazım olmadı fakat[1, sf. 70]'e göre $E$
enerjisinin bileşenleri vardır, bunlar birim kütledeki iç enerji $e$,
diğeri ise yine birim kütledeki kinetik enerji $V^2/2$. Nihai $E$
formül $E = e + V^2 / 2$.

Not: Altta gerçek dünyadan bir örnek, bir piston aşağı doğru inince
kütle aktarımı olmaz, ama iç hacimdeki enerji artar, çünkü kuvvet
çarpı mesafeye oranlı bir iş yapılmıştır.

![](phy_030_flgas4_01.jpg)

Böylece tüm gerekli formülleri elde etmiş olduk. Ürettiğimiz tüm
formülleri alt alta yazacak olursak,

$$
\frac{\partial\rho}{\partial t} + \nabla\cdot(\rho\mathbf V) =0.
$$

$$
\frac{\partial(\rho\mathbf V)}{\partial t} +
\nabla\cdot(\rho\mathbf V\mathbf V^T) + \nabla p =0
$$

$$
\dfrac{\partial(\rho E)}{\partial t} +
\nabla \cdot \left[(\rho E+p)\mathbf V \right] = 0
$$

Bu türetilen denklemler [1, sf. 77]'deki (muhafaza formu) Euler
denklemlerine benziyor mu? Orada,

Kütle

$$
\frac{\partial\rho}{\partial t}+\nabla\cdot(\rho\mathbf V)=0
$$

Momentum

$$
\frac{\partial(\rho u)}{\partial t}+\nabla\cdot(\rho u\mathbf V) =
-\frac{\partial p}{\partial x}
$$

$$
\frac{\partial(\rho v)}{\partial t}+\nabla\cdot(\rho v\mathbf V) =
-\frac{\partial p}{\partial y}
$$

$$
\frac{\partial(\rho w)}{\partial t}+\nabla\cdot(\rho w\mathbf V) =
-\frac{\partial p}{\partial z}
$$

Enerji

$$
\frac{\partial}{\partial t}\left[\rho\left(e+\frac{V^2}{2}\right)\right] +
\nabla\cdot\left[\rho\left(e+\frac{V^2}{2}\right)\mathbf V\right] =
-\frac{\partial(up)}{\partial x} 
- \frac{\partial(vp)}{\partial y} 
- \frac{\partial(wp)}{\partial z}
$$

olarak gösterilmişti.

Dikkat: [1]'in enerji denklemindeki gövde kuvveti $+\rho\dot q$ ve
hacimsel ısı eki $\rho\mathbf f\cdot\mathbf V$ terimleri atıldı çünkü
biz onları sıfır kabul ettik.

Kütle

Bu denklemi kontrol etmeye gerek yok, aynı formül.

Momentum 

Formül (5)'in x satırına bakalım

- $\rho\mathbf V\mathbf V^T$ ifadesinin x satırı suna eşittir, $(\rho
  u^2, \rho uv, \rho uw) = \rho u (u,v,w)=\rho u\mathbf V$. Boylece
  $\nabla \cdot ( )$ içindeki terimi elde ettik.

- $\partial(\rho\mathbf V) / \partial t$ ifadesinin x satırı
  $\partial(\rho u) / \partial t$, bu basit.

- Aynı şekilde $\nabla p$'nin x satırı $\frac{\partial p}{\partial
  x}$, gerçi (1) onu eşitliğin sağ tarafına almış, işareti eksi
  oluyor, ama aynı şey.

Hepsini biraraya koyunca

$$
\frac{\partial(\rho u)}{\partial t}+\nabla\cdot(\rho u\mathbf V) =
-\frac{\partial p}{\partial x}
$$

elde edebiliriz. Diğer satırlar y,z için benzer yaklaşım geçerli,
böylece (5)'teki momentum formülleri elde edilir.

Enerji

En son eriştiğimiz form

$$
\frac{\partial(\rho E)}{\partial t}+\nabla\cdot\big[(\rho E+p)\mathbf V\big]=0
$$

Uzaklaşım (divergence) lineer olduğu için İkinci terimi şöyle
açabiliriz,

$$
\frac{\partial(\rho E)}{\partial t} +
\nabla\cdot(\rho E\mathbf V) +
\nabla\cdot(p\mathbf V) = 0
$$

$p$ içeren basıncın yaptığı işi ayırıp sağa alabiliriz,

$$
\frac{\partial(\rho E)}{\partial t} +
\nabla\cdot(\rho E\mathbf V) = -
\nabla\cdot(p\mathbf V)
$$

Eşitliğin sağ tarafındakilerin bileşenlerini gösterirsek,

$$
\frac{\partial(\rho E)}{\partial t} +
\nabla\cdot(\rho E\mathbf V) =
-\frac{\partial(up)}{\partial x}
-\frac{\partial(vp)}{\partial y}
-\frac{\partial(wp)}{\partial z}
$$

$E=e+V^2/2$ değerini formüldeki yerlerine koyarsak,

$$
\frac{\partial}{\partial t}
\left[
   \rho\left(e+\frac{V^2}{2}\right)
\right] +
\nabla\cdot\left[
   \rho\left(e+\frac{V^2}{2}\right)\mathbf V
\right]
=
-\frac{\partial(up)}{\partial x}
-\frac{\partial(vp)}{\partial y}
-\frac{\partial(wp)}{\partial z}
$$

Anderson'un [1, sf. 78]'de gösterdiği formüle erişmiş oluyoruz.

Kaynaklar

[1] Anderson, *Computational Fluid Dynamics, The Basics With Applications*

[2] Bayramlı, *Fizik - Temel Fizik 1, İvme, Hız, Yerçekimi*

  