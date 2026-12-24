<img width="1200" height="1500" alt="Genome-Browser-LinkedIn" src="https://github.com/user-attachments/assets/dd90bb2d-a8d1-4a53-b780-63fd70ac53cb" />

# Genom Tarayıcısı · SQLite

RStudio'da proje dosyasını açın. R konsolunda gerekli paketleri bir kez kurun.

```r
install.packages(c("shiny", "dplyr", "jsonlite", "base64enc", "later"))
```

Yerel giriş için Python 3.11 (hashlib.scrypt desteğiyle) ve R oturumunda erişilebilir python komutu gerekir. Python için ek paket gerekmez. R konsolunda Sys.which("python") boş olmamalıdır.

Yeni bir bilgisayarda ilk açılışta admin parolasını belirleyin. Eski yerel owner.json varsa yönetici hesabı ilk çalıştırmada aktarılır. Hesaplar, parola doğrulama verileri, hareket geçmişi ve notlar proje klasörü dışında tools::R_user_dir("PACA-AU-Genome", "data") altında workspace.sqlite3 içinde saklanır. Bu dosyaları paylaşmayın. Bu yerel uygulama sadece 127.0.0.1 üzerinde kullanılmalıdır. Uygulama girişi bilgisayardaki veritabanı dosyalarını şifrelemez.

R 4.6.1 ile denendi. dplyr 1.1.1 veya üzeri gerekir.

```r
shiny::runApp("genome-browser", host = "127.0.0.1")
```

Çalışma dizini doğrudan ui.R dosyasını içeriyorsa shiny::runApp(".") kullanın.
Aynı dizinde source("checks.R", encoding = "UTF-8") ile kontrolleri çalıştırabilirsiniz.

Yerel ICGC PACA-AU ve ClinVar dosyalarını kullanan eğitim uygulamasıdır.
Başlangıç projesinde belirtilen örnek uygulama [Shiny Genome Browser](https://gallery.shinyapps.io/genome_browser/).

Varyantlar sekmesinde A olarak sabitle düğmesi o anki sonuçları oturum boyunca korur. Filtreleri değiştirerek B kümesini oluşturun. Karşılaştırma tablosundaki mutasyon kimliği, her iki kümedeki ayrıntıları açar. Örnek düğmesi filtreleri sıfırlayıp orijinal ve genişletilmiş verileri karşılaştırır. Oturum kapanınca A silinir. İki aramanın ayarlarını ayrı ayrı JSON olarak indirebilirsiniz.

## Ayarlar ve not defteri

- Profil bölümünde parolanızı değiştirin. Yeni parolalar 12–128 karakter olmalıdır.
- Yönetici hesap açabilir, yetki verebilir, hesapları pasifleştirebilir ve oturumları kapatabilir. Ana admin hesabı korunur.
- Araştırmacılar analiz yapabilir, dosya indirebilir ve kendi notlarını yönetebilir. İzleyiciler analizleri inceleyebilir. Uygulama içindeki yetkiler yerel dosya erişimini sınırlamaz.
- Güvenlik bölümünde oturum süresi, deneme sınırı ve bekleme süresi ayarlanır. Giriş ve işlem kaydı, bu sürümden itibaren hareketleri İstanbul saatiyle gösterir. Hatalı girişlerde yazılan ad kimliği doğrulanmış bir kişiyi göstermez.
- Notlar sayfayı ve seçili filtreleri saklar. Analizi aç düğmesi filtreleri geri yükler ve mevcut geçici A/B karşılaştırmasını temizler. Notlar arşivlenebilir ve geri alınabilir.

Yalıtılmış erişim testlerini uygulama dizininde python -B test_access.py ile çalıştırabilirsiniz.

## Genom veritabanı

Uygulama, database/genome.sqlite3 dosyasını salt okunur açar. Çalıştırmak için CSV dosyaları gerekmez. Veritabanını www klasörüne taşımayın. Uygulamayı REST veya ağ servisi kurmadan yerel olarak çalıştırabilirsiniz.

- Yönetici olarak Ayarlar → Veritabanı sekmesinde kaynak tabloların satır sayılarını ve dört analiz kapsamını inceleyin.
- Python 3.11 ve SQLite 3.31 veya üstü gerekir. Ek bir SQL sunucusu ya da R sürücüsü gerekmez.
- genome_sql.R, database/query.py üzerinden parametreli sorgular çalıştırır. Veritabanı seçimleri Shiny oturumunda işlenir. Statik seçenekler ve harita katmanları başlangıçta yüklenir.
- sources tablosu her dosyanın adını, satır sayısını, özgün sütun başlıklarını ve SHA-256 özetini saklar. On kaynak tablosu içe aktarılan metni korur. annotations, clinical, segments ve links tabloları uygulamaya hazır veriyi içerir. scenario_counts görünümü her donör ve analiz kapsamı için sayım yapar.
- SQL sorgu örneği `SELECT * FROM scenario_counts WHERE mode='full' AND method='all';`
- Uygulama dizininde `python database/verify.py` ile bütünlüğü kontrol edin. Orijinal data klasörü de mevcutsa tüm satırları doğrulamak için `python database/verify.py --csv` kullanın.
- Veriyi yenilemek için uygulamayı durdurun. Orijinal on CSV dosyasını data klasöründe bulundurun. Önce veritabanını yedekleyin. Ardından `python database/import_genome.py --replace` çalıştırın. Yeni dosya bütünlük kontrollerini geçince önceki dosyanın yerini alır. Uygulamayı yeniden başlatın.
- Genom-SQL-Dump.zip içindeki genome.sql isteğe bağlı SQLite yedeğidir. Boş bir SQLite veritabanına aktarılabilir. Hazır proje arşivinde genome.sqlite3 zaten bulunur.

