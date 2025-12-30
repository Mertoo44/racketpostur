#lang racket/gui
(require "ml-motoru.rkt")
(require "veritabani.rkt")
(require plot)

;; 1. BAŞLANGIÇ
(define tum-veri (veriyi-yukle "train.csv"))
(message-box "Veri Seti Analizi" (veriseti-analiz-ozeti tum-veri) #f '(ok no-icon))
(displayln "Modeller yarıştırılıyor...")
(define en-iyi-model (en-iyi-modeli-sec tum-veri))

;; 2. ARAYÜZ TASARIMI
(define pencere (new frame% [label "Akıllı Sağlık ve Mola Asistanı"] [width 550] [height 500]))

(define durum-metni (new message% [parent pencere] 
                         [label "Sistem Durumu: Beklemede..."]
                         [auto-resize #t]
                         [font (make-object font% 12 'default 'normal 'bold)]))

;; --- KONTROL AYARLARI PANELİ ---
(define ayar-paneli (new group-box-panel% [parent pencere] [label "Kontrol Ayarları"]))
(define ayar-satiri (new horizontal-panel% [parent ayar-paneli] [alignment '(center center)]))

(define sure-girisi (new text-field% [label "Süre: "] [parent ayar-satiri] [init-value "10"]))
(define birim-secimi (new choice% [label " Birim: "] [parent ayar-satiri] [choices '("Saniye" "Dakika")]))

;; Kontrol Butonları (Başlat / Durdur)
(define buton-paneli (new horizontal-panel% [parent pencere] [alignment '(center center)]))

(define baslat-butonu (new button% [parent buton-paneli]
                           [label "Sistemi Başlat"]
                           [callback (lambda (b e) 
                                       (let* ([sure-metni (send sure-girisi get-value)]
                                              [sure-sayisi (string->number sure-metni)]
                                              [birim (send birim-secimi get-selection)])
                                         (if (and sure-sayisi (> sure-sayisi 0))
                                             (let ([milisaniye (if (= birim 0) (* sure-sayisi 1000) (* sure-sayisi 60 1000))])
                                               (send zamanlayici start milisaniye)
                                               (send durum-metni set-label 
                                                     (format "Sistem Durumu: ~a ~a Aralıkla Analiz Yapılıyor..." 
                                                             sure-sayisi (if (= birim 0) "Saniye" "Dakika"))))
                                             (message-box "Hata" "Lütfen geçerli bir sayı giriniz."))))]))

(define durdur-butonu (new button% [parent buton-paneli]
                           [label "Sistemi Durdur"]
                           [callback (lambda (b e) (send zamanlayici stop) (send durum-metni set-label "Sistem Durumu: Durduruldu."))]))

;; İşlem Paneli
(define alt-panel (new vertical-panel% [parent pencere] [alignment '(center center)] [spacing 10]))

(define mola-butonu (new button% [parent alt-panel]
                         [label "Şu an Mola Verdim (Manuel Kayıt)"]
                         [min-width 200]
                         [callback (lambda (b e) (yeni-kayit-ekle "MANUEL_MOLA" #t) (message-box "Başarılı" "Molanız kaydedildi!"))]))

(define rapor-butonu (new button% [parent alt-panel]
                          [label "Günlük Sağlık Raporunu Göster"]
                          [min-width 200]
                          [callback (lambda (b e) (gunluk-rapor-olustur))]))

;; 3. MOLA UYARI SİSTEMİ
(define (mola-uyarisi-penceresi)
  (let ([cevap (message-box/custom "MOLA ZAMANI!" "Çok uzun süredir OTURUYORSUNUZ. Mola vermek ister misiniz?" "Evet" "Hayır" #f pencere '(caution default=1))])
    (if (= cevap 1) (yeni-kayit-ekle "OTURUYOR" #t) (yeni-kayit-ekle "OTURUYOR" #f))))

;; 4. RAPORLAMA VE GRAFİK
(define (gunluk-rapor-olustur)
  (let* ([kayitlar (tum-kayitlari-getir)]
         ;; Veritabanından mola sayısını (mola_durumu = 1) çekiyoruz
         [mola-sayisi (length (filter (lambda (x) (= (vector-ref x 1) 1)) kayitlar))]
         [oturma (length (filter (lambda (x) (equal? (vector-ref x 0) "OTURUYOR")) kayitlar))]
         [yurume (length (filter (lambda (x) (let ([h (vector-ref x 0)]) 
                                               (or (equal? h "YÜRÜYOR") (equal? h "MERDİVEN ÇIKIYOR") (equal? h "MERDİVEN İNİYOR")))) kayitlar))]
         [ayakta (length (filter (lambda (x) (let ([h (vector-ref x 0)]) 
                                               (or (equal? h "AYAKTA") (equal? h "UZANIYOR")))) kayitlar))])
    
    ;; --- MOLA SAYISINA GÖRE ÖNERİ BELİRLEME ---
    (define saglik-onerisi
      (cond
        [(= mola-sayisi 0) 
         "DİKKAT: Henüz hiç mola vermediniz! Bilgisayar başında uzun süre hareketsiz kalmak eklem ağrılarına yol açar. Lütfen hemen ayağa kalkın."]
        [(< mola-sayisi 5) 
         "ÖNERİ: Mola sayınız düşük kalmış. Göz yorgunluğunu önlemek için her 20 dakikada bir 20 saniye boyunca uzağa bakmanızı öneririm."]
        [(<= mola-sayisi 12) 
         "BİLGİ: İyi gidiyorsunuz! Mola disiplininiz yerinde. Kan dolaşımını desteklemek için molalarda omuzlarınızı dairesel hareketlerle esnetin."]
        [else 
         "TEBRİKLER: Mola disiplininiz harika! Sağlıklı bir çalışma düzeni kurmuşsunuz. Bu tempoyu koruyarak odaklanma sürenizi artırabilirsiniz."]))

    ;; 1. Grafik penceresini aç
    (define max-deger (max oturma yurume ayakta 1))
    (parameterize ([plot-new-window? #t])
      (plot (discrete-histogram (list (list "Oturma" oturma) (list "Yürüme/Hareket" yurume) (list "Ayakta/Diğer" ayakta))
                                 #:color "SkyBlue" #:line-color "Navy")
            #:title "Günlük Aktivite İstatistikleri" #:x-label "Hareket Kategorisi" #:y-label "Tespit Sayısı"
            #:y-min 0 #:y-max (+ max-deger 1) #:width 500 #:height 400))

    ;; 2. İstatistik ve Öneriyi Mesaj Kutusuyla Göster
    (message-box "Günlük Sağlık Raporu" 
                 (format "İstatistikler:\n- Toplam Yapılan Mola: ~a\n\nSağlık Öneriniz:\n~a" 
                         mola-sayisi saglik-onerisi) 
                 pencere)))

;; 5. ZAMANLAYICI
(define zamanlayici (new timer% [notify-callback (lambda ()
    (define rastgele-satir (list-ref tum-veri (random (length tum-veri))))
    (define ham-sonuc (en-iyi-model (take rastgele-satir 3)))
    (define tahmin (turkceye-cevir ham-sonuc))
    
    (send durum-metni set-label (string-append "Şu anki Durumunuz: " tahmin))
    (yeni-kayit-ekle tahmin #f) 
    
    (when (equal? tahmin "OTURUYOR") (mola-uyarisi-penceresi)))]
    [interval #f]))

(send pencere show #t)