#lang racket
(require csv-reading)
(provide (all-defined-out))

;; --- VERİ YÜKLEME ---
(define (veriyi-yukle dosya-yolu)
  (if (file-exists? dosya-yolu)
      (let ([csv-okuyucu (make-csv-reader (open-input-file dosya-yolu))])
        (cdr (csv-map (lambda (satir)
                        (list (string->number (first satir))
                              (string->number (second satir))
                              (string->number (third satir))
                              (last satir)))
                      csv-okuyucu)))
      (error "Hata: train.csv bulunamadı!")))

;; --- MODEL 1: KNN ---
(define (mesafe-hesapla n1 n2)
  (sqrt (apply + (map (lambda (a b) (expt (- a b) 2)) n1 n2))))

(define (knn-tahmin egitim-verisi yeni-gozlem k)
  (let* ([mesafeler (map (lambda (satir)
                           (cons (mesafe-hesapla (take satir 3) yeni-gozlem) (last satir)))
                         egitim-verisi)]
         [en-yakinlar (take (sort mesafeler < #:key car) k)])
    (cdr (first en-yakinlar))))

;; --- MODEL 2: GAUSSIAN NAIVE BAYES (İstatistiksel Model) ---
;; Her sınıf için ortalama ve varyans hesaplar
(define (ortalama-hesapla veriler) (/ (apply + veriler) (length veriler)))
(define (varyans-hesapla veriler ort)
  (/ (apply + (map (lambda (x) (expt (- x ort) 2)) veriler)) (length veriler)))

;; Gaussian Olasılık Yoğunluk Fonksiyonu
(define (gauss-olasilik x ort var)
  (let ([pay (exp (- (/ (expt (- x ort) 2) (* 2 (+ var 0.000001)))))]
        [payda (sqrt (* 2 pi (+ var 0.000001)))])
    (/ pay payda)))

;; Naive Bayes Eğitimi (Sınıf istatistiklerini çıkarır)
(define (nb-egit egitim-verisi)
  (let* ([siniflar (remove-duplicates (map last egitim-verisi))]
         [model (map (lambda (sinif)
                       (let* ([sinif-verileri (filter (lambda (s) (equal? (last s) sinif)) egitim-verisi)]
                              [ozellikler (list (map first sinif-verileri) 
                                                (map second sinif-verileri) 
                                                (map third sinif-verileri))]
                              [istatistikler (map (lambda (oz) 
                                                    (let ([o (ortalama-hesapla oz)])
                                                      (list o (varyans-hesapla oz o))))
                                                  ozellikler)])
                         (cons sinif istatistikler)))
                     siniflar)])
    model))

(define (nb-tahmin nb-modeli yeni-gozlem)
  (let* ([skorlar (map (lambda (sinif-paketi)
                         (let* ([sinif-adi (car sinif-paketi)]
                                [istatistikler (cdr sinif-paketi)]
                                [olasilik (for/fold ([p 1.0])
                                                    ([x yeni-gozlem] [ist istatistikler])
                                            (* p (gauss-olasilik x (first ist) (second ist))))])
                           (cons olasilik sinif-adi)))
                       nb-modeli)])
    (cdr (first (sort skorlar > #:key car)))))

;; --- MODEL YARIŞTIRMA (HAKEM) ---
(define (en-iyi-modeli-sec egitim-verisi)
  (let* ([test-seti (take egitim-verisi 50)] ;; İlk 50 satırı test için ayıralım
         [egit-seti (drop egitim-verisi 50)]
         ;; Modelleri hazırla
         [nb-modeli (nb-egit egit-seti)]
         
         ;; KNN Başarısı
         [knn-dogru (length (filter (lambda (s) (equal? (knn-tahmin egit-seti (take s 3) 3) (last s))) test-seti))]
         ;; NB Başarısı
         [nb-dogru (length (filter (lambda (s) (equal? (nb-tahmin nb-modeli (take s 3)) (last s))) test-seti))])
    
    (displayln (format "KNN Doğruluk: %~a" (* (/ knn-dogru 50.0) 100)))
    (displayln (format "Naive Bayes Doğruluk: %~a" (* (/ nb-dogru 50.0) 100)))
    
    (if (>= knn-dogru nb-dogru)
        (begin (displayln "KAZANAN: KNN Modeli") (lambda (yeni) (knn-tahmin egit-seti yeni 3)))
        (begin (displayln "KAZANAN: Naive Bayes Modeli") (lambda (yeni) (nb-tahmin nb-modeli yeni))))))

;; Çeviri Fonksiyonu
(define (turkceye-cevir sonuc)
  (cond [(equal? sonuc "SITTING") "OTURUYOR"]
        [(equal? sonuc "STANDING") "AYAKTA"]
        [(equal? sonuc "WALKING") "YÜRÜYOR"]
        [(equal? sonuc "WALKING_UPSTAIRS") "MERDİVEN ÇIKIYOR"] ;; Eksik olabilir, ekledik
        [(equal? sonuc "WALKING_DOWNSTAIRS") "MERDİVEN İNİYOR"] ;; Eksik olabilir, ekledik
        [(equal? sonuc "LAYING") "UZANIYOR"]
        [else (string-append "HAREKETLİ (" sonuc ")")])) ;; Bilmediği bir şey gelirse ham halini yazsın

;; --- VERİ SETİ ANALİZ FONKSİYONU ---
(define (veriseti-analiz-ozeti egitim-verisi)
  (let* ([toplam (length egitim-verisi)]
         [oturma (length (filter (lambda (x) (equal? (last x) "SITTING")) egitim-verisi))]
         [yurume (length (filter (lambda (x) (equal? (last x) "WALKING")) egitim-verisi))]
         [ayakta (length (filter (lambda (x) (equal? (last x) "STANDING")) egitim-verisi))]
         [diger (- toplam (+ oturma yurume ayakta))])
    
    (format "VERİ SETİ ANALİZ RAPORU\n\nBu analiz UCI HAR veri seti üzerinden yapılmıştır:\n\n- Toplam Örnek Sayısı: ~a\n- Oturma (SITTING) Kaydı: ~a\n- Yürüme (WALKING) Kaydı: ~a\n- Ayakta (STANDING) Kaydı: ~a\n- Diğer Hareketler: ~a\n\nAnaliz Tamamlandı. Modeller bu verilerle eğitilecek." 
            toplam oturma yurume ayakta diger)))