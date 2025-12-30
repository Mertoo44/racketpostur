#lang racket
(require db)
(provide (all-defined-out))

;; Veritabanı bağlantısı
(define db-baglantisi (sqlite3-connect #:database "saglik_verisi.db" #:mode 'create))

;; Tablo oluşturma
(define (veritabani-kur)
  (query-exec db-baglantisi
    "CREATE TABLE IF NOT EXISTS saglik_kayitlari (
       id INTEGER PRIMARY KEY, 
       zaman DATETIME DEFAULT CURRENT_TIMESTAMP, 
       hareket_turu TEXT, 
       mola_durumu INTEGER)"))

;; Kayıt ekleme
(define (yeni-kayit-ekle hareket mola-mi)
  (query-exec db-baglantisi
    "INSERT INTO saglik_kayitlari (hareket_turu, mola_durumu) VALUES (?, ?)"
    hareket (if mola-mi 1 0)))

;; Verileri çekme
(define (tum-kayitlari-getir)
  (query-rows db-baglantisi "SELECT hareket_turu, mola_durumu FROM saglik_kayitlari"))

;; Başlangıçta kur
(veritabani-kur)