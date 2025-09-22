# Overleaf İçin LaTeX Faylının İstifadəsi

## Faylların Yüklənməsi

1. **Overleaf-də yeni proyekt yaradın**
2. **Bu faylları yükləyin:**
   - `overleaf_analysis.tex` (əsas LaTeX faylı)
   - `analysis2_files/` qovluğunu bütünlüklə yükləyin
   - `references.bib` (əgər istifadə olunursa)

## Qovluq Strukturu

Overleaf proyektində aşağıdakı struktur olmalıdır:

```
Overleaf Project/
├── overleaf_analysis.tex (main file)
├── analysis2_files/
│   └── figure-latex/
│       ├── libraries-1.png
│       ├── segment-analysis-1.png
│       ├── premium-analysis-1.png  
│       ├── product-differentiation-1.png
│       ├── market-share-analysis-1.png
│       └── limitsiz-analysis-1.png
└── references.bib (optional)
```

## Kompilyasiya Parametrləri

1. **Compiler:** XeLaTeX seçin (Main menu → Settings → Compiler)
2. **Main document:** `overleaf_analysis.tex` olaraq təyin edin
3. **Font:** Times New Roman avtomatik yüklənəcək

## Cədvəl Formatlaması

Cədvəllər səhifəyə sığması üçün aşağıdakı texnikalar istifadə edilib:

- `\adjustbox{width=\textwidth,center}` - cədvəli səhifə eninə sığdırır
- `\footnotesize`, `\small`, `\tiny` - şrift ölçüsünü kiçildir
- `longtable` - uzun cədvəlləri səhifələr arasında bölür
- `landscape` mövqeyi - geniş cədvəllər üçün səhifəni döndərir

## Fiqur Referansları

Bütün fiqurlar düzgün referans edilib:
- `\includegraphics[width=0.9\textwidth]{analysis2_files/figure-latex/filename}`
- `.png` və `.pdf` formatları dəstəklənir
- `\label{}` və `\ref{}` komandaları ilə çarpaz referanslar mümkündür

## Mətn Codlaması

- UTF-8 codlaması avtomatik
- Azərbaycan dili babel paketi ilə dəstəklənir
- Xüsusi simvollar düzgün işlənir

## Kompilyasiya Problemləri Həlli

Əgər problem yaranarsa:
1. XeLaTeX compiler istifadə etdiyinizə əmin olun
2. Bütün şəkil fayllarının düzgün yüklənməsini yoxlayın
3. Fayl adlarında boşluq olmamasına diqqət edin
4. Font yükləmə problemlərində fontspec paketini yoxlayın

## Son Nəticə

Uğurlu kompilyasiyadan sonra:
- Düzgün formatlanmış cədvəllər (səhifəyə sığan)
- Keyfiyyətli qrafiklər və vizuallaşdırmalar  
- Düzgün Azərbaycan dili dəstəyi
- Professional görünüşlü PDF çıxış

Bu fayl Overleaf-də birbaşa istifadəyə hazırdır və bütün cədvəllər səhifə ölçüsünə optimallaşdırılıb.
