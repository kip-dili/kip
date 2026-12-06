# Türkçe hâllerle fonksiyon çağrıları

Depoyu açın. Rust ve Cargo kuruluysa Kip’i depo kökünden kurabilirsiniz.

```bash
cargo install --locked --path .
```

[haller.kip](haller.kip) dosyasında `karşılığı` adlı iki tanım var. İlk
tanım tamlayan hâlindeki bir tam sayıyı, ikinci tanım araç hâlindeki bir
tam sayıyı alıyor. `5'in` ilk tanımı, `5'le` ikinci tanımı çağırıyor.

```bash
kip fmt --check examples/haller.kip
kip --exec examples/haller.kip
mkdir -p target
kip compile -o target/haller examples/haller.kip
./target/haller
```

Yorumlayıcı ve derlenen program aynı üç satırı yazdırır.

```text
11
22
2
```

Son çağrıda `5'le` çıkarma işleminin ilk argümanını, `3'ün` ikinci
argümanını doldurur. Her argüman, taşıdığı hâle göre ilgili parametreyle
eşleşir. VS Code’da `farkını` üzerinde durarak
argümanların hangi parametreye bağlandığını inceleyebilirsiniz.
