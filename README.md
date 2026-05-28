# Milan Housing Price Prediction

Questo progetto ha come obiettivo la stima dei prezzi delle case in vendita nel comune di Milano. 

## Descrizione del Dataset

* Il dataset analizzato contiene le informazioni di 12.800 immobili in vendita.
* I dati sono suddivisi in un training set di 8.000 osservazioni (contenente la variabile target `selling_price`) e un test set di 4.800 osservazioni.
* Inizialmente il dataset presentava 16 variabili, ma la colonna `other_features` è stata trasformata in una serie di variabili dummy.
* A seguito di una fase di pulizia e aggregazione, il dataset finale è stato ridotto a 27 variabili.

## Data Cleaning e Imputazione dei Valori Mancanti

Per gestire i valori mancanti (NA) e le anomalie, sono state applicate diverse tecniche di imputazione:
* La variabile `square_meters` presentava valori anomali (sotto i 12 mq) che sono stati reimputati tramite una media condizionata a due livelli basata su stanze e bagni.
* Per i valori mancanti di `bathrooms_number`, `conditions` e `total_floors_in_building` è stata utilizzata una regressione polinomiale (polr).
* Variabili binarie o categoriche come `lift`, `heating_centralized` e `energy_efficiency_class` sono state imputate tramite regressione logistica binaria o ordinale.
* I valori mancanti di `condominium_fees` (e i valori anomali superiori a 11.000) e `year_of_construction` sono stati sostituiti tramite medie condizionate su altre variabili strutturali.
* L'unico valore mancante per la variabile `zone` è stato imputato aggregandolo a una categoria con caratteristiche immobiliari simili.

## Feature Engineering

Al fine di migliorare il potere predittivo dei modelli, sono state create e aggregate nuove variabili:
* **`distance`**: misura la distanza della zona dell'immobile rispetto alle coordinate del Duomo.
* **`zone_cluster_hc`**: raggruppa le varie zone della città in 20 cluster tramite un algoritmo di clustering gerarchico.
* **`security_level`**: variabile ordinale creata dall'unione di caratteristiche come sistema di allarme, videocitofono e porta blindata.
* **`luxury_level`**: variabile ordinale che segnala la presenza di caratteristiche rare (es. piscina, campo da tennis, idromassaggio).
* Molte variabili simili sono state aggregate per ridurre la dimensionalità, come ad esempio i vari tipi di giardini in `garden`, oppure i balconi in `balcony/terrace`.

## Scelta del Modello

* L'analisi preliminare ha evidenziato che l'applicazione di una trasformazione logaritmica alla variabile target `selling_price` rende la distribuzione molto più lineare e omoschedastica.
* È stata individuata una forte relazione lineare tra il logaritmo del prezzo e il logaritmo dei metri quadri (`square_meters`).
* Altre variabili risultate altamente significative nell'influenzare il prezzo includono i bagni (`bathrooms_number`) e la zona (`zone_cluster_hc`).
* Tra i vari modelli testati (Ridge, Lasso, GAM), si è optato per un semplice **modello di regressione lineare multipla (lm)**.
* La regressione lineare ha mostrato un Mean Absolute Error (MAE) sul set di validazione pari a 76937.59, un risultato paragonabile al modello GAM (76222.77) e superiore a modelli come la Ridge regression.

## Conclusioni

Si è preferito utilizzare un modello di regressione lineare (`lm`) per le previsioni finali in quanto le ipotesi alla base del modello risultano rispettate. A fronte di un errore solo marginalmente superiore rispetto a modelli più complessi come il GAM, la regressione lineare offre un vantaggio significativo in termini di interpretabilità economica e facilità di implementazione pratica.
