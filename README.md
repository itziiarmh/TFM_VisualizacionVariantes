# Herramienta para la visualización de variantes genéticas

Diseño de una app de Shiny que, a partir de una única variante genética, permita mostrar un gráfico de pista del gen con información del exón/intrón en el que se sitúa la variante de estudio así como un gráfico *lollipop* (en un intervalo configurable por el usuario) haciendo uso de *gosling.js*. 

La visualización contará con la clasificación de la variante de estudio y de todas las variantes encontradas basándose en ClinVar y, además, se ejecutará VEP para predecir el impacto funcional que tienen las variantes genéticas que se encuentren en el intervalo descrito, centrándose únicamente en el transcrito MANE. 

También será posible añadir filtros en función de la categoría de la clasificación de la variante así como del estatus de revisión determinado por ClinVar y contar con información adicional haciendo uso de los *plugins* de VEP SliceAI y BLOSUM62.

