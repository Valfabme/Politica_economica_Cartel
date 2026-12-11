# Política Económica: Agua, producción agrícola y presupuestos gobernamentales

#Librerias
library(tidyverse)
library(readxl)

# Base de datos
bd <- read_excel("data/Politica_economica_data.xlsx", sheet = "data", )

# Escala de los datos
bd$Wdw_agri <- bd$Wdw_agri*1000000000
bd$Wdw_tot <- bd$Wdw_tot*1000000000
bd$Gasto_id <- bd$Gasto_id*1000000
bd$GDP_agri <- bd$GDP_agri


# Calculo de la productividad Valor de producción agrícola (USD Current Prices) - Valor de extracción del sector agrícola (m3)

bd$productividad <- bd$GDP_agri/bd$Wdw_agri

mod <- lm(log(productividad) ~ log(Presupuesto_insti), data = bd)
summary(mod)

acf(mod$residuals)
pacf(mod$residuals)

# Grafica de productividad
grafica_productividad <- bd |>
	ggplot(aes(x = Año, y = productividad)) +
	geom_line(color = "#167D8D", linewidth = 1.1) +
	geom_point(color = "#167D8D", size = 2.8) +
	scale_x_continuous(breaks = scales::breaks_pretty()) +
	scale_y_continuous(labels = scales::label_number(accuracy = 0.01)) +
	labs(
		title = "Productividad  Valor de la producción - Volumen extraido de agua, Sector agrícola",
		subtitle = "Dólares por metro cubico",
		x = "Año",
		y = "Productividad (USD/m³)",
		caption = "Fuente: Elaboración pública con información de AQUASTAT | FAO"
	) +
	theme_minimal(base_size = 13) +
	theme(
		plot.title = element_text(face = "bold", size = 16, color = "#17324D"),
		plot.subtitle = element_text(color = "#526777"),
		axis.title = element_text(face = "bold", color = "#34495E"),
		panel.grid.minor = element_blank(),
		plot.caption = element_text(color = "#718096", hjust = 0)
	)

ggsave(
	filename = "productividad.png",
	plot = grafica_productividad,
	width = 10,
	height = 6,
	units = "in",
	dpi = 300,
	bg = "white"
)

grafica_productividad

# Grafica de extraccion de agua por sector
grafica_extraccion_sectores <- bd |>
	select(Año, Pr_wdw_a, Pr_wdw_I, Pr_wdw_h) |>
	pivot_longer(
		cols = starts_with("Pr_wdw_"),
		names_to = "Variable",
		values_to = "Participacion"
	) |>
	ggplot(aes(x = factor(Año), y = Participacion, fill = Variable)) +
	geom_col(position = position_dodge(width = 0.8), width = 0.72) +
	scale_fill_manual(
		values = c(
			Pr_wdw_a = "#167D8D",
			Pr_wdw_I = "#5AA6A6",
			Pr_wdw_h = "#91B9B0"
		),
		labels = c(
			Pr_wdw_a = "Agricultura",
			Pr_wdw_I = "Industria",
			Pr_wdw_h = "Familias"
		)
	) +
	scale_y_continuous(labels = scales::label_number(suffix = "%", accuracy = 1)) +
	labs(
		title = "Extracción de agua por sector",
		x = "Año",
		y = "Participación (%)",
		fill = "Sector",
		caption = "Fuente: Elaboración pública con información de AQUASTAT | FAO"
	) +
	theme_minimal(base_size = 13) +
	theme(
		plot.title = element_text(face = "bold", size = 16, color = "#17324D"),
		plot.subtitle = element_text(color = "#526777"),
		axis.title = element_text(face = "bold", color = "#34495E"),
		axis.text.x = element_text(angle = 45, hjust = 1),
		panel.grid.minor = element_blank(),
		plot.caption = element_text(color = "#718096", hjust = 0),
		legend.position = "top"
	)

ggsave(
	filename = "extraccion_agua_sectores.png",
	plot = grafica_extraccion_sectores,
	width = 12,
	height = 7,
	units = "in",
	dpi = 300,
	bg = "white"
)

grafica_extraccion_sectores
