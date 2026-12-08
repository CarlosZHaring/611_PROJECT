.PHONY: all build render figures clean

all: Project.html

build: .image-built

.image-built: Dockerfile
	docker build -t project-r .
	touch .image-built

output:
	mkdir -p output

output/figure1.png: figure1.R All_Pokemon.csv .image-built | output
	docker run --rm -v "$(CURDIR):/project" -w /project project-r Rscript figure1.R

output/figure2.png: figure2.R All_Pokemon.csv .image-built | output
	docker run --rm -v "$(CURDIR):/project" -w /project project-r Rscript figure2.R

output/figure3.png: figure3.R All_Pokemon.csv .image-built | output
	docker run --rm -v "$(CURDIR):/project" -w /project project-r Rscript figure3.R

output/figure4.png: figure4.R All_Pokemon.csv .image-built | output
	docker run --rm -v "$(CURDIR):/project" -w /project project-r Rscript figure4.R

figures: output/figure1.png output/figure2.png output/figure3.png output/figure4.png

Project.html: Project.Rmd output/figure1.png output/figure2.png output/figure3.png output/figure4.png .image-built
	docker run --rm -v "$(CURDIR):/project" -w /project project-r \
		Rscript -e "rmarkdown::render('Project.Rmd', output_file='output/Project.html')"

render: Project.html

clean:
	rm -f Project.html .image-built
	rm -rf output Project_files