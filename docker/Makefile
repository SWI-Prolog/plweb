RESTART=--restart unless-stopped
VOLUME=$(shell cd .. && pwd)/data
PORT=3400

PUBLISH=--publish=${PORT}:3400 --publish=3420:2022
ULIMIT=--ulimit nofile=65536:65536
# Normal use is ~1.5Gb.  Without a limit a runaway server takes down
# the whole host.  There is no swap, so memory-swap = memory.
LIMIT=--memory=3g --memory-swap=3g
DOPTS=${PUBLISH} ${ULIMIT} ${LIMIT} -v ${VOLUME}:/srv/plweb/data
HOPTS=-e HOST_HOSTNAME="$(shell hostname)"
IMG=plweb

all:
	@echo "Targets"
	@echo
	@echo "image            Build the plweb image"
	@echo "run              Run the image (detached)"
	@echo "restart          Stop and restart the image"
	@echo
	@echo "update-mostly	Rebuild most except for the OS"
	@echo "update-swipl	Rebuild swipl and plweb"
	@echo "update-plweb	Rebuild plweb"

image::
	docker build -t $(IMG) .

run:
	docker run --name=plweb -d ${RESTART} ${DOPTS} ${HOPTS} $(IMG)

restart:
	docker stop plweb
	docker rm plweb
	make run

bash:
	docker run -it ${DOPTS} $(IMG) --bash

update-plweb:
	sed -i 's/PLWEB_VERSION=.*/PLWEB_VERSION="'"$$(date)"'"/' Dockerfile
	make image

update-swipl:
	sed -i 's/SWIPL_VERSION=.*/SWIPL_VERSION="'"$$(date)"'"/' Dockerfile
	make image

