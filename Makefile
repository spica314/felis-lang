ENGINE ?= podman
TAG ?= dev
NECO_RS_IMAGE ?= localhost/neco-rs:$(TAG)
PROJECTS := finite-model-checking neco-sat plamo-3-translate-0.8b \
            ray-tracing-in-one-weekend-using-ptx ray-tracing-the-next-week-using-ptx

.PHONY: all neco-rs $(PROJECTS)
all: $(PROJECTS)

neco-rs:
	$(ENGINE) build $(BUILD_FLAGS) -f neco-rs/Dockerfile -t $(NECO_RS_IMAGE) .

$(PROJECTS): IMAGE = $(subst plamo-3-translate-0.8b,plamo-openai,$@)
$(PROJECTS): neco-rs
	$(ENGINE) build $(BUILD_FLAGS) --build-arg NECO_RS_IMAGE=$(NECO_RS_IMAGE) -f projects/$@/Dockerfile -t localhost/$(IMAGE):$(TAG) .
