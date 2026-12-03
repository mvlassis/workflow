#!/usr/bin/env bash

pipx install charmcraftcache

sudo snap install --edge jhack
sudo snap connect jhack:dot-local-share-juju snapd
sudo snap connect jhack:ssh-read snapd

sudo snap install terraform --classic
sudo snap install concierge --classic

sudo apt-get remove -y docker-ce docker-ce-cli containerd.io
sudo rm -rf /run/containerd

sudo concierge prepare -c "$(dirname "${BASH_SOURCE[0]}")/concierge.yaml"

# Patch Cilium config and restart it to pick up the changes
sudo k8s kubectl -n kube-system patch configmap cilium-config --type merge \
  --patch '{"data":{"bpf-lb-sock-hostns-only":"true"}}'
sudo k8s kubectl -n kube-system patch configmap cilium-config --type merge \
  --patch '{"data":{"cni-exclusive":"false"}}'
sudo k8s kubectl -n kube-system rollout restart ds/cilium

juju add-model kubeflow

# Add ceph
sudo snap install microceph
sudo microceph cluster bootstrap
sudo microceph disk add loop,4G,3
sudo microceph enable rgw
sudo radosgw-admin user create --uid=user --display-name=user --access-key=foo --secret-key=bar
