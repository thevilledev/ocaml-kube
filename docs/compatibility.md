# Kubernetes compatibility

## Policy

The client targets every Kubernetes minor release that upstream still lists as
an active branch. The normal upstream window is the newest three minors; a brief
four-release overlap can occur around a new minor release.

See the upstream [patch-release table](https://kubernetes.io/releases/patch-releases/)
and [version-skew policy](https://kubernetes.io/releases/version-skew-policy/)
for the current support window. The matrix retains 1.34 for regression coverage.

Compatibility means that the same source release passes the complete custom
resource integration scenario against the minor's real API server. It does not
mean that every alpha feature or every historical built-in API version is
available.

| Kubernetes | Status | Test environment |
| --- | --- | --- |
| 1.34 | CI lane and local matrix | kind v0.33 / node v1.34.11 |
| 1.35 | CI lane and local matrix | kind v0.33 / node v1.35.8 |
| 1.36 | CI lane and local matrix | kind v0.33 / node v1.36.4 |
| 1.37 | CI lane and local matrix | kind v0.33 / node v1.37.0 |
| 1.38 | Scheduled and manual integration lane | kind v0.33 node built from v1.38.0 release artifacts |

Pull requests and pushes to `main` run the complete scenario on 1.37, the
newest checksum-pinned node image published with kind v0.33. Monthly and
manual runs cover all five minors. The 1.38 lane builds its node image from
the Kubernetes release because kind v0.33 predates 1.38.

## Why one client release can span minors

The core client discovers API groups and resources at runtime and represents
unknown custom resources dynamically. Stable Kubernetes HTTP conventions,
`metav1` list/watch envelopes, JSON Patch, Merge Patch, and Server-Side Apply do
not require the client and server to share a minor version. Generated built-in
resource modules are versioned separately as `kube.api.v1_34` through
`kube.api.v1_38`, so schema updates do not force controller-runtime forks.

The reflector follows the upstream-required recovery sequence: on `410 Gone`, it
discards its cache, performs a fresh paginated LIST, and resumes from the returned
resource version. See the upstream [API concepts documentation](https://kubernetes.io/docs/reference/using-api/api-concepts/#efficient-detection-of-changes).

## Feature floor

The initial supported range deliberately starts at Kubernetes 1.34. All active
minors support CRD `apiextensions.k8s.io/v1`, watch bookmarks, status
subresources, Leases, and Server-Side Apply. Streaming initial events are exposed
as an opt-in client feature and require `resourceVersionMatch=NotOlderThan`.

Older clusters may work through the generic client but are not supported until a
repeatable compatibility lane proves them.
