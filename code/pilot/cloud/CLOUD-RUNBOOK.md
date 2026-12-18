# Cloud runbook (portability prototype, PI ruling 2026-10-21m Part 2)

One container image, one search per instance, no cluster. Worker counts are frozen: 16 for a search, 19 for a
certification evaluation (certification stays on the shared university cluster). Results never depend on the machine's core count, only on
`SLURM_CPUS_PER_TASK`, which the scripts set.

## 1. Build the image (any Linux machine with Docker; done locally on 2026-10-21)

```bash
pilot/cloud/build_context.sh ~/pilot_r1/cloud/ctx          # sources, engines, F0 1863cecb, harness (md5-checked)
cp pilot/cloud/* ~/pilot_r1/cloud/ctx/harness/pilot/cloud/  # current runner scripts into the context
docker build --network host -t atbo-cloud:proto -f pilot/cloud/Dockerfile ~/pilot_r1/cloud/ctx
docker save atbo-cloud:proto | gzip > atbo-cloud-proto.tar.gz  # portable copy
```

`/opt/atbo/MANIFEST.txt` inside the image lists every version (compiler, OpenBLAS, R, each library's BATON and
evolveTrial build fields, `.so` and `.rdb` md5s, all CRAN packages). `--network host` is only needed on this laptop
(Docker's bridge DNS does not resolve here).

## 2. Equivalence gate on the cloud platform (repeat on the chosen instance type before any Tier 1 search)

```bash
docker run --rm -v ~/pilot_r1/verify_stageA:/ref:ro -v $PWD/out:/out atbo-cloud:proto \
  bash /opt/atbo/harness/pilot/cloud/run_prototype.sh <tag> all
cat out/<tag>/EQUIV-RESULT.txt    # last line: CLOUD-EQUIV: PASS-BITWISE / NOT BITWISE
```

The reference directory (the shared university cluster outputs eqC1021/ and saC1021/, about 200 MB) is copied to the instance with the
image. The rule in `compare_equiv.R` is fixed; do not edit it after a run.

Local result 2026-10-21 (laptop stand-in): PASS-BITWISE 88/88; R23 search evaluation (R = 3,000, 16 workers) 102 s
median on a 20-core laptop, 1.2-1.4x slower than the shared university cluster on identical tasks. Repeat both on the cloud instance
(`docs/reviews/jasa_round1/rev2-now/CLOUD-PORTABILITY-REPORT.md`).

## 3. AWS (c7i.12xlarge: 48 vCPU = 24 physical cores, 96 GiB)

What the PI sets up once:
1. An AWS account (or a UNC-provided one) with billing access. Install AWS CLI v2 locally and run `aws configure sso`
   (or `aws configure` with an access key for an IAM user restricted to EC2, S3 and ECR in one region).
2. An S3 bucket for outputs, e.g. `s3://LAB-atbo-cloud/`, and an ECR repository `atbo-cloud` (or upload the
   saved image tarball to the bucket and `docker load` it on the instance).
3. Budget guard: AWS Budgets, monthly budget equal to the cap in dollars, alerts at 50, 80 and 100 percent to
   anonymous@example.org, plus a budget action that stops EC2 instances at 100 percent. Also request the on-demand vCPU quota
   for standard (C) instances: 48 vCPU per concurrent instance.

Per search (the coordinator runs this; no PI step):
```bash
aws ec2 run-instances --instance-type c7i.12xlarge --image-id <Amazon Linux 2023 or Ubuntu 24.04 AMI> \
  --count 1 --instance-initiated-shutdown-behavior terminate \
  --block-device-mappings 'DeviceName=/dev/xvda,Ebs={VolumeSize=60}' \
  --iam-instance-profile Name=atbo-s3-ecr --user-data file://user_data.sh --tag-specifications \
  'ResourceType=instance,Tags=[{Key=project,Value=atbo-tier1}]'
```
`user_data.sh`: install Docker, pull the image, run the search command with `SLURM_CPUS_PER_TASK=16`, then
`aws s3 sync /out s3://.../<search id>/` and `shutdown -h now` (the instance terminates itself, so an instance cannot
outlive its job). A hard wall limit is `timeout <hours>h docker run ...` inside the user data, set from the search's
historical wall plus margin, as the shared university cluster `--time` was.

## 4. GCP (comparable: c3d-highcpu-60 = 30 physical cores, or c3-highcpu-44 = 22 physical cores)

C3 has no 48-vCPU shape. c3-highcpu-44 (22 cores) still exceeds the 16 search workers plus the BATON master;
c3d-highcpu-60 matches the AWS core count most closely.

PI setup: a GCP project with billing, `gcloud` CLI (`gcloud init`, `gcloud auth login`), Artifact Registry repository
for the image, a Cloud Storage bucket for outputs, and a billing budget with alerts at 50/80/100 percent (budgets alert;
to stop spending automatically, a Pub/Sub budget notification triggers a small Cloud Function that disables billing or
stops instances, or simply rely on self-deleting instances with `--max-run-duration`).

```bash
gcloud compute instances create atbo-<search id> --machine-type c3d-highcpu-60 --zone us-east4-a \
  --image-family cos-stable --image-project cos-cloud --boot-disk-size 60GB \
  --max-run-duration <hours>h --instance-termination-action DELETE \
  --metadata-from-file startup-script=startup.sh --scopes storage-rw
```
`startup.sh` mirrors the AWS user data (`docker run`, `gsutil -m rsync -r /out gs://.../<search id>/`, then
`shutdown -h now`).

## 5. Budget accounting

The Tier 1 ledger stays in core-hours (cap 3,400). A cloud instance is billed per instance-hour; charge each
instance-hour as its physical cores (24 core-h on c7i.12xlarge), which overstates use relative to 16 workers and so
keeps the ledger conservative. The coordinator records instance id, start, stop and type per search, sums them before
each launch, and refuses a launch whose worst case (remaining searches x wall limit x 24) would pass the cap. Spot
instances are not used: an interrupted search cannot be resumed without changing the search (chunking was rejected).

## 6. Outputs

Each instance syncs `/out/<search id>/` (BATON result objects, evaluation history, logs, MANIFEST.txt) to the bucket
before it shuts down. Locally: `aws s3 sync s3://.../ ~/pilot_r1/cloud/tier1/` (or `gsutil -m rsync -r`), then
SHA256SUMS as for the shared university cluster copies. Certification of the selected designs runs on the shared university cluster at 19 workers with fresh
seeds, unchanged.
