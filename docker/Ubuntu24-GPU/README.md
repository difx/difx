# GPU DiFX Apptainer Image

To build the Apptainer image of GPU DiFX (git branch 'gpudifx')	, open a terminal in this directory and run:

```bash
$ make build
```

The image is bootstrapped from official NVidia docker 'nvidia/cuda'
and adds UCX, OpenMPI, and GPU DiFX.

