# pamsoft_grid_operator
 
```shell
docker build -t tercen/pamsoft_grid_qt_operator:1.0.12 .
```


##### Notes

Steps to install MCR in the rstudio image:

1. Upload the MCR to /home/rstudio/mcr/ ($MCRTMP) in the tercen-studio image

2. Create an installer_input.txt in $MCRTMP with the following content:

```
mode silent
destinationFolder /home/rstudio/mcr
agreeToLicense yes
product.MATLAB_Runtime___Core true
product.MATLAB_Runtime___Numerics true
product.MATLAB_Runtime___Image_Processing_Toolbox_Addin true
product.MATLAB_Runtime___Statistics_and_Machine_Learning_Toolbox_Addin true
```

3. Install pre-requisites libs
```
sudo apt-get install libxtst6
```

4. Install the MCR files  (Note that the it is necessary to pass the absolute path to the installer input file)
```
cd ~/mcr/
chmod +x install
chmod +x -R bin/
chmod +x -R sys/java/jre/glnxa64/jre/bin/
./install -inputfile /home/rstudio/MCR/tmp/installer_input.txt
```
5. Upload the standalone pamsoft_grid files to /mcr/exe and set execute permission to them (chmod +x)



##### Memory and parallelism

`memory_fit.R` sizes the run from the input instead of using constants:

- it asks Tercen for `0.16 GB + 320 B per crosstab row + 0.42 GB per CPU`
  (times a 1.5 safety factor) through `ctx$requestResources`, capped at 4 CPUs;
- it then starts only as many `pamsoft_grid` processes as fit in the memory
  limit the container actually received, reading the cgroup limit and the
  anonymous memory already in use. A run on a too-small booking degrades to
  fewer parallel processes instead of being OOM-killed (exit code 137). The
  decision and the RAM needed for full parallelism are written to the task log.

The coefficients were fitted on the anonymous memory peaks Tercen records on
each task (`stats_d_actual_ram_peak_anon`). Re-fit them when the MATLAB
runtime or the R parent changes noticeably. Unit tests:

```shell
docker run --rm --memory 2500m -v "$PWD":/op -w /op \
  --entrypoint Rscript pamgene/pamsoft_grid_qt_operator:1.4.2 tests/test_memory_fit.R
```
