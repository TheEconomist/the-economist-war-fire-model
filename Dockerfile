FROM condaforge/mambaforge

RUN apt-get update
RUN apt-get install -y git git-lfs libcurl4-openssl-dev 

COPY requirements.txt .

RUN mamba install -y --file requirements.txt

# Keep checkout's Git separate from the pinned R environment.
RUN mamba create -y --prefix /opt/isw-git --override-channels -c conda-forge 'git>=2.28' \
    && /opt/isw-git/bin/git --version
ENV PATH="/opt/isw-git/bin:${PATH}"
