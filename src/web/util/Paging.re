let switch_to = index => {
  WorkerClient.cancel();
  Updated.return(~historic=false, index);
};
