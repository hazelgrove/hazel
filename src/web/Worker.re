/* Web worker thread */
StdlibServed.load_sync();
WorkerServer.install_message_handler();
if (Option.is_some(StdlibServed.failure^)) {
  WorkerServer.post_message(NoLibrary);
};
