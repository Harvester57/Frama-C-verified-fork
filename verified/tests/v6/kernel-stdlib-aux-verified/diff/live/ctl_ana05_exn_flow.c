/* Entry stub for exn_flow_probe.cmxs: populates test_exn_ctl with
 * try { throw 1; } catch (int e) {} and invokes Exn_flow.remove_exn. */
int test_exn_ctl(void) { return 0; }
int main(void) { return test_exn_ctl(); }
