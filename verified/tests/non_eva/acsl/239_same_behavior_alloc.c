/* Issue #239: Logic_utils.is_same_behavior ignores b_allocation, dropping
 * frees p; when merging two declarations of f. */
/*@ requires p != \null;
    assigns \nothing; */
void f(int *p);

/*@ requires p != \null;
    assigns \nothing;
    frees p; */
void f(int *p);
