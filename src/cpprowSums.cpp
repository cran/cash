#include <Rcpp.h>
using namespace Rcpp;
//' rowSums
//' @param m A numeric matrix.
//' @returns A numeric vector.
//' @keywords internal
//' @noRd
//[[Rcpp::export]]
NumericVector cpprowSums(NumericMatrix m){
    int nrow=m.nrow(),ncol=m.ncol();
    NumericVector rowsums(nrow);
    for(int i=0;i<nrow;i++){
        double rowsum=0;
        for(int j=0;j<ncol;j++){
            rowsum+=m(i,j);
        }
        rowsums[i]=rowsum;
    }
    return rowsums;
}
