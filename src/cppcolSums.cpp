#include <Rcpp.h>
using namespace Rcpp;
//' colSums
//' @param m A numeric matrix.
//' @returns A numeric vector.
//' @keywords internal
//' @noRd
//[[Rcpp::export]]
NumericVector cppcolSums(NumericMatrix m){
    int nrow=m.nrow(),ncol=m.ncol();
    NumericVector colsums(ncol);
    for(int j=0;j<ncol;j++){
        double colsum=0;
        for(int i=0;i<nrow;i++){
            colsum+=m(i,j);
        }
        colsums[j]=colsum;
    }
    return colsums;
}
