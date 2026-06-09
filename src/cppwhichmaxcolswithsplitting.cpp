#include <Rcpp.h>
#include <vector>
using namespace Rcpp;
//' Output rowSums of dummy matrix indicating column maxima (0, 1, or split to tie-break)
//' @param m A numeric matrix.
//' @returns A numeric vector.
//' @keywords internal
//' @noRd
//[[Rcpp::export]]
NumericVector cppwhichmaxcolswithsplitting(NumericMatrix m){
    int nrow=m.nrow(),ncol=m.ncol();
    std::vector<int>indicesequal;
    NumericMatrix mout(nrow,ncol);
    for(int j=0;j<ncol;j++){
        double largest=m(0,j);
        int indexlargest=0;
        indicesequal.clear();
        indicesequal.push_back(indexlargest);
        for(int i=1;i<nrow;i++){
            if(m(i,j)>largest){
                largest=m(i,j);
                indexlargest=i;
                indicesequal.clear();
                indicesequal.push_back(indexlargest);
            }else if(m(i,j)==largest){
                indicesequal.push_back(i);
            }
        }
        int length=indicesequal.size();
        float len=indicesequal.size();
        for(int k=0;k<length;k++){
            int l=indicesequal[k];
            mout(l,j)=1/len;
        }
    }
    NumericVector rowsums;
    rowsums=rowSums(mout);
    return rowsums;
}
